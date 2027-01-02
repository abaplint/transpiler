import * as abaplint from "@abaplint/core";
import * as StatementTranspilers from "./statements";
import * as ExpressionTranspilers from "./expressions";
import * as StructureTranspilers from "./structures";
import {IStatementTranspiler} from "./statements/_statement_transpiler";
import {IExpressionTranspiler} from "./expressions/_expression_transpiler";
import {IStructureTranspiler} from "./structures/_structure_transpiler";
import {Chunk} from "./chunk";
import {ConstantTranspiler} from "./expressions";
import {ITranspilerOptions} from "./types";
import {DEFAULT_KEYWORDS} from "./keywords";
import {TypeFactoryRegistry} from "./type_factory_registry";
import {TranspileTypes} from "./transpile_types";
import {InlineDeclarations} from "./inline";

type IReference = ReturnType<abaplint.ISpaghettiScopeNode["getData"]>["references"][number];

/** the references of one scope, by where they start: built once per scope,
 *  so finding the reference at a token no longer walks every reference of
 *  the scope for every token, which made a long method quadratic */
const REFERENCE_INDEX = new WeakMap<readonly IReference[], {plain: Map<string, number[]>, virtual: Map<string, number[]>}>();

/** the references of a scope whose start equals the token's start, in the
 *  scope's own order -- the same set and order the linear scan found:
 *  Position.equals compares row and column, a VirtualPosition compares its
 *  virtual row and column and only with another VirtualPosition */
export function referencesAt(scope: abaplint.ISpaghettiScopeNode, token: abaplint.Token): IReference[] {
  const references = scope.getData().references;
  let index = REFERENCE_INDEX.get(references);
  if (index === undefined) {
    index = {plain: new Map(), virtual: new Map()};
    references.forEach((r, n) => {
      const start = r.position.getStart();
      const key = start instanceof abaplint.VirtualPosition
        ? start.vrow + ":" + start.vcol
        : start.getRow() + ":" + start.getCol();
      const map = start instanceof abaplint.VirtualPosition ? index!.virtual : index!.plain;
      const list = map.get(key);
      if (list === undefined) {
        map.set(key, [n]);
      } else {
        list.push(n);
      }
    });
    REFERENCE_INDEX.set(references, index);
  }
  const start = token.getStart();
  const found = [...(index.plain.get(start.getRow() + ":" + start.getCol()) ?? [])];
  if (start instanceof abaplint.VirtualPosition) {
    found.push(...(index.virtual.get(start.vrow + ":" + start.vcol) ?? []));
    found.sort((a, b) => a - b);
  }
  return found.map(n => references[n]);
}

export class Traversal {
  private readonly spaghetti: abaplint.ISpaghettiScope;
  private readonly file: abaplint.ABAPFile;
  private readonly obj: abaplint.ABAPObject;
  private sqlInferredType: abaplint.AbstractType | undefined;
  private readonly doOrWhileIndexBackups: Map<abaplint.Nodes.StatementNode, string> = new Map();
  private readonly statementsInsideLoop: WeakSet<abaplint.Nodes.StatementNode> = new WeakSet();
  private readonly enclosingDoOrWhile: WeakMap<abaplint.Nodes.StatementNode, abaplint.Nodes.StatementNode> = new WeakMap();
  /** DATA, CONSTANTS and FIELD-SYMBOLS nested in blocks, already declared in front of the block */
  private readonly declaredEarly: WeakSet<abaplint.INode> = new WeakSet();
  private emittingEarly = false;
  private blockDepth = 0;
  public readonly reg: abaplint.IRegistry;
  public readonly options: ITranspilerOptions | undefined;
  public readonly typeFactories: TypeFactoryRegistry | undefined;
  /** set when the executable program level code is collected into the program's main function,
   * shared with the traversals of its INCLUDEs, see traverseProgramLevel */
  public programMain: Chunk | undefined = undefined;

  public constructor(spaghetti: abaplint.ISpaghettiScope, file: abaplint.ABAPFile,
                     obj: abaplint.ABAPObject, reg: abaplint.IRegistry, options?: ITranspilerOptions,
                     typeFactories?: TypeFactoryRegistry) {
    this.spaghetti = spaghetti;
    this.file = file;
    this.obj = obj;
    this.reg = reg;
    this.options = options;
    this.typeFactories = typeFactories;
    this.buildStatementContext();
  }

  public toType(type: abaplint.AbstractType, options?: {packedDecimals?: number}): string {
    return TranspileTypes.toType(type, options, this.typeFactories, t => this.findEnumValueNames(t));
  }

  public declare(type: abaplint.TypedIdentifier): string {
    return TranspileTypes.declare(type, this.typeFactories, t => this.findEnumValueNames(t));
  }

  public declareStaticSkipVoid(pre: string, type: abaplint.TypedIdentifier): string {
    return TranspileTypes.declareStaticSkipVoid(pre, type, this.typeFactories, t => this.findEnumValueNames(t));
  }

  /** Build file-level control-flow context once instead of rescanning all
   * preceding statements for every DATA, CHECK, EXIT, and RETURN. */
  private buildStatementContext(): void {
    const loopStack: abaplint.Nodes.StatementNode[] = [];
    const doOrWhileStack: abaplint.Nodes.StatementNode[] = [];

    for (const statement of this.file.getStatements()) {
      const get = statement.get();
      if (get instanceof abaplint.Statements.Loop
          || get instanceof abaplint.Statements.While
          || get instanceof abaplint.Statements.SelectLoop
          || get instanceof abaplint.Statements.Do) {
        loopStack.push(statement);
      } else if (get instanceof abaplint.Statements.EndLoop
          || get instanceof abaplint.Statements.EndWhile
          || get instanceof abaplint.Statements.EndSelect
          || get instanceof abaplint.Statements.EndDo) {
        loopStack.pop();
      }

      if (loopStack.length > 0) {
        this.statementsInsideLoop.add(statement);
      }

      if (get instanceof abaplint.Statements.While
          || get instanceof abaplint.Statements.Do) {
        doOrWhileStack.push(statement);
      } else if (get instanceof abaplint.Statements.EndWhile
          || get instanceof abaplint.Statements.EndDo) {
        doOrWhileStack.pop();
      }

      const enclosing = doOrWhileStack[doOrWhileStack.length - 1];
      if (enclosing !== undefined) {
        this.enclosingDoOrWhile.set(statement, enclosing);
      }
    }
  }

  public static escapeNamespace(name: string | undefined) {
    return name?.replace(/\//g, "$");
  }

  /** appended to "ref.get()" where a method is called through a reference which can be initial,
   *  "(ref.get() ?? abap.throwRefIsInitial())" raises CX_SY_REF_IS_INITIAL instead of a TypeError */
  public static readonly REF_IS_INITIAL = " ?? abap.throwRefIsInitial()";

  /** the self reference "me", it is a FieldChain in eg. MethodCallChain and a SourceField in eg. MethodSource */
  public static isMe(node: abaplint.Nodes.ExpressionNode
    | abaplint.Nodes.TokenNode
    | abaplint.Nodes.StructureNode): boolean {

    return (node.get() instanceof abaplint.Expressions.FieldChain
      || node.get() instanceof abaplint.Expressions.SourceField)
      && node.concatTokens().toLowerCase() === "me";
  }

  public static prefixVariable(name: string | undefined) {
    if (name && DEFAULT_KEYWORDS.has(name)) {
      return "$" + name;
    }
    return name + "";
  }

  /** the javascript function name of a FORM, from the FormName expression or the ABAP name. FORM names
   * can contain dashes, eg. "top-of-page", and namespaces, all references must use this */
  public static formName(name: abaplint.Nodes.ExpressionNode | string): string {
    const abap = typeof name === "string" ? name : name.concatTokens();
    return Traversal.prefixVariable(Traversal.escapeNamespace(abap.toLowerCase())!.replace(/-/g, "$"));
  }

  public static isBracketComponent(name: string): boolean {
    return name.match(/^\d/) !== null || name.includes("/") || name.startsWith("%");
  }

  /** the access to a component of a structure, in brackets if the name is not a javascript identifier */
  public static componentAccess(name: string): string {
    return Traversal.isBracketComponent(name) ? `.get()["${name.toLowerCase()}"]` : ".get()." + name;
  }

  public getCurrentObject(): abaplint.ABAPObject {
    return this.obj;
  }

  /** true if the file is part of the current object, include programs are inlined into the object using them */
  public isCurrentObjectFile(filename: string): boolean {
    if (this.getCurrentObject().getABAPFileByName(filename) !== undefined) {
      return true;
    }
    const found = this.findObjectForFilename(filename);
    return found instanceof abaplint.Objects.Program && found.isInclude();
  }

  /** the object containing the file, undefined if the file is not in the registry */
  private findObjectForFilename(filename: string): abaplint.IObject | undefined {
    const file = this.reg.getFileByName(filename);
    return file === undefined ? undefined : this.reg.findObjectForFile(file);
  }

  public traverse(node: abaplint.INode | undefined): Chunk {
    if (node instanceof abaplint.Nodes.StructureNode) {
      return this.traverseStructure(node);
    } else if (node instanceof abaplint.Nodes.StatementNode) {
      return this.traverseStatement(node);
    } else if (node instanceof abaplint.Nodes.ExpressionNode) {
      return this.traverseExpression(node);
    } else if (node === undefined) {
      // perhaps the file contains syntax errors? these are not reported for dependencies
      throw new Error("Traverse, node undefined, " + this.getFilename());
    } else {
      throw new Error("Traverse, unexpected node type");
    }
  }

  public getFilename(): string {
    return this.file.getFilename();
  }

  /** source position attached to raised exceptions as EXTRA_CX, read by CX_ROOT->GET_SOURCE_POSITION */
  public buildExtraCX(node: abaplint.INode): string {
    return `{"INTERNAL_FILENAME": "${this.getFilename()}","INTERNAL_LINE": ${node.getFirstToken().getStart().getRow()}}`;
  }

  public getFile(): abaplint.ABAPFile {
    return this.file;
  }

  /** a traversal of another file of the current object, or of an include program expanded into it,
   * undefined if the file is not part of the object */
  public forFile(filename: string): Traversal | undefined {
    if (filename === this.getFilename()) {
      return this;
    } else if (this.isCurrentObjectFile(filename) === false) {
      return undefined;
    }
    const obj = this.findObjectForFilename(filename);
    const file = obj instanceof abaplint.ABAPObject ? obj.getABAPFileByName(filename) : undefined;
    return file === undefined ? undefined
      : new Traversal(this.spaghetti, file, this.obj, this.reg, this.options, this.typeFactories);
  }

  public getSpaghetti(): abaplint.ISpaghettiScope {
    return this.spaghetti;
  }

  public isSourceMapEnabled(): boolean {
    return this.options?.ignoreSourceMap !== true;
  }

  /** finds a statement in the _current_ file given a position */
  public findStatementInFile(pos: abaplint.Position): abaplint.Nodes.StatementNode | undefined {
    for (const s of this.file.getStatements()) {
      if (pos.isBetween(s.getStart(), s.getEnd())) {
        return s;
      }
    }
    return undefined;
  }

  private scopeCache: {
    cov: {start: abaplint.Position, end: abaplint.Position},
    filename: string,
    node: abaplint.ISpaghettiScopeNode
  } | undefined = undefined;

  /** MODIFY name. and DELETE name [FROM wa].: the name is a database table unless it is a variable of table type */
  public isDatabaseShortForm(target: abaplint.Nodes.ExpressionNode | undefined): boolean {
    if (target === undefined || target.getChildren().length !== 1) {
      return false;
    }
    const token = target.getFirstToken();
    const type = this.findCurrentScopeByToken(token)?.findVariable(token.getStr())?.getType();
    return !(type instanceof abaplint.BasicTypes.TableType);
  }

  /** the source is an IMPORTING parameter passed by reference, or a part of it: a component,
   *  an offset/length or a table expression, not what a reference in it points to. The kernel
   *  write-protects such a data object, and every field symbol and data reference made from it */
  public isReadOnlyParameter(source: abaplint.Nodes.ExpressionNode | undefined): boolean {
    const children = source?.getChildren();
    if (children === undefined || children.length !== 1 || !(children[0].get() instanceof abaplint.Expressions.FieldChain)) {
      return false;
    }
    const chain = children[0] as abaplint.Nodes.ExpressionNode;
    const first = chain.getFirstChild();
    if (!(first?.get() instanceof abaplint.Expressions.SourceField)) {
      return false;
    }
    for (const c of chain.getChildren()) {
      if (c.get() instanceof abaplint.Expressions.Dereference
          || (c instanceof abaplint.Nodes.TokenNode && (c.getFirstToken().getStr() === "->" || c.getFirstToken().getStr() === "=>"))) {
        return false;
      }
    }
    const token = first!.getFirstToken();
    const meta = this.findCurrentScopeByToken(token)?.findVariable(token.getStr())?.getMeta() || [];
    return meta.includes(abaplint.IdentifierMeta.MethodImporting)
      && !meta.includes(abaplint.IdentifierMeta.PassByValue)
      && !meta.includes(abaplint.IdentifierMeta.EventParameter);
  }

  public findCurrentScopeByToken(token: abaplint.Token) {
    const filename = this.file.getFilename();

    if (this.scopeCache
        && this.scopeCache.filename === filename
        && token.getEnd().isBetween(this.scopeCache.cov.start, this.scopeCache.cov.end)) {
      return this.scopeCache.node;
    }

    const node = this.spaghetti.lookupPosition(token.getStart(), filename);

// note: cache only works for leafs, as parent nodes cover multiple leaves
    if (node && node.getChildren().length === 0) {
      this.scopeCache = {
        cov: node.calcCoverage(),
        filename: filename,
        node: node,
      };
    } else {
      this.scopeCache = undefined;
    }

    if (node === undefined
        && this.obj instanceof abaplint.Objects.FunctionGroup
        && this.obj.getInclude(filename.split(".")[2].replace(/#/g, "/"))) {
      // code of an INCLUDE outside FORMs, methods and function modules is at the level of the function group, eg. the
      // DATA of the TOP include and the constants their VALUE names
      return this.spaghetti.getFirstChild()?.getFirstChild();
    }

    if (node === undefined
        && this.obj instanceof abaplint.Objects.Program
        && this.obj.getABAPFileByName(filename) === undefined
        && this.isCurrentObjectFile(filename)) {
      // INCLUDE in program, the program level scope only covers the main file
      return this.spaghetti.getFirstChild()?.getFirstChild();
    }

    if (node === undefined
        && this.obj instanceof abaplint.Objects.Class
        && this.isCurrentObjectFile(filename)) {
      // the local types, constants and data of a class pool, outside its local classes, are in its global scope
      return this.spaghetti.getFirstChild();
    }

    return node;
  }

  public getSQLInferredType(): abaplint.AbstractType | undefined {
    return this.sqlInferredType;
  }

  public traverseWithTableContext(tableName: string, expressionNode: abaplint.Nodes.ExpressionNode): Chunk {
    const tabl = this.reg.getObject("TABL", tableName) as abaplint.Objects.Table | undefined;
    this.sqlInferredType = tabl?.parseType(this.reg);
    const result = this.traverse(expressionNode);
    this.sqlInferredType = undefined;
    return result;
}

  public getInterfaceDefinition(token: abaplint.Token): abaplint.IInterfaceDefinition | undefined {
    let scope = this.findCurrentScopeByToken(token);

    while (scope !== undefined) {
      if (scope.getIdentifier().stype === abaplint.ScopeType.Interface) {
        return scope.findInterfaceDefinition(scope?.getIdentifier().sname);
      }
      scope = scope.getParent();
    }

    return undefined;
  }

  public getClassDefinition(token: abaplint.Token): abaplint.IClassDefinition | undefined {
    let scope = this.findCurrentScopeByToken(token);

    while (scope !== undefined) {
      if (scope.getIdentifier().stype === abaplint.ScopeType.ClassImplementation
          || scope.getIdentifier().stype === abaplint.ScopeType.ClassDefinition) {

        return scope.findClassDefinition(scope?.getIdentifier().sname);
      }
      scope = scope.getParent();
    }

    return undefined;
  }

  private isPrivateAttribute(token: abaplint.Token): boolean {
    const scope = this.findCurrentScopeByToken(token);
    if (scope === undefined) {
      throw new Error("isPrivateAttribute, unable to lookup position");
    }

    const name = token.getStr();
    if (name.toLowerCase() === "me") {
      return false;
    }
    const found = scope.findVariable(name);
    if (found instanceof abaplint.Types.ClassAttribute
        && found.getVisibility() === abaplint.Visibility.Private) {
      return true;
    }
    return false;
  }

  private isClassAttribute(token: abaplint.Token): boolean {
    const scope = this.findCurrentScopeByToken(token);
    if (scope === undefined) {
      throw new Error("isClassAttribute, unable to lookup position");
    }

    const name = token.getStr();
    if (name.toLowerCase() === "me") {
      return true;
    }
    const found = scope.findScopeForVariable(name);
    if (found && (found.stype === abaplint.ScopeType.MethodInstance
        || found.stype === abaplint.ScopeType.ClassImplementation)) {
      return true;
    }
    return false;
  }

  public prefixAndName(t: abaplint.Token, filename?: string): string {
    let name = t.getStr().toLowerCase().replace(/^!/, "");

    if (filename && this.isCurrentObjectFile(filename) === false) {
      // the prefix is from a different object
      const found = this.findObjectForFilename(filename);
      if (found instanceof abaplint.Objects.Interface) {
        return Traversal.escapeNamespace(this.lookupClassOrInterface(found.getName(), t)) + "." + found.getName().toLowerCase() + "$" + name;
      } else if (found) {
        return Traversal.escapeNamespace(this.lookupClassOrInterface(found.getName(), t)) + "." + name;
      }
    }

    const className = this.isStaticClassAttribute(t);
    if (className) {
      name = Traversal.escapeNamespace(className) + "." + name;
    } else if (name === "super") {
      return name;
    } else if (this.isClassAttribute(t)) {
      let escaped = Traversal.escapeNamespace(name);
      if (this.isPrivateAttribute(t)) {
        escaped = "#" + escaped;
      }
      name = "this." + escaped;
    } else if (this.isBuiltinVariable(t)) {
      name = "abap.builtin." + name.toLowerCase().replace("%", "$");
    } else if (this.isTypePool(t)) {
      const tp = this.isTypePool(t);
      name = `abap.TypePools["${tp}"].` + name.toLowerCase();
    }
    return name;
  }

  private isStaticClassAttribute(token: abaplint.Token): string | undefined {
    const scope = this.findCurrentScopeByToken(token);
    if (scope === undefined) {
      throw new Error(`isStaticClassAttribute, unable to lookup position, ${token.getStr()},${token.getRow()},${token.getCol()},` +
        this.file.getFilename());
    }

    const name = token.getStr();
    const found = scope.findScopeForVariable(name);
    const id = scope.findVariable(name);
    if (found && id
        && id.getMeta().includes(abaplint.IdentifierMeta.Static)
        && found.stype === abaplint.ScopeType.ClassImplementation) {
//      console.dir(found.sname);
      return found.sname.toLowerCase();
    }
    return undefined;
  }

    /** withInterfaces: also the methods of the interfaces the class implements, named INTF~METH,
     *  as in the methods of cl_abap_classdescr */
    public buildMethods(def: abaplint.IClassDefinition | abaplint.IInterfaceDefinition | undefined,
                        scope?: abaplint.ISpaghettiScopeNode, withInterfaces = false): string[] {
    const methods: string[] = [];
    if (def === undefined) {
      return methods;
    }

    const methodDefinitions = def.getMethodDefinitions();
    if (methodDefinitions === undefined) {
      // abaplint registers a definition before reading it, and stops reading at the first thing it cannot find
      const superClass = def.getSuperClass();
      const reason = superClass ? `its super class ${superClass} is not known` : "a super class, interface or type it names is not known";
      throw new Error(`${this.getFilename()}: the definition of ${def.getName()} could not be read: ${reason}`);
    }

    const names = new Set<string>();
    for (const m of methodDefinitions.getAll()) {
      names.add(m.getName().toUpperCase());
      methods.push(this.buildMethod(m.getName(), m, m.getVisibility()));
    }

    // an alias for an interface method is listed under its own name, pointing to the method
    for (const a of def.getAliases() || []) {
      const [intfName, methodName] = a.getComponent().split("~");
      if (methodName === undefined) {
        continue;
      }
      const aliased = this.findInterfaceDefinition(intfName, scope)?.getMethodDefinitions()?.getByName(methodName);
      if (aliased === undefined) {
        // not a method, or the interface is unknown
        continue;
      }
      methods.push(this.buildMethod(a.getName(), aliased, a.getVisibility(), a.getComponent()));
    }

    if (withInterfaces) {
      const visited = new Set<string>();
      for (const impl of def.getImplementing()) {
        this.buildInterfaceMethods(impl.name, scope, methods, names, visited);
      }
    }

    return methods;
  }

  /** the methods of the interface and of the interfaces it includes, each named by the interface
   *  that declares it, names holds the method names already listed, visited the interfaces */
  private buildInterfaceMethods(intfName: string, scope: abaplint.ISpaghettiScopeNode | undefined,
                                methods: string[], names: Set<string>, visited: Set<string>) {
    const prefix = intfName.toUpperCase() + "~";
    if (visited.has(prefix)) {
      // included more than once
      return;
    }
    visited.add(prefix);

    const idef = this.findInterfaceDefinition(intfName, scope);
    if (idef === undefined) {
      // unknown or void interface
      return;
    }

    for (const m of idef.getMethodDefinitions()?.getAll() || []) {
      const name = prefix + m.getName().toUpperCase();
      if (names.has(name) === false) {
        names.add(name);
        methods.push(this.buildMethod(name, m, m.getVisibility()));
      }
    }

    for (const inner of idef.getImplementing()) {
      this.buildInterfaceMethods(inner.name, scope, methods, names, visited);
    }
  }

  private buildMethod(name: string, m: abaplint.IMethodDefinition, visibility: abaplint.Visibility, aliasFor?: string): string {
    const optionalNames = m.getParameters().getOptional().map(o => o.toUpperCase());

    const parameters: string[] = [];
    for (const p of m.getParameters().getAll()) {
      const type = this.toType(p.getType());
      const optional = optionalNames.includes(p.getName().toUpperCase()) ? "X" : " ";

      let pKind = "";
      if (pKind === "") {
        pKind = m.getParameters().getImporting().find((t) => {return t.getName() === p.getName();}) ? "I" : "";
      }
      if (pKind === "") {
        pKind = m.getParameters().getChanging().find((t) => {return t.getName() === p.getName();}) ? "C" : "";
      }
      if (pKind === "") {
        pKind = m.getParameters().getExporting().find((t) => {return t.getName() === p.getName();}) ? "E" : "";
      }
      if (pKind === "") {
        pKind = m.getParameters().getReturning()?.getName() === p.getName() ? "R" : "";
      }

      parameters.push(`"${p.getName().toUpperCase()}": {"type": () => {return ${type
        };}, "is_optional": "${optional
        }", "parm_kind": "${pKind
        }", "type_name": "${p.getType().constructor.name}"}`);
    }

    // only written when set, a method without them is described as before
    let extra = "";
    if (m.isStatic() === true) {
      extra += `"is_class": "X", `;
    }
    if (m.getRaising().length > 0) {
      extra += `"exceptions": [${m.getRaising().map(e => `"${e.toUpperCase()}"`).join(", ")}], `;
    }
    if (aliasFor !== undefined) {
      extra += `"alias_for": "${aliasFor.toUpperCase()}", `;
    }

    return `"${name.toUpperCase()}": {"visibility": "${
      this.mapVisibility(visibility)}", ${extra}"parameters": {${
      parameters.join(", ")}}}`;
  }

  private mapVisibility(vis: abaplint.Visibility) {
    switch (vis) {
      case abaplint.Visibility.Private:
        return "I";
      case abaplint.Visibility.Protected:
        return "O";
      default:
        return "U";
    }
  }

  public buildAttributes(def: abaplint.IClassDefinition | abaplint.IInterfaceDefinition | undefined,
                         scope: abaplint.ISpaghettiScopeNode | undefined,
                         prefix = ""): Set<string> {
    // using a Set to avoid duplicates from nested identical interfaces
    const attr: Set<string> = new Set<string>();
    if (def === undefined) {
      return attr;
    }

    for (const a of def.getAttributes()?.getAll() || []) {
      const type = this.toType(a.getType());
      const runtime = this.mapVisibility(a.getVisibility());
      const isClass = a.getMeta().includes(abaplint.IdentifierMeta.Static) ? "X" : " ";
      const isReadOnly = a.getMeta().includes(abaplint.IdentifierMeta.AttributeReadOnly) ? "X" : " ";
      attr.add(`"${prefix + a.getName().toUpperCase()}": {"type": () => {return ${type};}, "visibility": "${
        runtime}", "is_constant": " ", "is_class": "${isClass}", "is_read_only": "${isReadOnly}"}`);
    }

    for (const a of def.getAttributes()?.getConstants() || []) {
      const type = this.toType(a.getType());
      let runtime: string;
      switch (a.getVisibility()) {
        case abaplint.Visibility.Private:
          runtime = "I";
          break;
        case abaplint.Visibility.Protected:
          runtime = "O";
          break;
        default:
          runtime = "U";
      }
      attr.add(`"${prefix + a.getName().toUpperCase()}": {"type": () => {return ${type};}, "visibility": "${
        runtime}", "is_constant": "X", "is_class": "X", "is_read_only": " "}`);
    }

    for (const impl of def.getImplementing()) {
      const idef = this.findInterfaceDefinition(impl.name, scope);
      this.buildAttributes(idef, scope, impl.name.toUpperCase() + "~").forEach(a => attr.add(a));
    }

    return attr;
  }

  public isBuiltinMethod(token: abaplint.Token): boolean {
    const scope = this.findCurrentScopeByToken(token);
    if (scope === undefined) {
      return false;
    }

    for (const r of referencesAt(scope, token)) {
      if (r.referenceType === abaplint.ReferenceType.BuiltinMethodReference) {
        return true;
      }
    }
    return false;
  }

  public isSQLConversion(token: abaplint.Token): string | undefined {
    const scope = this.findCurrentScopeByToken(token);
    for (const s of scope?.getData().sqlConversion || []) {
      if (s.token.getStart().equals(token.getStart())) {
        return s.fieldName;
      }
    }
    return undefined;
  }

  public findMethodReference(token: abaplint.Token, scope: abaplint.ISpaghettiScopeNode | undefined):
  undefined | {def: abaplint.Types.MethodDefinition, name: string} {
    let candidate: undefined | {def: abaplint.Types.MethodDefinition, name: string} = undefined;

    if (scope === undefined) {
      return undefined;
    }

    for (const r of referencesAt(scope, token)) {
      if (r.referenceType === abaplint.ReferenceType.MethodReference
          && r.resolved instanceof abaplint.Types.MethodDefinition) {
        let name = r.resolved.getName();
        if (r.extra?.ooName && r.extra?.ooType === "INTF") {
          name = r.extra.ooName + "$" + name;
        }

        candidate = {def: r.resolved, name};
        if (token.getStart() instanceof abaplint.VirtualPosition
          && name.toLowerCase().includes(token.getStr().toLowerCase()) === false) {
          // if its macros and they are nested everything can go wrong, so try looking for a better candidate
          continue;
        }
        return candidate;
      } else if (r.referenceType === abaplint.ReferenceType.BuiltinMethodReference) {
        const def = r.resolved as abaplint.Types.MethodDefinition;
        const name = def.getName();

        return {def, name};
      }
    }

    return candidate;
  }

  private isBuiltinVariable(token: abaplint.Token): boolean {
    const scope = this.findCurrentScopeByToken(token);
    if (scope === undefined) {
      throw new Error("isBuiltin, unable to lookup position");
    }

    const name = token.getStr();
    const found = scope.findScopeForVariable(name);
    if (found && found.stype === abaplint.ScopeType.BuiltIn) {
      return true;
    }
    return false;
  }

  public isTypePool(token: abaplint.Token): string | undefined {
    const ref = this.findReadOrWriteReference(token);
    if (ref?.getFilename().endsWith(".type.abap")) {
      return this.findObjectForFilename(ref.getFilename())?.getName();
    }
    return undefined;
  }

  // narrows the current type context of a chain, ie. "ls_struct-comp" or "lt_tab[ 1 ]-comp"
  public static narrowContextComponent(context: abaplint.AbstractType | undefined, name: string): abaplint.AbstractType | undefined {
    const structure = Traversal.dereferenceContext(context);
    if (structure instanceof abaplint.BasicTypes.StructureType) {
      return structure.getComponentByName(name);
    }
    return undefined;
  }

  // narrows the current type context of a chain, ie. "lo_ref->attr"
  public narrowContextAttribute(context: abaplint.AbstractType | undefined, name: string,
                                scope: abaplint.ISpaghettiScopeNode | undefined): abaplint.AbstractType | undefined {
    if (context instanceof abaplint.BasicTypes.ObjectReferenceType === false) {
      return undefined;
    }
    let identifierName: string | undefined = (context as abaplint.BasicTypes.ObjectReferenceType).getIdentifierName();
    const visited = new Set<string>();
    while (identifierName !== undefined && visited.has(identifierName.toUpperCase()) === false) {
      visited.add(identifierName.toUpperCase());
      const def: abaplint.IClassDefinition | abaplint.IInterfaceDefinition | undefined =
        this.findClassDefinition(identifierName, scope) || this.findInterfaceDefinition(identifierName, scope);
      if (def === undefined) {
        return undefined;
      }
      const type = def.getAttributes().findByName(name)?.getType();
      if (type !== undefined) {
        return type;
      }
      identifierName = def.getSuperClass();
    }
    return undefined;
  }

  private static dereferenceContext(context: abaplint.AbstractType | undefined): abaplint.AbstractType | undefined {
    let ret = context;
    if (ret instanceof abaplint.BasicTypes.TableType) {
      ret = ret.getRowType();
    }
    if (ret instanceof abaplint.BasicTypes.DataReference) {
      ret = ret.getType();
    }
    return ret;
  }

  // returns the interface name if interfaced
  public isInterfaceAttribute(token: abaplint.Token): string | undefined {
    const ref = this.findReadOrWriteReference(token);
    if (ref === undefined) {
      return undefined;
    }

    // local, also when the interface is declared in another include of the same object,
    // eg. a local interface in the locals_imp of a class, used in its test classes
    if (ref.getFilename() === this.getFilename()) {
      const scope = this.findCurrentScopeByToken(ref.getToken());
      if (scope?.getIdentifier().stype === abaplint.ScopeType.Interface) {
        return scope?.getIdentifier().sname;
      }
    } else if (this.isCurrentObjectFile(ref.getFilename())) {
      const scope = this.spaghetti.lookupPosition(ref.getStart(), ref.getFilename());
      if (scope?.getIdentifier().stype === abaplint.ScopeType.Interface) {
        return scope?.getIdentifier().sname;
      }
    }

    // global
    for (const obj of this.reg.getObjectsByType("INTF")) {
      if (obj.getFiles().some(f => f.getFilename() === ref.getFilename())) {
        return obj.getName().toLowerCase();
      }
    }

    return undefined;
  }

  public findReadOrWriteReference(token: abaplint.Token) {
    const scope = this.findCurrentScopeByToken(token);
    if (scope === undefined) {
      return undefined;
    }

    for (const r of referencesAt(scope, token)) {
      if (r.referenceType === abaplint.ReferenceType.DataReadReference
          || r.referenceType === abaplint.ReferenceType.DataWriteReference) {
        return r.resolved;
      }
    }
    return undefined;
  }

  private findInferredTypeReference(token: abaplint.Token) {
    const scope = this.findCurrentScopeByToken(token);
    if (scope === undefined) {
      return undefined;
    }

    for (const r of referencesAt(scope, token)) {
      if (r.referenceType === abaplint.ReferenceType.InferredType) {
        if (r.resolved instanceof abaplint.TypedIdentifier) {
          return r.resolved.getType();
        }
      }
    }
    return undefined;
  }

  private findTypeReference(token: abaplint.Token) {
    const scope = this.findCurrentScopeByToken(token);
    if (scope === undefined) {
      return undefined;
    }

    for (const r of referencesAt(scope, token)) {
      if (r.referenceType === abaplint.ReferenceType.TypeReference) {
        if (r.resolved instanceof abaplint.TypedIdentifier) {
          return r.resolved.getType();
        }
      }
    }
    return undefined;
  }

  private buildThisAttributes(def: abaplint.IClassDefinition, cName: string | undefined): string {
    let ret = "";
    const constants = def.getAttributes()?.getConstants() || [];
    for (const a of def.getAttributes()?.getAll() || []) {
      let escaped = Traversal.escapeNamespace(a.getName().toLowerCase());
      if (a.getMeta().includes(abaplint.IdentifierMeta.Static) === true) {
        ret += "this." + escaped + " = " + cName + "." + escaped + ";\n";
        const isConstant = constants.some(c => c.getName().toUpperCase() === a.getName().toUpperCase());
        if (a.getVisibility() === abaplint.Visibility.Private && isConstant === false) {
          ret += `this.FRIENDS_ACCESS_INSTANCE["${escaped}"] = this.${escaped};\n`;
        }
      } else {
        if (a.getVisibility() === abaplint.Visibility.Private) {
          escaped = "#" + escaped;
        }
        const name = "this." + escaped;
        ret += name + " = " + this.toType(a.getType()) + ";\n";
        ret += this.setValues(a, name);
        if (escaped?.startsWith("#")) {
          ret += `this.FRIENDS_ACCESS_INSTANCE["${escaped.replace("#", "")}"] = ${name};\n`;
        }
      }
    }
    return ret;
  }

  private buildFriendsAccess(def: abaplint.IClassDefinition, hasSuperClass: boolean): string {
    let ret = "";
    if (hasSuperClass === true) {
      // A subclass instance can be held through a superclass reference. In
      // that case friend access must still find private members declared by
      // the superclass.
      ret += "this.FRIENDS_ACCESS_INSTANCE = Object.create(sup.FRIENDS_ACCESS_INSTANCE || null);\n";
      ret += `this.FRIENDS_ACCESS_INSTANCE["SUPER"] = sup.FRIENDS_ACCESS_INSTANCE;\n`;
    } else {
      ret += "this.FRIENDS_ACCESS_INSTANCE = {\n";
    }

    for (const method of def.getMethodDefinitions()?.getAll() || []) {
      const name = method.getName().toLowerCase();
      if (name === "constructor" || method.isStatic() === true) {
        continue;
      }

      let privateHash = "";
      if (method.getVisibility() === abaplint.Visibility.Private) {
        privateHash = "#";
      }
      const methodName = privateHash + Traversal.escapeNamespace(name.replace("~", "$"));
      // NOTE: currently all are needed in the unit test setup
      if (hasSuperClass === true) {
        ret += `this.FRIENDS_ACCESS_INSTANCE["${name.replace("~", "$")}"] = this.${methodName}.bind(this);\n`;
      } else {
        ret += `"${name.replace("~", "$")}": this.${methodName}.bind(this),\n`;
      }
    }

    if (hasSuperClass === false) {
      ret += "};\n";
    }
    return ret;
  }

  public buildConstructorContents(scope: abaplint.ISpaghettiScopeNode | undefined,
                                  def: abaplint.IClassDefinition): string {

    let ret = "";

    if (def.getSuperClass() !== undefined || def.getName().toUpperCase() === "CX_ROOT") {
      ret += "const sup = super();\n";
    }

    const cName = Traversal.escapeNamespace(def.getName().toLowerCase());

    ret += `this.me = new abap.types.ABAPObject();
this.me.set(this);
this.INTERNAL_ID = abap.internalIdCounter++;
this.CONSTRUCTING = undefined;\n`;
    ret += this.buildFriendsAccess(def, def.getSuperClass() !== undefined);
    ret += this.buildThisAttributes(def, cName);

    // attributes from directly implemented interfaces(not interfaces implemented in super classes)
    for (const i of def.getImplementing()) {
      ret += this.dataFromInterfaces(i.name, scope, cName!);
      ret += this.aliasesFromInterfaces(i.name, scope, cName!);
      ret += this.eventsFromInterfaces(i.name, scope);
    }

    // handle aliases after initialization of carrier variables
    for (const a of def.getAliases() || []) {
      const thisName = `this.${a.getName().toLowerCase()}`;
      const aliasName = "this." + Traversal.escapeNamespace(a.getComponent().replace("~", "$").toLowerCase());
      ret += `if (${thisName} === undefined)\n`;
      ret += thisName + " = " + aliasName + ";\n";
      // or the method(if its a method) might be implemented as its aliased name
      ret += `else if (${aliasName} === undefined)\n`;
      ret += aliasName + " = " + thisName + ";\n";
    }
    // constants can be accessed both statically and via reference
    for (const c of def.getAttributes()?.getConstants() || []) {
      ret += "this." + Traversal.escapeNamespace(c.getName().toLowerCase()) + " = " + cName + "." + Traversal.escapeNamespace(c.getName().toLowerCase()) + ";\n";
    }
    for (const e of def.getEvents() || []) {
      const name = this.buildInternalName(def.getName(), def);
      ret += "this." + Traversal.escapeNamespace(e.getName().toLowerCase()) + " = {\"EVENT_NAME\": \"" + e.getName().toUpperCase() + "\", \"EVENT_CLASS\": \"" + name + "\"};\n";
    }

    return ret;
  }

  private eventsFromInterfaces(name: string, scope: abaplint.ISpaghettiScopeNode | undefined): string {
    let ret = "";

    const intf = this.findInterfaceDefinition(name, scope);
    if (intf === undefined) {
      return ret;
    }

    for (const e of intf.getEvents() || []) {
      const fname = Traversal.escapeNamespace(e.getName().toLowerCase());
      const iname = Traversal.escapeNamespace(intf?.getName().toLowerCase());
      const name = this.buildInternalName(intf.getName(), intf);
      ret += "this." + iname + "$" + fname + " = {\"EVENT_NAME\": \"" + e.getName().toUpperCase() + "\", \"EVENT_CLASS\": \"" + name + "\"};\n";
    }

    for (const i of intf.getImplementing() || []) {
      ret += this.eventsFromInterfaces(i.name, scope);
    }

    return ret;
  }

  public findInterfaceDefinition(name: string, scope: abaplint.ISpaghettiScopeNode | undefined) {
    let intf = scope?.findInterfaceDefinition(name);
    if (intf === undefined) {
      const iglobal = this.reg.getObject("INTF", name) as abaplint.Objects.Interface | undefined;
      intf = iglobal?.getDefinition();
    }
    return intf;
  }

  public findTable(name: string) {
    const tabl = this.reg.getObject("TABL", name) as abaplint.Objects.Table | undefined;
    return tabl;
  }

  public findClassDefinition(name: string | undefined, scope: abaplint.ISpaghettiScopeNode | undefined) {
    if (name === undefined || scope === undefined) {
      return undefined;
    }
    let clas = scope.findClassDefinition(name);
    if (clas === undefined) {
      const iglobal = this.reg.getObject("CLAS", name) as abaplint.Objects.Class | undefined;
      clas = iglobal?.getDefinition();
    }
    return clas;
  }

  private dataFromInterfaces(name: string, scope: abaplint.ISpaghettiScopeNode | undefined, cname: string): string {
    let ret = "";

    const intf = this.findInterfaceDefinition(name, scope);

    for (const a of intf?.getAttributes().getConstants() || []) {
      const fname = Traversal.escapeNamespace(a.getName().toLowerCase());
      const iname = Traversal.escapeNamespace(intf?.getName().toLowerCase());
      if (intf?.isGlobal() === true) {
        ret += "this." + iname + "$" + fname + " = abap.Classes['" + intf?.getName().toUpperCase() + "']." + iname + "$" + fname + ";\n";
      } else {
        ret += "this." + iname + "$" + fname + " = " + iname + "." + iname + "$" + fname + ";\n";
      }
    }

    for (const a of intf?.getAttributes().getAll() || []) {
      const n = Traversal.escapeNamespace(name.toLowerCase() + "$" + a.getName().toLowerCase());
      // note: interface inheritenace and super inheritance might be strange,
      if (a.getMeta().includes(abaplint.IdentifierMeta.Static) === true) {
        ret += "if (this." + n + " === undefined) this." + n + " = " + cname + "." + n + ";\n";
      } else {
        ret += "if (this." + n + " === undefined) this." + n + " = " + this.toType(a.getType()) + ";\n";
      }
    }

    for (const i of intf?.getImplementing() || []) {
      ret += this.dataFromInterfaces(i.name, scope, cname);
    }

    return ret;
  }

  private aliasesFromInterfaces(name: string, scope: abaplint.ISpaghettiScopeNode | undefined, cname: string): string {
    let ret = "";

    const intf = this.findInterfaceDefinition(name, scope);

    for (const a of intf?.getAliases() || []) {
      const iname = Traversal.escapeNamespace(intf?.getName().toLowerCase());
      const aname = Traversal.escapeNamespace(a.getName().toLowerCase());
      const cname = Traversal.escapeNamespace(a.getComponent().toLowerCase().replace("~", "$"));
      ret += "this." + iname + "$" + aname + " = this." + cname + ";\n";
    }

    for (const i of intf?.getImplementing() || []) {
      ret += this.aliasesFromInterfaces(i.name, scope, cname);
    }

    return ret;
  }

  // todo: delete this method?
  public lookupType(node: abaplint.Nodes.ExpressionNode,
                    scope: abaplint.ISpaghettiScopeNode | undefined): abaplint.AbstractType | undefined {
    if (scope === undefined) {
      return undefined;
    } else if (!(node.get() instanceof abaplint.Expressions.TypeName)
        && !(node.get() instanceof abaplint.Expressions.TypeNameOrInfer)) {
      throw new Error("lookupType, node is not a TypeName, " + node.get());
    }

    const name = node.concatTokens().toLowerCase();
    switch (name) {
      case "i":
        return abaplint.BasicTypes.IntegerType.get();
      case "f":
        return new abaplint.BasicTypes.FloatType();
      case "string":
        return abaplint.BasicTypes.StringType.get();
      case "xstring":
        return abaplint.BasicTypes.XStringType.get();
      case "decfloat16":
        return new abaplint.BasicTypes.DecFloat16Type();
      case "decfloat34":
        return new abaplint.BasicTypes.DecFloat34Type();
      case "utclong":
        return new abaplint.BasicTypes.UTCLongType();
      case "int8":
        return new abaplint.BasicTypes.Integer8Type();
      case "d":
        return new abaplint.BasicTypes.DateType();
      case "t":
        return new abaplint.BasicTypes.TimeType();
      default:
        break;
    }

    const found = this.findTypeReference(node.getFirstToken());
    if (found !== undefined) {
      return found;
    }

    const dtel = this.reg.getObject("DTEL", name) as abaplint.Objects.DataElement | undefined;
    if (dtel) {
      return dtel.parseType(this.reg);
    }

    const tabl = this.reg.getObject("TABL", name) as abaplint.Objects.Table | undefined;
    if (tabl) {
      return tabl.parseType(this.reg);
    }

    const view = this.reg.getObject("VIEW", name) as abaplint.Objects.View | undefined;
    if (view) {
      return view.parseType(this.reg);
    }

    const ttyp = this.reg.getObject("TTYP", name) as abaplint.Objects.TableType | undefined;
    if (ttyp) {
      return ttyp.parseType(this.reg);
    }

    if (name.includes("=>")) {
      const [className, typeName] = name.split("=>");
      const cls = this.findClassDefinition(className, scope);
      if (cls) {
        return cls.getTypeDefinitions().getByName(typeName)?.getType();
      }
      const intf = this.findInterfaceDefinition(className, scope);
      if (intf) {
        return intf.getTypeDefinitions().getByName(typeName)?.getType();
      }
    }

    // todo: yea, well, yea
    throw new Error("lookupType, type not found, " + node.concatTokens());
  }

  public lookupInferred(node: abaplint.Nodes.ExpressionNode,
                        scope: abaplint.ISpaghettiScopeNode | undefined): abaplint.AbstractType | undefined {
    if (scope === undefined) {
      return undefined;
    }

    return this.findInferredTypeReference(node.getFirstToken());
  }

  public determineType(node: abaplint.Nodes.ExpressionNode | abaplint.Nodes.StatementNode,
                       scope: abaplint.ISpaghettiScopeNode | undefined): abaplint.AbstractType | undefined {
    if (scope === undefined) {
      return undefined;
    }

    const found = node.findDirectExpression(abaplint.Expressions.Target);
    if (found === undefined) {
      return undefined;
    }

    let context: abaplint.AbstractType | undefined = undefined;
    for (const c of found.getChildren()) {
      if (context === undefined) {
        context = scope.findVariable(c.getFirstToken().getStr())?.getType();
      } else if (c.get() instanceof abaplint.Expressions.ComponentName
          && context instanceof abaplint.BasicTypes.StructureType) {
        context = context.getComponentByName(c.getFirstToken().getStr());
      } else if (c.get() instanceof abaplint.Expressions.AttributeName
          && context instanceof abaplint.BasicTypes.ObjectReferenceType) {
        const concat = c.concatTokens();
        if (concat.includes("~")) {
          const [iname, aname] = concat.split("~");
          const intf = this.findInterfaceDefinition(iname, scope);
          context = intf?.getAttributes().findByName(aname)?.getType();
        } else {
          // Global references can carry an identifier rather than a class definition.
          context = this.narrowContextAttribute(context, concat, scope);
        }
      } else if (c.get() instanceof abaplint.Expressions.AttributeName
          && context instanceof abaplint.BasicTypes.DataReference) {
        const type = context.getType();
        if (type instanceof abaplint.BasicTypes.StructureType) {
          context = type.getComponentByName(c.concatTokens());
        }
      }
    }

    return context;
  }

  public isInsideLoop(node: abaplint.Nodes.StatementNode): boolean {
    return this.statementsInsideLoop.has(node) && !this.declaredEarly.has(node);
  }

  public isInsideDoOrWhile(node: abaplint.Nodes.StatementNode): boolean {
    return this.findCurrentDoOrWhileIndexBackup(node) !== undefined;
  }

  public registerDoOrWhileIndexBackup(node: abaplint.Nodes.StatementNode, name: string): void {
    this.doOrWhileIndexBackups.set(node, name);
  }

  public findCurrentDoOrWhileIndexBackup(node: abaplint.Nodes.StatementNode): string | undefined {
    const enclosing = this.enclosingDoOrWhile.get(node);
    return enclosing === undefined ? undefined : this.doOrWhileIndexBackups.get(enclosing);
  }

  public registerClassOrInterface(def: abaplint.IClassDefinition | abaplint.IInterfaceDefinition | undefined): string {
    if (def === undefined) {
      return "";
    }
    const name = this.buildInternalName(def.getName(), def);
    return `abap.Classes['${name}'] = ${Traversal.escapeNamespace(def.getName().toLowerCase())};`;
  }

  public setValues(identifier: abaplint.TypedIdentifier, name: string) {
    // an enumerated value of a class or interface, declared without STRUCTURE: number the
    // values in the order they are declared, like the STRUCTURE components in setValues below
    if (identifier.getValue() === "novalueClassAttributeEnum"
        && !(identifier.getType() instanceof abaplint.BasicTypes.StructureType)) {
      const index = this.findEnumValueIndex(identifier);
      return index === undefined ? "" : Traversal.prefixVariable(name) + ".set(" + index + ");\n";
    }
    return Traversal.setValues(this.resolveStructuredValue(identifier) ?? identifier, name);
  }

  /** VALUE structured_constant: abaplint only gives the value of elementary constants, so the chain
   *  is followed to the constant declaring the components. path holds the constants followed so far */
  private resolveStructuredValue(identifier: abaplint.TypedIdentifier,
                                 path: abaplint.TypedIdentifier[] = []): abaplint.TypedIdentifier | undefined {
    if (identifier.getValue() !== undefined) {
      return identifier;
    }
    const filename = identifier.getFilename();
    const start = identifier.getStart();
    const obj = this.findObjectForFilename(filename);
    if (!(obj instanceof abaplint.ABAPObject) || path.includes(identifier)) {
      return undefined;
    }
    const chain = obj.getABAPFileByName(filename)?.getStatements()
      .find(s => start.isBetween(s.getStart(), s.getEnd()))
      ?.findFirstExpression(abaplint.Expressions.Value)?.findDirectExpression(abaplint.Expressions.SimpleFieldChain);
    if (chain === undefined) {
      return undefined;
    }

    // the constant can be declared in another object, eg. a global interface the class implements
    const scope = this.spaghetti.lookupPosition(start, filename)
      ?? new abaplint.SyntaxLogic(this.reg, obj).run().spaghetti.lookupPosition(start, filename);
    const token = (chain.findDirectExpression(abaplint.Expressions.AttributeName) ?? chain).getFirstToken();
    const source = scope && referencesAt(scope, token)
      .find(r => r.referenceType === abaplint.ReferenceType.DataReadReference)?.resolved;
    if (!(source instanceof abaplint.TypedIdentifier)) {
      return undefined;
    }

    let type: abaplint.AbstractType | undefined = source.getType();
    let value: any = this.resolveStructuredValue(source, [...path, identifier])?.getValue();
    for (const c of chain.findDirectExpressions(abaplint.Expressions.ComponentName)) {
      const name = c.concatTokens().toUpperCase();
      type = type instanceof abaplint.BasicTypes.StructureType ? type.getComponentByName(name) : undefined;
      value = Object.entries(value ?? {}).find(([key]) => key.toUpperCase() === name)?.[1];
    }
    if (type instanceof abaplint.BasicTypes.StructureType !== identifier.getType() instanceof abaplint.BasicTypes.StructureType) {
      return undefined;
    }
    value = Traversal.fillValues(Traversal.flatValues(value, type), identifier.getType());
    return new abaplint.TypedIdentifier(identifier.getToken(), filename, identifier.getType(), identifier.getMeta(), value);
  }

  /** the values of the elementary fields in order, a field without a value keeps its position.
   *  The group of INCLUDE TYPE ... AS repeats the fields beside it, so it is skipped */
  private static flatValues(value: any, type: abaplint.AbstractType | undefined): any[] {
    return type instanceof abaplint.BasicTypes.StructureType
      ? type.getComponents().filter(c => !c.asInclude).flatMap(c => Traversal.flatValues(value?.[c.name], c.type)) : [value];
  }

  /** assigns the values to the elementary fields in order, the nested structures can differ from the source */
  private static fillValues(values: any[], type: abaplint.AbstractType): any {
    return type instanceof abaplint.BasicTypes.StructureType
      ? Object.fromEntries(type.getComponents().filter(c => !c.asInclude).map(c => [c.name, Traversal.fillValues(values, c.type)]))
      : values.shift();
  }

  /** the names of the constants of an enumerated type declared in a class or interface, in the
   *  order they are declared, which is the order setValues numbers them in */
  public findEnumValueNames(type: abaplint.BasicTypes.EnumType): string[] | undefined {
    const [owner, name] = (type.getQualifiedName() ?? "").toUpperCase().split("=>");
    if (name === undefined) {
      // declared in a program or a procedure: there the values are the names already
      return undefined;
    }
    // a local class or interface of this object hides a global one of the same name
    for (const obj of [this.obj, this.reg.getObject("CLAS", owner), this.reg.getObject("INTF", owner)]) {
      if (!(obj instanceof abaplint.ABAPObject)) {
        continue;
      }
      for (const file of obj.getABAPFiles()) {
        const structure = file.getStructure();
        const definitions = [...structure?.findAllStructures(abaplint.Structures.ClassDefinition) ?? [],
          ...structure?.findAllStructures(abaplint.Structures.Interface) ?? []];
        for (const definition of definitions) {
          const declared = definition.findDirectStatement(abaplint.Statements.ClassDefinition)
            ?.findFirstExpression(abaplint.Expressions.ClassName)
            ?? definition.findDirectStatement(abaplint.Statements.Interface)
              ?.findFirstExpression(abaplint.Expressions.InterfaceName);
          if (declared?.concatTokens().toUpperCase() !== owner) {
            continue;
          }
          for (const enumeration of definition.findAllStructures(abaplint.Structures.TypeEnum)) {
            const begin = enumeration.findDirectStatement(abaplint.Statements.TypeEnumBegin);
            if (begin?.findFirstExpression(abaplint.Expressions.NamespaceSimpleName)?.concatTokens().toUpperCase() !== name) {
              continue;
            }
            const names: string[] = [];
            for (const child of enumeration.getChildren()) {
              if (child instanceof abaplint.Nodes.StatementNode
                  && (child.get() instanceof abaplint.Statements.Type || child.get() instanceof abaplint.Statements.TypeEnum)) {
                names.push(child.findFirstExpression(abaplint.Expressions.NamespaceSimpleName)?.concatTokens().toUpperCase() ?? "");
              }
            }
            return names;
          }
        }
      }
    }
    return undefined;
  }

  /** position of an enumerated value in its TYPES BEGIN OF ENUM, counting from 0 */
  private findEnumValueIndex(identifier: abaplint.TypedIdentifier): number | undefined {
    // the enum can be declared in another object, eg. a global interface the class implements
    const filename = identifier.getFilename();
    const obj = this.findObjectForFilename(filename);
    const file = obj instanceof abaplint.ABAPObject ? obj.getABAPFileByName(filename) : undefined;
    for (const enumeration of file?.getStructure()?.findAllStructures(abaplint.Structures.TypeEnum) || []) {
      const values = enumeration.getChildren().filter(c => c instanceof abaplint.Nodes.StatementNode
        && (c.get() instanceof abaplint.Statements.Type || c.get() instanceof abaplint.Statements.TypeEnum));
      const index = values.findIndex(v => (v as abaplint.Nodes.StatementNode)
        .findFirstExpression(abaplint.Expressions.NamespaceSimpleName)?.getFirstToken().getStart().equals(identifier.getStart()));
      if (index >= 0) {
        return index;
      }
    }
    return undefined;
  }

  public static setValues(identifier: abaplint.TypedIdentifier, name: string) {
    const val = identifier.getValue();
    let ret = "";

    // abaplint can use this sentinel for enum-like class constants. Synthesize
    // deterministic member values so the enum fields have distinct runtime values.
    if (val === "novalueClassAttributeEnum") {
      const type = identifier.getType();
      if (type instanceof abaplint.BasicTypes.StructureType) {
        let index = 0;
        for (const component of type.getComponents()) {
          const fieldName = component.name.toLowerCase();
          ret += Traversal.prefixVariable(name)
            + ".get()["
            + JSON.stringify(fieldName)
            + "].set("
            + index
            + ");\n";
          index++;
        }
      }
      return ret;
    }

    const handle = (val: any, name: string) => {
      if (typeof val === "string") {
        const e = /^\s*[+-]?\s*\d+\s*$/.test(val)
          ? ConstantTranspiler.integerValue(val)
          : ConstantTranspiler.escape(ConstantTranspiler.trimTextFieldLiteral(val));
        ret += name + ".set(" + e + ");\n";
      } else if (typeof val === "object") {
        const a: any = val;
        for (const v of Object.keys(val)) {
          const s = a[v];
          if (s === undefined) {
            continue;
          }
          handle(s, name + Traversal.componentAccess(v.toLowerCase()));
        }
      }
    };

    handle(val, Traversal.prefixVariable(name));

    return ret;
  }

  public buildInternalName(name: string, def: abaplint.IClassDefinition | abaplint.IInterfaceDefinition | undefined): string {
    if (def) {
      if (def.isGlobal() === false) {
        const prefix = this.buildPrefix();
        return `${prefix}${def?.getName()?.toUpperCase()}`;
      } else {
        return def?.getName()?.toUpperCase();
      }
    }

// assume global
    return name.toUpperCase();
  }

  /** raises CX_SY_DYN_CALL_ILLEGAL_METHOD, as ABAP does when a method without implementation is called,
   * the class and the method named. classNameJs is a JavaScript expression giving the class name */
  public buildRaiseIllegalMethod(classNameJs: string, methodUpper: string, token: abaplint.Token): string {
    const exception = this.lookupClassOrInterface("'CX_SY_DYN_CALL_ILLEGAL_METHOD'", token, true);
    const notFound = `"CX_SY_DYN_CALL_ILLEGAL_METHOD not found, " + ${classNameJs} + "->${methodUpper} is not implemented"`;
    return `if (${exception} === undefined) { throw new Error(${notFound}); }\n` +
      `throw await new ${exception}().constructor_({` +
      `classname: new abap.types.String().set(${classNameJs}), ` +
      `methodname: new abap.types.String().set("${methodUpper}")});\n`;
  }

  public lookupClassOrInterface(name: string | undefined, token: abaplint.Token | undefined, directGlobal = false): string {
    if (name === undefined || token === undefined) {
      return "abap.Classes['undefined']";
    }

    if (directGlobal === true) {
      return "abap.Classes[" + name + ".trimEnd()]";
    }

    const scope = this.findCurrentScopeByToken(token);
    let def: abaplint.IClassDefinition | abaplint.IInterfaceDefinition | undefined = scope?.findClassDefinition(name);
    if (def === undefined) {
      def = scope?.findInterfaceDefinition(name);
    }

    const internalName = this.buildInternalName(name, def);
    return "abap.Classes['" + internalName + "']";
  }

  public buildPrefix(): string {
    return this.obj.getType() + "-" + this.obj.getName() + "-";
  }

////////////////////////////

  /** In ABAP, DATA, CONSTANTS and FIELD-SYMBOLS are visible in the whole method/form/program, but a
   * javascript "let" inside the block of an IF, LOOP, TRY etc. is not. So before each block on
   * method/form/program level the declarations nested in it are output, in source order, and
   * skipped inside the block. They then exist after the block even if the branch did not run,
   * and are initialized once, also when the block is a loop */
  private traverseProcedureLevel(node: abaplint.Nodes.StructureNode): Chunk {
    const ret = new Chunk();
    // FORMs, methods and function modules declare their own inline declarations
    const programLevel = InlineDeclarations.isProgramLevelScope(this.findCurrentScopeByToken(node.getFirstToken()));
    for (const c of node.getChildren()) {
      if (programLevel === true) {
        ret.appendString(InlineDeclarations.buildDeclarations(c, this, true));
      }
      if (c instanceof abaplint.Nodes.StructureNode && Traversal.isDeclaration(c) === false) {
        ret.appendChunk(this.declareNestedEarly(c));
        this.blockDepth++;
        try {
          ret.appendChunk(this.traverseStructure(c));
        } finally {
          this.blockDepth--;
        }
      } else {
        ret.appendChunk(this.traverse(c));
      }
    }
    return ret;
  }

  private declareNestedEarly(block: abaplint.Nodes.StructureNode): Chunk {
    const found: (abaplint.Nodes.StructureNode | abaplint.Nodes.StatementNode)[] = [];
    Traversal.findNestedDeclarations(block, found);

    for (const node of found) {
      this.declaredEarly.add(node);
      if (node instanceof abaplint.Nodes.StructureNode) {
        for (const statement of node.findAllStatementNodes()) {
          this.declaredEarly.add(statement);
        }
      }
    }

    const ret = new Chunk();
    this.emittingEarly = true;
    try {
      for (const node of found) {
        ret.appendChunk(this.traverse(node));
      }
    } finally {
      this.emittingEarly = false;
    }
    return ret;
  }

  private static isDeclaration(node: abaplint.Nodes.StructureNode): boolean {
    const get = node.get();
    return get instanceof abaplint.Structures.Data
      || get instanceof abaplint.Structures.Constants
      || get instanceof abaplint.Structures.Types;
  }

  private static findNestedDeclarations(node: abaplint.Nodes.StructureNode,
                                        found: (abaplint.Nodes.StructureNode | abaplint.Nodes.StatementNode)[]): void {
    for (const c of node.getChildren()) {
      if (c instanceof abaplint.Nodes.StatementNode) {
        const get = c.get();
        if (get instanceof abaplint.Statements.Data
            || get instanceof abaplint.Statements.Constant
            || get instanceof abaplint.Statements.FieldSymbol) {
          found.push(c);
        }
      } else if (c instanceof abaplint.Nodes.StructureNode) {
        const get = c.get();
        if (get instanceof abaplint.Structures.Data || get instanceof abaplint.Structures.Constants) {
          found.push(c);
        } else {
          Traversal.findNestedDeclarations(c, found);
        }
      }
    }
  }

  private static readonly PROGRAM_LEVEL_DECLARATIONS = [
    abaplint.Statements.Data, abaplint.Statements.DataBegin, abaplint.Statements.DataEnd,
    abaplint.Statements.Constant, abaplint.Statements.ConstantBegin,
    abaplint.Statements.Type, abaplint.Statements.TypeBegin, abaplint.Statements.TypeEnum,
    abaplint.Statements.FieldSymbol, abaplint.Statements.Static, abaplint.Statements.StaticBegin,
    abaplint.Statements.Tables, abaplint.Statements.TypePools, abaplint.Statements.Ranges, abaplint.Statements.Nodes,
    abaplint.Statements.Parameter, abaplint.Statements.SelectOption, abaplint.Statements.SelectionScreen,
    abaplint.Statements.ClassDeferred, abaplint.Statements.InterfaceDeferred,
    abaplint.Statements.ClassDefinitionLoad, abaplint.Statements.InterfaceLoad,
    abaplint.Statements.Define, abaplint.Statements.Include, abaplint.Statements.Report, abaplint.Statements.Program,
  ];

  private static isProgramLevelDeclaration(node: abaplint.INode): boolean {
    const get = node.get();
    if (node instanceof abaplint.Nodes.StatementNode) {
      return Traversal.PROGRAM_LEVEL_DECLARATIONS.some(d => get instanceof d);
    } else if (node instanceof abaplint.Nodes.StructureNode) {
      return get instanceof abaplint.Structures.Data
        || get instanceof abaplint.Structures.Constants
        || get instanceof abaplint.Structures.Types
        || get instanceof abaplint.Structures.TypeEnum
        || get instanceof abaplint.Structures.Statics
        || get instanceof abaplint.Structures.Define;
    }
    return false;
  }

  /** Splits the top level of a program, or of an INCLUDE expanded into it: declarations, classes and FORMs
   * stay on module level and are returned, the executable statements and event blocks are appended to
   * programMain. Declarations nested in executable blocks are global in ABAP, they stay on module level */
  private traverseProgramLevel(node: abaplint.Nodes.StructureNode, main: Chunk): Chunk {
    const ret = new Chunk();
    for (const c of node.getChildren()) {
      if (c instanceof abaplint.Nodes.StatementNode) {
        // event statements like INITIALIZATION are executable, REPORT, PARAMETERS etc. are declarations
        (Traversal.isProgramLevelDeclaration(c) ? ret : main).appendChunk(this.traverse(c));
        continue;
      } else if (!(c.get() instanceof abaplint.Structures.Normal)) {
        // classes, interfaces, FORMs
        ret.appendChunk(this.traverse(c));
        continue;
      }
      for (const n of c.getChildren()) {
        // inline declarations are program global like DATA, so they stay on module level too
        ret.appendString(InlineDeclarations.buildDeclarations(n, this, true));
        if (Traversal.isProgramLevelDeclaration(n)) {
          ret.appendChunk(this.traverse(n));
        } else if (n instanceof abaplint.Nodes.StructureNode) {
          ret.appendChunk(this.declareNestedEarly(n));
          this.blockDepth++;
          try {
            main.appendChunk(this.traverseStructure(n));
          } finally {
            this.blockDepth--;
          }
        } else {
          main.appendChunk(this.traverse(n));
        }
      }
    }
    return ret;
  }

  protected traverseStructure(node: abaplint.Nodes.StructureNode): Chunk {
    if (this.declaredEarly.has(node) && this.emittingEarly === false) {
      return new Chunk();
    } else if (this.programMain !== undefined && node.get() instanceof abaplint.Structures.Any) {
      return this.traverseProgramLevel(node, this.programMain);
    } else if (this.blockDepth === 0 && node.get() instanceof abaplint.Structures.Normal) {
      return this.traverseProcedureLevel(node);
    }

    const list: any = StructureTranspilers;
    const ret = new Chunk();

    const search = node.get().constructor.name + "Transpiler";
    if (list[search]) {
      const transpiler = new list[search]() as IStructureTranspiler;
      ret.appendChunk(transpiler.transpile(node, this));
      return ret;
    }

    for (const c of node.getChildren()) {
      if (c instanceof abaplint.Nodes.StructureNode) {
        ret.appendChunk(this.traverseStructure(c));
      } else if (c instanceof abaplint.Nodes.StatementNode) {
        ret.appendChunk(this.traverseStatement(c));
      } else {
        throw new Error("traverseStructure, unexpected child node type");
      }
    }
    return ret;
  }

  protected traverseStatement(node: abaplint.Nodes.StatementNode): Chunk {
    if (this.declaredEarly.has(node) && this.emittingEarly === false) {
      return new Chunk();
    }
    const list: any = StatementTranspilers;
    const search = node.get().constructor.name + "Transpiler";
    if (list[search]) {
      const transpiler = new list[search]() as IStatementTranspiler;
      const chunk = transpiler.transpile(node, this);
      // baseline: statements that emitted no mappings still resolve to their source
      chunk.ensureStartMapping(node, this);
      chunk.appendString("\n");
      return chunk;
    }
    throw new Error(`Statement ${node.get().constructor.name} not supported, ${node.concatTokens()}`);
  }

  protected traverseExpression(node: abaplint.Nodes.ExpressionNode): Chunk {
    const list: any = ExpressionTranspilers;
    const search = node.get().constructor.name + "Transpiler";
    if (list[search]) {
      const transpiler = new list[search]() as IExpressionTranspiler;
      return transpiler.transpile(node, this);
    }
    throw new Error(`Expression ${node.get().constructor.name} not supported, ${node.concatTokens()}`);
  }

}
