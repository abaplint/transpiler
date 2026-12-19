/* eslint-disable max-len */
import * as abaplint from "@abaplint/core";
import {IStatementTranspiler} from "./_statement_transpiler";
import {Traversal} from "../traversal";
import {ConstantTranspiler, FieldChainTranspiler} from "../expressions";
import {Chunk} from "../chunk";
import {UniqueIdentifier} from "../unique_identifier";
import {ClassConstructors} from "../class_constructors";
import {StaticAttributeAccess} from "../static_attribute_access";

export class MethodImplementationTranspiler implements IStatementTranspiler {

  public transpile(node: abaplint.Nodes.StatementNode, traversal: Traversal): Chunk {
    const token = node.findFirstExpression(abaplint.Expressions.MethodName)!.getFirstToken();
    let methodName = token.getStr();

    const scope = traversal.findCurrentScopeByToken(token);
    if (scope === undefined) {
      throw new Error("MethodTranspiler, scope not found, " + methodName + ", " + traversal.getFilename());
    } else if (scope.getIdentifier().sname !== methodName) {
      throw new Error("MethodTranspiler, wrong scope found, " + scope.getIdentifier().sname + ", " + methodName + ", " + scope.getIdentifier().filename);
    }

    let after = "";

    const classDef = traversal.getClassDefinition(token);

    let unique = "";
    if (methodName.toUpperCase() === "CONSTRUCTOR" && classDef) {
// note that all ABAP identifiers are lower cased, sometimes the kernel does magic, so it needs to know the method input name
      unique = "INPUT";
//      after = traversal.buildConstructorContents(scope.getParent(), classDef);
      methodName = "constructor_";
    }

    const methodDef = this.findMethodParameters(scope);
    const defaults: abaplint.Nodes.ExpressionNode[] = [];

    const vars = scope.getData().vars;
    for (const n in vars) {
      const identifier = vars[n];
      const varName = n.toLowerCase();
      const varPrefixed = Traversal.prefixVariable(varName);
      if (identifier.getMeta().includes(abaplint.IdentifierMeta.MethodImporting)
          || identifier.getMeta().includes(abaplint.IdentifierMeta.MethodChanging)
          || identifier.getMeta().includes(abaplint.IdentifierMeta.EventParameter)
          || identifier.getMeta().includes(abaplint.IdentifierMeta.MethodExporting)) {
        if (unique === "") {
          unique = "INPUT";
        }

        const parameterDefault = methodDef?.getParameterDefault(varName);
        const isOptional = methodDef?.getOptional().includes(varName.toUpperCase());
        const passByValue = identifier.getMeta().includes(abaplint.IdentifierMeta.PassByValue);

        const type = identifier.getType();
        if (identifier.getMeta().includes(abaplint.IdentifierMeta.MethodExporting)) {
          after += `let ${varPrefixed} = ${unique}?.${varName} || ${traversal.toType(identifier.getType())};\n`;
        } else if (identifier.getMeta().includes(abaplint.IdentifierMeta.MethodImporting)
            && parameterDefault === undefined
            && passByValue === false
            && isOptional === false
            && type.isGeneric() === false) {

          after += `let ${varPrefixed} = ${unique}?.${varName};\n`;
          if (identifier.getType().getQualifiedName() !== undefined && identifier.getType().getQualifiedName() !== "") {
            // an actual with another type name is passed as it is when its technical type is the same,
            // like a c LENGTH 1 for an abap_bool, so a reference to the parameter is a reference to the actual
            const compatible = MethodImplementationTranspiler.sameTechnicalType(type, varPrefixed);
            after += `if ((${varPrefixed}?.getQualifiedName === undefined || ${varPrefixed}.getQualifiedName() !== "${identifier.getType().getQualifiedName()?.toUpperCase()}")`
              + (compatible ? ` && !(${compatible})` : "") + `) { ${varPrefixed} = undefined; }\n`;
          } else if (type instanceof abaplint.BasicTypes.GenericObjectReferenceType) {
            // REF TO object: an actual typed with an interface or a class is passed as a reference typed OBJECT,
            // so a dynamic name reaches the components of the dynamic type, not only those of the actual's static type
            const actual = `(${varPrefixed} instanceof abap.types.FieldSymbol ? ${varPrefixed}.getPointer() : ${varPrefixed})`;
            after += `if (${actual} instanceof abap.types.ABAPObject && (${actual}.getQualifiedName() || "OBJECT").toUpperCase() !== "OBJECT") { ${varPrefixed} = undefined; }\n`;
          }
          after += `if (${varPrefixed} === undefined) { ${varPrefixed} = ${traversal.toType(identifier.getType())}.set(${unique}.${varName}); }\n`;

        } else if (identifier.getMeta().includes(abaplint.IdentifierMeta.MethodImporting)
            && type.isGeneric() === true) {
          if (isOptional === true) {
            after += `let ${varPrefixed} = ${unique}?.${varName} || ${traversal.toType(identifier.getType())};\n`;
          } else {
            after += `let ${varPrefixed} = ${unique}?.${varName};\n`;
          }
          if (passByValue === true) {
            // pass by value: the method works on its own copy, also for a generic type,
            // which keeps the type of the actual parameter.
            // A field symbol that is unassigned or assigned with CASTING is passed on as it is
            after += `if (${varPrefixed} instanceof abap.types.FieldSymbol) {
  if (${varPrefixed}.getPointer()?.clone !== undefined) { ${varPrefixed} = ${varPrefixed}.getPointer().clone(); }
} else if (${unique}?.${varName} !== undefined && ${varPrefixed}?.clone !== undefined) {
  ${varPrefixed} = ${varPrefixed}.clone();
}\n`;
          }
          if (type instanceof abaplint.BasicTypes.NumericGenericType) {
            after += `if (${varPrefixed}.constructor.name === "Character") {
  ${varPrefixed} = ${traversal.toType(identifier.getType())};
  ${varPrefixed}.set(${unique}?.${varName});
}\n`;
          } else if (type instanceof abaplint.BasicTypes.XSequenceType) {
            // only a literal can be character-like here, its content is the bytes: '010203' is
            // x LENGTH 3, and an odd number of digits is filled with 0 on the right, '012' is 0120.
            after += `if (${varPrefixed}?.constructor.name === "Character" || ${varPrefixed}?.constructor.name === "String") {
  const hex = ${varPrefixed}.get().trimEnd();
  ${varPrefixed} = new abap.types.Hex({length: Math.ceil(hex.length / 2)}).set(hex.padEnd(Math.ceil(hex.length / 2) * 2, "0"));
}\n`;
          }

        } else if (identifier.getMeta().includes(abaplint.IdentifierMeta.MethodImporting)
            && type.isGeneric() === false) {
          after += traversal.declare(identifier) + "\n";
          // note: it might be nessesary to do a type conversion, eg char is passed to xstring parameter
          after += "if (" + unique + " && " + unique + "." + varName + ") {" + varPrefixed + ".set(" + unique + "." + varName + ");}\n";
        } else {
          after += traversal.declare(identifier) + "\n";
          after += "if (" + unique + " && " + unique + "." + varName + ") {" + varPrefixed + " = " + unique + "." + varName + ";}\n";
        }

        if (parameterDefault) {
          defaults.push(parameterDefault);
          const val = this.buildDefault(parameterDefault, traversal, methodDef?.getFilename());
          if (passByValue === true || identifier.getMeta().includes(abaplint.IdentifierMeta.MethodChanging)) {
            after += "if (" + unique + " === undefined || " + unique + "." + varName + " === undefined) {" + varPrefixed + ".set(" + val + ");}\n";
          } else {
            after += "if (" + unique + " === undefined || " + unique + "." + varName + " === undefined) {" + varPrefixed + " = " + val + ";}\n";
          }
        }
      } else if (identifier.getMeta().includes(abaplint.IdentifierMeta.MethodReturning)) {
        // the caller flags a consumed RETURNING value in INPUT, see MethodCallParamTranspiler,
        // so "result IS SUPPLIED" needs the parameter even if the method has nothing else
        if (unique === "") {
          unique = "INPUT";
        }
        after = after + traversal.declare(identifier) + "\n";
      }
    }

    if (after.length > 0) { // argh
      after = "\n" + after;
      after = after.substring(0, after.length - 1);
    }

    const method = this.findMethod(methodName, classDef, traversal);
    let staticMethod = "";

    methodName = methodName.replace("~", "$").toLowerCase();
    if (methodName === "then") {
// todo, this should be a checked in the validation step, but no abaplint rule for it?
// it messes up promises when "this" is returned
      throw new Error(`Method name "then" not allowed`);
    }

    let superClassName = classDef?.getSuperClass();
    while (superClassName !== undefined) {
      const superDef = traversal.findClassDefinition(superClassName, scope);
      const alias = superDef?.getAliases().find(a => a.getName().toLowerCase() === methodName);
      if (alias !== undefined) {
        methodName = alias.getComponent().replace("~", "$").toLowerCase();
        break;
      }
      superClassName = superDef?.getSuperClass();
    }

    // https://github.com/tc39/proposal-class-fields
    let isPrivate = "";
    if (method?.getVisibility() === abaplint.Visibility.Private
        && method.isStatic() === false) {
      isPrivate = "#";
    }

    if (method && method.isStatic()) {
      // in ABAP static methods can be called with instance arrows, "->"
      const className = scope.getParent()?.getIdentifier().sname?.toLowerCase();
      staticMethod = "async " + isPrivate + Traversal.escapeNamespace(methodName) + "(" + unique + ") {\n" +
        "return " + Traversal.escapeNamespace(className) + "." + Traversal.escapeNamespace(methodName) + "(" + unique + ");\n" +
        "}\n" + "static ";
    }

    UniqueIdentifier.resetIndexBackup();

    let guard = "";
    if (classDef !== undefined && this.isRedefinition(token.getStr(), classDef)) {
      guard = "\n" + this.buildRedefinitionGuard(classDef, Traversal.escapeNamespace(methodName)!, unique, traversal, scope, token);
    }

    const checks = this.buildClassConstructorChecks(token.getStr(), method, classDef, defaults, traversal, scope);

    const str = staticMethod + "async " + isPrivate + Traversal.escapeNamespace(methodName) + "(" + unique + ") {" + guard + checks + after;
    return new Chunk().append(str, node, traversal);
  }

  /** While a superclass constructor runs, ABAP treats the object as an instance of that superclass:
   * redefinitions in its subclasses are not called, also not from methods the constructor calls.
   * Each constructor records the class it belongs to in the instance while it runs, and restores
   * the previous value at the end, see MethodTranspiler. A FINAL class has no subclasses, so
   * there are no redefinitions to skip while its constructor runs */
  public static tracksConstruction(cdef: abaplint.IClassDefinition | undefined): boolean {
    return cdef !== undefined && cdef.isFinal() === false;
  }

  public static buildConstructingStart(cdef: abaplint.IClassDefinition, traversal: Traversal, token: abaplint.Token): string {
    return "const CONSTRUCTING_PREVIOUS = this.CONSTRUCTING;\nthis.CONSTRUCTING = "
      + MethodImplementationTranspiler.ownClass(cdef, traversal, token) + ";\ntry {\n";
  }

  public static readonly CONSTRUCTING_END = "} finally {\nthis.CONSTRUCTING = CONSTRUCTING_PREVIOUS;\n}\n";

  /** the class via the registry, not via its JavaScript name: a parameter or variable of the
   * same name would shadow that. The lookup only runs while an object is under construction */
  private static ownClass(cdef: abaplint.IClassDefinition, traversal: Traversal, token: abaplint.Token): string {
    return traversal.lookupClassOrInterface(cdef.getName(), token);
  }

  /** A redefinition runs the superclass implementation while the object is under construction
   * and the class being constructed is neither this class nor one of its subclasses. A superclass
   * can implement an interface method under an alias name, so those names are tried as well. If the
   * method is abstract in the class being constructed, ABAP raises CX_SY_DYN_CALL_ILLEGAL_METHOD,
   * which ends in the runtime error CALL_METHOD_NOT_IMPLEMENTED when it is not caught */
  private buildRedefinitionGuard(cdef: abaplint.IClassDefinition, methodName: string, input: string,
                                 traversal: Traversal, scope: abaplint.ISpaghettiScopeNode, token: abaplint.Token): string {
    const names = [methodName];
    if (methodName.includes("$")) {
      let superClassName = cdef.getSuperClass();
      while (superClassName !== undefined) {
        const superDef = traversal.findClassDefinition(superClassName, scope);
        for (const a of superDef?.getAliases() || []) {
          const name = Traversal.escapeNamespace(a.getName().toLowerCase())!;
          const component = Traversal.escapeNamespace(a.getComponent().replace("~", "$").toLowerCase());
          if (component === methodName && names.includes(name) === false) {
            names.push(name);
          }
        }
        superClassName = superDef?.getSuperClass();
      }
    }

    const clas = MethodImplementationTranspiler.ownClass(cdef, traversal, token);
    return `if (this.CONSTRUCTING !== undefined && this.CONSTRUCTING !== ${clas} && !(this.CONSTRUCTING.prototype instanceof ${clas})) {
const SUPER_METHOD = ${names.map(n => "super." + n).join(" ?? ")};
if (SUPER_METHOD === undefined) {
${traversal.buildRaiseIllegalMethod("this.CONSTRUCTING.INTERNAL_NAME.split(\"-\").pop()", token.getStr().toUpperCase(), token)}}
return SUPER_METHOD.call(this${input === "" ? "" : ", " + input});
}`;
  }

  /** before the parameters, as their default values can read static attributes: a static method, also one of an
   *  interface, runs the class constructors of its class, see ClassConstructors; the checks of the body follow in
   *  MethodTranspiler. Defaults can be from the definition in another file, they are resolved in the method's scope */
  private buildClassConstructorChecks(name: string, method: abaplint.IMethodDefinition | undefined,
                                      classDef: abaplint.IClassDefinition | undefined, defaults: abaplint.Nodes.ExpressionNode[],
                                      traversal: Traversal, scope: abaplint.ISpaghettiScopeNode): string {
    let ret = "";
    if (method?.isStatic() === true && name.toUpperCase() !== "CLASS_CONSTRUCTOR"
        && ClassConstructors.inChain(classDef, traversal, scope)) {
      const className = scope.getParent()?.getIdentifier().sname?.toLowerCase();
      ret += ClassConstructors.check(Traversal.escapeNamespace(className)!);
    }
    ret += StaticAttributeAccess.entryChecks(defaults, traversal, ClassConstructors.chainNames(classDef, traversal, scope), scope);
    return ret === "" ? "" : "\n" + ret.trimEnd();
  }

  private isRedefinition(name: string, cdef: abaplint.IClassDefinition): boolean {
    return cdef.getMethodDefinitions().getByName(name)?.isRedefinition() === true;
  }

/////////////////////////////

  private buildDefault(parameterDefault: abaplint.Nodes.ExpressionNode, traversal: Traversal, filename: string | undefined) {
    let val: string;
    if (parameterDefault.get() instanceof abaplint.Expressions.Constant) {
      val = new ConstantTranspiler().transpile(parameterDefault, traversal).getCode();
    } else if (parameterDefault.get() instanceof abaplint.Expressions.FieldChain) {
      val = this.buildDefaultFallback(parameterDefault, traversal, filename);
    } else {
      throw new Error("MethodImplementationTranspiler, unknown default param type");
    }
    return val;
  }

  private buildDefaultFallback(parameterDefault: abaplint.Nodes.ExpressionNode, traversal: Traversal, filename: string | undefined) {
    let val: string;
    const firstTokenLower = parameterDefault.getFirstToken().getStr().toLowerCase();
    const concat = parameterDefault.concatTokens().toLowerCase();
    if (firstTokenLower === "abap_true") {
      val = "abap.builtin.abap_true";
    } else if (firstTokenLower === "abap_false") {
      val = "abap.builtin.abap_false";
    } else if (firstTokenLower === "abap_undefined") {
      val = "abap.builtin.abap_undefined";
    } else if (firstTokenLower === "space") {
      val = "abap.builtin.space";
    } else if (concat === "sy-langu") {
      val = "abap.builtin.sy.get().langu";
    } else if (concat === "sy-mandt") {
      val = "abap.builtin.sy.get().mandt";
    } else if (concat === "sy-uname") {
      val = "abap.builtin.sy.get().uname";
    } else if (concat === "sy-sysid") {
      val = "abap.builtin.sy.get().sysid";
    } else if (concat === "sy-msgid") {
      val = "abap.builtin.sy.get().msgid";
    } else if (concat === "sy-msgty") {
      val = "abap.builtin.sy.get().msgty";
    } else if (concat === "sy-msgno") {
      val = "abap.builtin.sy.get().msgno";
    } else if (concat === "sy-msgv1") {
      val = "abap.builtin.sy.get().msgv1";
    } else if (concat === "sy-msgv2") {
      val = "abap.builtin.sy.get().msgv2";
    } else if (concat === "sy-msgv3") {
      val = "abap.builtin.sy.get().msgv3";
    } else if (concat === "sy-msgv4") {
      val = "abap.builtin.sy.get().msgv4";
    } else {
      // note: this can be difficult, the "def" might be from an interface, ie. a different scope than the method
      val = new FieldChainTranspiler().transpile(parameterDefault, traversal, true, filename, true).getCode();
      const escaped = Traversal.prefixVariable(firstTokenLower);
      if (val.startsWith(firstTokenLower) === true) {
        val = "this." + val;
      } else if (escaped !== firstTokenLower && val.startsWith(escaped) === true) {
        // an attribute named like a JavaScript keyword, eg. "false", is the property this.false, not the variable $false
        val = "this." + firstTokenLower + val.substring(escaped.length);
      }
    }
    return val;
  }

  private findMethod(name: string, cdef: abaplint.IClassDefinition | undefined, traversal: Traversal) {
    if (cdef === undefined) {
      return undefined;
    }

    if (name.includes("~")) {
      const split = name.split("~");
      const intfName = split[0];
      name = split[1];
      const scope = traversal.findCurrentScopeByToken(cdef.getToken());
      const intf = traversal.findInterfaceDefinition(intfName, scope);
      return intf?.getMethodDefinitions()?.getByName(name);
    } else {
      return cdef.getMethodDefinitions()?.getByName(name);
    }
  }

  private findMethodParameters(scope: abaplint.ISpaghettiScopeNode): abaplint.Types.MethodParameters | undefined {
    for (const r of scope.getData().references) {
      if (r.referenceType === abaplint.ReferenceType.MethodImplementationReference
          && r.resolved instanceof abaplint.Types.MethodDefinition) {
        return r.resolved.getParameters();
      }
    }
    return undefined;
  }


  /** a JavaScript condition, true when the value has the technical type of the elementary type,
   *  undefined for any other type, then only the type name decides */
  private static sameTechnicalType(type: abaplint.AbstractType, name: string): string | undefined {
    const B = abaplint.BasicTypes;
    if (type instanceof B.CharacterType) {
      return `${name} instanceof abap.types.Character && ${name}.getLength() === ${type.getLength()}`;
    } else if (type instanceof B.NumericType) {
      return `${name} instanceof abap.types.Numc && ${name}.getLength() === ${type.getLength()}`;
    } else if (type instanceof B.HexType) {
      return `(${name} instanceof abap.types.Hex || ${name} instanceof abap.types.HexUInt8) && ${name}.getLength() === ${type.getLength()}`;
    } else if (type instanceof B.PackedType) {
      return `${name} instanceof abap.types.Packed && ${name}.getLength() === ${type.getLength()} && ${name}.getDecimals() === ${type.getDecimals()}`;
    } else if (type instanceof B.IntegerType) {
      return `${name} instanceof abap.types.Integer`;
    } else if (type instanceof B.Integer8Type) {
      return `${name} instanceof abap.types.Integer8`;
    } else if (type instanceof B.StringType) {
      return `${name} instanceof abap.types.String`;
    } else if (type instanceof B.XStringType) {
      return `${name} instanceof abap.types.XString`;
    } else if (type instanceof B.FloatType) {
      return `${name} instanceof abap.types.Float`;
    } else if (type instanceof B.DateType) {
      return `${name} instanceof abap.types.Date`;
    } else if (type instanceof B.TimeType) {
      return `${name} instanceof abap.types.Time`;
    }
    return undefined;
  }
}
