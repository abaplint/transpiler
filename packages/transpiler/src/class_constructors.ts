import * as abaplint from "@abaplint/core";
import {IClassLookup} from "./_class_lookup";

/** Class constructors run at the first use of their class, as on a system, not when the code is loaded:
 *  - static method call, NEW, CREATE OBJECT: at the statement, the static methods check their own class
 *  - static attribute: on entry of the procedure containing the access, see StaticAttributeAccess
 *  Only classes with a class constructor in their chain get checks, see abap.classConstructor in the runtime */
export class ClassConstructors {
  private static readonly kernel = new WeakMap<abaplint.IClassDefinition, boolean>();

  /** true when the class or one of its super classes has a class constructor, not counting kernel ones */
  public static inChain(def: abaplint.IClassDefinition | undefined, lookup: IClassLookup,
                        scope: abaplint.ISpaghettiScopeNode | undefined): boolean {
    return ClassConstructors.withClassConstructor(def, lookup, scope).length > 0;
  }

  /** the class and its super classes that have a class constructor, not counting kernel ones */
  public static withClassConstructor(def: abaplint.IClassDefinition | undefined, lookup: IClassLookup,
                                     scope: abaplint.ISpaghettiScopeNode | undefined): abaplint.IClassDefinition[] {
    const ret: abaplint.IClassDefinition[] = [];
    let current = def;
    for (let guard = 0; current !== undefined && guard < 100; guard++) {
      if (current.getMethodDefinitions()?.getByName("CLASS_CONSTRUCTOR") !== undefined
          && ClassConstructors.isKernel(current, lookup) === false) {
        ret.push(current);
      }
      const superName = current.getSuperClass();
      current = superName === undefined ? undefined : lookup.findClassDefinition(superName, scope);
    }
    return ret;
  }

  /** the check for a static method addressed as className=>methodName without calling it, eg. by SET HANDLER: the class
   *  declaring the method is accessed, for a method of a super class named through a sub class only the super class.
   *  methodName upper case, intf~method for an interface method; empty if the chain has no class constructor */
  public static checkForStaticMethod(className: string, methodName: string, lookup: IClassLookup,
                                     scope: abaplint.ISpaghettiScopeNode | undefined): string {
    const def = ClassConstructors.declaringClassOfMethod(className, methodName, lookup, scope);
    return def !== undefined && ClassConstructors.inChain(def, lookup, scope)
      ? ClassConstructors.check(ClassConstructors.jsName(def, lookup))
      : "";
  }

  /** the class or super class of className declaring the method, for intf~method the one implementing the interface */
  private static declaringClassOfMethod(className: string, methodName: string, lookup: IClassLookup,
                                        scope: abaplint.ISpaghettiScopeNode | undefined): abaplint.IClassDefinition | undefined {
    const intf = methodName.includes("~") ? methodName.split("~")[0] : undefined;
    let def = lookup.findClassDefinition(className, scope);
    for (let guard = 0; def !== undefined && guard < 100; guard++) {
      const declares = intf === undefined
        ? def.getMethodDefinitions()?.getByName(methodName) !== undefined
        : def.getImplementing().some(i => i.name.toUpperCase() === intf);
      if (declares) {
        return def;
      }
      const superName = def.getSuperClass();
      def = superName === undefined ? undefined : lookup.findClassDefinition(superName, scope);
    }
    return undefined;
  }

  /** the JS code of the class, via abap.Classes as the accesses to its components, local classes are registered there
   *  when they are defined */
  public static jsName(def: abaplint.IClassDefinition, lookup: IClassLookup): string {
    return "abap.Classes['" + lookup.buildInternalName(def.getName(), def) + "']";
  }

  /** the statement that runs the class constructors of clas, the JS code of a class, if not done yet */
  public static check(clas: string): string {
    return `if (${clas}.INTERNAL_CCTOR_DONE === false) await abap.classConstructor(${clas});\n`;
  }

  /** for creating an object of the class name at token, the start of the expression "check && " if its chain has a
   *  class constructor, else empty; clas the JS code of the class */
  public static checkPrefixFor(name: string, clas: string, token: abaplint.Token, lookup: IClassLookup): string {
    return ClassConstructors.needsCheck(name, token, lookup)
      ? `(${clas}.INTERNAL_CCTOR_DONE === false && await abap.classConstructor(${clas}), true) && `
      : "";
  }

  private static needsCheck(name: string, token: abaplint.Token, lookup: IClassLookup): boolean {
    const scope = lookup.findCurrentScopeByToken(token);
    return ClassConstructors.inChain(lookup.findClassDefinition(name, scope), lookup, scope);
  }

  /** the upper case names of the class and its super classes: while a method of the class runs,
   *  their class constructors have run */
  public static chainNames(def: abaplint.IClassDefinition | undefined, lookup: IClassLookup,
                           scope: abaplint.ISpaghettiScopeNode | undefined): Set<string> {
    const ret = new Set<string>();
    let current = def;
    for (let guard = 0; current !== undefined && guard < 100; guard++) {
      ret.add(current.getName().toUpperCase());
      const superName = current.getSuperClass();
      current = superName === undefined ? undefined : lookup.findClassDefinition(superName, scope);
    }
    return ret;
  }

  /** a class constructor with @KERNEL code is part of the runtime, eg. an open-abap class setting the values of
   *  constants a system has built in. It runs when the code is loaded, as other code reads those values at load */
  public static isKernel(def: abaplint.IClassDefinition, lookup: IClassLookup): boolean {
    let ret = ClassConstructors.kernel.get(def);
    if (ret === undefined) {
      const method = ClassConstructors.findImplementations(def, lookup)
        .flatMap(impl => impl.findAllStructures(abaplint.Structures.Method))
        .find(m => ClassConstructors.nameOf(m, abaplint.Statements.MethodImplementation, abaplint.Expressions.MethodName) === "CLASS_CONSTRUCTOR");
      ret = method?.concatTokens().includes("@KERNEL") === true;
      ClassConstructors.kernel.set(def, ret);
    }
    return ret;
  }

  /** the CLASS ... IMPLEMENTATION structures of the class in the files of its object */
  private static findImplementations(def: abaplint.IClassDefinition, lookup: IClassLookup): abaplint.Nodes.StructureNode[] {
    const file = lookup.reg.getFileByName(def.getFilename());
    const obj = file === undefined ? undefined : lookup.reg.findObjectForFile(file);
    const files = obj instanceof abaplint.ABAPObject ? obj.getABAPFiles() : [];
    return files
      .flatMap(f => f.getStructure()?.findAllStructures(abaplint.Structures.ClassImplementation) || [])
      .filter(impl => ClassConstructors.nameOf(impl, abaplint.Statements.ClassImplementation, abaplint.Expressions.ClassName)
        === def.getName().toUpperCase());
  }

  /** the upper case name in the first statement of the structure */
  private static nameOf(node: abaplint.Nodes.StructureNode,
                        statement: Parameters<abaplint.Nodes.StructureNode["findFirstStatement"]>[0],
                        expression: Parameters<abaplint.Nodes.StatementNode["findFirstExpression"]>[0]): string | undefined {
    return node.findFirstStatement(statement)?.findFirstExpression(expression)?.concatTokens().toUpperCase();
  }

}
