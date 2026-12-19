import * as abaplint from "@abaplint/core";
import {IClassLookup} from "./_class_lookup";
import {ClassConstructors} from "./class_constructors";

/** A static attribute accessed as class=>attr runs the class constructors of the class declaring it. A system runs them
 *  at the start of the procedure or event block containing the first access, so the checks go on its entry, also for an
 *  access in a branch that is not taken. Constants do not run a class constructor, see ClassConstructors */
export class StaticAttributeAccess {
  /** checks for the declaring classes of the static attributes accessed as class=>attr in the nodes,
   *  constructed: names of classes whose class constructors have run for sure, eg. in a method of the class,
   *  scope: where the class names are resolved, if not at their tokens, eg. for nodes in another file */
  public static entryChecks(nodes: abaplint.INode | abaplint.INode[], lookup: IClassLookup, constructed?: Set<string>,
                            scope?: abaplint.ISpaghettiScopeNode): string {
    const found = new Map<string, string>();
    for (const node of Array.isArray(nodes) ? nodes : [nodes]) {
      StaticAttributeAccess.collect(node, lookup, found, constructed, scope);
    }
    let ret = "";
    for (const clas of found.values()) {
      ret += ClassConstructors.check(clas);
    }
    return ret;
  }

  private static collect(node: abaplint.INode, lookup: IClassLookup, found: Map<string, string>,
                         constructed: Set<string> | undefined, scope: abaplint.ISpaghettiScopeNode | undefined): void {
    const children = node.getChildren();
    for (let i = 0; i < children.length; i++) {
      const child = children[i];
      const arrow = children[i + 1];
      const attribute = children[i + 2];
      if (child instanceof abaplint.Nodes.ExpressionNode
          && child.get() instanceof abaplint.Expressions.ClassName
          && arrow instanceof abaplint.Nodes.TokenNode && arrow.getFirstToken().getStr() === "=>"
          && attribute instanceof abaplint.Nodes.ExpressionNode && attribute.get() instanceof abaplint.Expressions.AttributeName) {
        StaticAttributeAccess.add(child, attribute.concatTokens(), lookup, found, constructed, scope);
      }
      if (child instanceof abaplint.Nodes.StructureNode && StaticAttributeAccess.isOwnProcedure(child)) {
        // the code of other procedures and classes runs when they are entered, not here
        continue;
      } else if (!(child instanceof abaplint.Nodes.TokenNode)) {
        StaticAttributeAccess.collect(child, lookup, found, constructed, scope);
      }
    }
  }

  private static isOwnProcedure(node: abaplint.Nodes.StructureNode): boolean {
    const get = node.get();
    return get instanceof abaplint.Structures.ClassImplementation
      || get instanceof abaplint.Structures.ClassDefinition
      || get instanceof abaplint.Structures.Interface
      || get instanceof abaplint.Structures.Form
      || get instanceof abaplint.Structures.FunctionModule
      || get instanceof abaplint.Structures.Method
      || get instanceof abaplint.Structures.Module;
  }

  private static add(className: abaplint.Nodes.ExpressionNode, attribute: string, lookup: IClassLookup,
                     found: Map<string, string>, constructed: Set<string> | undefined,
                     resolveIn: abaplint.ISpaghettiScopeNode | undefined): void {
    const token = className.getFirstToken();
    const scope = resolveIn ?? lookup.findCurrentScopeByToken(token);
    const def = StaticAttributeAccess.declaringClass(className.concatTokens(), attribute.toUpperCase(), lookup, scope);
    if (def === undefined || ClassConstructors.inChain(def, lookup, scope) === false) {
      return;
    }
    const key = def.getName().toUpperCase();
    if (found.has(key) === false && constructed?.has(key) !== true) {
      found.set(key, ClassConstructors.jsName(def, lookup));
    }
  }

  /** the class declaring the static attribute name, upper case, of the class className or its super classes;
   *  undefined for a constant, as constants do not run a class constructor */
  private static declaringClass(className: string, name: string, lookup: IClassLookup,
                                scope: abaplint.ISpaghettiScopeNode | undefined): abaplint.IClassDefinition | undefined {
    let def = lookup.findClassDefinition(className, scope);
    for (let guard = 0; def !== undefined && guard < 100; guard++) {
      const attributes = def.getAttributes();
      if (attributes === undefined || attributes.getConstants().some(c => c.getName().toUpperCase() === name)) {
        return undefined;
      } else if (attributes.getStatic().some(a => a.getName().toUpperCase() === name)) {
        return def;
      }
      const superName = def.getSuperClass();
      def = superName === undefined ? undefined : lookup.findClassDefinition(superName, scope);
    }
    return undefined;
  }

}
