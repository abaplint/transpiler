/* eslint-disable max-len */
import * as abaplint from "@abaplint/core";
import {IStatementTranspiler} from "./_statement_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";

export class ClassImplementationTranspiler implements IStatementTranspiler {

  public transpile(node: abaplint.Nodes.StatementNode, traversal: Traversal): Chunk {
    const token = node.findFirstExpression(abaplint.Expressions.ClassName)!.getFirstToken();
    return new Chunk().append(this.buildHeader(token, traversal), node, traversal);
  }

  /** the class header with the static metadata, up to and including the opening brace,
   * token is the class name in the CLASS ... IMPLEMENTATION or CLASS ... DEFINITION statement */
  public buildHeader(token: abaplint.Token, traversal: Traversal): string {
    const def = traversal.getClassDefinition(token);

    let ret = "class " + Traversal.escapeNamespace(token.getStr().toLowerCase());

    if (token.getStr().toLowerCase() === "cx_root") {
      // special case for exceptions
      ret += " extends Error";
    } else if (def?.getSuperClass()) {
      ret += " extends " + Traversal.escapeNamespace(def?.getSuperClass()?.toLowerCase());
    }

    const scope = traversal.findCurrentScopeByToken(token);
    // the friends, by name: the runtime lets them write READ-ONLY attributes through a dynamic ASSIGN
    const friends = def?.getFriends() || [];
    const friendsLine = friends.length > 0
      ? `\nstatic FRIENDS = [${friends.map(f => `"` + f.toUpperCase() + `"`).join(",")}];`
      : "";

    return ret + ` {
static STATIC_SUPER = ${Traversal.escapeNamespace(def?.getSuperClass()?.toLowerCase())};
static INTERNAL_TYPE = 'CLAS';
static INTERNAL_NAME = '${traversal.buildInternalName(token.getStr(), def)}';
static IMPLEMENTED_INTERFACES = [${this.findImplementedByClass(traversal, def, scope).map(e => `"` + e.toUpperCase() + `"`).join(",")}];
static ATTRIBUTES = {${Array.from(traversal.buildAttributes(def, scope)).join(",\n")}};
static METHODS = {${traversal.buildMethods(def, scope, true).join(",\n")}};${friendsLine}`;
  }

  private findImplementedInterface(traversal: Traversal, def?: abaplint.IInterfaceDefinition, scope?: abaplint.ISpaghettiScopeNode): string[] {
    if (def === undefined || scope === undefined) {
      return [];
    }

    const list = def.getImplementing().map(i => i.name.toUpperCase());

    for (const i of def.getImplementing()) {
      const idef = traversal.findInterfaceDefinition(i.name, scope);
      list.push(...this.findImplementedInterface(traversal, idef, scope));
    }

    return list;
  }

  private findImplementedByClass(traversal: Traversal, def?: abaplint.IClassDefinition, scope?: abaplint.ISpaghettiScopeNode): string[] {
    if (def === undefined || scope === undefined) {
      return [];
    }

    const list = def.getImplementing().map(i => i.name.toUpperCase());

    for (const i of def.getImplementing()) {
      const idef = traversal.findInterfaceDefinition(i.name, scope);
      list.push(...this.findImplementedInterface(traversal, idef, scope));
    }

    let sup = def.getSuperClass();
    while (sup !== undefined) {
      const sdef = traversal.findClassDefinition(sup, scope);
      list.push(...this.findImplementedByClass(traversal, sdef, scope));
      sup = sdef?.getSuperClass();
    }

    return list;
  }

}
