import {Expressions, Nodes} from "@abaplint/core";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";
import {FieldSymbolTranspiler} from "./field_symbol";

export class LetTranspiler {

  public transpile(node: Nodes.ExpressionNode, traversal: Traversal): Chunk {

    if (!(node.get() instanceof Expressions.Let)) {
      throw new Error("LetTranspiler, Expected Let");
    }

    const ret = new Chunk();

    for (const def of node.findAllExpressions(Expressions.InlineFieldDefinition)) {
      const fieldSymbol = def.findDirectExpression(Expressions.FieldSymbol);
      const nameToken = fieldSymbol ?? def.findDirectExpression(Expressions.Field);
      if (nameToken === undefined) {
        throw new Error("LetTranspiler, Expected Field");
      }
      const name = nameToken.concatTokens();
      const scope = traversal.findCurrentScopeByToken(node.getFirstToken());
      const variable = scope?.findVariable(name);
      if (variable === undefined) {
        throw new Error("LetTranspiler, Expected Variable");
      }
      const source = def.findDirectExpression(Expressions.Source);
      if (fieldSymbol) {
        // a field symbol of a LET points to the source, it is no copy
        const fs = new FieldSymbolTranspiler().transpile(fieldSymbol, traversal).getCode();
        ret.appendString(`let ${fs} = new abap.types.FieldSymbol(${traversal.toType(variable.getType())});`);
        if (source) {
          ret.appendString(fs + `.assign(${traversal.traverse(source).getCode()});`);
        }
        continue;
      }

      ret.appendString(traversal.declare(variable));
      if (source) {
        ret.appendString(name + `.set(${traversal.traverse(source).getCode()});`);
      }
    }

    return ret;
  }

}