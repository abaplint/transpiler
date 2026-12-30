import {Nodes, Expressions} from "@abaplint/core";
import {IExpressionTranspiler} from "./_expression_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";

export class FunctionParameterTTranspiler implements IExpressionTranspiler {

  public transpile(node: Nodes.ExpressionNode, traversal: Traversal): Chunk {
    return new Chunk()
      .appendChunk(traversal.traverse(node.findDirectExpression(Expressions.FunctionParameterName)))
      .appendString(": ")
      .appendChunk(traversal.traverse(node.findDirectExpression(Expressions.Target)));
  }

}
