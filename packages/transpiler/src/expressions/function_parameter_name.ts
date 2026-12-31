import {Nodes} from "@abaplint/core";
import {IExpressionTranspiler} from "./_expression_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";

export class FunctionParameterNameTranspiler implements IExpressionTranspiler {

  public transpile(node: Nodes.ExpressionNode, traversal: Traversal): Chunk {
    const raw = node.concatTokens().toLowerCase().replace(/^!/, "");
    const name = Traversal.escapeNamespace(raw)!;

    // names of function module parameters can contain dashes, these are not javascript identifiers
    return new Chunk().append(name.includes("-") ? `"${name}"` : name, node, traversal);
  }

}
