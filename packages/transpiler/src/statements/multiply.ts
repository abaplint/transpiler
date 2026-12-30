import * as abaplint from "@abaplint/core";
import {IStatementTranspiler} from "./_statement_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";

export class MultiplyTranspiler implements IStatementTranspiler {

  public transpile(node: abaplint.Nodes.StatementNode, traversal: Traversal): Chunk {
    const target = traversal.traverse(node.findDirectExpression(abaplint.Expressions.Target));
    const source = traversal.traverse(node.findDirectExpression(abaplint.Expressions.SimpleSource3));

    const ret = new Chunk();
    ret.appendChunk(target);
    ret.append(".set(abap.operators.multiply(", node, traversal);
    ret.appendChunk(target);
    ret.append(",", node, traversal);
    ret.appendChunk(source);
    ret.append("));", node.getLastToken(), traversal);
    return ret;
  }

}
