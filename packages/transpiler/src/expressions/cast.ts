import {Nodes, Expressions} from "@abaplint/core";
import {IExpressionTranspiler} from "./_expression_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";
import {TypeNameOrInfer} from "./type_name_or_infer";
import {LetTranspiler} from "./let";

export class CastTranspiler implements IExpressionTranspiler {

  public transpile(node: Nodes.ExpressionNode, traversal: Traversal): Chunk {
    const ret = new Chunk();

    const source = node.findDirectExpression(Expressions.Source);
    if (source === undefined) {
      throw new Error("CastTranspiler, Source not found");
    }

    const tni = node.findDirectExpression(Expressions.TypeNameOrInfer);
    if (tni === undefined) {
      throw new Error("CastTranspiler, TypeNameOrInfer not found");
    }
    const type = new TypeNameOrInfer().findType(tni, traversal);
    const target = traversal.toType(type);

    ret.appendString("(await abap.statements.cast(")
      .appendString(target)
      .appendString(", ")
      .appendChunk(traversal.traverse(source))
      .appendString(", " + traversal.buildExtraCX(node))
      .append("))", node.getLastToken(), traversal);

    const lett = node.findDirectExpression(Expressions.Let);
    if (lett !== undefined) {
      // the LET bindings are declared in a scope of their own, before the operand is read
      const letCode = new LetTranspiler().transpile(lett, traversal).getCode();
      return new Chunk().appendString(`(await (async () => { ${letCode} return ${ret.getCode()}; })())`);
    }

    return ret;
  }

}