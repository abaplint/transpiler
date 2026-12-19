import {Expressions, Nodes} from "@abaplint/core";
import {IExpressionTranspiler} from "./_expression_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";

export class CondTranspiler implements IExpressionTranspiler {

  public transpile(node: Nodes.ExpressionNode, traversal: Traversal): Chunk {
    // EQUIV binds weaker than AND and OR: "a AND b EQUIV c OR d" is "(a AND b) EQUIV (c OR d)",
    // so the operands of EQUIV are the parts between the EQUIV tokens
    const operands: Chunk[] = [new Chunk()];
    const equivTokens: Nodes.TokenNode[] = [];

    for (const c of node.getChildren()) {
      const current = operands[operands.length - 1];
      if (c.get() instanceof Expressions.Compare
          || c.get() instanceof Expressions.CondSub) {
        current.appendChunk(traversal.traverse(c));
      } else if (c instanceof Nodes.TokenNode
          && c.getFirstToken().getStr().toUpperCase() === "OR") {
        current.append(" || ", c, traversal);
      } else if (c instanceof Nodes.TokenNode
          && c.getFirstToken().getStr().toUpperCase() === "AND") {
        current.append(" && ", c, traversal);
      } else if (c instanceof Nodes.TokenNode
          && c.getFirstToken().getStr().toUpperCase() === "EQUIV") {
        equivTokens.push(c);
        operands.push(new Chunk());
      }
    }

    if (operands.length === 1) {
      return operands[0];
    }

    // both operands are JavaScript booleans, EQUIV is true when they are equal
    const ret = new Chunk();
    operands.forEach((operand, index) => {
      if (index > 0) {
        ret.append(" === ", equivTokens[index - 1], traversal);
      }
      ret.appendString("(");
      ret.appendChunk(operand);
      ret.appendString(")");
    });
    return ret;
  }

}
