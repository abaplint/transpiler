import {Nodes} from "@abaplint/core";
import {Chunk} from "../chunk";
import {Traversal} from "../traversal";
import {IExpressionTranspiler} from "./_expression_transpiler";

export class ArithOperatorTranspiler implements IExpressionTranspiler {

  public transpile(node: Nodes.ExpressionNode, traversal: Traversal): Chunk {
    let search = node.concatTokens().toUpperCase();
    // macro workaround,
    search = search.replace(/ /g, "");
    switch(search) {
      case "+":
        return new Chunk().append("abap.operators.add", node, traversal);
      case "-":
        return new Chunk().append("abap.operators.minus", node, traversal);
      case "*":
        return new Chunk().append("abap.operators.multiply", node, traversal);
      case "/":
        return new Chunk().append("abap.operators.divide", node, traversal);
      case "**":
        return new Chunk().append("abap.operators.power", node, traversal);
      case "DIV":
        return new Chunk().append("abap.operators.div", node, traversal);
      case "MOD":
        return new Chunk().append("abap.operators.mod", node, traversal);
      case "BIT-AND":
        return new Chunk().append("abap.operators.bitand", node, traversal);
      case "BIT-OR":
        return new Chunk().append("abap.operators.bitor", node, traversal);
      case "BIT-XOR":
        return new Chunk().append("abap.operators.bitxor", node, traversal);
      default: {
        // called with the operands, like the operators above
        const message = JSON.stringify(`Operator "${search}", not supported, transpiler`);
        return new Chunk().append(`(() => { throw new Error(${message}); })`, node, traversal);
      }
    }
  }

}