import * as abaplint from "@abaplint/core";
import {IStatementTranspiler} from "./_statement_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";

export class DescribeTranspiler implements IStatementTranspiler {

  public transpile(node: abaplint.Nodes.StatementNode, traversal: Traversal): Chunk {

    const options: string[] = [];
    const concat = node.concatTokens().toUpperCase();

    const field = node.findExpressionAfterToken("FIELD");
    if (field) {
      options.push("field: " + traversal.traverse(field).getCode());
    }

    const type = node.findExpressionAfterToken("TYPE");
    if (type) {
      options.push("type: " + traversal.traverse(type).getCode());
    }

    // OUTPUT-LENGTH is three tokens. Both lengths can occur in the same statement.
    const children = node.getChildren();
    for (const [i, child] of children.entries()) {
      if (child instanceof abaplint.Nodes.TokenNode && child.concatTokens().toUpperCase() === "LENGTH") {
        const key = children[i - 1].concatTokens() === "-" ? "outputLength" : "length";
        options.push(key + ": " + traversal.traverse(children[i + 1]).getCode());
      }
    }

    const decimals = node.findExpressionAfterToken("DECIMALS");
    if (decimals) {
      options.push("decimals: " + traversal.traverse(decimals).getCode());
    }

    const lines = node.findExpressionAfterToken("LINES");
    if (lines) {
      options.push("lines: " + traversal.traverse(lines).getCode());
    }

    const table = node.findExpressionAfterToken("TABLE");
    if (table) {
      options.push("table: " + traversal.traverse(table).getCode());
    }

    if (concat.includes("IN CHARACTER MODE")) {
      options.push("mode: 'CHARACTER'");
    }

    if (concat.includes("IN BYTE MODE")) {
      options.push("mode: 'BYTE'");
    }

    return new Chunk()
      .append("abap.statements.describe({", node, traversal)
      .appendString(options.join(", "))
      .append("});", node.getLastToken(), traversal);
  }

}