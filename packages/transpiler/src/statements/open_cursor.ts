import * as abaplint from "@abaplint/core";
import {IStatementTranspiler} from "./_statement_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";
import {findConnection} from "./insert_database";
import {SQLCondTranspiler, SQLOrderByTranspiler, SourceTranspiler} from "../expressions";

export class OpenCursorTranspiler implements IStatementTranspiler {

  public transpile(node: abaplint.Nodes.StatementNode, traversal: Traversal): Chunk {

    const target = traversal.traverse(node.findDirectExpression(abaplint.Expressions.SQLTarget)).getCode();
    const selectExpression = node.findDirectExpression(abaplint.Expressions.Select);

    let select = "SELECT ";
    select += traversal.traverse(selectExpression?.findDirectExpression(abaplint.Expressions.SQLFieldList)).getCode() + " ";
    select += traversal.traverse(selectExpression?.findDirectExpression(abaplint.Expressions.SQLFrom)).getCode();

    const cond = selectExpression?.findDirectExpression(abaplint.Expressions.SQLCond);
    if (cond) {
      select += "WHERE " + new SQLCondTranspiler().transpile(cond, traversal).getCode() + " ";
    }

    const upTo = selectExpression?.findDirectExpression(abaplint.Expressions.SQLUpTo);
    if (upTo) {
      const source = upTo.findFirstExpression(abaplint.Expressions.SimpleSource3);
      if (source) {
        select += `UP TO " + ${new SourceTranspiler(true).transpile(source, traversal).getCode()} + " ROWS `;
      } else {
        select += upTo.concatTokens() + " ";
      }
    }

    const orderBy = selectExpression?.findDirectExpression(abaplint.Expressions.SQLOrderBy);
    if (orderBy) {
      select += new SQLOrderByTranspiler().transpile(orderBy, traversal).getCode();
    }

    const options: string[] = [];
    if (orderBy?.concatTokens().toUpperCase() === "ORDER BY PRIMARY KEY") {
      const from = selectExpression?.findAllExpressions(abaplint.Expressions.SQLFromSource) || [];
      const table = from.length === 1 ? traversal.findTable(from[0].concatTokens()) : undefined;
      const keys = table?.listKeys(traversal.reg).map(k => k.toLowerCase()) || [];
      if (keys.length > 0) {
        options.push(`"primaryKey": ${JSON.stringify(keys)}`);
      }
    }
    const connection = node.findDirectExpression(abaplint.Expressions.DatabaseConnection);
    if (connection) {
      const con = findConnection(connection, traversal);
      options.push(`"connection": ${con}`);
    }

    return new Chunk().append(`await abap.statements.openCursor(${target}, "${select}", {${options.join(", ")}});`, node, traversal);
  }

}
