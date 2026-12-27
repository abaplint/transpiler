import {Nodes} from "@abaplint/core";
import * as abaplint from "@abaplint/core";
import {IExpressionTranspiler} from "./_expression_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";
import {SimpleSource3Transpiler} from "./simple_source3";
import {FieldChainTranspiler} from "./field_chain";
import {SQLFieldNameTranspiler} from "./sql_field_name";
import {SourceTranspiler} from "./source";
import {ConstantTranspiler} from "./constant";
import {SQLFieldListTranspiler} from "./sql_field_list";
import {SQLFromTranspiler} from "./sql_from";
import {SQLFunctionTranspiler} from "./sql_function";

export class SQLCondTranspiler implements IExpressionTranspiler {

  public transpile(node: Nodes.ExpressionNode, traversal: Traversal, table?: abaplint.Objects.Table | undefined): Chunk {
    let ret = "";
    for (const c of node.getChildren()) {
      if (c instanceof abaplint.Nodes.ExpressionNode
          && c.get() instanceof abaplint.Expressions.SQLCompare) {
        if (ret !== "") {
          ret += " ";
        }
        if (c.findDirectExpression(abaplint.Expressions.Dynamic)) {
          const chain = c.findDirectExpression(abaplint.Expressions.Dynamic)?.findFirstExpression(abaplint.Expressions.FieldChain);
          if (chain) {
            const code = new FieldChainTranspiler(false).transpile(chain, traversal).getCode();
            ret += `" + abap.expandDynamic(${code}, (name) => {try { return eval(name);} catch {}}) + "`;
          } else {
            const concat = c.concatTokens();
            if (concat.toUpperCase() === "('ENABLE_SQLITE = ABAP_TRUE')") {
              // yea, this is a workaround
              ret += ` \\"enable_sqlite\\" = 'X'`;
            } else {
              throw new Error("SQL Condition, transpiler todo, dyn cond, " + concat + ", " + traversal.getFilename());
            }
          }
        } else if (c.findDirectExpression(abaplint.Expressions.SQLIn)) {
          ret += this.sqlIn(c, traversal, traversal.getFilename(), table);
        } else if (this.findSubselect(c)) {
          ret += this.subselectCondition(c, traversal, table);
        } else {
          ret += this.basicCondition(c, traversal, traversal.getFilename(), table);
        }
      } else if (c instanceof abaplint.Nodes.ExpressionNode) {
        ret += " " + this.transpile(c, traversal, table).getCode();
      } else {
        ret += " " + c.concatTokens();
      }
    }

    const c = new Chunk();
    return c.appendString(ret.trim());
  }

  private sqlIn(c: abaplint.Nodes.ExpressionNode, traversal: Traversal,
                filename: string, table: abaplint.Objects.Table | undefined): string {
    const fieldName = c.findDirectExpression(abaplint.Expressions.SQLFieldName)
      || c.findDirectExpression(abaplint.Expressions.SQLAliasField);
    const sqlFunction = c.getFirstChild()?.get() instanceof abaplint.Expressions.SQLFunction
      ? c.getFirstChild() as abaplint.Nodes.ExpressionNode : undefined;
    const sqlin = c.findDirectExpression(abaplint.Expressions.SQLIn);
    const subselect = sqlin === undefined ? undefined : this.findSubselect(sqlin);

    if ((fieldName === undefined && sqlFunction === undefined) || sqlin === undefined) {
      throw new Error("SQL Condition, transpiler todo, " + c.concatTokens());
    }

    const fieldCode = () => sqlFunction
      ? new SQLFunctionTranspiler().transpile(sqlFunction, traversal).getCode()
      : new SQLFieldNameTranspiler().transpile(fieldName!, traversal).getCode();

    let pre = "";
    if (c.concatTokens().toUpperCase().includes(" NOT IN ")) {
      pre = "NOT ";
    }

    if (subselect) {
      return `${fieldCode()} ${pre}IN ${this.sqlSubselect(subselect, traversal, table)}`;
    }

    const source = c.findFirstExpression(abaplint.Expressions.SimpleSource3);

    if (source === undefined) {
      throw new Error("SQL Condition, transpiler todo, " + c.concatTokens());
    }

    if (sqlin.getChildren().length === 2) {
      const s = new SourceTranspiler().transpile(source, traversal).getCode();
      if (sqlFunction) {
        return `${pre}" + abap.expandIN("${fieldCode()}", ${s}, true) + "`;
      }
      return `${pre}" + abap.expandIN("${fieldName!.concatTokens()}", ${s}) + "`;
    } else {
      const cond: string[] = [];
      for (const s of sqlin.findDirectExpressions(abaplint.Expressions.SQLSource).concat(
          sqlin.findDirectExpressions(abaplint.Expressions.SQLSourceNoSpace))) {
        const field = fieldCode();
        const sourc = this.sqlSource(s, traversal, filename, table);
        cond.push(field + " = " + sourc);
      }
      const ret = pre + "( " + cond.join(" OR ") + " )";
      return ret;
    }
  }

  private basicCondition(c: abaplint.Nodes.ExpressionNode, traversal: Traversal, filename: string,
                         table: abaplint.Objects.Table | undefined): string {
    let ret = "";
    const subselect = this.findSubselect(c);
    if (subselect) {
      return this.subselectCondition(c, traversal, table);
    }

    if (c.getChildren().length !== 3) {
      return this.basicConditionNew(c, traversal, filename, table);
    }

    let fieldName: string | undefined = undefined;
    const fieldNameExpression = c.findDirectExpression(abaplint.Expressions.SQLFieldName)
      || c.findDirectExpression(abaplint.Expressions.SQLAliasField);
    if (fieldNameExpression) {
      fieldName = new SQLFieldNameTranspiler().transpile(fieldNameExpression, traversal).getCode();
    }
    const operator = c.findDirectExpression(abaplint.Expressions.SQLCompareOperator);
    const source = c.findDirectExpression(abaplint.Expressions.SQLSource);

    if (fieldName && source && operator === undefined && c.findDirectTokenByText("LIKE")) {
      ret += fieldName + " LIKE ";
      ret += this.sqlSource(source, traversal, filename, table);
      return ret;
    }

    if (fieldNameExpression && c.getChildren().length === 3 && c.concatTokens().toUpperCase().endsWith(" IS NULL")) {
      ret += fieldName + " IS NULL";
      return ret;
    }

    const sqlFunction = c.findDirectExpression(abaplint.Expressions.SQLFunction);
    if (sqlFunction && c.getFirstChild() === sqlFunction && operator && source) {
      return new SQLFunctionTranspiler().transpile(sqlFunction, traversal).getCode() + " "
        + this.sqlOperator(operator.concatTokens()) + " "
        + this.sqlSource(source, traversal, filename, table);
    }

    const aggregation = c.findDirectExpression(abaplint.Expressions.SQLAggregation);
    if (aggregation && operator && source) {
      return aggregation.concatTokens() + " " + this.sqlOperator(operator.concatTokens()) + " "
        + this.sqlSource(source, traversal, filename, table, true);
    }

    if (fieldName === undefined || operator === undefined || source === undefined) {
      throw new Error("SQL Condition, transpiler todo2, " + c.concatTokens());
    }

    const op = this.sqlOperator(operator.concatTokens());
    ret += fieldName + " " + op + " ";
    ret += this.sqlSource(source, traversal, filename, table);

    return ret;
  }

  private subselectCondition(c: abaplint.Nodes.ExpressionNode, traversal: Traversal,
                             table: abaplint.Objects.Table | undefined): string {
    const subselect = this.findSubselect(c);
    if (subselect === undefined) {
      throw new Error("SQL Condition, subselect not found, " + c.concatTokens());
    }

    const fieldNameExpression = c.findDirectExpression(abaplint.Expressions.SQLFieldName)
      || c.findDirectExpression(abaplint.Expressions.SQLAliasField);
    const operator = c.findDirectExpression(abaplint.Expressions.SQLCompareOperator);
    if (fieldNameExpression && operator) {
      const fieldName = new SQLFieldNameTranspiler().transpile(fieldNameExpression, traversal).getCode();
      const quantifier = c.getChildren().find(child => child instanceof abaplint.Nodes.TokenNode
        && ["ALL", "ANY", "SOME"].includes(child.getFirstToken().getStr().toUpperCase()));
      const suffix = quantifier ? " " + quantifier.concatTokens() : "";
      return `${fieldName} ${this.sqlOperator(operator.concatTokens())}${suffix} ${this.sqlSubselect(subselect, traversal, table)}`;
    }

    if (c.findDirectTokenByText("EXISTS")) {
      const not = c.findDirectTokenByText("NOT") ? "NOT " : "";
      return `${not}EXISTS ${this.sqlSubselect(subselect, traversal, table)}`;
    }

    throw new Error("SQL Condition, unsupported subselect, " + c.concatTokens());
  }

  private findSubselect(node: abaplint.Nodes.ExpressionNode): abaplint.Nodes.ExpressionNode | undefined {
    const grouped = node.findDirectExpression(abaplint.Expressions.SQLSetOpGroup);
    if (grouped) {
      return grouped;
    }

    // Older parser releases represent the scalar form as an inline sequence
    // instead of wrapping it in SQLSetOpGroup.
    if (node.getTokens().some(token => token.getStr().toUpperCase() === "SELECT")) {
      return node;
    }

    return undefined;
  }

  private sqlSubselect(node: abaplint.Nodes.ExpressionNode, traversal: Traversal,
                       table: abaplint.Objects.Table | undefined): string {
    const fieldList = node.findFirstExpression(abaplint.Expressions.SQLFieldList);
    const from = node.findFirstExpression(abaplint.Expressions.SQLFrom);
    if (fieldList === undefined || from === undefined) {
      throw new Error("SQL Condition, malformed subselect, " + node.concatTokens());
    }

    const tokens = node.getTokens();
    const selectIndex = tokens.findIndex(token => token.getStr().toUpperCase() === "SELECT");
    const distinct = selectIndex >= 0 && tokens[selectIndex + 1]?.getStr().toUpperCase() === "DISTINCT";
    let ret = `(SELECT${distinct ? " DISTINCT" : ""} `;
    ret += new SQLFieldListTranspiler().transpile(fieldList, traversal).getCode();
    ret += " " + new SQLFromTranspiler().transpile(from, traversal).getCode().trim();

    const where = node.findFirstExpression(abaplint.Expressions.SQLCond);
    if (where) {
      const subTable = from.findFirstExpression(abaplint.Expressions.DatabaseTable);
      const conditionTable = subTable ? traversal.findTable(subTable.concatTokens()) : table;
      ret += " WHERE " + new SQLCondTranspiler().transpile(where, traversal, conditionTable).getCode();
    }

    return ret + ")";
  }

  private sqlSource(source: abaplint.Nodes.ExpressionNode, traversal: Traversal, filename: string,
                    table: abaplint.Objects.Table | undefined, numericHost = false) {
    let ret = "";
    const simple = source.findDirectExpression(abaplint.Expressions.SimpleSource3);
    const hostExpression = source.findDirectExpression(abaplint.Expressions.Source);
    const alias = source.findDirectExpression(abaplint.Expressions.SQLAliasField);
    if (source.getFirstToken().getStr() === "@" && hostExpression) {
      const code = new SourceTranspiler(numericHost).transpile(hostExpression, traversal).getCode();
      ret += this.sqlHost(code, numericHost);
    } else if (simple && simple.findDirectExpression(abaplint.Expressions.Constant) === undefined) {
      const code = new SimpleSource3Transpiler(numericHost).transpile(simple, traversal).getCode();
      ret += this.sqlHost(code, numericHost);
    } else if (alias) {
      // SQLAliasField might be a SQL reference or value from ABAP interface
      const pre = alias.concatTokens().split("~")[0];
      const found = traversal.findInterfaceDefinition(pre, traversal.findCurrentScopeByToken(alias.getFirstToken()));
      if (found) {
        let name = traversal.prefixAndName(alias.getFirstToken(), filename).replace("~", "$");
        name = Traversal.escapeNamespace(name)!;
        ret += "'\" + abap.sqlEscape(" + name + ".get()) + \"'";
      } else {
        let concat = source.concatTokens();
        if (concat.includes("~") && concat.split("~")[0].includes("/")) {
          concat = "'" + concat.replace("~", "'~");
        }
        ret += concat;
      }
    } else {
      const concat = source.concatTokens();
      const conversionField = traversal.isSQLConversion(source.getFirstToken());
      if (conversionField) {
        const field = (table?.parseType(traversal.reg) as abaplint.BasicTypes.StructureType).getComponentByName(conversionField);
        // the literal is emitted as JavaScript, an integer like 007 must not become an octal literal
        const value = ConstantTranspiler.normalizeInteger(concat);
        ret += "'\" + abap.sqlEscape(" + traversal.toType(field!) + ".set(" + value + ").get()) + \"'";
      } else if (concat.startsWith("`")) {
        ret += "'" + concat.substring(1, concat.length - 1).replace(/'/g, "''") + "'";
      } else {
        ret += concat;
      }
    }
    return ret;
  }

  /** code: the data object, the runtime takes its value; with numericHost the value itself */
  private sqlHost(code: string, numericHost: boolean): string {
    if (numericHost) {
      return `" + ((value) => typeof value === "number" || typeof value === "bigint" ? value `
        + `: "'" + abap.sqlEscape(value) + "'")(${code}) + "`;
    }
    return "'\" + abap.sqlEscape(" + code + ") + \"'";
  }

  private basicConditionNew(node: abaplint.Nodes.ExpressionNode, traversal: Traversal, filename: string,
                            table: abaplint.Objects.Table | undefined): string {
    const sourceWithComponents = this.sourceWithComponents(node, traversal);
    if (sourceWithComponents) {
      return sourceWithComponents;
    }

    let ret = "";
    let hostExpression = false;
    for (const child of node.getChildren()) {
      if (!(child instanceof abaplint.Nodes.ExpressionNode) && child.getFirstToken().getStr() === "@") {
        hostExpression = true;
        continue;
      }
      if (ret !== "") {
        ret += " ";
      }
      if (hostExpression
          && child instanceof abaplint.Nodes.ExpressionNode
          && child.get() instanceof abaplint.Expressions.SimpleSource3) {
        const code = new SimpleSource3Transpiler().transpile(child, traversal).getCode();
        ret += `'" + abap.sqlEscape(${code}) + "'`;
        hostExpression = false;
      } else if ((child.get() instanceof abaplint.Expressions.SQLFieldName
          || child.get() instanceof abaplint.Expressions.SQLAliasField)
          && child instanceof abaplint.Nodes.ExpressionNode) {
        if (hostExpression) {
          let name = traversal.prefixAndName(child.getFirstToken(), filename).replace("~", "$");
          name = Traversal.prefixVariable(Traversal.escapeNamespace(name)!);
          ret += `'" + abap.sqlEscape(${name}.get()) + "'`;
          hostExpression = false;
        } else {
          ret += new SQLFieldNameTranspiler().transpile(child, traversal).getCode();
        }
      } else if (child.get() instanceof abaplint.Expressions.SQLSource
          && child instanceof abaplint.Nodes.ExpressionNode) {
        ret += this.sqlSource(child, traversal, filename, table);
      } else if (child.get() instanceof abaplint.Expressions.SQLCompareOperator
          && child instanceof abaplint.Nodes.ExpressionNode) {
        ret += this.sqlOperator(child.concatTokens());
      } else {
        ret += child.concatTokens();
      }
    }
    return ret;
  }

  private sourceWithComponents(node: abaplint.Nodes.ExpressionNode, traversal: Traversal): string | undefined {
    const children = node.getChildren();
    const fieldName = children[0];
    const operator = children[1];
    const source = children[2];
    if (!(fieldName instanceof abaplint.Nodes.ExpressionNode)
        // field = structure-component, and tab~field = structure-component
        || !(fieldName.get() instanceof abaplint.Expressions.SQLFieldName
          || fieldName.get() instanceof abaplint.Expressions.SQLAliasField)
        || !(operator instanceof abaplint.Nodes.ExpressionNode)
        || !(operator.get() instanceof abaplint.Expressions.SQLCompareOperator)
        || !(source instanceof abaplint.Nodes.ExpressionNode)
        || !(source.get() instanceof abaplint.Expressions.SQLSource)
        || children.length < 5
        || (children.length - 3) % 2 !== 0) {
      return undefined;
    }

    const components: string[] = [];
    for (let i = 3; i < children.length; i += 2) {
      const dash = children[i];
      const component = children[i + 1];
      // the component selector is the token Dash; a minus sign is arithmetic
      if (!(dash instanceof abaplint.Nodes.TokenNode)
          || !(dash.getFirstToken() instanceof abaplint.Tokens.Dash)
          || !(component instanceof abaplint.Nodes.ExpressionNode)
          || !(component.get() instanceof abaplint.Expressions.SQLFieldName)) {
        return undefined;
      }
      components.push(component.concatTokens().toLowerCase());
    }

    const simple = source.findDirectExpression(abaplint.Expressions.SimpleSource3);
    if (simple === undefined || simple.findDirectExpression(abaplint.Expressions.Constant)) {
      return undefined;
    }

    let code = new SimpleSource3Transpiler(false).transpile(simple, traversal).getCode();
    for (const component of components) {
      if (component.match(/^\d/) || component.includes("/")) {
        code += `.get()["${component}"]`;
      } else {
        code += `.get().${component}`;
      }
    }

    const field = new SQLFieldNameTranspiler().transpile(fieldName, traversal).getCode();
    return `${field} ${this.sqlOperator(operator.concatTokens())} '" + abap.sqlEscape(${code}) + "'`;
  }

  private sqlOperator(op: string): string {
    if (op.toUpperCase() === "EQ") {
      return "=";
    } else if (op.toUpperCase() === "NE") {
      return "<>";
    }
    return op;
  }

}
