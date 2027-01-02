import {Expressions, Nodes, BuiltIn, Statements} from "@abaplint/core";
import {IExpressionTranspiler} from "./_expression_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";
import {FieldChainTranspiler} from "./field_chain";

export class CompareTranspiler implements IExpressionTranspiler {

  public transpile(node: Nodes.ExpressionNode, traversal: Traversal): Chunk {
// todo, this is not correct

    let concat = node.concatTokens().toUpperCase();

    let pre = concat.startsWith("NOT ") ? "!" : "";

    const selectionTable = node.findDirectExpression(Expressions.SelectionTable);
    if (selectionTable) {
      const operands = this.selectionTableOperands(selectionTable, traversal);
      if (operands === undefined) {
        return this.notSupported(node, traversal);
      }
      return new Chunk().appendString(pre + "abap.compare.in(")
        .append(operands.field, selectionTable, traversal)
        .appendString(", ")
        .append(operands.table, selectionTable, traversal)
        .appendString(")");
    }

    const sources = node.findDirectExpressionsMulti(
      [Expressions.Source, Expressions.SourceFieldSymbolChain, Expressions.SourceFieldSymbol]);
    if (sources.length === 1) {
      const s0 = traversal.traverse(sources[0]);

      if (concat.startsWith("NOT ") && concat.endsWith(" IS NOT INITIAL")) {
        return new Chunk().appendString("abap.compare.initial(").appendChunk(s0).appendString(") === true");
      } else if ((concat.startsWith("NOT ") && concat.endsWith(" IS INITIAL"))
          || concat.endsWith(" IS NOT INITIAL")) {
        return new Chunk().appendString("abap.compare.initial(").appendChunk(s0).appendString(") === false");
      } else if (concat.endsWith(" IS INITIAL")) {
        return new Chunk().appendString("abap.compare.initial(").appendChunk(s0).appendString(")");
      }

      if ((concat.startsWith("NOT ") && concat.endsWith(" IS BOUND"))
          || concat.endsWith("IS NOT BOUND")) {
        return new Chunk().appendString("abap.compare.initial(").appendChunk(s0).appendString(")");
      } else if (concat.endsWith("IS BOUND")) {
        return new Chunk().appendString("abap.compare.initial(").appendChunk(s0).appendString(") === false");
      }

      if ((concat.startsWith("NOT ") && concat.endsWith(" IS ASSIGNED"))
          || concat.endsWith("IS NOT ASSIGNED")) {
        return new Chunk().appendString("abap.compare.assigned(").appendChunk(s0).appendString(") === false");
      } else if (concat.endsWith("IS ASSIGNED")) {
        return new Chunk().appendString("abap.compare.assigned(").appendChunk(s0).appendString(")");
      }

      // a table parameter is often named with its body suffix (it_x[] IS
      // SUPPLIED): the parameter is it_x, "[]" is no part of a JS name
      if (/ IS (NOT )?(SUPPLIED|REQUESTED)$/.test(concat)) {
        concat = concat.replace(/\[\](?= IS )/, "");
      }
      if (concat.endsWith(" IS SUPPLIED")) {
        if (concat.startsWith("NOT ")) {
          concat = concat.replace("NOT ", "");
        }
        return new Chunk().appendString(pre + "(INPUT && INPUT." + concat.replace(" IS SUPPLIED", "" + ")").toLowerCase());
      } else if (concat.endsWith(" IS NOT SUPPLIED")) {
        return new Chunk().appendString(pre + "(INPUT === undefined || INPUT." + concat.replace(" IS NOT SUPPLIED", "").toLowerCase() + " === undefined)");
      }
      if (concat.endsWith(" IS REQUESTED")) {
        const field = concat.replace(" IS REQUESTED", "").toLowerCase();
        // yea, for function modules the naming is revereed, using "importing"
        return new Chunk().appendString(pre + "INPUT && (INPUT." + field + " || INPUT.importing?." + field + ")");
      } else if (concat.endsWith(" IS NOT REQUESTED")) {
        const field = concat.replace(" IS NOT REQUESTED", "").toLowerCase();
        return new Chunk().appendString(pre + "INPUT && INPUT." + field + " === undefined && INPUT.importing?." + field + " === undefined");
      }

      if (concat.includes(" IS INSTANCE OF ") || concat.includes(" IS NOT INSTANCE OF ")) {
        const notted = concat.startsWith("NOT ") !== concat.includes(" IS NOT INSTANCE OF ");
        const falsed = notted ? " === false" : "";
        const expr = node.findDirectExpression(Expressions.ClassName);
        const cname = expr?.concatTokens();
        const lookup = cname?.toUpperCase() === "OBJECT" ? '"OBJECT"' : traversal.lookupClassOrInterface(cname, expr?.getFirstToken());
        return new Chunk().appendString("abap.compare.instance_of(").appendChunk(s0).appendString(`, ${lookup})` + falsed);
      }
    } else if (sources.length === 2 && node.findDirectTokenByText("IN")) {
      if (concat.search(" NOT IN ") >= 0) {
        pre = pre === "!" ? "" : "!";
      }
      const s0 = traversal.traverse(sources[0]);
      const s1 = traversal.traverse(sources[1]);
      return new Chunk().appendString(pre + "abap.compare.in(").join([s0, s1]).appendString(")");
    } else if (sources.length === 2) {
      const operator = traversal.traverse(node.findDirectExpression(Expressions.CompareOperator));
      const s0 = traversal.traverse(sources[0]);
      const s1 = traversal.traverse(sources[1]);
      return new Chunk().appendString(pre + "abap.compare.").appendChunk(operator).appendString("(").join([s0, s1]).appendString(")");
    } else if (sources.length === 3 && node.findDirectTokenByText("BETWEEN")) {
      if (concat.search(" NOT BETWEEN ") >= 0) {
        pre = pre === "!" ? "" : "!";
      }
      const s0 = traversal.traverse(sources[0]);
      const s1 = traversal.traverse(sources[1]);
      const s2 = traversal.traverse(sources[2]);
      return new Chunk().appendString(pre + "abap.compare.between(").join([s0, s1, s2]).appendString(")");
    }

    const chain = node.findDirectExpression(Expressions.MethodCallChain);
    if (chain) {
      const negated = concat.startsWith("NOT ");
      const name = chain.getFirstToken().getStr();
      if (BuiltIn.isPredicate(name)) {
        // todo, this is not completely correct if there is a method shadowing the name
        const operator = negated ? 'ne' : 'eq';
        return new Chunk().appendString(`abap.compare.${operator}(` + traversal.traverse(chain).getCode() + `, abap.builtin.abap_true)`);
      } else {
        return new Chunk().appendString(pre + `abap.compare.initial(${traversal.traverse(chain).getCode()}) === false`);
      }
    }

    return this.notSupported(node, traversal);
  }

  /** fails when the condition is evaluated, an expression as it is placed inside eg. "if (...)" */
  private notSupported(node: Nodes.ExpressionNode, traversal: Traversal): Chunk {
    const message = JSON.stringify(`Condition "${node.concatTokens()}", not supported, transpiler`);
    return new Chunk().append(`(() => { throw new Error(${message}); })()`, node, traversal);
  }

  /** "s_carr" as a condition by itself is short for "field IN s_carr", the field is the one after FOR in the
   * SELECT-OPTIONS declaring it. Undefined if there is no such field, or it cannot be reached from the condition */
  private selectionTableOperands(node: Nodes.ExpressionNode, traversal: Traversal): {field: string, table: string} | undefined {
    const scope = traversal.findCurrentScopeByToken(node.getFirstToken());
    const table = scope?.findVariable(node.concatTokens());
    if (scope === undefined || table === undefined) {
      return undefined;
    }

    // the declaration can be in a different file than the condition
    const declaring = traversal.forFile(table.getFilename());
    const statement = declaring?.getFile().getStatements().find(s => s.get() instanceof Statements.SelectOption
      && s.findDirectExpression(Expressions.FieldSub)?.getFirstToken().getStart().equals(table.getStart()));
    const chain = statement?.findExpressionAfterToken("FOR");
    if (declaring === undefined || !(chain?.get() instanceof Expressions.FieldChain)) {
      // eg. FOR (dynamic)
      return undefined;
    }

    if (chain.getFirstChild()?.get() instanceof Expressions.SourceField) {
      const token = chain.getFirstToken();
      const field = declaring.findCurrentScopeByToken(token)?.findVariable(token.getStr());
      const visible = scope.findVariable(token.getStr());
      if (field === undefined || visible === undefined
          || visible.getFilename() !== field.getFilename()
          || visible.getStart().equals(field.getStart()) === false) {
        // not a variable, or hidden by a local variable with the same name
        return undefined;
      }
    }

    return {
      field: new FieldChainTranspiler().transpile(chain, declaring).getCode(),
      table: Traversal.prefixVariable(Traversal.escapeNamespace(table.getName().toLowerCase())),
    };
  }

}
