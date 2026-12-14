/* eslint-disable max-len */
import * as abaplint from "@abaplint/core";
import {IStatementTranspiler} from "./_statement_transpiler";
import {FieldChainTranspiler, FieldLengthTranspiler, FieldSymbolTranspiler, SourceTranspiler, TargetTranspiler} from "../expressions";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";

export class AssignTranspiler implements IStatementTranspiler {

  private tableExpressionSafeSource(node: abaplint.Nodes.ExpressionNode | undefined, code: string): string {
    if (node?.findFirstExpression(abaplint.Expressions.TableExpression) === undefined) {
      return code;
    }

    // not indented, Chunk.runIndentationLogic indents by brace depth
    return `(await (async () => {
try {
return ${code};
} catch (error) {
if (abap.isLineNotFound(error)) {
return undefined;
}
throw error;
}
})())`;
  }

  /** ASSIGN of a statically specified data object, e.g. a variable, an attribute or an offset/length,
   *  does not set sy-subrc, a dereference, a table expression or COMPONENT does */
  private isStaticDataObject(node: abaplint.Nodes.StatementNode, source: abaplint.Nodes.ExpressionNode | undefined): boolean {
    const concat = node.concatTokens().toUpperCase();
    if (source === undefined
        || concat.startsWith("ASSIGN COMPONENT ")
        || concat.includes(" INCREMENT ")
        || concat.includes(" ELSE UNASSIGN")
        || source.findFirstExpression(abaplint.Expressions.Dereference) !== undefined
        || source.findFirstExpression(abaplint.Expressions.TableExpression) !== undefined) {
      return false;
    }
    // field symbols are left as they are, not measured
    const first = source.findFirstExpression(abaplint.Expressions.FieldChain)?.getFirstChild();
    return first !== undefined && !(first.get() instanceof abaplint.Expressions.SourceFieldSymbol);
  }

  /** ASSIGN dobj INCREMENT inc TO <fs> [CASTING] [RANGE range]., dobj is parsed as the Target,
   *  inc as the AssignSource */
  private transpileIncrement(node: abaplint.Nodes.StatementNode, traversal: Traversal, fs: string): Chunk {
    const options: string[] = ["target: " + fs];

    const dobj = node.findDirectExpression(abaplint.Expressions.Target);
    options.push("source: " + new TargetTranspiler().transpile(dobj!, traversal).getCode());

    const inc = node.findDirectExpression(abaplint.Expressions.AssignSource)?.findDirectExpression(abaplint.Expressions.Source);
    options.push("increment: " + new SourceTranspiler(false).transpile(inc!, traversal).getCode());

    const range = node.findDirectExpression(abaplint.Expressions.Source);
    if (range !== undefined) {
      options.push("range: " + new SourceTranspiler(false).transpile(range, traversal).getCode());
    }

    const concat = node.concatTokens().toUpperCase();
    if (concat.includes(" CASTING")) {
      options.push("casting: true");
    }

    return new Chunk().append("abap.statements.assign({", node, traversal)
      .appendString(options.join(", "))
      .append("});", node.getLastToken(), traversal);
  }

  public transpile(node: abaplint.Nodes.StatementNode, traversal: Traversal): Chunk {
    if (node.findDirectTokenByText("INCREMENT") !== undefined) {
      let fsTarget = node.findDirectExpression(abaplint.Expressions.FSTarget);
      if (fsTarget?.getFirstChild()?.get() instanceof abaplint.Expressions.InlineFS) {
        fsTarget = fsTarget.findFirstExpression(abaplint.Expressions.TargetFieldSymbol);
      }
      return this.transpileIncrement(node, traversal, new FieldSymbolTranspiler().transpile(fsTarget!, traversal).getCode());
    }

    const assignSource = node.findDirectExpression(abaplint.Expressions.AssignSource);

    const sourceExpressions = assignSource?.findDirectExpressionsMulti([abaplint.Expressions.Source,abaplint.Expressions.SimpleSource3]) || [];
    const sources = sourceExpressions.map(
      e => this.tableExpressionSafeSource(e, new SourceTranspiler(false).transpile(e, traversal).getCode()));

    let fsTarget = node.findDirectExpression(abaplint.Expressions.FSTarget);
    if (fsTarget?.getFirstChild()?.get() instanceof abaplint.Expressions.InlineFS) {
      fsTarget = fsTarget.findFirstExpression(abaplint.Expressions.TargetFieldSymbol);
    }
    const fs = new FieldSymbolTranspiler().transpile(fsTarget!, traversal).getCode();

    const options: string[] = [];

    const concat = node.concatTokens().toUpperCase();
    if (concat.startsWith("ASSIGN COMPONENT ")) {
      options.push("component: " + sources.shift());
    }

    options.push("target: " + fs);
    if (sources.length !== 0
        && assignSource?.findDirectExpression(abaplint.Expressions.Dynamic) === undefined) {
      // Check for struct-(var) pattern: dynamic component access via FieldLength after -
      const sourceExprForCheck = sourceExpressions[0];
      const fieldChainForCheck = sourceExprForCheck?.findFirstExpression(abaplint.Expressions.FieldChain);
      const fcChildren = fieldChainForCheck?.getChildren() ?? [];
      const lastFC = fcChildren[fcChildren.length - 1];
      const prevFC = fcChildren[fcChildren.length - 2];
      const isStructDynField = fieldChainForCheck !== undefined
        && lastFC instanceof abaplint.Nodes.ExpressionNode
        && lastFC.get() instanceof abaplint.Expressions.FieldLength
        && prevFC instanceof abaplint.Nodes.TokenNode
        && prevFC.getFirstToken().getStr() === "-";
      if (isStructDynField) {
        const componentCode = new FieldLengthTranspiler().transpile(
          lastFC as abaplint.Nodes.ExpressionNode, traversal).getCode();
        const fullSource = sources.pop()!;
        // Strip trailing .get().getOffset(...) to recover the base structure variable
        const getOffsetIdx = fullSource.lastIndexOf(".get().getOffset(");
        const baseSourceCode = getOffsetIdx >= 0 ? fullSource.substring(0, getOffsetIdx) : fullSource;
        options.push("component: " + componentCode);
        options.push("source: " + baseSourceCode);
      } else {
        options.push("source: " + sources.pop());
        if (this.isStaticDataObject(node, sourceExprForCheck)) {
          options.push("keepSubrc: true");
        }
      }
      // the source is an IMPORTING parameter passed by reference, the field symbol is write-protected
      if (traversal.isReadOnlyParameter(sourceExpressions[sourceExpressions.length - 1])) {
        options.push("readOnly: true");
      }
    } else {

      let dynamicName = "";
      const first = assignSource?.getFirstChild();
      // dynamicSource below already contains the first source expression.
      // Keep only the dynamic suffix in dynamicName, otherwise structure
      // components in that expression are resolved a second time at runtime.
      const dynamicNameChildren = first?.get() instanceof abaplint.Expressions.Source
        ? assignSource?.getChildren().slice(1)
        : assignSource?.getChildren();
      for (const c of dynamicNameChildren || []) {
        if (c instanceof abaplint.Nodes.ExpressionNode
            && c.get() instanceof abaplint.Expressions.Dynamic
            && c.findFirstExpression(abaplint.Expressions.ConstantString)) {
          if (dynamicName !== "") {
            dynamicName += " + ";
          }
          dynamicName += c.findFirstExpression(abaplint.Expressions.ConstantString)?.getFirstToken().getStr();
        } else if (c instanceof abaplint.Nodes.ExpressionNode
            && c.get() instanceof abaplint.Expressions.Dynamic
            && c.findDirectExpression(abaplint.Expressions.FieldChain)) {
          if (dynamicName !== "") {
            dynamicName += " + ";
          }
          dynamicName +=  new FieldChainTranspiler(true).transpile(c.findDirectExpression(abaplint.Expressions.FieldChain) as abaplint.Nodes.ExpressionNode, traversal).getCode();
        } else if (c.concatTokens() === "(" || c.concatTokens() === ")") {
          continue;
        } else if (c.concatTokens() === "=>" || c.concatTokens() === "->") {
          if (dynamicName !== "") {
            dynamicName += " + ";
          }
          dynamicName += "'" + c.concatTokens() + "'";
        } else {
          if (dynamicName !== "") {
            dynamicName += " + ";
          }
          dynamicName += "'" + c.concatTokens() + "'";
        }
      }
      options.push(`dynamicName: ` + dynamicName);

      // the class the statement is in: a READ-ONLY attribute reached by the dynamic name is
      // write-protected outside its class and subclasses, see the runtime
      const currentClass = traversal.getClassDefinition(node.getFirstToken());
      if (currentClass !== undefined) {
        options.push(`fromClass: '${traversal.buildInternalName(currentClass.getName(), currentClass)}'`);
      }

      // dynamicSource is the first part of the dynamic part
      if (first?.get() instanceof abaplint.Expressions.Dynamic && first instanceof abaplint.Nodes.ExpressionNode) {
        const firstFirst = first.getChildren()[1];
        if (firstFirst?.get() instanceof abaplint.Expressions.Constant) {
          const s = firstFirst.getFirstToken().getStr().toLowerCase().match(/\w+/)?.toString();
          options.push(`dynamicSource: (() => {
  try { return ${s}; } catch {}
  try { return this.${s}; } catch {}
})()`);
        } else if (firstFirst?.get() instanceof abaplint.Expressions.FieldChain && firstFirst instanceof abaplint.Nodes.ExpressionNode) {
          const code = new FieldChainTranspiler(true).transpile(firstFirst, traversal).getCode();
          options.push(`dynamicSource: (() => {
  const name = ${code}.toLowerCase().replace(/[~\\/]/g, "$").match(/[\\w\\$\\/]+/)[0];
  try { return eval(name); } catch {}
  try { return eval("this." + name); } catch {}
})()`);
        }
      } else if (first?.get() instanceof abaplint.Expressions.Source && first instanceof abaplint.Nodes.ExpressionNode) {
//        const name = first.concatTokens().toLowerCase();
        const name = new SourceTranspiler().transpile(first, traversal).getCode();
        options.push(`dynamicSource: (() => {
  try { return ${name}; } catch {}
  try { return this.${name}; } catch {}
})()`);
      }
    }

    if (concat.endsWith(" CASTING.") || concat.includes(" CASTING TYPE ")) {
      options.push("casting: true");
    }

    const ret = new Chunk().append("abap.statements.assign({", node, traversal)
      .appendString(options.join(", "))
      .append("});", node.getLastToken(), traversal);
    return ret;
  }

}
