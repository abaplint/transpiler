import * as abaplint from "@abaplint/core";
import {IStatementTranspiler} from "./_statement_transpiler";
import {Traversal} from "../traversal";
import {UniqueIdentifier} from "../unique_identifier";
import {FieldChainTranspiler, SourceTranspiler} from "../expressions";
import {Chunk} from "../chunk";

export class LoopTranspiler implements IStatementTranspiler {
  private unique = "";
  private targetCode = "";
  private readonly injectFrom: string | undefined = undefined;
  private readonly skipInto: boolean | undefined = undefined;
  private readonly atLast: string | undefined = undefined;
  private readonly groupEntry: string | undefined = undefined;

  /** groupEntry: LOOP AT GROUP, the JS name of the current group of the enclosing group loop */
  public constructor(options?: {injectFrom?: string, skipInto?: boolean, atLast?: string, groupEntry?: string}) {
    this.injectFrom = options?.injectFrom;
    this.skipInto = options?.skipInto;
    this.atLast = options?.atLast;
    this.groupEntry = options?.groupEntry;
  }

  public getTarget() {
    return this.unique;
  }

  /** the code assigning the row in getTarget() to the INTO, ASSIGNING or REFERENCE INTO target, can be empty */
  public getTargetCode() {
    return this.targetCode;
  }

  private determineInto(node: abaplint.Nodes.StatementNode): abaplint.Nodes.ExpressionNode | undefined {
    const loopTarget = node.findDirectExpression(abaplint.Expressions.LoopTarget);
    let into = loopTarget?.findDirectExpression(abaplint.Expressions.Target);
    if (into?.getFirstChild()?.get() instanceof abaplint.Expressions.InlineData) {
      into = into.findFirstExpression(abaplint.Expressions.TargetField);
    }
    return into;
  }

  public transpile(node: abaplint.Nodes.StatementNode, traversal: Traversal): Chunk {
    if (!(node.get() instanceof abaplint.Statements.Loop)) {
      throw new Error("LoopTranspiler, unexpected node");
    }

    const loopSource = node.findDirectExpression(abaplint.Expressions.LoopSource)?.getFirstChild();
    const source = traversal.traverse(loopSource).getCode();

    this.unique = UniqueIdentifier.get();
    let target = "";
    // LOOP ... ASSIGNING <fs> or REFERENCE INTO dref: the runtime keeps <fs> or dref on the loop row
    let registered: string | undefined = undefined;
    // the abap expression the target-assignment line should map back to
    let targetNode: abaplint.Nodes.ExpressionNode | undefined = undefined;
    const into = this.determineInto(node);
    // the row target only, a GROUP BY has its own INTO, ASSIGNING or REFERENCE INTO for the group
    const loopTarget = node.findDirectExpression(abaplint.Expressions.LoopTarget);
    if (into && this.skipInto !== true) {
      targetNode = into;
      const concat = " " + (loopTarget?.concatTokens().toUpperCase() ?? "") + " ";
      const t = traversal.traverse(into).getCode();

      const scope = traversal.findCurrentScopeByToken(node.getFirstToken());
      const typ = traversal.determineType(node, scope);
      if (concat.includes(" REFERENCE INTO ")) {
        // target is assumed to be a data reference
        target = t + ".assign(" + this.unique + ");";
        // a plain variable only, not a component or an attribute reached through a reference
        if (into.get() instanceof abaplint.Expressions.TargetField
            || (into.getChildren().length === 1 && into.getFirstChild()?.get() instanceof abaplint.Expressions.TargetField)) {
          registered = t;
        }
      } else if (typ instanceof abaplint.BasicTypes.DataReference) {
        // row type and target is assumed to be data references
        target = t + ".assign(" + this.unique + ".getPointer());";
      } else {
        target = t + ".set(" + this.unique + ");";
      }
    } else if (this.skipInto !== true) {
      const assigning = loopTarget?.findFirstExpression(abaplint.Expressions.FSTarget)
        ?.findFirstExpression(abaplint.Expressions.FieldSymbol);
      if (assigning) {
        targetNode = assigning;
        registered = traversal.traverse(assigning).getCode();
        target = registered + ".assign(" + this.unique + ");";
      } else if (!node.concatTokens().toUpperCase().includes(" TRANSPORTING NO FIELDS") && this.hasHeaderLine(loopSource, traversal)) {
        // LOOP AT itab. without a target: the row goes into the header line of the table
        target = source + ".getHeader().set(" + this.unique + ");";
      }
    }

    const extra: string[] = [];
    const fromNode = node.findExpressionAfterToken("FROM");
    if (fromNode) {
      const from = new SourceTranspiler().transpile(fromNode, traversal).getCode();
      extra.push("from: " + from);
    } else if (this.injectFrom) {
      extra.push("from: " + this.injectFrom);
    }

    const toNode = node.findExpressionAfterToken("TO");
    if (toNode) {
      const to = new SourceTranspiler().transpile(toNode, traversal).getCode();
      extra.push("to: " + to);
    }

    const keyNode = node.findExpressionAfterToken("KEY");
    if (keyNode) {
      if (keyNode.get() instanceof abaplint.Expressions.Dynamic) {
        const children = keyNode.getChildren();
        if (children[1] instanceof abaplint.Nodes.ExpressionNode
            && children[1].get() instanceof abaplint.Expressions.FieldChain) {
          const t = new FieldChainTranspiler(true).transpile(children[1], traversal);
          extra.push(`usingKey: ${t.getCode()}`);
        } else {
          extra.push(`usingKey: ${keyNode.concatTokens()}`);
        }
      } else {
        extra.push(`usingKey: "${keyNode.concatTokens()}"`);
      }
    }

    const whereNode = node.findDirectExpression(abaplint.Expressions.ComponentCond);
    if (whereNode) {
      const where = traversal.traverse(whereNode).getCode();
      // todo, evil workaround removing "await",
      extra.push("where: async " + where);
    }

    const afterWhere = node.findExpressionAfterToken("WHERE");
    if (afterWhere && afterWhere.get() instanceof abaplint.Expressions.Dynamic) {
      const condition = afterWhere.findFirstExpression(abaplint.Expressions.FieldChain);
      let code: string;
      if (condition) {
        code = new FieldChainTranspiler(true).transpile(condition, traversal).getCode();
      } else {
        code = `"transpiler, const dynamic loop where todo"`;
      }
      extra.push(`dynamicWhere: {condition: ${code}, evaluate: (name) => {try { return eval(name);} catch {}}}`);
    }

    if (registered !== undefined && node.findDirectExpression(abaplint.Expressions.LoopGroupBy) === undefined) {
      extra.push("registered: " + registered);
    }

    if (this.atLast !== undefined) {
      extra.push(`atLast: (last) => { ${this.atLast} = last; }`);
    }

    const topEquals: {[key: string]: string} = {};
    // only a pure conjunction makes each top-level `=` a condition every row
    // has to meet: `a = 1 OR b = 2` narrows by neither
    const onlyAnd = whereNode?.getChildren().every(
      c => !(c instanceof abaplint.Nodes.TokenNode) || c.concatTokens().toUpperCase() !== "OR") ?? true;
    for (const compare of onlyAnd ? whereNode?.findDirectExpressions(abaplint.Expressions.ComponentCompare) || [] : []) {
      const op = compare.findDirectExpression(abaplint.Expressions.CompareOperator)?.concatTokens().toUpperCase();
      if (op !== "=" && op !== "EQ") {
        continue;
      } else if (compare.findDirectTokenByText("NOT")) {
        continue;
      }
      const simple = compare.findDirectExpression(abaplint.Expressions.ComponentChainSimple);
      if (simple?.getChildren().length !== 1) {
        continue;
      }
      const tsource = traversal.traverse(compare.findDirectExpression(abaplint.Expressions.Source));
      topEquals[simple.concatTokens().toLowerCase()] = tsource.getCode();
    }
    if (Object.keys(topEquals).length > 0) {
      const fields: string[] = [];
      for (const n in topEquals) {
        fields.push(`"${n}": ` + topEquals[n]);
      }
      extra.push("topEquals: {" + fields.join(",") + "}");
    }

    let concat = "";
    if (extra.length > 0) {
      concat = ",{" + extra.join(",") + "}";
    }
    // map the loop head to the statement start and the target-assignment line
    // (foo.set(unique)) back to the INTO/ASSIGNING target expression
    this.targetCode = target;
    const ret = new Chunk();
    if (this.groupEntry !== undefined) {
      // LOOP AT GROUP allows only WHERE
      const where = whereNode ? `,{where: async ${traversal.traverse(whereNode).getCode()}}` : "";
      ret.append(`for await (const ${this.unique} of abap.statements.loopGroup(${this.groupEntry}${where})) {`, node, traversal);
    } else {
      ret.append(`for await (const ${this.unique} of abap.statements.loop(${source}${concat})) {`, node, traversal);
    }
    ret.appendString("\n");
    if (target !== "") {
      ret.append(target, targetNode ?? node, traversal);
    }
    return ret;
  }


  private hasHeaderLine(loopSource: abaplint.Nodes.ExpressionNode | abaplint.Nodes.TokenNode | undefined, traversal: Traversal): boolean {
    if (loopSource === undefined || /^[\w\/]+$/.test(loopSource.concatTokens()) === false) {
      return false;
    }
    const token = loopSource.getFirstToken();
    const type = traversal.findCurrentScopeByToken(token)?.findVariable(loopSource.concatTokens())?.getType();
    return type instanceof abaplint.BasicTypes.TableType && type.isWithHeader();
  }

}