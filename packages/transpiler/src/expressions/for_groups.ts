import {BasicTypes, Expressions, Nodes} from "@abaplint/core";
import {Traversal} from "../traversal";
import {FieldSymbolTranspiler} from "../statements";
import {SourceFieldSymbolTranspiler} from "./source_field_symbol";
import {UniqueIdentifier} from "../unique_identifier";
import {GroupLoops} from "../group_loops";

export interface ForGroupsDescriptor {
  /** declarations to emit before the loop, eg. inline field symbols */
  declarations: string[];
  open: string;
  preBody: string[];
  close: string;
}

/** FOR GROUPS group OF member IN itab GROUP BY key [ASCENDING|DESCENDING [AS TEXT]] [WITHOUT MEMBERS] */
export class ForGroupsTranspiler {

  public transpile(forExpression: Nodes.ExpressionNode, traversal: Traversal): ForGroupsDescriptor {
    const targets = forExpression.getChildren().filter(c => c instanceof Nodes.ExpressionNode
      && (c.get() instanceof Expressions.TargetField || c.get() instanceof Expressions.TargetFieldSymbol)) as Nodes.ExpressionNode[];
    // first Source is the table after IN, the GROUP BY key is the Source after GROUP BY
    const sources = forExpression.findDirectExpressions(Expressions.Source);
    const source = sources[0];
    if (targets.length !== 2 || source === undefined) {
      throw new Error("FOR GROUPS, unexpected structure, " + forExpression.concatTokens());
    }
    if (forExpression.findDirectExpression(Expressions.LoopGroupByComponent)) {
      throw new Error("FOR GROUPS, GROUP BY with components, todo, " + forExpression.concatTokens());
    }
    const groupByToken = forExpression.findDirectTokenByText("BY");
    const groupBy = groupByToken === undefined
      ? undefined
      : sources.find(s => s.getFirstToken().getStart().isAfter(groupByToken.getStart()));
    if (groupBy === undefined) {
      throw new Error("FOR GROUPS, GROUP BY expected, " + forExpression.concatTokens());
    }

    const declarations: string[] = [];
    const [groupNode, memberNode] = targets;
    const row = UniqueIdentifier.get();
    const loopEntry = UniqueIdentifier.get();

    let memberInGenerator: string;
    let memberInBody: string;
    if (memberNode.get() instanceof Expressions.TargetFieldSymbol) {
      declarations.push(this.declareFieldSymbol(memberNode, traversal));
      const name = new SourceFieldSymbolTranspiler().transpile(memberNode, traversal).getCode();
      memberInGenerator = `${name}.assign(${row});`;
      memberInBody = `${name}.assign(${loopEntry}.members[0]);`;
    } else {
      const name = traversal.traverse(memberNode).getCode();
      memberInGenerator = `const ${name} = ${row}.clone();`;
      memberInBody = `const ${name} = ${loopEntry}.members[0].clone();`;
    }

    let groupInBody: string;
    if (groupNode.get() instanceof Expressions.TargetFieldSymbol) {
      declarations.push(this.declareFieldSymbol(groupNode, traversal));
      const name = new SourceFieldSymbolTranspiler().transpile(groupNode, traversal).getCode();
      groupInBody = `${name}.assign(${loopEntry}.key);`;
    } else {
      groupInBody = `const ${traversal.traverse(groupNode).getCode()} = ${loopEntry}.key.clone();`;
    }

    const options: string[] = [];
    const whereNode = forExpression.findDirectExpression(Expressions.ComponentCond);
    if (whereNode) {
      options.push("where: async " + traversal.traverse(whereNode).getCode());
    }
    const fromNode = forExpression.findExpressionAfterToken("FROM");
    if (fromNode) {
      options.push("from: " + traversal.traverse(fromNode).getCode());
    }
    const toNode = forExpression.findExpressionAfterToken("TO");
    if (toNode) {
      options.push("to: " + traversal.traverse(toNode).getCode());
    }
    const keyNode = forExpression.findExpressionAfterToken("KEY");
    if (keyNode) {
      options.push(`usingKey: "${keyNode.concatTokens().toLowerCase()}"`);
    }
    const opts = options.length === 0 ? "" : `, {${options.join(", ")}}`;

    const groups = UniqueIdentifier.get();
    const key = UniqueIdentifier.get();
    const rawKey = UniqueIdentifier.get();
    const entry = UniqueIdentifier.get();

    let ordered = `${groups}.values()`;
    const text = forExpression.findDirectTokenByText("TEXT") !== undefined;
    if (forExpression.findDirectTokenByText("ASCENDING")) {
      ordered = text
        ? `[...${groups}.values()].sort((a, b) => abap.compare.compareText(a.key, b.key))`
        : `[...${groups}.values()].sort((a, b) => abap.compare.lt(a.key, b.key) ? -1 : abap.compare.gt(a.key, b.key) ? 1 : 0)`;
    } else if (forExpression.findDirectTokenByText("DESCENDING")) {
      ordered = text
        ? `[...${groups}.values()].sort((a, b) => abap.compare.compareText(b.key, a.key))`
        : `[...${groups}.values()].sort((a, b) => abap.compare.gt(a.key, b.key) ? -1 : abap.compare.lt(a.key, b.key) ? 1 : 0)`;
    }

    // groups are kept in order of first occurrence
    // a generator has no lexical this, the sources can use attributes of the instance
    const generator = `(async function*() {\n`
      + `const ${groups} = new Map();\n`
      + `for await (const ${row} of abap.statements.loop(${traversal.traverse(source).getCode()}${opts})) {\n`
      + `${memberInGenerator}\n`
      + `const ${key} = ${traversal.traverse(groupBy).getCode()};\n`
      + `const ${rawKey} = ${key}.get();\n`
      + `let ${entry} = ${groups}.get(${rawKey});\n`
      + `if (${entry} === undefined) {\n`
      + `${entry} = {key: ${key}.clone(), members: [], tabix: []};\n`
      + `${groups}.set(${rawKey}, ${entry});\n`
      + `}\n`
      + `${entry}.members.push(${row});\n`
      + `${entry}.tabix.push(abap.builtin.sy.get().tabix.get());\n`
      + `}\n`
      + `for (const value of ${ordered}) {\n`
      + `yield value;\n`
      + `}\n`
      + `}).call(this)`;

    // for FOR ... IN GROUP inside the loop
    GroupLoops.push(groupNode.concatTokens().toLowerCase(), loopEntry);

    return {
      declarations,
      open: `for await (const ${loopEntry} of ${generator}) {`,
      preBody: [groupInBody, memberInBody],
      close: "}",
    };
  }

  /** abaplint does not always add the FOR GROUPS targets to the scope, or types them void,
   *  then the field symbol is declared untyped, it is only ever assigned to rows of the source */
  private declareFieldSymbol(node: Nodes.ExpressionNode, traversal: Traversal): string {
    const token = node.getFirstToken();
    const found = traversal.findCurrentScopeByToken(token)?.findVariable(token.getStr());
    if (found !== undefined && !(found.getType() instanceof BasicTypes.VoidType)) {
      return new FieldSymbolTranspiler().transpile(node, traversal).getCode();
    }
    const name = new SourceFieldSymbolTranspiler().transpile(node, traversal).getCode();
    return `let ${name} = new abap.types.FieldSymbol();`;
  }

}
