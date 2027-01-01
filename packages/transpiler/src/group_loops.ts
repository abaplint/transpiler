import {Expressions, Nodes} from "@abaplint/core";

/** the group loops being transpiled, LOOP AT ... GROUP BY and FOR GROUPS */
export class GroupLoops {
  /** innermost last: name is the group variable, or the row target for a group loop without group target,
   *  entry the JS name of the current group */
  private static readonly loops: {name: string, entry: string}[] = [];

  public static push(name: string, entry: string): void {
    this.loops.push({name, entry});
  }

  /** the group loops added by the callback are only known inside of it */
  public static scoped<T>(callback: () => T): T {
    const length = this.loops.length;
    try {
      return callback();
    } finally {
      this.loops.length = length;
    }
  }

  /** the JS name of the current group of the innermost group loop with the name */
  public static find(name: string | undefined): string | undefined {
    return [...this.loops].reverse().find(g => g.name === name)?.entry;
  }

  /** FOR ... IN GROUP group: the JS name of the current group, undefined for FOR ... IN itab */
  public static findForEntry(forExpression: Nodes.ExpressionNode): string | undefined {
    const loop = forExpression.findDirectExpression(Expressions.InlineLoopDefinition);
    if (loop?.findDirectTokenByText("GROUP") === undefined) {
      return undefined;
    }
    const name = loop.findDirectExpression(Expressions.Source)?.concatTokens().toLowerCase();
    const entry = this.find(name);
    if (entry === undefined) {
      throw new Error("FOR IN GROUP, no enclosing group loop for " + name);
    }
    return entry;
  }
}
