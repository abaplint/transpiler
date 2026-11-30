import {Expressions, INode, Nodes, Statements, Structures} from "@abaplint/core";

// this rearranges the AST to take precedence into account

enum EventKind {
  None,
  Start,
  End,
  AtLineSelection,
  AtSelectionScreen,
}

export class Rearranger {

  public run(type: string, node: Nodes.StructureNode | undefined): Nodes.StructureNode | undefined {
    if (!node) {
      return undefined;
    }

    if (type === "INTF") {
// no arithmethic expressions in global interfaces
      return node;
    }

    const flattened = this.flatten(node);
    const rebuilt = this.rebuild(flattened);
    const rearranged = this.rearrangeListEvents(rebuilt as Nodes.StructureNode);
    return rearranged;
  }

  /** Rearranges list event blocks so START-OF-SELECTION runs before END-OF-SELECTION,
   *  matching ABAP runtime behavior regardless of source order */
  private rearrangeListEvents(node: Nodes.StructureNode): Nodes.StructureNode {
    if (!(node.get() instanceof Structures.Any)) {
      return node;
    }

    const children = node.getChildren();

    // Check if there are any list event statements
    const hasStartOfSelection = children.some(c => c instanceof Nodes.StatementNode && c.get() instanceof Statements.StartOfSelection);
    const hasEndOfSelection = children.some(c => c instanceof Nodes.StatementNode && c.get() instanceof Statements.EndOfSelection);
    const hasAtLineSelection = children.some(c => c instanceof Nodes.StatementNode && c.get() instanceof Statements.AtLineSelection);
    const hasAtSelectionScreen = children.some(c => c instanceof Nodes.StatementNode && c.get() instanceof Statements.AtSelectionScreen);

    if (!hasStartOfSelection && !hasEndOfSelection && !hasAtLineSelection && !hasAtSelectionScreen) {
      return node;
    }

    // Split children into: preamble (before first event), event blocks (keyed by event type)
    const preamble: (Nodes.StatementNode | Nodes.StructureNode)[] = [];
    const startBlocks: (Nodes.StatementNode | Nodes.StructureNode)[] = [];
    const endBlocks: (Nodes.StatementNode | Nodes.StructureNode)[] = [];
    // AT LINE-SELECTION and AT SELECTION-SCREEN are interactive events, their blocks are discarded

    let currentEvent = EventKind.None;

    for (const child of children) {
      if (child instanceof Nodes.StatementNode && child.get() instanceof Statements.StartOfSelection) {
        currentEvent = EventKind.Start;
        startBlocks.push(child);
      } else if (child instanceof Nodes.StatementNode && child.get() instanceof Statements.EndOfSelection) {
        currentEvent = EventKind.End;
        endBlocks.push(child);
      } else if (child instanceof Nodes.StatementNode && child.get() instanceof Statements.AtLineSelection) {
        currentEvent = EventKind.AtLineSelection;
      } else if (child instanceof Nodes.StatementNode && child.get() instanceof Statements.AtSelectionScreen) {
        currentEvent = EventKind.AtSelectionScreen;
      } else {
        switch (currentEvent) {
          case EventKind.None:
            preamble.push(child as Nodes.StatementNode | Nodes.StructureNode);
            break;
          case EventKind.Start:
            startBlocks.push(child as Nodes.StatementNode | Nodes.StructureNode);
            break;
          case EventKind.End:
            endBlocks.push(child as Nodes.StatementNode | Nodes.StructureNode);
            break;
          case EventKind.AtLineSelection:
          case EventKind.AtSelectionScreen:
            // discard: these are interactive events not executed in batch
            break;
          default:
            break;
        }
      }
    }

    // Reassemble: preamble, then START-OF-SELECTION blocks, then END-OF-SELECTION blocks
    // AT LINE-SELECTION and AT SELECTION-SCREEN blocks are omitted
    const newChildren = [...preamble, ...startBlocks, ...endBlocks];
    node.setChildren(newChildren);

    return node;
  }

/////////////////

  private rebuild(node: INode): INode {
    if (node instanceof Nodes.TokenNode) {
      return node;
    }

    const children = node.getChildren();
    children.forEach(this.rebuild.bind(this));

    if (node instanceof Nodes.ExpressionNode) {
      this.precedence(node);
    }

    return node;
  }

  // this takes a single flattened node, and splits into binary nodes according to precedence and left to right processing
  private precedence(node: Nodes.ExpressionNode) {
    const children = node.getChildren();
    const arith = node.findDirectExpressions(Expressions.ArithOperator);
    // after flattening it might have multiple operators under the samenode
    if (arith.length <= 1) {
      return;
    }

    let splitAt: Nodes.ExpressionNode | undefined;

    // lowest precedence: +, - (skip **, *, /, MOD, DIV)
    for (let i = arith.length - 1; i >= 0; i--) {
      const a = arith[i];
      const concat = a.concatTokens().toUpperCase();
      if (concat === "*"
          || concat === "/"
          || concat === "**"
          || concat === "MOD"
          || concat === "DIV") {
        continue;
      }
      splitAt = a;
      break;
    }

    // medium precedence: *, /, MOD, DIV (skip only **)
    if (splitAt === undefined) {
      for (let i = arith.length - 1; i >= 0; i--) {
        const a = arith[i];
        const concat = a.concatTokens().toUpperCase();
        if (concat === "**") {
          continue;
        }
        splitAt = a;
        break;
      }
    }

    // fallback: all ** operators, right-associative: 2 ** 3 ** 2 is 2 ** ( 3 ** 2 )
    if (splitAt === undefined) {
      // a leading sign binds weaker than **: - a ** 2 ** 3 is - ( a ** ( 2 ** 3 ) ). The sign stays
      // in front of the chain, the source transpiler then negates the whole, as for a single **
      let signs = 0;
      while (signs < children.length && children[signs] instanceof Nodes.TokenNode
          && ["-", "+"].includes(children[signs].getFirstToken().getStr())) {
        signs++;
      }
      if (signs > 0) {
        const temp = new Nodes.ExpressionNode(node.get());
        temp.setChildren(children.slice(signs));
        this.precedence(temp);
        node.setChildren(children.slice(0, signs).concat([temp]));
        return;
      }
      splitAt = arith[0];
    }

    const index = children.indexOf(splitAt);

    let left: (Nodes.TokenNode | Nodes.ExpressionNode)[] = [];
    {
      const lhs = children.slice(0, index);
      if (lhs.length > 1) {
        const temp = new Nodes.ExpressionNode(node.get());
        temp.setChildren(lhs);
        this.precedence(temp);
        left.push(temp);
      } else {
        left = lhs;
      }
    }

    let right: (Nodes.TokenNode | Nodes.ExpressionNode)[] = [];
    {
      const rhs = children.slice(index + 1);
      if (rhs.length > 1) {
        const temp = new Nodes.ExpressionNode(node.get());
        temp.setChildren(rhs);
        this.precedence(temp);
        right.push(temp);
      } else {
        right = rhs;
      }
    }

    node.setChildren(left.concat([splitAt]).concat(right));
  }

  // this flattens the arithmethic expressions so all related is under the same node
  private flatten(node: INode): INode {
    if (node instanceof Nodes.TokenNode) {
      return node;
    }

    const children = node.getChildren();
    children.forEach(this.flatten.bind(this));

    const last = children[children.length - 1];
    const secondLast = children[children.length - 2];
    if (last === undefined
        || secondLast === undefined
        || !(last instanceof Nodes.ExpressionNode)
        || !(last.get() instanceof Expressions.Source)
        || !(secondLast instanceof Nodes.ExpressionNode)
        || !(secondLast.get() instanceof Expressions.ArithOperator)) {
      return node;
    }

    const nestedArith = last.findDirectExpressions(Expressions.ArithOperator);
    if (nestedArith.length === 0) {
      return node;
    }

    const withoutLast = node.getChildren().slice(0, children.length - 1);

    // The nested children come up so that precedence can be decided across
    // the whole chain, and everything before the nested operator has to
    // arrive as one operand. For "a * b / c" that is already true, b being a
    // single Source. For "a * CONV f( b ) / c" it is not: CONV is five
    // children, and hoisting them one by one puts the type name and the
    // body beside the arithmetic, where the transpiler reads them as
    // operands and loses the rest of the expression. So the head is wrapped
    // back into one Source before it moves.
    const nested = last.getChildren();
    const firstOperator = nested.findIndex((c) =>
      c instanceof Nodes.ExpressionNode && c.get() instanceof Expressions.ArithOperator);
    // A sign binds weaker than **: in "2 * - a ** b" the sign belongs to "a ** b", so the
    // head takes the whole ** chain after the operand, "- a ** b", not only "- a"
    let headEnd = firstOperator;
    const first = nested[0];
    if (first instanceof Nodes.TokenNode && ["-", "+"].includes(first.getFirstToken().getStr())) {
      while (headEnd + 1 < nested.length
          && nested[headEnd] instanceof Nodes.ExpressionNode
          && nested[headEnd].get() instanceof Expressions.ArithOperator
          && nested[headEnd].concatTokens().trim() === "**") {
        headEnd += 2;
      }
    }
    let head = nested.slice(0, headEnd);
    if (head.length > 1) {
      const operand = new Nodes.ExpressionNode(last.get());
      operand.setChildren(head);
      head = [operand];
    }

    const flat = withoutLast.concat(head, nested.slice(headEnd));
    node.setChildren(flat);

    return node;
  }

}