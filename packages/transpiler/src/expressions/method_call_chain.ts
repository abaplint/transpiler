import {Nodes, Expressions, Types} from "@abaplint/core";
import {IExpressionTranspiler} from "./_expression_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";
import {MethodCallTranspiler} from "./method_call";

export class MethodCallChainTranspiler implements IExpressionTranspiler {
  private readonly discardResult: boolean;

  /** @param discardResult the value of the last call in the chain is not consumed,
   *                       ie. the chain is a standalone CALL statement */
  public constructor(discardResult = false) {
    this.discardResult = discardResult;
  }

  public transpile(node: Nodes.ExpressionNode, traversal: Traversal): Chunk {
    let ret = new Chunk();
    const children = node.getChildren();
    const calls = node.findDirectExpressions(Expressions.MethodCall);
    const lastCall = calls[calls.length - 1];

    for (let i = 0; i < children.length; i++) {
      const c = children[i];
      if (c instanceof Nodes.ExpressionNode && c.get() instanceof Expressions.MethodCall) {
        const isFirst = c === node.getFirstChild();
        // "me->name( )" has the same semantics as the unqualified "name( )",
        // only the first call in the chain is on "me", the rest is dispatched dynamically
        const viaMe = c === children[2] && Traversal.isMe(children[0]);

        let prefix: string | undefined = undefined;
        let method: {def: Types.MethodDefinition, name: string} | undefined = undefined;
        const nameToken = isFirst || viaMe
          ? c.findDirectExpression(Expressions.MethodName)?.getFirstToken()
          : undefined;
        // resolving the method reference is a linear scan of the scope, only do it when it can matter
        const enclosingClass = nameToken ? traversal.enclosingConstructorClass(nameToken) : undefined;
        if (nameToken && enclosingClass !== undefined) {
          method = traversal.findMethodReference(nameToken, traversal.findCurrentScopeByToken(nameToken));
          prefix = traversal.constructorPrototypePrefix(nameToken, method?.def, enclosingClass);
        }

        const discard = this.discardResult === true && c === lastCall;
        const sub = prefix === undefined
          ? new MethodCallTranspiler("", undefined, discard).transpile(c, traversal)
          : new MethodCallTranspiler(".bind(this)", method, discard).transpile(c, traversal);

        if (sub.getCode().startsWith("abap.builtin.")
            || sub.getCode().startsWith("await abap.builtin.")) {
          ret.appendChunk(sub);
        } else {
          let receiver = ret;
          let t = isFirst ? "this." : "";
          if (prefix !== undefined) {
            t = prefix;
            receiver = new Chunk(); // discard the "this.me.get()." built for the viaMe case
          }
          ret = new Chunk()
            .appendString("(await ")
            .append(t, node, traversal)
            .appendChunk(receiver)
            .appendChunk(sub)
            .appendString(")");
        }
      } else if (c instanceof Nodes.ExpressionNode && c.get() instanceof Expressions.FieldChain) {
        ret.appendChunk(traversal.traverse(c));
      } else if (c instanceof Nodes.ExpressionNode && c.get() instanceof Expressions.NewObject) {
        ret.appendChunk(traversal.traverse(c));
      } else if (c instanceof Nodes.ExpressionNode && c.get() instanceof Expressions.ClassName) {
        ret = new Chunk().append(traversal.lookupClassOrInterface(c.getFirstToken().getStr(), c.getFirstToken()), c, traversal);
      } else if (c instanceof Nodes.ExpressionNode && c.get() instanceof Expressions.MethodName) {
        const name = Traversal.escapeNamespace(c.getFirstToken().getStr().toLowerCase().replace("~", "$"));
        ret.append(name!, c, traversal);
      } else if (c instanceof Nodes.TokenNode && c.getFirstToken().getStr() === "->") {
        const previous = children[i - 1];
        if (ret.getCode() === "super") {
          ret.append(".", c, traversal);
        } else if (Traversal.isMe(previous) || previous.get() instanceof Expressions.NewObject) {
          // the reference cannot be initial
          ret.append(".get().", c, traversal);
        } else {
          // a call through an initial reference raises CX_SY_REF_IS_INITIAL
          ret = new Chunk().appendString("(").appendChunk(ret).append(".get()" + Traversal.REF_IS_INITIAL + ").", c, traversal);
        }
      } else if (c instanceof Nodes.TokenNode && c.getFirstToken().getStr() === "=>") {
        ret.append(".", c, traversal);
      } else if (c instanceof Nodes.TokenNode && c.getFirstToken().getStr() === "-") {
        ret.append(".get()", c, traversal);
      } else if (c instanceof Nodes.ExpressionNode && c.get() instanceof Expressions.ComponentName) {
        ret.append("." + c.concatTokens().toLowerCase(), c, traversal);
      } else if (c instanceof Nodes.ExpressionNode && c.get() instanceof Expressions.Cast) {
        ret.appendChunk(traversal.traverse(c));
      } else if (c instanceof Nodes.ExpressionNode && c.get() instanceof Expressions.AttributeName) {
        // an attribute between two calls, eg. "doc->get_workbook( )->worksheet->at_position( 1 )"
        ret.appendChunk(traversal.traverse(c));
      } else {
        ret.append("MethodCallChainTranspilerTodo$" + c.get().constructor.name, c, traversal);
      }
    }

    const code = ret.getCode();
    if (code.startsWith("(") && code.endsWith(")") && MethodCallChainTranspiler.wrapped(code)) {
      return new Chunk().append(code.substr(1, code.length - 2), node, traversal);
    } else {
      return ret;
    }
  }

  /** true when the first parenthesis closes at the very end, "(a)(b)" is two groups and not one wrapped in parentheses */
  private static wrapped(code: string): boolean {
    let depth = 0;
    let quote = "";
    for (let i = 0; i < code.length; i++) {
      const c = code[i];
      if (quote !== "") {
        if (c === "\\") {
          i++;
        } else if (c === quote) {
          quote = "";
        }
      } else if (c === "\"" || c === "'" || c === "`") {
        quote = c;
      } else if (c === "(") {
        depth++;
      } else if (c === ")" && --depth === 0 && i < code.length - 1) {
        return false;
      }
    }
    return true;
  }

}
