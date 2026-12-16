import * as abaplint from "@abaplint/core";
import {IStatementTranspiler} from "./_statement_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";
import {ConstantTranspiler, MethodCallBodyTranspiler, MethodCallChainTranspiler, MethodSourceTranspiler} from "../expressions";

export class CallTranspiler implements IStatementTranspiler {

  public transpile(node: abaplint.Nodes.StatementNode, traversal: Traversal): Chunk {

    const chain = node.findDirectExpression(abaplint.Expressions.MethodCallChain);
    if (chain) {
      let pre = "";
      let post = "";
      const receiving = chain.findFirstExpression(abaplint.Expressions.MethodParameters
        )?.findDirectExpression(abaplint.Expressions.ParameterT
        )?.findDirectExpression(abaplint.Expressions.Target);
      if (receiving) {
        // a failing conversion into the RECEIVING target is a runtime error, see abap.setMethodResult
        pre = "abap.setMethodResult(" + traversal.traverse(receiving).getCode() + ", ";
        post = ")";
      }

      post += ";";

      const exceptions = node.findFirstExpression(abaplint.Expressions.ParameterListExceptions);
      if (exceptions) {
        const build = CallTranspiler.buildExceptions(exceptions);
        pre = build.pre + pre;
        post += build.post;
      }

      // without RECEIVING the value of the last call in the chain is thrown away
      const chainChunk = new MethodCallChainTranspiler(receiving === undefined).transpile(chain, traversal);
      let chainCode = chainChunk.getCode();
      if (chainCode.startsWith("await super.constructor(")) {
        const def = traversal.getClassDefinition(node.getFirstToken());
        if (def !== undefined && def.getSuperClass() === undefined) {
          // a class without a superclass inherits from OBJECT, whose constructor does nothing,
          // the JS class extends nothing and has no super.constructor_ to call
          return new Chunk();
        }
// semantics of constructors in JS vs ABAP is different, so the "constructor_" has been introduced,
        chainCode = chainCode.replace("await super.constructor(", "await super.constructor_(");
      }

      return new Chunk()
        .appendString(pre)
        .appendString(chainCode)
        .append(post, node.getLastToken(), traversal);
    }

    const methodSource = node.findDirectExpression(abaplint.Expressions.MethodSource);
    if (methodSource) {
      let body = "";
      let pre = "";
      let post = "";

      const nameToken = methodSource.getLastChild()?.getFirstToken();
      const m = nameToken ? traversal.findMethodReference(nameToken, traversal.findCurrentScopeByToken(nameToken)) : undefined;

      const methodCallBody = node.findDirectExpression(abaplint.Expressions.MethodCallBody);
      if (methodCallBody) {
        if (methodCallBody.findDirectTokenByText("EXCEPTION")) {
          return new Chunk(`throw new Error("EXCEPTION-TABLE not supported, todo");`);
        }
        if (methodCallBody.findDirectTokenByText("PARAMETER")) {
          const source = traversal.traverse(methodCallBody.findDirectExpression(abaplint.Expressions.Source)).getCode();
          pre = 'await abap.parametersCall(';
          body = ", " + source + ")";
        } else {
          body = new MethodCallBodyTranspiler(m?.def).transpile(methodCallBody, traversal).getCode();
          body = "(" + body + ")";
        }
      }

      const receiving = node.findFirstExpression(abaplint.Expressions.MethodParameters)?.findExpressionAfterToken("RECEIVING");
      if (receiving) {
        const target = traversal.traverse(receiving.findDirectExpression(abaplint.Expressions.Target));
        pre = "abap.setMethodResult(" + target.getCode() + ", ";
        post = ")";
      }

      const exceptions = node.findFirstExpression(abaplint.Expressions.ParameterListExceptions);
      if (exceptions) {
        const build = CallTranspiler.buildExceptions(exceptions);
        pre = build.pre + pre;
        post += build.post;
      }

      const checked = methodCallBody ? CallTranspiler.dynamicTypeChecked(methodCallBody, traversal) : [];
      let ms = new MethodSourceTranspiler(pre, false, true, checked).transpile(methodSource, traversal).getCode();
      if (ms === "await super.get().constructor") {
// semantics of constructors in JS vs ABAP is different, so the "constructor_" has been introduced,
        ms = "await super.constructor_";
      } else if (ms.startsWith("await super.get()")) {
        ms = ms.replace("await super.get()", "await super");
      }

      if (nameToken) {
        const scope = traversal.findCurrentScopeByToken(nameToken);
        if (m?.def.getVisibility() === abaplint.Visibility.Private
            && m.def.isStatic() === false) {
          const id = scope?.getParent()?.getParent()?.getIdentifier();
          if (id?.stype === abaplint.ScopeType.ClassImplementation
              && m.def.getClassName().toUpperCase() === id.sname.toUpperCase()) {
            ms = ms.replace("await this.me.get().", "await this.");
            ms = ms.replace("await this.", "await this.#");
          } else {
            const checked = Traversal.REF_IS_INITIAL + ").";
            if (ms.includes(".get().") || ms.includes(checked)) {
              let last: string[] | string = ms.split(".");
              last = last[last.length - 1];
              ms = ms.replace(".get()." + last, ".get().FRIENDS_ACCESS['" + last + "']");
              ms = ms.replace(checked + last, checked + "FRIENDS_ACCESS['" + last + "']");
            } else {
              throw new Error("CallTranspiler, todo, refactor CALL");
            }
          }
        }
      }

      if (body === "") {
        body = "()";
      }

      return new Chunk().appendString(ms).appendString(body + post + ";");
    }

    throw new Error("CallTranspiler, todo");
  }

  /** the EXPORTING parameters whose actual is a variable or a field symbol, by their lower case name,
   *  for a dynamic method name the runtime compares their type with the formal, a literal, a constant
   *  or an expression is passed as before */
  private static dynamicTypeChecked(body: abaplint.Nodes.ExpressionNode, traversal: Traversal): string[] {
    const lists: abaplint.Nodes.ExpressionNode[] = [];
    const param = body.findDirectExpression(abaplint.Expressions.MethodCallParam);
    for (const parent of [body, param]) {
      const direct = parent?.findDirectExpression(abaplint.Expressions.ParameterListS);
      if (direct) {
        lists.push(direct);
      }
      const listS = parent?.findDirectExpression(abaplint.Expressions.MethodParameters
        )?.findDirectExpression(abaplint.Expressions.ParameterListS);
      if (listS) {
        lists.push(listS);
      }
    }

    const ret: string[] = [];
    for (const list of lists) {
      for (const p of list.findDirectExpressions(abaplint.Expressions.ParameterS)) {
        const name = p.findDirectExpression(abaplint.Expressions.ParameterName)?.getFirstToken().getStr().toLowerCase().replace(/^!/, "");
        const source = p.findDirectExpression(abaplint.Expressions.Source);
        if (name !== undefined && source !== undefined && CallTranspiler.isVariable(source, traversal)) {
          ret.push(name);
        }
      }
    }
    return ret;
  }

  /** a variable, a component of a structured variable, or a field symbol, not a constant */
  private static isVariable(source: abaplint.Nodes.ExpressionNode, traversal: Traversal): boolean {
    const children = source.getChildren();
    const chain = children[0];
    if (children.length !== 1 || !(chain instanceof abaplint.Nodes.ExpressionNode)
        || !(chain.get() instanceof abaplint.Expressions.FieldChain)) {
      return false;
    }
    const parts = chain.getChildren();
    const first = parts[0];
    if (first.get() instanceof abaplint.Expressions.SourceFieldSymbol) {
      return parts.length === 1;
    } else if (!(first.get() instanceof abaplint.Expressions.SourceField)) {
      return false;
    }
    for (let i = 1; i < parts.length; i++) {
      const expected = i % 2 === 1
        ? parts[i].get() instanceof abaplint.Tokens.Dash
        : parts[i].get() instanceof abaplint.Expressions.ComponentName;
      if (expected === false) {
        return false;
      }
    }
    if (parts.length % 2 === 0) {
      return false;
    }
    const token = first.getFirstToken();
    const variable = traversal.findCurrentScopeByToken(token)?.findVariable(token.getStr());
    if (variable === undefined) {
      return false;
    }
    const meta = variable.getMeta();
    // a constant, also a READ-ONLY static attribute
    return !(meta.includes(abaplint.IdentifierMeta.ReadOnly) && meta.includes(abaplint.IdentifierMeta.Static));
  }

  public static buildExceptions(node: abaplint.Nodes.ExpressionNode) {
    let pre = "";
    let post = "";

    pre = "try {\n" + pre;

    post += `\nabap.builtin.sy.get().subrc.set(0);
} catch (e) {
if (e.classic) {
switch (e.classic.toUpperCase()) {\n`;
    for (const e of node.findAllExpressions(abaplint.Expressions.ParameterException)) {
      const name = e.getFirstToken().getStr().toUpperCase();
      // todo, also handle SimpleChain,
      const integer = e.findFirstExpression(abaplint.Expressions.Integer);
      if (integer === undefined) {
        continue;
      }
      const value = ConstantTranspiler.normalizeInteger(integer.concatTokens());
      if (name === "OTHERS") {
        post += `default: abap.builtin.sy.get().subrc.set(${value}); break;\n`;
      } else {
        post += `case "${name}": abap.builtin.sy.get().subrc.set(${value}); break;\n`;
      }
    }
    post += `}
} else {
throw e;
}
}`;

    return {pre, post};
  }

}