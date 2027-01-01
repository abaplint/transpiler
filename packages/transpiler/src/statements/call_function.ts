import * as abaplint from "@abaplint/core";
import {IStatementTranspiler} from "./_statement_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";
import {FieldChainTranspiler, SourceTranspiler} from "../expressions";
import {CallTranspiler} from "./call";
import {ClassConstructors} from "../class_constructors";

export class CallFunctionTranspiler implements IStatementTranspiler {

  public transpile(node: abaplint.Nodes.StatementNode, traversal: Traversal): Chunk {
    const fmchild = node.findDirectExpression(abaplint.Expressions.FunctionName)?.getFirstChild();
    if (fmchild === undefined) {
      throw new Error("CallFunctionTranspilerNameNotFound");
    }
    let fmname: string;
    if (fmchild instanceof abaplint.Nodes.ExpressionNode
        && fmchild.get() instanceof abaplint.Expressions.FieldChain) {
      fmname = new FieldChainTranspiler(true).transpile(fmchild, traversal).getCode();
      fmname = fmname + ".trimEnd()";
    } else {
      fmname = fmchild.concatTokens().toUpperCase();
    }

    let param = "";
    const fmp = node.findDirectExpression(abaplint.Expressions.FunctionParameters);
    if (fmp) {
      param = traversal.traverse(fmp).getCode();
    }

    const ret = new Chunk();
    const extra = traversal.buildExtraCX(node);

    const exceptions = node.findFirstExpression(abaplint.Expressions.ParameterListExceptions);
    if (exceptions) {
      ret.appendString("try {\n");
    }

    const calling = node.findExpressionAfterToken("CALLING");
    const dest = node.findDirectExpression(abaplint.Expressions.Destination)?.findDirectExpression(abaplint.Expressions.Source);
    const updateTask = node.findDirectTokenByText("UPDATE") !== undefined;
    if (dest && updateTask === false) {
      const s = new SourceTranspiler(true).transpile(dest, traversal);
      param = param.replace("{", ",").replace(/}$/, "");
      ret.appendString(`await abap.statements.callFunction({name:${fmname},extra:${extra},destination:${s.getCode()}${param}});`);
    } else if (calling && updateTask === false) {
      param = param.replace("{", ",").replace(/}$/, "");
      // typically used in combination with STARTING NEW TASK so dont await,
      ret.appendString(`abap.statements.callFunction({name:${fmname},extra:${extra},calling:this.${
        calling.concatTokens().toLowerCase()}${param}});`);
    } else {
      const illegalFunc = traversal.lookupClassOrInterface("'CX_SY_DYN_CALL_ILLEGAL_FUNC'", node.getFirstToken(), true);
      const call = `abap.FunctionModules[${fmname}]`;
      // raised as RAISE EXCEPTION TYPE does it, the class constructors of the exception class first, see ClassConstructors
      // eslint-disable-next-line max-len
      ret.appendString(`if (${call} === undefined) { if (${illegalFunc} === undefined) { throw "CX_SY_DYN_CALL_ILLEGAL_FUNC not found"; } else { ${ClassConstructors.check(illegalFunc).trimEnd()} throw Object.assign(await new ${illegalFunc}().constructor_({function: new abap.types.String().set(${fmname})}), {EXTRA_CX: ${extra}});} }\n`);
      if (updateTask) {
        param = param.replace("{", ",").replace(/}$/, "");
        ret.appendString(`await abap.statements.callFunction({name:${fmname},extra:${extra},updateTask:true${param}});`);
      } else {
        ret.appendString(`await ${call}(${param});`);
      }
    }

    if (exceptions) {
      const build = CallTranspiler.buildExceptions(exceptions);
      ret.appendString(build.post);
    }

    return ret;
  }

}