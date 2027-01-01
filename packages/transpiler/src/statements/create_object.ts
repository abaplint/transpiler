import * as abaplint from "@abaplint/core";
import {IStatementTranspiler} from "./_statement_transpiler";
import {Traversal} from "../traversal";
import {Chunk} from "../chunk";
import {FieldChainTranspiler} from "../expressions";
import {UniqueIdentifier} from "../unique_identifier";
import {UnknownTypesEnum} from "../types";
import {CallTranspiler} from "./call";
import {ClassToCreate, DynamicClassToCreate, StaticClassToCreate} from "../object_creation";

export class CreateObjectTranspiler implements IStatementTranspiler {

  public transpile(node: abaplint.Nodes.StatementNode, traversal: Traversal): Chunk {
    const target = traversal.traverse(node.findDirectExpression(abaplint.Expressions.Target)).getCode();

    let para = "";
    const parameters = node.findFirstExpression(abaplint.Expressions.ParameterListS);
    if (parameters) {
      para = traversal.traverse(parameters).getCode();
    }

    const clas = this.findClassToCreate(node, traversal);
    let ret = clas.prepare();
    let create: string;
    const parameterTable = this.findParameterTable(node);
    if (parameterTable) {
      // PARAMETER-TABLE: the constructor runs through parametersCall like a dynamic CALL METHOD,
      // the target is set only after the constructor has finished
      const instance = UniqueIdentifier.get();
      const source = traversal.traverse(parameterTable).getCode();
      create = `const ${instance} = ${clas.instantiate()};\n` +
        `await abap.parametersCall(async (p) => { await ${instance}.constructor_(p); }, ${source});\n` +
        `${target}.set(${instance});`;
    } else {
      create = target + ".set(" + clas.create(para) + ");";
    }
    // EXCEPTIONS: a classic exception raised by the constructor sets sy-subrc, the target is not changed
    const exceptions = node.findDirectExpression(abaplint.Expressions.ParameterListExceptions);
    if (exceptions) {
      const build = CallTranspiler.buildExceptions(exceptions);
      ret += build.pre + create + build.post;
    } else {
      ret += create;
    }

    return new Chunk(ret);
  }

  /** TYPE (name) is a class named at runtime, else the class is known when transpiling */
  private findClassToCreate(node: abaplint.Nodes.StatementNode, traversal: Traversal): ClassToCreate {
    const token = node.getFirstToken();
    const dynamic = node.findDirectExpression(abaplint.Expressions.Dynamic);
    const constant = dynamic?.findFirstExpression(abaplint.Expressions.ConstantString);
    const field = dynamic?.findFirstExpression(abaplint.Expressions.FieldChain);
    if (constant) {
      return new DynamicClassToCreate(constant.getFirstToken().getStr(), this.findTargetTypeName(node, traversal), token, traversal);
    } else if (field) {
      const name = new FieldChainTranspiler(true).transpile(field, traversal).getCode();
      return new DynamicClassToCreate(name, this.findTargetTypeName(node, traversal), token, traversal);
    }
    return new StaticClassToCreate(this.findClassName(node, traversal), token, traversal);
  }

  /** The Source after PARAMETER-TABLE, tokens PARAMETER, -, TABLE */
  private findParameterTable(node: abaplint.Nodes.StatementNode): abaplint.Nodes.ExpressionNode | undefined {
    const children = node.getChildren();
    for (let i = 3; i < children.length; i++) {
      const child = children[i];
      if (child instanceof abaplint.Nodes.ExpressionNode
          && child.get() instanceof abaplint.Expressions.Source
          && children[i - 1].concatTokens().toUpperCase() === "TABLE"
          && children[i - 3].concatTokens().toUpperCase() === "PARAMETER") {
        return child;
      }
    }
    return undefined;
  }

  /** The name of the target reference's STATIC type, or undefined when there
   * is nothing to check against - a generic `REF TO object`, or a target this
   * cannot resolve (which is reported by findClassName on the static path and
   * must not turn a working dynamic CREATE OBJECT into a transpile error
   * here). */
  private findTargetTypeName(node: abaplint.Nodes.StatementNode, traversal: Traversal): string | undefined {
    const scope = traversal.findCurrentScopeByToken(node.getFirstToken());
    if (scope === undefined) {
      return undefined;
    }
    const type = traversal.determineType(node, scope);
    if (type instanceof abaplint.BasicTypes.ObjectReferenceType) {
      return type.getIdentifierName();
    }
    return undefined;
  }

  private findClassName(node: abaplint.Nodes.StatementNode, traversal: Traversal) {
    const c = node.findDirectExpression(abaplint.Expressions.ClassName);
    if (c) {
      return c.concatTokens();
    }

    const scope = traversal.findCurrentScopeByToken(node.getFirstToken());
    if (scope === undefined) {
      throw new Error("CreateObjectTranspiler, unable to lookup position");
    }

    const target = node.findDirectExpression(abaplint.Expressions.Target);
    if (target === undefined) {
      throw new Error(`CreateObjectTranspiler, target not found`);
    }

    const type = traversal.determineType(node, scope);
    if (type === undefined) {
      throw new Error(`CreateObjectTranspiler, target variable "${target?.concatTokens()}" not found in scope`);
    } else if (type instanceof abaplint.BasicTypes.GenericObjectReferenceType) {
      return "object";
    } else if (!(type instanceof abaplint.BasicTypes.ObjectReferenceType)) {
      if (traversal.options?.unknownTypes !== UnknownTypesEnum.runtimeError) {
        throw new Error(`CreateObjectTranspiler, target variable "${target?.concatTokens()}" not a object reference`);
      } else {
        return "RUNTIME_ERROR";
      }
    }

    return type.getIdentifierName();
  }

}
