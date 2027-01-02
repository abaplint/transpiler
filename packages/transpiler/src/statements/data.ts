import * as abaplint from "@abaplint/core";
import {IStatementTranspiler} from "./_statement_transpiler";
import {Traversal} from "../traversal";
import {ConstantTranspiler} from "../expressions/constant";
import {FieldChainTranspiler} from "../expressions";
import {Chunk} from "../chunk";

export class DataTranspiler implements IStatementTranspiler {
  private readonly skipLoopScoping: boolean;
  private variableName = "";
  private loopScoped = false;

  public constructor(options?: {skipLoopScoping?: boolean}) {
    this.skipLoopScoping = options?.skipLoopScoping === true;
  }

  /** name of the declared javascript variable, set by transpile() */
  public getVariableName(): string {
    return this.variableName;
  }

  /** set by transpile(), true if the declaration is inside a loop */
  public isLoopScoped(): boolean {
    return this.loopScoped;
  }

  /** DATA is scoped to the enclosing method/form/program, but when the statement is inside a
   * loop the generated declaration ends up inside the javascript block of the loop. Declaring
   * with "var" hoists it out of the block, and the guard makes sure its constructed only on the
   * first pass, ie. contents are kept across iterations, matching ABAP */
  public static wrapLoopScoped(name: string, chunk: Chunk): Chunk {
    return new Chunk()
      .appendString(`if (${name} === undefined) {\n`)
      .appendChunk(chunk)
      .appendString("\n}");
  }

  public transpile(node: abaplint.Nodes.StatementNode, traversal: Traversal): Chunk {
    const token = node.findFirstExpression(abaplint.Expressions.DefinitionName)?.getFirstToken();
    if (token === undefined) {
      throw new Error("DataTranspiler, token not found");
    }

    const scope = traversal.findCurrentScopeByToken(token);
    if (scope === undefined) {
      throw new Error("DataTranspiler, scope not found: " + node.concatTokens());
    }

    const found = scope.findVariable(token.getStr());
    if (found === undefined) {
      throw new Error("DataTranspiler, var not found, \"" + token.getStr() + "\", " + traversal.getFilename() + ", line: " + token.getRow());
    }

    this.variableName = Traversal.prefixVariable(Traversal.escapeNamespace(found.getName().toLowerCase()));

    let value: string;
    const behindReference = node.findFirstExpression(abaplint.Expressions.Value)?.concatTokens().includes("->") === true;
    if (behindReference || (found.getValue() !== undefined && node.concatTokens().includes(" & "))) {
      value = "\n" + traversal.setValues(found, this.variableName);
    } else {
      value = DataTranspiler.buildValue(node, this.variableName, traversal);
    }

    // for enum types, initialize with the first enum value
    if (found.getType() instanceof abaplint.BasicTypes.EnumType && value === "") {
      const enumDefault = DataTranspiler.findEnumDefault(scope, found.getType());
      if (enumDefault) {
        value = "\n" + this.variableName + ".set(\"" + enumDefault + "\");";
      }
    }

    let packedDecimals: number | undefined;
    if (found.getType() instanceof abaplint.BasicTypes.PackedType) {
      const decimals = node.findFirstExpression(abaplint.Expressions.Decimals)?.findFirstExpression(abaplint.Expressions.Integer);
      if (decimals) {
        packedDecimals = parseInt(decimals.concatTokens(), 10);
      }
    }

    this.loopScoped = traversal.isInsideLoop(node);

    const ret = new Chunk()
      .appendString(this.loopScoped === true ? "var " : "let ")
      .appendString(this.variableName)
      .appendString(" = " + traversal.toType(found.getType(), {packedDecimals}))
      .appendString(";")
      .appendString(value);

    if (this.loopScoped === true && this.skipLoopScoping === false) {
      return DataTranspiler.wrapLoopScoped(this.variableName, ret);
    }

    return ret;
  }

  public static findEnumDefault(scope: abaplint.ISpaghettiScopeNode, _enumType: abaplint.AbstractType): string | undefined {
    let current: abaplint.ISpaghettiScopeNode | undefined = scope;
    while (current) {
      const vars = current.getData().vars;
      for (const key of Object.keys(vars)) {
        const v = vars[key];
        if (v.getMeta().includes(abaplint.IdentifierMeta.Enum)) {
          const structType = v.getType();
          if (structType instanceof abaplint.BasicTypes.StructureType) {
            const components = structType.getComponents();
            if (components.length > 0) {
              return components[0].name.toUpperCase();
            }
          }
        }
      }
      current = current.getParent();
    }
    return undefined;
  }

  public static buildValue(node: abaplint.Nodes.StatementNode, name: string, traversal: Traversal): string {
    let value = "";
    const val = node.findFirstExpression(abaplint.Expressions.Value);
    if (val) {
      const int = val.findFirstExpression(abaplint.Expressions.Integer);
      const str = val.findFirstExpression(abaplint.Expressions.ConstantString);
      if (int) {
        value = "\n" + name + ".set(" + ConstantTranspiler.integerValue(int.concatTokens()) + ");";
      } else if (str) {
        const escaped = ConstantTranspiler.escape(ConstantTranspiler.trimTextFieldLiteral(str.concatTokens()));
        value = "\n" + name + ".set(" + escaped + ");";
      } else if (val.getChildren()[1].get() instanceof abaplint.Expressions.SimpleFieldChain2) {
        const chain = val.getChildren()[1] as abaplint.Nodes.ExpressionNode;
        if (chain.concatTokens().includes("->")) {
          value = "\n" + traversal.setValueBehindReference(chain, name);
        } else {
          value = "\n" + name + ".set(" + new FieldChainTranspiler().transpile(chain, traversal).getCode() + ");";
        }
      }
    }
    return value;
  }

}
