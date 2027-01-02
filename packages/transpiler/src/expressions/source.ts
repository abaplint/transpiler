import {AbstractType, BasicTypes, Expressions, Nodes} from "@abaplint/core";
import {AttributeChainTranspiler, ComponentChainTranspiler, CondBodyTranspiler, FieldChainTranspiler, StringTemplateTranspiler, SwitchBodyTranspiler, TypeNameOrInfer} from ".";
import {Chunk} from "../chunk";
import {ConstantTranspiler} from "./constant";
import {CorrespondingBodyTranspiler} from "./corresponding_body";
import {FilterBodyTranspiler} from "./filter_body";
import {GroupLoops} from "../group_loops";
import {IExpressionTranspiler} from "./_expression_transpiler";
import {ReduceBodyTranspiler} from "./reduce_body";
import {Traversal} from "../traversal";
import {LetTranspiler} from "./let";
import {ValueBodyTranspiler} from "./value_body";

export class SourceTranspiler implements IExpressionTranspiler {
  private readonly addGet: boolean;
  private readonly calculation: "int8" | "decfloat34" | "i" | undefined;

  /** calculation: the calculation type the target gives integer operands, each operation
   *  gets its left operand as an int8, or as a decfloat34 when the target is p, f or decfloat34;
   *  with "i" the operands stay as they are and "+", "-" and "*" are the operators that check
   *  the range of i */
  public constructor(addGet = false, calculation?: "int8" | "decfloat34" | "i") {
    this.addGet = addGet;
    this.calculation = calculation;
  }

  private static readonly INTEGER_OPERATORS: {[operator: string]: string} = {
    "+": "abap.operators.addInt",
    "-": "abap.operators.minusInt",
    "*": "abap.operators.multiplyInt",
  };

  private negation(): string {
    return this.calculation === "i" ? "abap.operators.minusInt(0, " : "abap.operators.minus(0, ";
  }

  // the operands of a chain of & / && (the rearranger leaves them as a binary
  // tree of Source nodes); an empty list when the node is not such a chain
  private concatOperands(node: Nodes.ExpressionNode): Nodes.ExpressionNode[] {
    const children = node.getChildren();
    if (children.length !== 3) {
      return [];
    }
    const op = children[1];
    if (!(op instanceof Nodes.TokenNode) || (op.getFirstToken().getStr() !== "&&" && op.getFirstToken().getStr() !== "&")) {
      return [];
    }
    const side = (c: Nodes.TokenNode | Nodes.ExpressionNode): Nodes.ExpressionNode[] => {
      if (c instanceof Nodes.ExpressionNode && c.get() instanceof Expressions.Source) {
        const inner = this.concatOperands(c);
        return inner.length > 0 ? inner : [c];
      }
      const wrapped = new Nodes.ExpressionNode(new Expressions.Source());
      wrapped.setChildren([c]);
      return [wrapped];
    };
    return [...side(children[0]), ...side(children[2])];
  }

  public transpile(node: Nodes.ExpressionNode, traversal: Traversal, context?: AbstractType): Chunk {
    let ret = new Chunk();
    const post = new Chunk();

    const children = node.getChildren();

    // a & b & c ... : one flat concat([a, b, c]) instead of one nested
    // concat( ) per operand (a long chain would otherwise exhaust the stack
    // of a parser with a small budget, e.g. a service worker's)
    const operands = this.concatOperands(node);
    if (operands.length > 2) {
      const flat = new Chunk().appendString("abap.operators.concat([");
      for (let i = 0; i < operands.length; i++) {
        if (i > 0) {
          flat.appendString(",");
        }
        flat.appendChunk(new SourceTranspiler(false).transpile(operands[i], traversal, context));
      }
      flat.appendString("])");
      if (this.addGet) {
        flat.appendString(".get()");
      }
      return flat;
    }

    // Pre-scan for unary prefix +/- tokens (WDashW / WPlusW) before any expression
    let prefixNegated = false;
    let startIdx = 0;
    while (startIdx < children.length) {
      const c = children[startIdx];
      if (c instanceof Nodes.TokenNode) {
        const s = c.getFirstToken().getStr();
        if (s === "-") { prefixNegated = !prefixNegated; startIdx++; }
        else if (s === "+") { startIdx++; }
        else { break; }
      } else { break; }
    }

    // whether the operand left of the next operator already has the calculation type
    let leftIsCalculation = false;
    for (let i = startIdx; i < children.length; i++) {
      const c = children[i];
      const isLast = i === children.length - 1;

      if (c instanceof Nodes.ExpressionNode) {
        if (c.get() instanceof Expressions.FieldChain) {
          ret.appendChunk(new FieldChainTranspiler(this.addGet).transpile(c, traversal));
        } else if (c.get() instanceof Expressions.Constant) {
          ret.appendChunk(new ConstantTranspiler(this.addGet).transpile(c, traversal));
        } else if (c.get() instanceof Expressions.StringTemplate) {
          ret.appendChunk(new StringTemplateTranspiler().transpile(c, traversal, context));
        } else if (c.get() instanceof Expressions.Cond) {
          ret.appendChunk(traversal.traverse(c));
        } else if (c.get() instanceof Expressions.ArithOperator) {
          // a leading sign belongs to the first operand: - a + b is ( - a ) + b, and the
          // same for -, *, /, DIV and MOD. It binds weaker than **, - a ** 2 is - ( a ** 2 ),
          // so there the whole expression stays negated, below
          if (prefixNegated === true && c.concatTokens().trim() !== "**") {
            ret = new Chunk().appendString(this.negation()).appendChunk(ret).appendString(")");
            prefixNegated = false;
          }
          // "/" rounds in calculation type int8, the runtime's divide() does not know the target
          let operator = this.calculation === "int8" && c.concatTokens().trim() === "/"
            ? new Chunk().append("abap.operators.divideInt8", c, traversal)
            : traversal.traverse(c);
          // calculation type i: the operator checks the range of i
          const checked = this.calculation === "i" ? SourceTranspiler.INTEGER_OPERATORS[c.concatTokens().trim()] : undefined;
          if (checked !== undefined) {
            operator = new Chunk().append(checked, c, traversal);
          }
          if (this.calculation !== undefined && this.calculation !== "i" && leftIsCalculation === false) {
            const type = this.calculation === "int8" ? "Integer8" : "DecFloat34";
            ret = new Chunk().appendChunk(operator).appendString(`(new abap.types.${type}().set(`).appendChunk(ret).appendString("),");
          } else {
            ret = new Chunk().appendChunk(operator).appendString("(").appendChunk(ret).appendString(",");
          }
          // the result of an operation with an int8 or decfloat34 operand has that type
          leftIsCalculation = true;
          post.appendString(")");
          if (this.addGet) {
            post.append(".get()", c, traversal);
          }
        } else if (c.get() instanceof Expressions.MethodCallChain) {
          ret.appendChunk(traversal.traverse(c));
          const code = ret.getCode();
          if (code.includes("await")) {
            ret = new Chunk().appendString("(").appendChunk(ret).appendString(")");
          }
          if (this.addGet && isLast === true) {
            ret.append(".get()", c, traversal);
          }
        } else if (c.get() instanceof Expressions.Source) {
          ret.appendChunk(new SourceTranspiler(this.addGet, this.calculation).transpile(c, traversal));
          leftIsCalculation = c.findDirectExpression(Expressions.ArithOperator) !== undefined;
        } else if (c.get() instanceof Expressions.Arrow) {
          ret = new Chunk().appendString("(").appendChunk(ret).appendString(").get().");
        } else if (c.get() instanceof Expressions.AttributeChain) {
          ret.appendChunk(new AttributeChainTranspiler().transpile(c, traversal));
        } else if (c.get() instanceof Expressions.ComponentChain) {
          ret = new Chunk().appendString("(").appendChunk(ret).appendString(").get().");
          ret.appendChunk(new ComponentChainTranspiler().transpile(c, traversal));
          if (this.addGet && isLast === true) {
            ret.append(".get()", c, traversal);
          }
        } else if (c.get() instanceof Expressions.Dereference) {
          ret = new Chunk().appendString("(").appendChunk(ret).appendString(").dereference()");
        } else if (c.get() instanceof Expressions.TextElement) {
          const key = c.findFirstExpression(Expressions.TextElementKey)?.concatTokens().toUpperCase();
          const textSymbol = key === undefined
            ? undefined
            : traversal.getCurrentObject().getTextSymbols()[key]?.entry;
          const value = textSymbol ?? c.concatTokens();
          ret = new Chunk().appendString(`new abap.types.String().set(${JSON.stringify(value)})`);
        } else if (c.get() instanceof Expressions.TypeNameOrInfer) {
          continue;
        } else if (c.get() instanceof Expressions.ConvBody) {
          const typ = node.findFirstExpression(Expressions.TypeNameOrInfer);
          if (typ === undefined) {
            throw new Error("TypeNameOrInfer not found in ConvBody");
          }
          ret = new Chunk().appendString(new TypeNameOrInfer().transpile(typ, traversal).getCode());
          ret.appendString(".set(");
          const context = new TypeNameOrInfer().findType(typ, traversal);
          const convSource = c.findDirectExpression(Expressions.Source)!;
          ret.appendString(new SourceTranspiler().transpile(convSource, traversal, context).getCode());
          ret.appendString(")");
          if (this.addGet) {
            ret.appendString(".get()");
          }
          const convLet = c.findDirectExpression(Expressions.Let);
          if (convLet) {
            // the LET bindings are declared in a scope of their own, before the value is built
            const letCode = new LetTranspiler().transpile(convLet, traversal).getCode();
            ret = new Chunk().appendString(`(await (async () => { ${letCode} return ${ret.getCode()}; })())`);
          }
        } else if (c.get() instanceof Expressions.ValueBody) {
          continue;
        } else if (c.get() instanceof Expressions.CorrespondingBody) {
          continue;
        } else if (c.get() instanceof Expressions.CondBody) {
          continue;
        } else if (c.get() instanceof Expressions.ReduceBody) {
          continue;
        } else if (c.get() instanceof Expressions.SwitchBody) {
          continue;
        } else if (c.get() instanceof Expressions.FilterBody) {
          continue;
        } else {
          ret.appendString("SourceUnknown$" + c.get().constructor.name);
        }
      } else if (c instanceof Nodes.TokenNode && (c.getFirstToken().getStr() === "&&" || c.getFirstToken().getStr() === "&")) {
        ret = new Chunk().appendString("abap.operators.concat(").appendChunk(ret).appendString(",");
        post.appendString(")");
        if (this.addGet) {
          post.append(".get()", c, traversal);
        }
      } else if (c instanceof Nodes.TokenNodeRegex && c.getFirstToken().getStr().toUpperCase() === "BOOLC") {
        ret.append("abap.builtin.boolc(", c, traversal);
        post.append(")", c, traversal);
      } else if (c instanceof Nodes.TokenNodeRegex && c.getFirstToken().getStr().toUpperCase() === "XSDBOOL") {
        ret.append("abap.builtin.xsdbool(", c, traversal);
        post.append(")", c, traversal);
      } else if (c instanceof Nodes.TokenNode && c.getFirstToken().getStr().toUpperCase() === "VALUE") {
        const typ = node.findDirectExpression(Expressions.TypeNameOrInfer);
        if (typ === undefined) {
          throw new Error("TypeNameOrInfer not found in ValueBody");
        }
        const valueBody = node.findDirectExpression(Expressions.ValueBody);
        if (valueBody) {
          ret.appendChunk(GroupLoops.scoped(() => new ValueBodyTranspiler().transpile(typ, valueBody, traversal)));
        } else {
          const context = new TypeNameOrInfer().findType(typ, traversal);
          ret.appendString(traversal.toType(context));
        }
      } else if (c instanceof Nodes.TokenNode && c.getFirstToken().getStr().toUpperCase() === "CORRESPONDING") {
        const typ = node.findDirectExpression(Expressions.TypeNameOrInfer);
        if (typ === undefined) {
          throw new Error("TypeNameOrInfer not found in CorrespondingBody");
        }
        const correspondingBody = node.findDirectExpression(Expressions.CorrespondingBody);
        if (correspondingBody === undefined) {
          throw new Error("CorrespondingBody not found");
        }
        ret.appendChunk(new CorrespondingBodyTranspiler().transpile(typ, correspondingBody, traversal));
      } else if (c instanceof Nodes.TokenNode && c.getFirstToken().getStr().toUpperCase() === "COND") {
        const typ = node.findDirectExpression(Expressions.TypeNameOrInfer);
        if (typ === undefined) {
          throw new Error("TypeNameOrInfer not found in CondBody");
        }
        const condBody = node.findDirectExpression(Expressions.CondBody);
        if (condBody === undefined) {
          throw new Error("CondBody not found");
        }
        ret.appendChunk(new CondBodyTranspiler().transpile(typ, condBody, traversal));
      } else if (c instanceof Nodes.TokenNode && c.getFirstToken().getStr().toUpperCase() === "SWITCH") {
        const typ = node.findDirectExpression(Expressions.TypeNameOrInfer);
        if (typ === undefined) {
          throw new Error("TypeNameOrInfer not found in SwitchBody");
        }
        const switchBody = node.findDirectExpression(Expressions.SwitchBody);
        if (switchBody === undefined) {
          throw new Error("SwitchBody not found");
        }
        ret.appendChunk(new SwitchBodyTranspiler().transpile(typ, switchBody, traversal));
      } else if (c instanceof Nodes.TokenNode && c.getFirstToken().getStr().toUpperCase() === "FILTER") {
        const typ = node.findDirectExpression(Expressions.TypeNameOrInfer);
        if (typ === undefined) {
          throw new Error("TypeNameOrInfer not found in FilterBody");
        }
        const filterBody = node.findDirectExpression(Expressions.FilterBody);
        if (filterBody === undefined) {
          throw new Error("FilterBody not found");
        }
        ret.appendChunk(new FilterBodyTranspiler().transpile(typ, filterBody, traversal));
      } else if (c instanceof Nodes.TokenNode && c.getFirstToken().getStr().toUpperCase() === "REDUCE") {
        const typ = node.findDirectExpression(Expressions.TypeNameOrInfer);
        if (typ === undefined) {
          throw new Error("TypeNameOrInfer not found in ReduceBody");
        }
        const reduceBody = node.findDirectExpression(Expressions.ReduceBody);
        if (reduceBody === undefined) {
          throw new Error("ReduceBody not found");
        }
        ret.appendChunk(GroupLoops.scoped(() => new ReduceBodyTranspiler().transpile(typ, reduceBody, traversal)));
      } else if (c instanceof Nodes.TokenNode && c.getFirstToken().getStr().toUpperCase() === "REF") {
        const infer = node.findDirectExpression(Expressions.TypeNameOrInfer);
        if (infer === undefined) {
          throw new Error("transpiler: REF, TypeNameOrInfer not found");
        }
        const scope = traversal.findCurrentScopeByToken(infer.getFirstToken());
        // also REF type( dobj ), the syntax check records the type of the reference for # and for a type
        const inferType = traversal.lookupInferred(infer, scope);
        if (inferType === undefined) {
          throw new Error("transpiler: REF # todo, lookupInferred, " + node.concatTokens());
        }
        if (!(inferType instanceof BasicTypes.DataReference) && !(inferType instanceof BasicTypes.VoidType)) {
          throw new Error("transpiler: REF # unexpected type");
        }
        const typ = traversal.toType(inferType);
        ret.append(`abap.statements.getReference(${typ}, `, c, traversal);
        // a reference to an IMPORTING parameter passed by reference is write-protected
        post.append(traversal.isReadOnlyParameter(node.findDirectExpression(Expressions.Source)) ? ", true)" : ")", c, traversal);
      } else if (c instanceof Nodes.TokenNode && c.getFirstToken().getStr().toUpperCase() === "BIT") { // todo, this will not work in the general case
        ret.append("abap.operators.bitnot(", c, traversal);
        post.append(")", c, traversal);
      }
    }

    ret.appendChunk(post);

    if (prefixNegated) {
      ret = new Chunk().appendString(this.negation()).appendChunk(ret).appendString(")");
    }

//    console.dir("return: " + ret.getCode());

    return ret;
  }

}
