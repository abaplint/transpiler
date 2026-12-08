import {Expressions, Nodes} from "@abaplint/core";
import {Chunk} from "../chunk";
import {Traversal} from "../traversal";
import {IExpressionTranspiler} from "./_expression_transpiler";

export class ConstantTranspiler implements IExpressionTranspiler {
  private readonly addGet: boolean;

  public constructor(addGet = false) {
    this.addGet = addGet;
  }

  /** An ABAP integer literal as the argument of a set( ): a JavaScript number, or the digits as a
   *  string when a number would lose precision, above 2^53, for an int8 or p VALUE.
   *  Input that is not an integer literal is returned unchanged */
  public static integerValue(str: string): string {
    const normalized = ConstantTranspiler.normalizeInteger(str);
    if (/^-?\d+$/.test(normalized) && Number.isSafeInteger(Number(normalized)) === false) {
      return JSON.stringify(normalized);
    }
    return normalized;
  }

  /** Normalizes an ABAP integer literal to a JavaScript decimal integer literal, which is also
   *  valid in strict mode, where leading zeros give an octal literal and a SyntaxError.
   *  "007" -> "7", "000" -> "0", "-007" -> "-7", "- 010" -> "-10", "+5" -> "5", "-000" -> "0".
   *  Input that is not an integer literal is returned unchanged */
  public static normalizeInteger(str: string): string {
    const match = str.replace(/\s/g, "").match(/^([+-]?)(\d+)$/);
    if (match === null) {
      return str;
    }
    const digits = match[2].replace(/^0+(?=\d)/, "");
    return match[1] === "-" && digits !== "0" ? "-" + digits : digits;
  }

  private handleInteger(int: Nodes.ExpressionNode, traversal: Traversal): Chunk {
    const concat = ConstantTranspiler.normalizeInteger(int.concatTokens());
    const parsed = Number.parseInt(concat, 10);
    let code: string;
    if (concat.length > 18) {
      // its potentially larger than Number.MAX_SAFE_INTEGER
      // https://stackoverflow.com/questions/1379934/large-numbers-erroneously-rounded-in-javascript
      code = `new abap.types.Integer8().set("${concat}")`;
    } else if (parsed > 2147483647 || parsed < -2147483648) {
      code = `new abap.types.Integer8().set("${concat}")`;
    } else if (parsed >= -10 && parsed <= 200) {
      code = `abap.IntegerFactory.get(${concat})`;
    } else {
      code = `new abap.types.Integer().set(${concat})`;
    }
    if (this.addGet === true) {
      code += ".get()";
    }
    return new Chunk().append(code, int, traversal);
  }

  public transpile(node: Nodes.ExpressionNode, traversal: Traversal): Chunk {
    const int = node.findFirstExpression(Expressions.Integer);
    if (int) {
      return this.handleInteger(int, traversal);
    }

    let str = node.findDirectExpression(Expressions.ConstantString);
    if (str === undefined) {
      str = node.findDirectExpression(Expressions.TextElementString);
    }
    if (str) {
      const res = str.getFirstToken().getStr();
      if (res.startsWith("'") && this.addGet === false) {
        const code = this.handleCharacter(res);
        return new Chunk().append(code, node, traversal);
      } else if (res.startsWith("`") && this.addGet === false) {
        const code = "new abap.types.String().set(" + ConstantTranspiler.escape(res) + ")";
        return new Chunk().append(code, node, traversal);
      } else {
        const code = ConstantTranspiler.escape(ConstantTranspiler.trimTextFieldLiteral(res));
        return new Chunk().append(code, node, traversal);
      }
    }

    const concat = node.findDirectExpression(Expressions.ConcatenatedConstant);
    if (concat) {
      const chunk = new Chunk().appendString("abap.operators.concat([");
      let first = true;
      for (const child of concat.getChildren()) {
        const res = child.getFirstToken().getStr();
        if (first === true) {
          first = false;
        } else if (res !== "&"){
          chunk.appendString(",");
        }
        if (res.startsWith("'") && this.addGet === false) {
          const code = this.handleCharacter(res);
          chunk.append(code, node, traversal);
        } else if (res.startsWith("`") && this.addGet === false) {
          const code = "new abap.types.String().set(" + ConstantTranspiler.escape(res) + ")";
          chunk.append(code, node, traversal);
        }
      }
      chunk.appendString("])");
      return chunk;
    }

    return new Chunk(`todo, Constant`);
  }

  private handleCharacter(res: string): string {
    // length of the value: strip the enclosing quotes first, an escaped
    // quote ('') inside counts as one character and must not merge with them
    const inner = res.substring(1, res.length - 1).replace(/''/g, "'");
    let length = inner.length;
    if (length <= 0) {
      // note: Characters cannot have length = zero, 1 is minimum
      length = 1;
    }
    const code = "abap.CharacterFactory.get(" + length + ", " + ConstantTranspiler.escape(res) + ")";
//    const code = "new abap.types.Character(" + length + ").set(" + ConstantTranspiler.escape(res) + ")";
    return code;
  }

  // text field literals are of type c, trailing blanks are not part of the value
  public static trimTextFieldLiteral(str: string): string {
    if (str.startsWith("'") && str.endsWith("'") && str.length >= 2) {
      return "'" + str.substring(1, str.length - 1).trimEnd() + "'";
    }
    return str;
  }

  public static escape(str: string): string {
    str = str.replace(/\\/g, "\\\\");

    if (str.startsWith("'")) {
      const reg = new RegExp(/(.+)''(.+)/g);
      while (reg.test(str)) {
        str = str.replace(reg, "$1\\'$2");
      }
    } else if (str.startsWith("`")) {
      const reg = new RegExp(/(.+)``(.+)/g);
      while (reg.test(str)) {
        str = str.replace(reg, "$1\\`$2");
      }
      str = str.replace(/\$\{/g, "\\${");
    } else if (str.includes("\n")
        || str.includes("\r")
        || str.includes("\r")
        || str.includes("\t")
        || str.includes("\f")
        || str.includes("\v")
        || str.includes("\b")) {
      str = JSON.stringify(str);
    }

    return str;
  }

}