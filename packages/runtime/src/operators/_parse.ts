import {Character, Date,Time,Hex, Float, Integer, DecFloat34, HexUInt8, Integer8} from "../types";
import {XString} from "../types/xstring";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {String} from "../types/string";
import {throwError} from "../throw_error";

export function parse(val: INumeric | ICharacter | string | number | Float | Integer |Integer8): number {
  if (typeof val === "number") {
    return val;
  } else if (typeof val === "string") {
    const trimmed = val.trim();
    if (trimmed === "") {
      return 0;
    } else if (trimmed.includes(".")) {
      return parseFloat(trimmed);
    } else {
      return parseInt(trimmed, 10);
    }
  } else if (val instanceof Integer) {
    // optimize, as this is the most common case
    return val.get();
  } else if (val instanceof Float) {
    return val.getRaw();
  } else if (val instanceof Character) {
    // constants remember what they parse to, the value cannot change
    return val.getNumeric();
  } else if (val instanceof XString) {
    if (val.get() === "") {
      return 0;
    }
    return parseInt(val.get(), 16);
  } else if (val instanceof Hex || val instanceof HexUInt8) {
    let num = parseInt(val.get(), 16);
// handle two complement,
    if (val.getLength() >= 4) {
      const maxVal = Math.pow(2, val.get().length / 2 * 8);
      if (num > maxVal / 2 - 1) {
        num = num - maxVal;
      }
    }
    return num;
  } else if (val instanceof Time || val instanceof Date) {
    return val.getNumeric();
  } else if (val instanceof DecFloat34) {
    return val.getRaw();
  } else if (val instanceof Integer8) {
    const bigint = val.get();
    if (bigint > BigInt(Number.MAX_SAFE_INTEGER) || bigint < BigInt(Number.MIN_SAFE_INTEGER)) {
      throw new Error("int8 value too large for table expression index");
    }
    return Number(bigint);
  } else {
    return parse(val.get());
  }
}

const OPERAND_TEXT = /^([+-]?)(\d*\.?\d*)(?:[eE][+-]?\d+)?([+-]?)$/;
const INTEGER_TEXT = /^\s*[+-]?\d+\s*$/;

/** text that is an integer with an optional leading sign, the operators take a shortcut for it */
export function isIntegerCharacter(value: String | Character): boolean {
  return INTEGER_TEXT.test(value.get());
}

/** The text of a character-like operand of an arithmetic expression as a number. Blanks are
 *  zero, the sign may lead or trail, "12-" is -12. Any other text, "X", "1X", "1,5" or "0x1",
 *  raises CX_SY_CONVERSION_NO_NUMBER, as on a system. An exponent is accepted: the calculation
 *  type f takes it, other calculation types do not, and here the calculation type is not known */
export function parseOperandText(text: string): number {
  const trimmed = text.trim();
  if (trimmed === "") {
    return 0;
  }
  const match = OPERAND_TEXT.exec(trimmed);
  if (match === null
      || match[2] === ""
      || match[2] === "."
      || (match[1] !== "" && match[3] !== "")) {
    throwError("CX_SY_CONVERSION_NO_NUMBER");
  }
  const value = parseFloat(trimmed.substring(0, trimmed.length - match[3].length));
  // + 0, so that "0-" is 0 and not -0
  return (match[3] === "-" ? -value : value) + 0;
}

/** an operand of an arithmetic expression as a number, like parse(), but character-like text
 *  that is no number raises CX_SY_CONVERSION_NO_NUMBER instead of giving NaN */
export function parseOperand(val: INumeric | ICharacter | string | number | Float | Integer | Integer8): number {
  if (typeof val === "string") {
    return parseOperandText(val);
  } else if (val instanceof Character || val instanceof String) {
    return parseOperandText(val.get());
  }
  return parse(val);
}
