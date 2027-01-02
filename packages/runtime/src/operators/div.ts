import {int8Result} from "../types/integer8";
import {throwError} from "../throw_error";
import {Integer, Integer8} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {parseOperand} from "./_parse";
import {asFloat, int8Value, int8ZeroDivisor, isFloatWithInteger8} from "./_float_integer8";
import {checkDivisor, isPackedCalculation, packedResult, toDecimal, textOperands} from "./_decfloat";
import {divDecimal} from "../types/_decimal";

export function div(left: INumeric | ICharacter | Integer8 | string | number, right: INumeric | Integer8 | ICharacter | string | number) {
  if (isFloatWithInteger8(left, right)) {
    return div(asFloat(left), asFloat(right));
  }
  // before int8: p is above int8 in the calculation type, and the int8 branch takes the other operand as a whole number
  if (isPackedCalculation(left, right)) {
    const l = toDecimal(left);
    const r = toDecimal(right);
    return packedResult(checkDivisor(l, r) ? divDecimal(l, r) : r, 0);
  }

  if (left instanceof Integer8 || right instanceof Integer8) {
    const l = int8Value(left);
    const r = int8Value(right);
    const zero = int8ZeroDivisor(l, r);
    if (zero !== undefined) {
      return zero;
    }
    // DIV leaves a remainder that is never negative, 0 <= l - r * div < |r|,
    // so a truncated quotient moves down for a positive divisor and up for
    // a negative one: 7 DIV -2 = -3, -7 DIV -2 = 4
    const remainder = l % r;
    let div = l / r;
    if (remainder < 0n) {
      div = r > 0n ? div - 1n : div + 1n;
    }
    return int8Result(div);
  }

  const text = textOperands(left, right);
  if (text !== undefined) {
    return packedResult(checkDivisor(text.left, text.right) ? divDecimal(text.left, text.right) : text.right, 0);
  }

  const l = parseOperand(left);
  const r = parseOperand(right);
  if (r === 0) {
    if (l === 0) {
      return new Integer().set(0);
    } else {
      throwError("CX_SY_ZERODIVIDE");
    }
  } else {
    // floor only for a positive divisor; for a negative one the quotient
    // rounds up, so that the remainder a - b * ( a DIV b ) is not negative
    // not checked against the range of i, p DIV 100 into a p target is not an i;
    // -2147483648 DIV -1 into an i raises at the target
    return Integer.arithmeticResult(r > 0 ? Math.floor(l / r) : -Math.floor(l / -r));
  }
}

