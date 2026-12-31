import {int8Result} from "../types/integer8";
import {throwError} from "../throw_error";
import {Float, Integer, Integer8} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {parseOperand} from "./_parse";
import {asFloat, int8Value, int8ZeroDivisor, isFloatWithInteger8} from "./_float_integer8";
import {checkDivisor, decFloat34Result, isDecFloat34Operand, isPackedCalculation, packedResult, toDecimal, textOperands} from "./_decfloat";
import {divideDecimal} from "../types/_decimal";

// todo, this will only work when the target value is an integer?
export function divide(left: INumeric | ICharacter | Integer8 | string | number,
                       right: INumeric | ICharacter | Integer8 | string | number) {
  if (isDecFloat34Operand(left) || isDecFloat34Operand(right)) {
    const l = toDecimal(left);
    const r = toDecimal(right);
    return decFloat34Result(checkDivisor(l, r) ? divideDecimal(l, r) : r);
  }
  if (isPackedCalculation(left, right)) {
    // before int8: p is above int8 in the calculation type, and the int8 branch takes the other operand as a whole number
    // a system computes the quotient in the precision of the target; the 34 significant
    // digits of the intermediate are enough for the target's set( ) to round exactly
    const l = toDecimal(left);
    const r = toDecimal(right);
    const quotient = checkDivisor(l, r) ? divideDecimal(l, r) : r;
    return packedResult(quotient, 0);
  }

  if (left instanceof Integer8 || right instanceof Integer8) {
    if (isFloatWithInteger8(left, right)) {
      return divide(asFloat(left), asFloat(right));
    }
    const l = int8Value(left);
    const r = int8Value(right);
    const zero = int8ZeroDivisor(l, r);
    if (zero !== undefined) {
      return zero;
    }
    return int8Result(l / r);
  }

  const text = textOperands(left, right);
  if (text !== undefined) {
    return packedResult(checkDivisor(text.left, text.right) ? divideDecimal(text.left, text.right) : text.right, 0);
  }

  const r = parseOperand(right);
  const l = parseOperand(left);

  if (r === 0) {
    if (l === 0) {
      return new Integer().set(0);
    } else {
      throwError("CX_SY_ZERODIVIDE");
    }
  }
  const val = l / r;

  const ret = new Float().set(val);
  if (isIntegerOperand(left) && isIntegerOperand(right)) {
    ret.setIntegerCalculationType();
  }
  return ret;
}

function isIntegerOperand(val: INumeric | ICharacter | Integer8 | string | number): boolean {
  return val instanceof Integer && val.isIntegerCalculationType();
}

/** "/" in calculation type int8, which the transpiler knows from an int8 target: the
 * operands are int8 and the quotient is rounded half away from zero, 7 / 2 = 4, -7 / 2 = -4 */
export function divideInt8(left: INumeric | ICharacter | Integer8 | string | number,
                           right: INumeric | ICharacter | Integer8 | string | number) {
  const l = left instanceof Integer8 ? left.get() : new Integer8().set(left as INumeric).get();
  const r = right instanceof Integer8 ? right.get() : new Integer8().set(right as INumeric).get();
  const zero = int8ZeroDivisor(l, r);
  if (zero !== undefined) {
    return zero;
  }
  let q = l / r;
  const rem = l % r;
  if ((rem < 0n ? -rem : rem) * 2n >= (r < 0n ? -r : r)) {
    q = (l < 0n) === (r < 0n) ? q + 1n : q - 1n;
  }
  return int8Result(q);
}
