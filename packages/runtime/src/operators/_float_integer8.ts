import {Float, Integer8} from "../types";
import {INumeric} from "../types/_numeric";
import {throwError} from "../throw_error";
import {parseOperand} from "./_parse";

/** f takes precedence over int8 in the calculation type: an operation with an f operand and an
 *  int8 operand is calculated in f, so the operators call themselves again with asFloat( ) of both */
export function isFloatWithInteger8(left: unknown, right: unknown): boolean {
  return (left instanceof Float && right instanceof Integer8)
    || (left instanceof Integer8 && right instanceof Float);
}

/** an operand of isFloatWithInteger8 as an f, an int8 beyond 2^53 is rounded; typed as the
 *  operators take it, they handle a Float operand */
export function asFloat(val: unknown): INumeric {
  const ret = val instanceof Integer8 ? new Float().set(Number(val.get())) : val as Float;
  return ret as unknown as INumeric;
}

/** an operand of an operation in calculation type int8, as a bigint */
export function int8Value(val: unknown): bigint {
  return val instanceof Integer8 ? val.get() : BigInt(parseOperand(val as INumeric));
}

/** a divisor of zero in calculation type int8: 0 divided by 0 is 0, anything else raises
 *  CX_SY_ZERODIVIDE; undefined when the divisor is not zero */
export function int8ZeroDivisor(l: bigint, r: bigint): Integer8 | undefined {
  if (r !== 0n) {
    return undefined;
  } else if (l === 0n) {
    return new Integer8().set(0n);
  }
  throwError("CX_SY_ZERODIVIDE");
}
