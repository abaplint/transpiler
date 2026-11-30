import {parse} from "../operators/_parse";
import {Float, Hex, HexUInt8, Integer8, Packed} from "../types";

/** an operand compared with an int8, as a bigint: an x field is converted to
 * int8 like in a move (the last eight bytes, signed), not through a number,
 * which would lose precision above 2^53. Text with decimals, eg. '1.5', is
 * converted to int8 as in a move, rounding half away from zero */
export function int8Operand(value: any): bigint {
  if (value instanceof Integer8) {
    return value.get();
  } else if (value instanceof Hex || value instanceof HexUInt8) {
    return new Integer8().set(value).get();
  } else if (value instanceof Packed && value.getDecimals() === 0) {
    // a whole p, also one calculated from an int8 and a p, is exact as it is
    return value.getScaled();
  }
  const parsed = parse(value);
  if (Number.isInteger(parsed)) {
    return BigInt(parsed);
  }
  return BigInt(Math.sign(parsed) * Math.round(Math.abs(parsed)));
}

/** compares two operands, at least one of them an int8: -1, 0 or 1.
 * With an f operand the comparison type is f, with a p operand with decimals it
 * is p, exact; otherwise both are compared as int8 */
export function compareInt8(left: any, right: any): number {
  if (left instanceof Float || right instanceof Float) {
    const l = left instanceof Integer8 ? Number(left.get()) : parse(left);
    const r = right instanceof Integer8 ? Number(right.get()) : parse(right);
    return l === r ? 0 : (l > r ? 1 : -1);
  }
  let l: bigint;
  let r: bigint;
  if (left instanceof Packed && left.getDecimals() > 0) {
    l = left.getScaled();
    r = int8Operand(right) * 10n ** BigInt(left.getDecimals());
  } else if (right instanceof Packed && right.getDecimals() > 0) {
    l = int8Operand(left) * 10n ** BigInt(right.getDecimals());
    r = right.getScaled();
  } else {
    l = int8Operand(left);
    r = int8Operand(right);
  }
  return l === r ? 0 : (l > r ? 1 : -1);
}
