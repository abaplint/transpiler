import {int8Result} from "../types/integer8";
import {Character, DecFloat34, FieldSymbol, Float, Integer, Integer8, Packed} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {isIntegerCharacter, parseOperand} from "./_parse";
import {asFloat, int8Value, isFloatWithInteger8} from "./_float_integer8";
import {String} from "../types/string";
import {decFloat34Result, isDecFloat34Operand, isPackedCalculation, packedDecimals, packedResult, toDecimal, textOperands} from "./_decfloat";
import {subtractDecimal} from "../types/_decimal";
import {packedCalculation} from "./_packed";

export function minus(left: INumeric | ICharacter | string | Integer8 | number | Integer | Float | FieldSymbol,
                      right: INumeric | ICharacter | string | Integer8 | number | Integer | Float | FieldSymbol):
  Integer | Integer8 | Float | DecFloat34 | Packed {

  if (left instanceof FieldSymbol) {
    if (left.getPointer() === undefined) {
      throw new Error("GETWA_NOT_ASSIGNED");
    }
    return minus(left.getPointer(), right);
  }

  if (right instanceof FieldSymbol) {
    if (right.getPointer() === undefined) {
      throw new Error("GETWA_NOT_ASSIGNED");
    }
    return minus(left, right.getPointer());
  }

  if (isDecFloat34Operand(left) || isDecFloat34Operand(right)) {
    return decFloat34Result(subtractDecimal(toDecimal(left), toDecimal(right)));
  }

  if (left instanceof Integer && right instanceof Integer) {
    return Integer.arithmeticResult(left.get() - right.get());
  } else if (left instanceof Float && right instanceof Float) {
    // Two floats fall through the rest of the chain to exactly this, and
    // float arithmetic is the most common thing there is: the remaining type
    // tests all fail, and then parse() is called on each operand, which for a
    // Float is getRaw(). It sits after the integer branch on purpose, so that
    // integer arithmetic pays nothing for it.
    return new Float().set(left.getRaw() - right.getRaw());
  }
  if (isPackedCalculation(left, right)) {
    return packedCalculation("-", left, right)
      ?? packedResult(subtractDecimal(toDecimal(left), toDecimal(right)), packedDecimals(left, right));
  }
  if (left instanceof Integer8 || right instanceof Integer8) {
    if (isFloatWithInteger8(left, right)) {
      return minus(asFloat(left), asFloat(right));
    }
    const l = int8Value(left);
    const r = int8Value(right);
    return int8Result(l - r);
  } else if (typeof left === "number" && typeof right === "number"
      && Number.isInteger(left) && Number.isInteger(right)) {
    return Integer.arithmeticResult(left - right);

  } else if (typeof left === "number" && Number.isInteger(left) && right instanceof Integer) {
    return Integer.arithmeticResult(left - right.get());
  } else if (typeof right === "number" && Number.isInteger(right) && left instanceof Integer) {
    return Integer.arithmeticResult(left.get() - right);

  } else if ((left instanceof String || left instanceof Character) && isIntegerCharacter(left) && right instanceof Integer) {
    return Integer.arithmeticResult(Number.parseInt(left.get(), 10) - right.get()).clearIntegerCalculationType();
  } else if ((right instanceof String || right instanceof Character) && isIntegerCharacter(right) && left instanceof Integer) {
    return Integer.arithmeticResult(left.get() - Number.parseInt(right.get(), 10)).clearIntegerCalculationType();
  }

  const text = textOperands(left, right);
  if (text !== undefined) {
    return packedResult(subtractDecimal(text.left, text.right), 0);
  }

  return new Float().set(parseOperand(left) - parseOperand(right));
}