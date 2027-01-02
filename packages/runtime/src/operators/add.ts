import {int8Result} from "../types/integer8";
import {Character, DecFloat34, FieldSymbol, Float, Hex, Integer, Integer8, Packed} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {String} from "../types/string";
import {isIntegerCharacter, parseOperand} from "./_parse";
import {asFloat, int8Value, isFloatWithInteger8} from "./_float_integer8";
import {decFloat34Result, isDecFloat34Operand, isPackedCalculation, packedDecimals, packedResult, toDecimal, textOperands} from "./_decfloat";
import {addDecimal} from "../types/_decimal";
import {packedCalculation} from "./_packed";

export function add(left: INumeric | ICharacter | string | number | Float | Integer | Hex | FieldSymbol,
                    right: INumeric | ICharacter | string | number  | Float | Integer | Hex | FieldSymbol):
  Integer | Integer8 | Float | DecFloat34 | Packed {

  if (left instanceof Integer && right instanceof Integer) {
    return Integer.arithmeticResult(left.get() + right.get());
  } else if (left instanceof Float && right instanceof Float) {
    // Two floats fall through the rest of the chain to exactly this, and
    // float arithmetic is the most common thing there is: the remaining type
    // tests all fail, and then parse() is called on each operand, which for a
    // Float is getRaw(). It sits after the integer branch on purpose, so that
    // integer arithmetic pays nothing for it.
    return new Float().set(left.getRaw() + right.getRaw());
  } else if (isDecFloat34Operand(left) || isDecFloat34Operand(right)) {
    return decFloat34Result(addDecimal(toDecimal(left), toDecimal(right)));
  }
  // a field symbol on a p is looked through here, before the int8 branch takes its operand as an integer
  if (isPackedCalculation(left, right)) {
    return packedCalculation("+", left, right)
      ?? packedResult(addDecimal(toDecimal(left), toDecimal(right)), packedDecimals(left, right));
  }
  if (typeof left === "number" && typeof right === "number"
      && Number.isInteger(left) && Number.isInteger(right)) {
    return Integer.arithmeticResult(left + right);

  } else if (typeof left === "number" && Number.isInteger(left) && right instanceof Integer) {
    return Integer.arithmeticResult(left + right.get());
  } else if (typeof right === "number" && Number.isInteger(right) && left instanceof Integer) {
    return Integer.arithmeticResult(left.get() + right);

  } else if ((left instanceof String || left instanceof Character) && isIntegerCharacter(left) && right instanceof Integer) {
    return Integer.arithmeticResult(Number.parseInt(left.get(), 10) + right.get()).clearIntegerCalculationType();
  } else if ((right instanceof String || right instanceof Character) && isIntegerCharacter(right) && left instanceof Integer) {
    return Integer.arithmeticResult(left.get() + Number.parseInt(right.get(), 10)).clearIntegerCalculationType();
  } else if ((left instanceof String || left instanceof Character)
      && (right instanceof String || right instanceof Character)
      && isIntegerCharacter(left)
      && isIntegerCharacter(right)) {
    return Integer.arithmeticResult(Number.parseInt(left.get(), 10) + Number.parseInt(right.get(), 10)).clearIntegerCalculationType();
  } else if (isFloatWithInteger8(left, right)) {
    return add(asFloat(left), asFloat(right));
  } else if (left instanceof Integer8 || right instanceof Integer8) {
    return int8Result(int8Value(left) + int8Value(right));
  }

  if (left instanceof FieldSymbol) {
    if (left.getPointer() === undefined) {
      throw new Error("GETWA_NOT_ASSIGNED");
    }
    return add(left.getPointer(), right);
  }

  if (right instanceof FieldSymbol) {
    if (right.getPointer() === undefined) {
      throw new Error("GETWA_NOT_ASSIGNED");
    }
    return add(left, right.getPointer());
  }

  const text = textOperands(left, right);
  if (text !== undefined) {
    return packedResult(addDecimal(text.left, text.right), 0);
  }

  const ret = new Float().set(parseOperand(left) + parseOperand(right));
  return ret;
}
