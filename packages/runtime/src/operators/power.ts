import {Float, Integer8} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {parseOperand} from "./_parse";
import {asFloat, int8Value, isFloatWithInteger8} from "./_float_integer8";

export function power(left: INumeric | ICharacter | Integer8 | string | number, right: INumeric | ICharacter | Integer8 | string | number) {
  if (left instanceof Integer8 || right instanceof Integer8) {
    if (isFloatWithInteger8(left, right)) {
      return power(asFloat(left), asFloat(right));
    }
    const l = int8Value(left);
    const r = int8Value(right);
    return new Integer8().set(l ** r);
  }

  return new Float().set(Math.pow(parseOperand(left), parseOperand(right)));
}