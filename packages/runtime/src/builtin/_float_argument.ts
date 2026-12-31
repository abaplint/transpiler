import {DecFloat34, FieldSymbol, Float} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";

/** The argument of a floating point function, like sqrt or exp, as a number. get() of a decfloat
 * writes the decimal separator as a comma, where parseFloat() stops */
export function floatArgument(val: number | string | ICharacter | INumeric): number {
  let value: any = val;
  while (value instanceof FieldSymbol) {
    value = value.getPointer();
  }
  if (typeof value === "number") {
    return value;
  } else if (typeof value === "string") {
    return parseFloat(value);
  } else if (value instanceof Float || value instanceof DecFloat34) {
    return value.getRaw();
  }
  return parseFloat(value.get().toString());
}
