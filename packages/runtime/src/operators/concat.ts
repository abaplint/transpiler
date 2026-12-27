import {Character, FieldSymbol, String} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";

export function concat(left: INumeric | ICharacter | string | number | any[], right: INumeric | ICharacter | string | number): String {
  if (Array.isArray(left)) {
// used in ampersand concatenation
    let res = concat(left[0], left[1]);
    for (let i = 2; i < left.length; i++) {
      res = concat(res, left[i]);
    }
    return res;
  }

  return new String().set(toText(left) + toText(right));
}

function toText(value: INumeric | ICharacter | string | number): string {
  if (typeof value === "string" || typeof value === "number") {
    return value + "";
  } else if (value instanceof Character) {
    return value.getTrimEnd();
  }
  const field = value instanceof FieldSymbol ? value.getPointer() : value;
  if (field instanceof String) {
    // an enumerated value is the name of its constant
    return field.getText();
  }
  return value.get() + "";
}
