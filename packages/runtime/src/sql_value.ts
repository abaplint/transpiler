import {FieldSymbol, Packed} from "./types";

/** The value of a data object for an SQL statement. The value of a packed number is a
 * javascript number, which has about 15 digits, so its text is taken: exact, without
 * trailing zeros after the decimal point. Anything else is its own value, a value which
 * is no data object is returned as it is. */
export function sqlValue(field: any): any {
  if (field instanceof FieldSymbol) {
    const pointer = field.getPointer();
    return pointer instanceof Packed ? sqlValue(pointer) : field.get();
  } else if (field instanceof Packed) {
    const text = field.toFixed(field.getDecimals());
    return text.includes(".") ? text.replace(/\.?0+$/, "") : text;
  } else if (typeof field?.get === "function") {
    return field.get();
  }
  return field;
}
