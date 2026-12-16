import {Integer} from "../types";
import {AnyOfInput, anyOfRange} from "./_any_of";

/** The number of characters of val, in the range off/len, that do not occur in sub */
export function count_any_not_of(input: AnyOfInput) {
  const {range, chars} = anyOfRange(input);
  let found = 0;
  for (const char of range.split("")) {
    if (!chars.has(char)) {
      found++;
    }
  }
  return new Integer().set(found);
}
