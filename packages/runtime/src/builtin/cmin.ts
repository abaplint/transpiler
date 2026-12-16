import {String} from "../types";
import {CharExtremumInput, charExtremum} from "./_extremum_char";

/** The smallest of the character-like arguments val1 to val9 */
export function cmin(input: CharExtremumInput): String {
  return charExtremum(input, false);
}
