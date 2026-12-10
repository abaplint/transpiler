import {String} from "../types";
import {CharExtremumInput, charExtremum} from "./_extremum_char";

/** The largest of the character-like arguments val1 to val9 */
export function cmax(input: CharExtremumInput): String {
  return charExtremum(input, true);
}
