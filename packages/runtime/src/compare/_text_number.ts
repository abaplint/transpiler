import {Character, DecFloat34, Float, Integer, Integer8, Packed, String} from "../types";
import {parseDecimal} from "../types/_decimal";
import {isFloatText} from "../types/float";
import {isIntegerText} from "../types/integer";
import {isInteger8Text} from "../types/integer8";
import {isPackedText} from "../types/packed";

function isNumberText(numeric: unknown, text: string): boolean | undefined {
  if (numeric instanceof Integer) {
    return isIntegerText(text);
  } else if (numeric instanceof Integer8) {
    return isInteger8Text(text);
  } else if (numeric instanceof Packed) {
    return isPackedText(text);
  } else if (numeric instanceof Float) {
    return isFloatText(text);
  } else if (numeric instanceof DecFloat34) {
    return parseDecimal(text) !== undefined;
  }
  return undefined;
}

/** c or string compared with i, int8, p, f or decfloat: the text is converted to the numeric
 * type like in a move, and a text that is no number fails as it does there. In a comparison the
 * failure is the runtime error CONVT_NO_NUMBER, not the catchable CX_SY_CONVERSION_NO_NUMBER */
export function checkTextNumber(left: unknown, right: unknown): void {
  let valid: boolean | undefined = undefined;
  if (left instanceof Character || left instanceof String) {
    valid = isNumberText(right, left.get());
  } else if (right instanceof Character || right instanceof String) {
    valid = isNumberText(left, right.get());
  }
  if (valid === false) {
    throw new Error("CONVT_NO_NUMBER");
  }
}
