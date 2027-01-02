import {floatArgument} from "./_float_argument";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {throwError} from "../throw_error";

export function log(input: {val: number | string | ICharacter | INumeric}) {
  const num_in = floatArgument(input.val);
  if (num_in < 0) {
    throwError("CX_SY_ARG_OUT_OF_DOMAIN");
  } else if (num_in === 0) {
    throwError("CX_SY_ARITHMETIC_OVERFLOW");
  }
  return Math.log(num_in);
}
