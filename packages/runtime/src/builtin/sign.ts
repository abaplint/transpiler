import {floatArgument} from "./_float_argument";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";

export function sign(input: {val: number | string | ICharacter | INumeric}) {
  const num_in = floatArgument(input.val);
  return Math.sign(num_in);
}