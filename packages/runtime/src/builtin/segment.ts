import {throwError} from "../throw_error";
import {String} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {position} from "./_position";

export function segment(input: {val: ICharacter | string, index: INumeric | number, sep: ICharacter | string}) {
  let val = input.val;
  if (typeof val !== "string") {
    val = val.get();
  }
  let sep = input.sep;
  if (typeof sep !== "string") {
    sep = sep.get();
  }
  let index = position(input.index)!;

  // an empty value has no segment at all, while split( ) gives one empty element for it
  if (index === 0 || sep.length === 0 || val === "") {
    throwError("CX_SY_STRG_PAR_VAL");
  }

  const array = val.split(sep);

  if (index < 0) {
    array.reverse();
    index = Math.abs( index );
  }

  if (index > array.length) {
    throwError("CX_SY_STRG_PAR_VAL");
  }

  return new String().set(array[index - 1]);
}