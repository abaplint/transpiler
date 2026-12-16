import {ICharacter} from "../types/_character";
import {String} from "../types/string";
import {INumeric} from "../types/_numeric";
import {throwError} from "../throw_error";
import {position} from "./_position";

export interface IShiftRight {
  val: ICharacter | string,
  sub?: ICharacter | string,
  places?: ICharacter | INumeric | string
  circular?: INumeric;
}

export function shift_right(input: IShiftRight): ICharacter {
  let val = typeof input.val === "string" ? input.val : input.val.get();

  if (input.sub) {
    const sub = typeof input.sub === "string" ? input.sub : input.sub.get();
    while(val.endsWith(sub)) {
      val = val.substr(0, val.length - sub.length);
    }
  } else if (input.places) {
    // the characters at the right end are dropped, as shift_left( ) drops them at the left
    const places = position(input.places)!;
    if (places > val.length) {
      throwError("CX_SY_RANGE_OUT_OF_BOUNDS");
    }
    val = val.substring(0, val.length - places);
  } else if (input.circular) {
    // the characters at the right end move to the front
    if (val.length > 0) {
      const rightShifts = position(input.circular)! % val.length;
      val = val.slice(val.length - rightShifts) + val.slice(0, val.length - rightShifts);
    }
  } else {
    return shift_right({val: input.val, sub: " "});
  }
  return new String().set(val);
}