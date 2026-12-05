import {String} from "../types";
import {ICharacter} from "../types/_character";

export function reverse(input: {val: ICharacter | string}) {
  let val: string;
  if (typeof input.val === "string") {
    val = input.val;
  } else {
    val = input.val.get();
  }
  val = val.split("").reverse().join("");
  return new String().set(val);
}