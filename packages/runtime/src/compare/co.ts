import {Structure} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {ABAP} from "..";

declare const abap: ABAP;

export function co(left: number | string | ICharacter | INumeric, right: string | Structure | ICharacter): boolean {
  let l: string;
  if (typeof left === "number" || typeof left === "string") {
    l = left.toString();
  } else {
    l = left.get().toString();
  }

  let r: string;
  if (typeof right === "string") {
    r = right.toString();
  } else if (right instanceof Structure) {
    r = right.getCharacter();
  } else {
    r = right.get().toString();
  }

  let fdpos = 0;
  for (const c of l) {
    if (r.includes(c) === false) {
      abap.builtin.sy.get().fdpos.set(fdpos);
      return false;
    }
    fdpos++;
  }
  abap.builtin.sy.get().fdpos.set(fdpos);

  return true;
}