import {throwError} from "../throw_error";
import {Integer} from "../types";
import {initial} from "../compare";
import {ABAPRegExp} from "../abap_regex";
import {IFindInput, find} from "./find";
import {position} from "./_position";

/** The offset right after the occurrence occ of sub or regex, -1 when there is none */
export function find_end(input: IFindInput) {
  const val = typeof input.val === "string" ? input.val : input.val.get();
  const off = position(input.off) ?? 0;
  const len = position(input.len) ?? val.length - off;
  if (off < 0 || len < 0 || off + len > val.length) {
    throwError("CX_SY_RANGE_OUT_OF_BOUNDS");
  }
  const window = val.substring(0, off + len);

  const text = (v: any) => typeof v === "string" ? v : v?.get();
  const regex = text(input.regex) ?? text(input.pcre);
  if (regex === undefined) {
    const sub = text(input.sub) ?? "";
    const found = find({val: window, sub, off, occ: input.occ, case: input.case}).get();
    return new Integer().set(found < 0 ? -1 : found + sub.length);
  }

  let occ = position(input.occ) ?? 1;
  if (occ === 0) {
    throwError("CX_SY_STRG_PAR_VAL");
  }
  const insensitive = input.case !== undefined && initial(input.case);
  const matches = [...window.substring(off).matchAll(ABAPRegExp.create(regex, insensitive ? "gi" : "g"))];
  if (occ < 0) {
    occ = matches.length + occ + 1;
  }
  const match = matches[occ - 1];
  return new Integer().set(match === undefined ? -1 : off + match.index! + match[0].length);
}
