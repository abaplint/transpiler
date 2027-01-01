import {String} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {throwError} from "../throw_error";
import {position} from "./_position";
import {ABAPRegExp} from "../abap_regex";

export type ContainsInput = {
  val: ICharacter
  regex?: ICharacter
  pcre?: ICharacter
  sub?: ICharacter
  start?: ICharacter
  end?: ICharacter
  case?: ICharacter,
  off?: INumeric,
  len?: INumeric,
  occ?: INumeric,
};

export function contains(input: ContainsInput) {
  let val = input.val.get();

  // the search range, off and len as contains_any_of( ) reads them
  const off = position(input.off) ?? 0;
  const len = position(input.len);
  if (off < 0 || off > val.length) {
    throwError("CX_SY_RANGE_OUT_OF_BOUNDS");
  }
  if (len !== undefined && (len < 0 || off + len > val.length)) {
    throwError("CX_SY_RANGE_OUT_OF_BOUNDS");
  }
  val = val.substring(off, len === undefined ? val.length : off + len);

  const occ = position(input.occ) ?? 1;
  if (occ <= 0) {
    throw new Error("runtime, contains() todo, occ not positive");
  }

  // case defaults to abap_true, the search is case sensitive
  const insensitive = input.case !== undefined && input.case.get() !== "X";
  const fold = (s: string) => insensitive ? s.toLowerCase() : s;

  let ret = false;
  if (input.regex) {
    const found = val.match(new RegExp(input.regex.get(), insensitive ? "gi" : "g"));
    ret = found !== null && found.length >= occ;
  } else if (input.pcre) {
    // PCRE syntax as find( ) and matches( ) read it, e.g. \p{Lu} needs the u flag
    const pcre = ABAPRegExp.convertAnchors(input.pcre.get(), "\\n?");
    const found = val.match(ABAPRegExp.create(pcre, insensitive ? "gi" : "g"));
    ret = found !== null && found.length >= occ;
  } else if (input.sub) {
    const sub = fold(input.sub.get());
    const text = fold(val);
    let count = 0;
    let from = 0;
    while (count < occ) {
      const found = text.indexOf(sub, from);
      if (found < 0) {
        break;
      }
      count++;
      from = found + 1;
    }
    ret = count >= occ;
  } else if (input.start) {
    // with occ, the substring occurs occ times in a row at the start
    ret = fold(val).startsWith(fold(input.start.get()).repeat(occ));
  } else if (input.end) {
    ret = fold(val).endsWith(fold(input.end.get()).repeat(occ));
  }

  return new String().set(ret ? "X" : " ");
}
