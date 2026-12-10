import {throwError} from "../throw_error";
import {Character, FieldSymbol} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {position} from "./_position";

export type AnyOfInput = {
  val: ICharacter | FieldSymbol | string,
  sub: ICharacter | FieldSymbol | string,
  off?: INumeric | number,
  len?: INumeric | number,
};

function text(input: ICharacter | FieldSymbol | string): string {
  if (typeof input === "string") {
    return input;
  }
  if (input instanceof FieldSymbol) {
    const pointer = input.getPointer() as ICharacter | undefined;
    if (pointer === undefined) {
      throw new Error("GETWA_NOT_ASSIGNED");
    }
    return text(pointer);
  }
  // trailing blanks of a text field do not count, the same as converting it to string
  return input instanceof Character ? input.getTrimEnd() : input.get();
}

/** The searched range of val, off and len as count_any_of( ) and count_any_not_of( ) read them,
 *  and the characters of sub as a set */
export function anyOfRange(input: AnyOfInput): {range: string, chars: Set<string>} {
  const val = text(input.val);
  const off = position(input.off) ?? 0;
  const len = position(input.len) ?? val.length - off;
  if (off < 0 || len < 0 || off + len > val.length) {
    throwError("CX_SY_RANGE_OUT_OF_BOUNDS");
  }
  return {range: val.substring(off, off + len), chars: new Set(text(input.sub).split(""))};
}
