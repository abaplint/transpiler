import {ICharacter} from "../types/_character";
import {String} from "../types/string";
import {ISubstringSearchInput, substringLength, substringOccurrence} from "./_substring_occurrence";

/** The text up to the occurrence occ of sub or regex, the occurrence included, the len characters that end with it */
export function substring_to(input: ISubstringSearchInput): ICharacter {
  const found = substringOccurrence(input);
  if (found === undefined) {
    return new String().set("");
  }
  const end = found.offset + found.length;
  const len = substringLength(input.len, end);
  return new String().set(found.val.substring(len === undefined ? 0 : end - len, end));
}
