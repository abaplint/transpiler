import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {String} from "../types/string";
import {ABAPRegExp} from "../abap_regex";
import {Character, FieldSymbol} from "../types";
import {position} from "./_position";

export interface IReplaceInput {
  val: string | ICharacter | FieldSymbol,
  sub?: string | ICharacter | FieldSymbol,
  with?: string | ICharacter | FieldSymbol,
  regex?: string | ICharacter | FieldSymbol,
  pcre?: string | ICharacter | FieldSymbol,
  off?: INumeric,
  len?: INumeric,
  occ?: INumeric,
}

function dereference(input: string | ICharacter | FieldSymbol | undefined): string | ICharacter | undefined {
  if (input instanceof FieldSymbol) {
    const pointer = input.getPointer() as ICharacter | undefined;
    if (pointer === undefined) {
      throw new Error("GETWA_NOT_ASSIGNED");
    }
    return pointer;
  }
  return input;
}

/** with sub the text is inserted as it is, a replacer function is never read as a pattern;
 *  with regex or pcre $1, $& and the like refer to the match, and a backslash takes the next
 *  character literally */
function substitute(val: string, search: RegExp, wi: string, literal: boolean): string {
  return literal ? val.replace(search, () => wi) : val.replace(search, ABAPRegExp.convertReplacement(wi));
}

/** the replacement of one match, a JavaScript replacement pattern with $$, $&, $n, $` and $',
 *  args are the arguments String.prototype.replace gives a replacer function */
function expand(template: string, args: any[]): string {
  const hasNamedGroups = typeof args[args.length - 1] === "object";
  const whole: string = args[args.length - (hasNamedGroups ? 2 : 1)];
  const offset: number = args[args.length - (hasNamedGroups ? 3 : 2)];
  const match: string = args[0];
  const groups: (string | undefined)[] = args.slice(1, args.length - (hasNamedGroups ? 3 : 2));
  return template.replace(/\$(\$|&|`|'|\d{1,2})/g, (all: string, token: string) => {
    if (token === "$") {
      return "$";
    } else if (token === "&") {
      return match;
    } else if (token === "`") {
      return whole.substring(0, offset);
    } else if (token === "'") {
      return whole.substring(offset + match.length);
    }
    const group = parseInt(token, 10);
    if (group >= 1 && group <= groups.length) {
      return groups[group - 1] ?? "";
    }
    return all;
  });
}

export function replace(input: IReplaceInput) {
  const source = dereference(input.val)!;
  const withSource = dereference(input.with);
  const subSource = dereference(input.sub);
  const regexInput = dereference(input.pcre || input.regex);

  let val: string | undefined;
  if (typeof source === "string") {
    val = source;
  } else if (source instanceof Character) {
    val = source.getTrimEnd();
  } else {
    val = source.get();
  }

  let wi: string | undefined = undefined;
  if (typeof withSource === "string") {
    wi = withSource;
  } else if (withSource instanceof Character) {
    wi = withSource.getTrimEnd();
  } else if (withSource) {
    wi = withSource.get();
  }

  let sub: string | RegExp | undefined = undefined;
  if (typeof subSource === "string") {
    sub = subSource;
  } else if (subSource instanceof Character) {
    sub = subSource.getTrimEnd();
  } else if (subSource) {
    sub = subSource.get();
  }
  if (sub !== undefined) {
    sub = ABAPRegExp.escapeRegExp(sub);
  }

  if (typeof regexInput === "string") {
    sub = ABAPRegExp.create(ABAPRegExp.convert(regexInput), "g");
  } else if (regexInput) {
    sub = ABAPRegExp.create(ABAPRegExp.convert(regexInput.get()), "g");
  }

  const offset = position(input.off);
  const length = position(input.len);

  if (offset !== undefined && length !== undefined && typeof source === "string") {
    val = val.substring(0, offset) + wi + val.substring(offset + length);
  } else if (offset !== undefined && length !== undefined && !(typeof source === "string")) {
    val = source.getOffset({offset: 0, length: offset}).get() +
          wi +
          source.getOffset({offset: offset + length}).get();
  } else if (input.occ === undefined && sub && wi !== undefined) {
    if (typeof sub === "string") {
      sub = new RegExp(sub);
    }
    val = substitute(val, sub, wi, regexInput === undefined);
  } else if (input.occ && position(input.occ) === 0 && sub && wi !== undefined) {
    if (typeof sub === "string") {
      sub = new RegExp(sub, "g");
    }
    val = substitute(val, sub, wi, regexInput === undefined);
  } else if (input.occ && sub && wi !== undefined) {
    // occ > 0 is the occ-th occurrence, occ < 0 counted from the end, no such occurrence leaves the value as it is
    const occ = position(input.occ)!;
    const search = typeof sub === "string" ? new RegExp(sub, "g") : new RegExp(sub.source, sub.flags.includes("g") ? sub.flags : sub.flags + "g");
    const count = Array.from(val.matchAll(search)).length;
    const target = occ > 0 ? occ - 1 : count + occ;
    if (target >= 0 && target < count) {
      const template = regexInput === undefined ? undefined : ABAPRegExp.convertReplacement(wi);
      let index = 0;
      val = val.replace(search, (...args: any[]) => {
        const match: string = args[0];
        if (index++ !== target) {
          return match;
        }
        return template === undefined ? wi! : expand(template, args);
      });
    }
  }

  return new String().set(val);
}
