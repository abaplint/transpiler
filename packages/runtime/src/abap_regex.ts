import {IRegexOptions} from "./statements/find";
import {throwError} from "./throw_error";

// https://github.com/TooTallNate/pcre-to-regexp/blob/master/src/index.ts
export class ABAPRegExp {
  // the POSIX character classes ABAP takes inside a bracket expression, and what the same
  // characters are in a JavaScript class; print keeps the ASCII range the [^[:print:]] rule
  // below has always answered
  private static readonly POSIX_CLASSES: {[name: string]: string} = {
    "alpha": "a-zA-Z",
    "alnum": "a-zA-Z0-9",
    "upper": "A-Z",
    "lower": "a-z",
    "digit": "0-9",
    "xdigit": "0-9A-Fa-f",
    "space": "\\s",
    "blank": " \\t",
    "cntrl": "\\x00-\\x1F\\x7F",
    "print": "\\x20-\\x7E",
    "graph": "\\x21-\\x7E",
    "punct": "@%\\.\\,\\-\\{\\}\\[\\]\\:\\!\\?\\(\\)\\;\\'",
    "word": "\\w",
  };

  /** every [:name:] inside a bracket expression becomes the JavaScript characters of that
   * class, so [[:alpha:]], [^[:alpha:][:digit:]] and [[:alpha:]_] all work; an unknown name
   * raises CX_SY_REGEX like a system does */
  private static convertPosixClasses(input: string): string {
    let ret = "";
    let inClass = false;
    for (let i = 0; i < input.length; i++) {
      const c = input[i];
      if (c === "\\" && i + 1 < input.length) {
        ret += c + input[i + 1];
        i++;
      } else if (inClass && c === "[" && input[i + 1] === ":") {
        const end = input.indexOf(":]", i + 2);
        const name = end === -1 ? undefined : input.substring(i + 2, end);
        if (name === undefined || /^[a-z]+$/.test(name) === false) {
          ret += c;
          continue;
        }
        const chars = ABAPRegExp.POSIX_CLASSES[name];
        if (chars === undefined) {
          throwError("CX_SY_REGEX");
        }
        ret += chars;
        i = end + 1;
      } else if (inClass) {
        ret += c;
        if (c === "]") {
          inClass = false;
        }
      } else if (c === "[") {
        inClass = true;
        ret += c;
        // a ] right after [ or [^ is a character, not the end of the class
        if (input[i + 1] === "^") {
          ret += "^";
          i++;
        }
        if (input[i + 1] === "]") {
          ret += "]";
          i++;
        }
      } else {
        ret += c;
      }
    }
    return ret;
  }

  // converts from ABAP specific regex to javascript regex
  public static convert(input: string): string {
    let ret = input;

    // https://github.com/micromatch/posix-character-classes#posix-character-classes
    ret = ret.replace(/\[\^\[:print:\]\]/g, "[\\x00-\\x1F\\x7F]");

    ret = ABAPRegExp.convertPosixClasses(ret);

    // https://help.sap.com/doc/abapdocu_750_index_htm/7.50/en-US/abenregex_syntax_specials.htm
    ret = ret.replace(/\\C/g, "[a-zA-Z]");

    ret = ret.replace("[[:space:]]", "\\s");

    return ABAPRegExp.convertAnchors(ret, "\\n*");
  }

  /** The buffer anchors \A, \z and \Z, trailing is what \Z skips before the end, by default
   * what PCRE takes in ABAP: at most one newline, which is \r\n, \r or \n */
  public static convertAnchors(input: string, trailing = "(?:\\r\\n?|\\n)?"): string {
    // note that the "m" flag can be set, so ^ and $ cannot be used
    // https://help.sap.com/doc/abapdocu_750_index_htm/7.50/en-US/abenregex_search.htm
    return input.replace(/\\[\s\S]/g, (m) => {
      switch (m) {
        case "\\A":
          return "(?<![\\s\\S])";
        case "\\z":
          return "(?![\\s\\S])";
        case "\\Z":
          return "(?=" + trailing + "(?![\\s\\S]))";
        default:
          return m;
      }
    });
  }

  /** JavaScript has no possessive quantifiers (a++, a*+, a?+, a{2,}+) and no atomic groups ((?>…)). Both are
   * rewritten with the usual emulation: a lookahead never gives back what it matched, so (?=(X))\N matches X
   * atomically. The inserted capturing groups shift the numbers of the groups after them; back references in
   * the pattern are renumbered, but submatches reported to the caller would be shifted, so this is only used
   * where no submatches are reported. A pattern without these constructs, or one that is not understood,
   * is returned unchanged. */
  public static emulatePossessive(pattern: string): string {
    type Token = {kind: "atom" | "open" | "close" | "quant" | "backref" | "other", text: string,
      capturing?: boolean, atomic?: boolean, possessive?: boolean, open?: number, group?: number};
    const p = pattern;
    const tokens: Token[] = [];
    const openGroups: number[] = [];
    let i = 0;
    while (i < p.length) {
      const c = p[i];
      if (c === "\\") {
        const n = p[i + 1];
        if (n === undefined || n === "Q" || n === "g") {
          return pattern;
        }
        let j = i + 2;
        if (/[1-9]/.test(n)) {
          while (j < p.length && /[0-9]/.test(p[j])) {
            j++;
          }
          tokens.push({kind: "backref", text: p.substring(i, j), group: parseInt(p.substring(i + 1, j), 10)});
          i = j;
          continue;
        }
        if ("pPxk".includes(n) && (p[j] === "{" || p[j] === "<")) {
          const end = p.indexOf(p[j] === "{" ? "}" : ">", j);
          if (end === -1) {
            return pattern;
          }
          j = end + 1;
        }
        tokens.push({kind: "atom", text: p.substring(i, j)});
        i = j;
      } else if (c === "[") {
        let j = i + 1;
        if (p[j] === "^") {
          j++;
        }
        if (p[j] === "]") {
          j++;
        }
        while (j < p.length && p[j] !== "]") {
          if (p[j] === "\\") {
            j += 2;
          } else if (p[j] === "[" && p[j + 1] === ":" && p.indexOf(":]", j + 2) !== -1) {
            j = p.indexOf(":]", j + 2) + 2;
          } else {
            j++;
          }
        }
        if (j >= p.length) {
          return pattern;
        }
        tokens.push({kind: "atom", text: p.substring(i, j + 1)});
        i = j + 1;
      } else if (c === "(") {
        let j = i + 1;
        let capturing = true;
        let atomic = false;
        if (p[j] === "?") {
          capturing = false;
          if (p[j + 1] === ">") {
            atomic = true;
            j += 2;
          } else if (p[j + 1] === ":" || p[j + 1] === "=" || p[j + 1] === "!") {
            j += 2;
          } else if (p[j + 1] === "<" && (p[j + 2] === "=" || p[j + 2] === "!")) {
            j += 3;
          } else if (p[j + 1] === "<" && /[A-Za-z_]/.test(p[j + 2] ?? "") && p.indexOf(">", j) !== -1) {
            capturing = true;
            j = p.indexOf(">", j) + 1;
          } else {
            return pattern; // inline options, conditionals, comments, ...
          }
        } else if (p[j] === "*") {
          return pattern; // backtracking control verbs
        }
        openGroups.push(tokens.length);
        tokens.push({kind: "open", text: p.substring(i, j), capturing, atomic});
        i = j;
      } else if (c === ")") {
        const open = openGroups.pop();
        if (open === undefined) {
          return pattern;
        }
        tokens.push({kind: "close", text: ")", open});
        i++;
      } else if (c === "*" || c === "+" || c === "?" || (c === "{" && /^\{\d+(,\d*)?\}/.test(p.substring(i)))) {
        const end = c === "{" ? p.indexOf("}", i) + 1 : i + 1;
        const previous = tokens[tokens.length - 1];
        if (previous === undefined || ["open", "quant", "other"].includes(previous.kind)) {
          return pattern;
        }
        const possessive = p[end] === "+";
        const lazy = p[end] === "?";
        tokens.push({kind: "quant", text: p.substring(i, lazy ? end + 1 : end), possessive});
        i = possessive || lazy ? end + 1 : end;
      } else if (c === "|" || c === "^" || c === "$") {
        tokens.push({kind: "other", text: c});
        i++;
      } else {
        tokens.push({kind: "atom", text: c});
        i++;
      }
    }
    if (openGroups.length > 0 || tokens.some(t => t.possessive === true || t.atomic === true) === false) {
      return pattern;
    }

    // a possessive quantifier makes the atom before it atomic, together with the quantifier
    const wrapStarts = new Set<number>();
    for (let t = 0; t < tokens.length; t++) {
      if (tokens[t].possessive === true) {
        const previous = tokens[t - 1];
        wrapStarts.add(previous.kind === "close" ? previous.open! : t - 1);
      }
    }

    const groupNumbers = new Map<number, number>(); // original group number -> number in the result
    const atomicNumbers = new Map<number, number>(); // token index of the opening "(?>" -> inserted group
    const wrapNumbers: number[] = []; // inserted groups of possessive quantifiers, innermost last
    let original = 0;
    let count = 0;
    const out: (string | Token)[] = [];
    for (let t = 0; t < tokens.length; t++) {
      const token = tokens[t];
      if (wrapStarts.has(t)) {
        wrapNumbers.push(++count);
        out.push("(?=(");
      }
      if (token.kind === "open" && token.atomic === true) {
        atomicNumbers.set(t, ++count);
        out.push("(?=(");
      } else if (token.kind === "open") {
        if (token.capturing === true) {
          groupNumbers.set(++original, ++count);
        }
        out.push(token.text);
      } else if (token.kind === "close" && tokens[token.open!].atomic === true) {
        out.push("))(?:\\" + atomicNumbers.get(token.open!) + ")");
      } else if (token.kind === "backref") {
        out.push(token);
      } else {
        out.push(token.text);
      }
      if (token.possessive === true) {
        out.push("))(?:\\" + wrapNumbers.pop() + ")");
      }
    }

    let ret = "";
    for (const o of out) {
      if (typeof o === "string") {
        ret += o;
      } else {
        const renumbered = groupNumbers.get(o.group!);
        if (renumbered === undefined) {
          return pattern;
        }
        ret += "\\" + renumbered;
      }
    }
    return ret;
  }

  /** A JavaScript regular expression for an ABAP pattern; Unicode properties like \p{L} need the u flag */
  public static create(pattern: string, flags: string): RegExp {
    return new RegExp(pattern, /\\[pP]\{/.test(pattern) ? flags + "u" : flags);
  }

  /** The replacement text of a regex replacement in JavaScript notation: $0 and $& are the match, $1 to $9
   * a submatch, a backslash takes the next character literally, and any other $ is a dollar sign */
  public static convertReplacement(input: string): string {
    let ret = "";
    for (let i = 0; i < input.length; i++) {
      const c = input[i];
      const next = input[i + 1];
      if (c === "\\" && next !== undefined) {
        ret += next === "$" ? "$$" : next;
        i++;
      } else if (c === "$" && (next === "0" || next === "&")) {
        ret += "$&";
        i++;
      } else if (c === "$" && next !== undefined && "123456789`'".includes(next)) {
        ret += c + next;
        i++;
      } else if (c === "$" && next === "{" && /^\{\d+\}/.test(input.substring(i + 1))) {
        const digits = /^\{(\d+)\}/.exec(input.substring(i + 1))![1];
        ret += digits === "0" ? "$&" : "$" + digits;
        i += digits.length + 2;
      } else if (c === "$") {
        ret += "$$";
      } else {
        ret += c;
      }
    }
    return ret;
  }

  /** Extended mode: white space outside a character class is ignored and # starts a comment to the end of the line */
  public static removeExtended(pattern: string): string {
    let ret = "";
    let inClass = false;
    for (let i = 0; i < pattern.length; i++) {
      const c = pattern[i];
      if (c === "\\" && i + 1 < pattern.length) {
        ret += c + pattern[i + 1];
        i++;
      } else if (inClass) {
        ret += c;
        if (c === "]") {
          inClass = false;
        }
      } else if (c === "[") {
        inClass = true;
        ret += c;
        // a ] right after [ or [^ is a character, not the end of the class
        if (pattern[i + 1] === "^") {
          ret += "^";
          i++;
        }
        if (pattern[i + 1] === "]") {
          ret += "]";
          i++;
        }
      } else if (c === "#") {
        while (i + 1 < pattern.length && pattern[i + 1] !== "\n") {
          i++;
        }
      } else if (/\s/.test(c) === false) {
        ret += c;
      }
    }
    return ret;
  }

  public static escapeRegExp(text: string) {
    return text.replace(/[-[\]{}()*+?.,\\^$|#]/g, "\\$&");
  }

  public static getRegex(options: IRegexOptions): RegExp {
    if (options.regex) {
      if (typeof options.regex === "string") {
        if (options.regex === "") {
          throw new Error("FIND, runtime, no input, regex empty");
        }
      } else if (options.regex.get() === "") {
        throw new Error("FIND, runtime, no input, regex empty");
      }
    }

    let ignoreCase = options.ignoringCase === true ? "i" : "";
    let multiLine = "m";
    let dotAll = "";
    let extended = false;
    const allOccurrences = options.all === true ? "g" : "";

    let r = options.regex!;
    if (r === undefined) {
      r = options.pcre!;
    }
    if (typeof r !== "string") {
      r = r.get();
    }

    // identified by its ABAP name, the name of the JavaScript class does not survive minification
    const internalName: string | undefined = (r as any).constructor?.INTERNAL_NAME;
    if (typeof internalName === "string" && internalName.split("-").pop() === "CL_ABAP_REGEX") {
      const obj = r;
      // TODO: tackle the "mv_" variables properly, this is a workaround
      // @ts-ignore
      r = obj.mv_pattern.get() as string;
      // @ts-ignore
      if (obj.mv_ignore_case.get() === "X") {
        ignoreCase = 'i';
      }
      // a regex from create_pcre( ) carries its options: the anchors match at line breaks only with
      // enable_multiline, the dot matches a line break only with dot_all, and extended is the default
      // @ts-ignore
      if (obj.mv_pcre?.get() === "X") {
        // @ts-ignore
        multiLine = obj.mv_multiline?.get() === "X" ? "m" : "";
        // @ts-ignore
        dotAll = obj.mv_dot_all?.get() === "X" ? "s" : "";
        // @ts-ignore
        extended = obj.mv_extended?.get() === "X";
      }
    } else if (typeof r !== "string") {
      throw new Error("getRegex(), unexpected input");
    }

    r = ABAPRegExp.convert(r);
    if (extended === true) {
      r = ABAPRegExp.removeExtended(r);
    }

    if (r.length === 0 && options.all === true) {
      throw new Error("getRegex(), zero length input");
    }

    return ABAPRegExp.create(r, multiLine + dotAll + ignoreCase + allOccurrences);
  }
}
