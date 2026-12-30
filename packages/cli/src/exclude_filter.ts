/** V8 stops optimizing expressions with more than 20 KB of source, keep each combined one below that.
    The bound also keeps the combined expressions far from the engine limits on size and captures. */
const MAX_COMBINED_LENGTH = 16 * 1024;

// a character matching itself, quantifiers and all other syntax characters are left out
const LITERAL = "(?:[\\w \\-/%~#@,:;=!&'\"<>]|\\\\[!-/:-@\\[-`{-~])";
// one level of alternatives, capturing or not
const GROUP = `\\((?:\\?:)?(?:${LITERAL}|\\|)*\\)`;

/** Patterns which can be alternatives of one expression without changing what they match: there are no
    backreferences, named groups, or top level alternatives. They start with literal text, which is
    what makes the combined expression fast. Unbounded quantifiers are only accepted at the very end,
    many alternatives with eg. ".*" in front are slower combined than tested one by one. */
const COMBINABLE = new RegExp(`^${LITERAL}(?:${LITERAL}|\\.|${GROUP})*(?:\\.[*+])?\\$?$`);

function combine(sources: string[], prefix: string, suffix: string): RegExp[] {
  const ret: RegExp[] = [];
  let batch: string[] = [];
  let length = 0;
  const flush = () => {
    if (batch.length > 0) {
      // the alternatives must not be wrapped in groups, that prevents V8 from merging common prefixes
      ret.push(new RegExp(prefix + batch.join("|") + suffix, "i"));
    }
    batch = [];
    length = 0;
  };
  for (const source of sources) {
    if (length + source.length + 1 > MAX_COMBINED_LENGTH) {
      flush();
    }
    batch.push(source);
    length += source.length + 1;
  }
  flush();
  return ret;
}

/** Returns a function telling if a filename matches any of the patterns, case insensitive. The result is
    the same as testing each pattern by itself, and throws for invalid patterns.
    Compile once per configuration, and reuse for all filenames. */
export function compileExcludeFilter(patterns: readonly string[] | null | undefined): (filename: string) => boolean {
  const floating: string[] = [];
  const anchored: string[] = [];
  const individual: RegExp[] = [];

  for (const pattern of patterns ?? []) {
    const regex = new RegExp(pattern, "i");
    // ".*foo" is found in exactly the same filenames as "foo"
    const source = regex.source.replace(/^\.\*\??/, "");
    if (source.length >= MAX_COMBINED_LENGTH) {
      // might be too large for the engine, which is not reported before it is used
      individual.push(regex);
    } else if (COMBINABLE.test(source)) {
      floating.push(source);
    } else if (regex.source.startsWith("^") && COMBINABLE.test(regex.source.substring(1))) {
      anchored.push(regex.source.substring(1));
    } else {
      individual.push(regex);
    }
  }

  const filters = [...combine(floating, "", ""), ...combine(anchored, "^(?:", ")"), ...individual];
  return (filename) => filters.some(filter => filter.test(filename));
}
