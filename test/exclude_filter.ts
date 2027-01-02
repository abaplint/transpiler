import {expect} from "chai";
import {mkdirSync, mkdtempSync, rmSync, writeFileSync} from "fs";
import {tmpdir} from "os";
import * as path from "path";
import {compileExcludeFilter} from "../packages/cli/src/exclude_filter";
import {FileOperations} from "../packages/cli/src/file_operations";
import {loadLibraries} from "../packages/cli/src/libraries";

/** the original implementation, each pattern tested by itself */
function reference(files: string[], exclude?: string[], input?: string[]): string[] {
  const inputFilters = (input ?? []).map(pattern => new RegExp(pattern, "i"));
  const excludeFilters = (exclude ?? []).map(pattern => new RegExp(pattern, "i"));
  return files.filter(f => (inputFilters.length === 0 || inputFilters.some(a => a.test(f)))
    && excludeFilters.some(a => a.test(f)) === false);
}

const NAMES = [
  "zcl_foo.clas.abap", "zcl_foo.clas.xml", "zcl_foobar.clas.abap", "ZCL_UPPER.clas.abap", "zcl_fooxclas.prog.abap",
  "zcl_foo.clas.testclasses.abap", "zaa.prog.abap", "zabab.prog.abap", "zif_bar.intf.abap", "z1.tabl.xml",
  "#foo#cl_bar.clas.abap", "zk(1).prog.abap", "zæøå.prog.abap", "package.devc.xml", "zlast.prog.abap",
];
const FILES = NAMES.flatMap(n => ["C:/work/src/" + n, "/home/user/src/sub/" + n]).concat(["", "zcl_foo.clas.abap", "a\nzcl_foo\nb", "/x/\u212a.abap"]);

const LISTS: {[name: string]: string[]} = {
  "empty list": [],
  "empty pattern": [""],
  "empty pattern among others": ["nomatch", "", "zcl_foo\\."],
  "escaped dots": ["zcl_foo\\.clas\\.", "zif_bar\\.intf\\.abap"],
  "unescaped dots": ["zcl_foo.clas."],
  "mixed case": ["ZCL_FOO\\.", "zcl_upper\\."],
  "overlapping prefixes": ["/zcl_foo", "/zcl_foobar", "/zcl_foo\\.clas", "/zcl_f"],
  "anchors": ["^c:/work/src/zcl_foo\\.", "^zcl_foo", "^/home/.*xml$", "\\.xml$", "^$"],
  "anchor applies to its own pattern only": ["^/home/user/src/sub/zaa", "zif_bar", "^zlast"],
  "top level alternation": ["^/home/user/src/sub/zaa|zif_bar", "zlast|nomatch$", "a|"],
  "grouped alternation": ["zcl_foo\\.(clas|prog)\\.(abap|xml)$", "zif_(?:foo|bar)\\."],
  "captures and backreferences": ["zcl_(foo)\\.", "z(a)\\1\\.", "z(ab)\\1\\."],
  "octal escape, not a backreference": ["(zif_bar)", "z\\61\\.", "z\\1"],
  "duplicate named groups": ["z(?<n>a)\\k<n>\\.", "z(?<n>ab)\\k<n>\\."],
  "\\k is literal without named groups": ["\\k<n>", "(?<n>zlast)", "z\\k"],
  "lookaround": ["zcl_foo(?!bar)", "(?<=sub/)zaa"],
  "leading and trailing wildcards": [".*/zcl_foo\\..*", ".*?zaa.*$", "zif_bar.+", ".*", "z1.*xml"],
  "leading wildcard and newline": [".*b$", "zcl_foo.*$", "^zcl_foo"],
  "quantifiers": ["zcl_fo+\\.", "zcl_x*foo", "zcl_foo?b", "z(ab)+\\.", "zc{1}l", "zcl_foo{"],
  "classes and escapes": ["z[ai]", "z\\d\\.", "\\bzaa\\b", "z\\(1\\)", "zk\\(1\\)", "\\/zlast\\.", "\\#foo\\#cl", "\\x7a1", "]"],
  "non ascii": ["zæøå", "ZÆØÅ", "k\\.abap", "\u212a"],
};

describe("Exclude filter, same result as testing each pattern", () => {
  for (const [name, patterns] of Object.entries(LISTS)) {
    it(name, () => {
      // together, and each by itself so one pattern does not hide another
      for (const list of [patterns, [...patterns].reverse(), ...patterns.map(p => [p])]) {
        const excluded = compileExcludeFilter(list);
        expect(FILES.filter(f => !excluded(f)), JSON.stringify(list)).to.deep.equal(reference(FILES, list));
      }
    });
  }

  it("missing list excludes nothing", () => {
    expect(compileExcludeFilter(undefined)("foo")).to.equal(false);
    expect(compileExcludeFilter(null)("foo")).to.equal(false);
  });

  it("random lists built from regex fragments", () => {
    const fragments = ["zcl_", "foo", "a", "b", "\\.", ".", "clas", "^", "$", "|", "(", ")", "(?:", "(a)", "\\1", ".*", "/", "+", "?",
      "(?<n>a)", "\\k<n>", "[ab]", "abap", "\\", "{", "}", "]", "sub/", "FOO", " ", "\\/", "_", "é", "\\b", "(?=z)", "(foo|bar)", "*"];
    let seed = 1;
    const random = (max: number) => {
      seed = (seed * 48271) % 2147483647;
      return seed % max;
    };
    let valid = 0;
    for (let i = 0; i < 5000; i++) {
      const list: string[] = [];
      for (let j = 0; j < 1 + random(5); j++) {
        const pattern = Array.from({length: 1 + random(5)}, () => fragments[random(fragments.length)]).join("");
        try {
          new RegExp(pattern, "i");
          list.push(pattern);
        } catch {
          expect(() => compileExcludeFilter([pattern]), pattern).to.throw(SyntaxError);
        }
      }
      valid += list.length;
      const excluded = compileExcludeFilter(list);
      expect(FILES.filter(f => !excluded(f)), JSON.stringify(list)).to.deep.equal(reference(FILES, list));
    }
    expect(valid).to.be.greaterThan(5000);
  });

  it("large lists spanning several combined expressions", () => {
    const patterns = Array.from({length: 3000}, (_, i) => `/zcl_generated_${i}\\.(clas|prog)\\.`);
    const files = Array.from({length: 400}, (_, i) => `/src/${i % 3 === 0 ? "ZCL" : "zcl"}_generated_${i * 10}.${i % 2 ? "clas" : "intf"}.æ`);
    for (const list of [patterns, patterns.map(p => "^/src" + p)]) {
      const excluded = compileExcludeFilter(list);
      expect(files.filter(f => !excluded(f))).to.deep.equal(reference(files, list));
    }
  });

  it("a pattern too large for the engine fails when it is reached, as by itself", () => {
    const large = "x".repeat(40000);
    expect(() => reference(["/zaa"], [large])).to.throw(SyntaxError);
    expect(() => compileExcludeFilter([large, "zbb"])("/zaa")).to.throw(SyntaxError);
    expect(compileExcludeFilter(["z[a]a", large])("/zaa")).to.equal(true);
  });

  it("more captures than one expression can have", () => {
    const patterns = ["x".repeat(16000), "zaa" + "()".repeat(1000), ...Array.from({length: 40000}, (_, i) => `(q)${i}b`),
      ...Array.from({length: 40000}, (_, i) => `q()${i}q`), "zlast"];
    const excluded = compileExcludeFilter(patterns);
    for (const file of ["/zaa.prog.abap", "/zlæst", "/zlast.prog.abap", "/q19999q"]) {
      expect(excluded(file), file).to.equal(reference([file], patterns).length === 0);
    }
  });

  it("an invalid pattern gives the same error as by itself", () => {
    for (const invalid of ["(", "[", "*", "a)", "\\", "(?<n>a)(?<n>b)"]) {
      let message = "";
      try {
        new RegExp(invalid, "i");
      } catch (error) {
        message = error.message;
      }
      expect(message).to.not.equal("");
      expect(() => compileExcludeFilter(["zcl_foo", invalid, "b"]), invalid).to.throw(SyntaxError, message);
    }
    // valid when joined, but not one by one
    expect(() => compileExcludeFilter(["(a", "b)"])).to.throw(SyntaxError);
  });
});

describe("Exclude filter, loading files", () => {
  let folder = "";
  let log: typeof console.log;
  const output: string[] = [];

  before(() => {
    folder = mkdtempSync(path.join(tmpdir(), "abaplint-exclude-"));
    for (const sub of ["one", "two"]) {
      mkdirSync(path.join(folder, sub, "src", "nested"), {recursive: true});
      for (const name of NAMES) {
        writeFileSync(path.join(folder, sub, "src", name), sub);
        writeFileSync(path.join(folder, sub, "src", "nested", name), sub);
      }
    }
  });

  beforeEach(() => {
    output.length = 0;
    log = console.log;
    console.log = (message: string) => output.push(message);
  });

  afterEach(() => {
    console.log = log;
  });

  after(() => {
    rmSync(folder, {recursive: true, force: true});
  });

  const loaded = (files: {filename: string, relative?: string}[]) => files.map(f => f.relative + "|" + f.filename);
  const expected = (files: string[]) => files.map(f => path.relative(folder, path.dirname(f)) + "|" + path.basename(f));

  it("ordered file list and counts, with and without input filter", async () => {
    // the second folder is listed first, and one folder twice
    const folders = ["two", "one", "two"].map(f => path.join(folder, f));
    const all = folders.flatMap(f => FileOperations.globSync(f + "/**"));
    expect(all.length).to.equal(NAMES.length * 6);
    for (const input_filter of [undefined, [], ["zcl_foo", "\\.xml$"]]) {
      for (const exclude_filter of [undefined, ...Object.values(LISTS), ["/one/src/nested/", "/two/src/zcl_foo\\."]]) {
        output.length = 0;
        const files = await FileOperations.loadFiles({
          input_folder: folders, input_filter, exclude_filter, output_folder: folder, options: {}});
        const wanted = reference(all, exclude_filter, input_filter);
        expect(loaded(files), JSON.stringify(exclude_filter)).to.deep.equal(expected(wanted));
        expect(output).to.deep.equal([
          wanted.length + " files added from source", (all.length - wanted.length) + " files skipped in source"]);
      }
    }
  });

  it("library exclude_filter", async () => {
    // library folders are relative to the current directory
    const lib = path.relative(process.cwd(), path.join(folder, "one"));
    const all = FileOperations.globSync(lib + "/src/**").filter(f => !f.endsWith(".clas.testclasses.abap"));
    for (const exclude_filter of [undefined, ...Object.values(LISTS)]) {
      const [result] = await loadLibraries({input_folder: "", output_folder: folder, options: {}, libs: [{folder: lib, exclude_filter}]});
      expect(loaded(result.files), JSON.stringify(exclude_filter)).to.deep.equal(expected(reference(all, exclude_filter)));
    }
  });
});
