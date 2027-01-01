import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Builtin functions - matches", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("matches 01", async () => {
    const code = `
    DATA lv_bool TYPE abap_bool.
    lv_bool = boolc( matches( val = 'moo' regex = 'moo' ) ).
    ASSERT lv_bool = abap_true.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("matches 02", async () => {
    const code = `
    DATA lv_bool TYPE abap_bool.
    lv_bool = boolc( matches( val = 'moo' regex = 'o' ) ).
    ASSERT lv_bool = abap_false.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("matches pcre", async () => {
    const code = `
    DATA val TYPE abap_bool.
    val = boolc( matches( val = 'hello' pcre = 'hello' ) ).
    ASSERT val = abap_true.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("matches in IF", async () => {
    const code = `
IF matches( val = '123' regex = '123' ).
  WRITE / 'yes'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`yes`);
  });

  it("matches in IF, NOT", async () => {
    const code = `
IF NOT matches( val = '123' regex = '321' ).
  WRITE / 'yes'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`yes`);
  });

  it("matches(), Unicode property and the whole text", async () => {
    const code = `
IF matches( val = '8' pcre = '\\p{N}' ) = abap_true.
  WRITE / 'digit'.
ENDIF.
IF matches( val = 'ab' pcre = 'a|b' ) = abap_false.
  WRITE / 'not whole'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("digit\nnot whole");
  });

  it("matches(), possessive quantifiers", async () => {
    const code = `
IF matches( val = 'abbc' pcre = 'ab++c' ).
  WRITE / 'abbc'.
ENDIF.
IF NOT matches( val = 'ac' pcre = 'ab++c' ).
  WRITE / 'not ac'.
ENDIF.
IF NOT matches( val = 'aaa' pcre = 'a++a' ).
  WRITE / 'gives nothing back'.
ENDIF.
IF NOT matches( val = 'a' pcre = 'a?+a' ).
  WRITE / 'optional'.
ENDIF.
IF matches( val = 'aab' pcre = 'a{2}+b' ) AND NOT matches( val = 'aaa' pcre = 'a{1,}+a' ).
  WRITE / 'intervals'.
ENDIF.
IF NOT matches( val = 'ababab' pcre = '(ab)++ab' ).
  WRITE / 'group'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("abbc\nnot ac\ngives nothing back\noptional\nintervals\ngroup");
  });

  it("matches(), atomic groups", async () => {
    const code = `
IF NOT matches( val = 'aaa' pcre = '(?>a+)a' ).
  WRITE / 'atomic'.
ENDIF.
IF matches( val = 'aab' pcre = '(?>a+)b' ).
  WRITE / 'aab'.
ENDIF.
IF NOT matches( val = 'abc' pcre = '(?>a|ab)c' ).
  WRITE / 'first alternative'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("atomic\naab\nfirst alternative");
  });

  it("matches(), back references after a possessive quantifier", async () => {
    const code = `
IF matches( val = 'xxyy' pcre = 'x*+(y)\\1' ).
  WRITE / 'renumbered'.
ENDIF.
IF NOT matches( val = 'xxyz' pcre = 'x*+(y)\\1' ).
  WRITE / 'still compared'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("renumbered\nstill compared");
  });

  it("pcre, anchors \\A and \\z", async () => {
    const code = `
    ASSERT matches( val = \`12\` pcre = \`\\A[0-9]+\\z\` ).
    ASSERT NOT matches( val = \`1a\` pcre = \`\\A[0-9]+\\z\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, anchor \\Z", async () => {
    const code = `
    ASSERT matches( val = \`12\` pcre = \`\\A[0-9]+\\Z\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, anchor \\Z does not consume the newline", async () => {
    const code = `
    ASSERT matches( val = |12\\n| pcre = \`[0-9]+\\Z\\n\` ).
    ASSERT NOT matches( val = |12\\n| pcre = \`[0-9]+\\Z\` ).
    ASSERT NOT matches( val = |12\\n\\n| pcre = \`[0-9]+\\Z\\n\\n\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, escaped backslash before A and z", async () => {
    const code = `
    ASSERT matches( val = \`\\A1\\z\` pcre = \`\\\\A1\\\\z\` ).
    ASSERT NOT matches( val = \`1\` pcre = \`\\\\A1\\\\z\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, anchors with possessive quantifier and back reference", async () => {
    const code = `
    ASSERT matches( val = \`aabb\` pcre = \`\\Aa++(b)\\1\\z\` ).
    ASSERT NOT matches( val = \`aabc\` pcre = \`\\Aa++(b)\\1\\z\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, anchors with Unicode property", async () => {
    const code = `
    ASSERT matches( val = \`AB\` pcre = \`\\A\\p{Lu}+\\z\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, anchor \\Z does not consume carriage return and newline", async () => {
    const code = `
    ASSERT matches( val = |12\\r\\n| pcre = \`12\\Z\\r\\n\` ).
    ASSERT NOT matches( val = |12\\r\\n| pcre = \`12\\Z\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

});
