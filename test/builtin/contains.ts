// import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Builtin functions - contains", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("basic, true", async () => {
    const code = `
    DATA val TYPE abap_bool.
    val = boolc( contains( val = '12' regex = '\\d' ) ).
    ASSERT val = abap_true.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("basic, false", async () => {
    const code = `
    DATA val TYPE abap_bool.
    val = boolc( contains( val = 'ab' regex = '\\d' ) ).
    ASSERT val = abap_false.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("basic, AND", async () => {
    const code = `
DATA val TYPE abap_bool.
val = boolc( abap_true = abap_true AND contains( val = 'ab' regex = '\\d' ) ).
ASSERT val = abap_false.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("sub, start, end", async () => {
    const code = `
DATA lv_bool TYPE abap_bool.

lv_bool = boolc( contains( val = 'axaxa' sub = 'x' ) ).
ASSERT lv_bool = abap_true.
lv_bool = boolc( contains( val = 'axaxa' sub = 'b' ) ).
ASSERT lv_bool = abap_false.

lv_bool = boolc( contains( val = 'axaxa' start = 'a' ) ).
ASSERT lv_bool = abap_true.
lv_bool = boolc( contains( val = 'axaxa' start = 'b' ) ).
ASSERT lv_bool = abap_false.

lv_bool = boolc( contains( val = 'axaxa' end = 'a' ) ).
ASSERT lv_bool = abap_true.
lv_bool = boolc( contains( val = 'axaxa' end = 'b' ) ).
ASSERT lv_bool = abap_false.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, true", async () => {
    const code = `
    DATA val TYPE abap_bool.
    val = boolc( contains( val = 'abcdef' pcre = '^abc' ) ).
    ASSERT val = abap_true.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, false", async () => {
    const code = `
    DATA val TYPE abap_bool.
    val = boolc( contains( val = 'xabc' pcre = '^abc' ) ).
    ASSERT val = abap_false.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, lookahead", async () => {
    const code = `
    ASSERT contains( val = 'foobar' pcre = 'foo(?=bar)' ).
    ASSERT NOT contains( val = 'foobaz' pcre = 'foo(?=bar)' ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, unicode property", async () => {
    const code = `
    ASSERT contains( val = 'abC' pcre = '\\p{Lu}' ).
    ASSERT NOT contains( val = 'abc' pcre = '\\p{Lu}' ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, occ", async () => {
    const code = `
    ASSERT contains( val = 'a1b2' pcre = '\\d' occ = 2 ).
    ASSERT NOT contains( val = 'a1b2' pcre = '\\d' occ = 3 ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, case insensitive", async () => {
    const code = `
    ASSERT contains( val = 'ABC' pcre = 'abc' case = abap_false ).
    ASSERT NOT contains( val = 'ABC' pcre = 'abc' ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, anchors \\A and \\z", async () => {
    const code = `
    ASSERT contains( val = \`12\` pcre = \`\\A[0-9]+\\z\` ).
    ASSERT NOT contains( val = \`a12\` pcre = \`\\A[0-9]+\` ).
    ASSERT NOT contains( val = \`12a\` pcre = \`[0-9]+\\z\` ).
    ASSERT NOT contains( val = |12\\n| pcre = \`[0-9]+\\z\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, anchor \\Z takes one newline at the end", async () => {
    const code = `
    ASSERT contains( val = \`12\` pcre = \`[0-9]+\\Z\` ).
    ASSERT contains( val = |12\\n| pcre = \`[0-9]+\\Z\` ).
    ASSERT NOT contains( val = |12\\n\\n| pcre = \`[0-9]+\\Z\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, escaped backslash before A", async () => {
    const code = `
    ASSERT contains( val = \`x\\A1\` pcre = \`\\\\A1\` ).
    ASSERT NOT contains( val = \`1\` pcre = \`\\\\A1\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, anchor after an escaped backslash", async () => {
    const code = `
    ASSERT contains( val = \`x\\\` pcre = \`\\\\\\z\` ).
    ASSERT NOT contains( val = \`\\x\` pcre = \`\\\\\\z\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, anchors case insensitive", async () => {
    const code = `
    ASSERT contains( val = \`ABC\` pcre = \`\\Aabc\\z\` case = abap_false ).
    ASSERT NOT contains( val = \`ABC\` pcre = \`\\Aabc\\z\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("pcre, anchor \\Z takes a carriage return as newline", async () => {
    const code = `
    ASSERT contains( val = |12\\r| pcre = \`2\\Z\` ).
    ASSERT contains( val = |12\\r\\n| pcre = \`2\\Z\` ).
    ASSERT contains( val = |12\\r\\n| pcre = \`2\\r\\Z\` ).
    ASSERT NOT contains( val = |12\\n\\r| pcre = \`2\\Z\` ).
    ASSERT NOT contains( val = |12\\r\\n| pcre = \`2\\z\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

});
