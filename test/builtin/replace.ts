import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}


async function output(code: string): Promise<string> {
  const js = await run(code);
  const f = new AsyncFunction("abap", js);
  await f(abap);
  return abap.console.get();
}

describe("Builtin functions - replace", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("replace 01", async () => {
    const code = `
    DATA result TYPE string.
    result = replace( val = 'hello' sub = 'l' with = 'o' ).
    WRITE result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("heolo");
  });

  it("replace 02", async () => {
    const code = `
    DATA result TYPE string.
    result = replace( val = 'hello' sub = 'l' with = 'o' occ = 0).
    WRITE result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("heooo");
  });

  it("replace 03", async () => {
    const code = "DATA lv_exp TYPE string VALUE 'bar [ [ foo'.\n" +
      "lv_exp = replace( val = lv_exp sub = `[ ` with = '[' occ = 0 ).\n" +
      "WRITE lv_exp.";
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("bar [[foo");
  });

  it("replace 04", async () => {
    const code = `DATA rv_escaped TYPE string VALUE 'foo\\bar'.
    rv_escaped = replace( val = rv_escaped sub = '\\' with = '\\\\' occ = 0 ).
    WRITE rv_escaped.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foo\\\\bar");
  });

  it("replace with regex", async () => {
    const code = `data text type string.
text = replace( val   = to_lower( 'O M G' )
                regex = \`[ .,]\`
                with  = \`\`
                occ   = 0 ).
write text.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("omg");
  });

  it("replace with pcre", async () => {
    const code = `data text type string.
text = replace( val   = to_lower( 'O M G' )
                pcre  = \`[ .,]\`
                with  = \`\`
                occ   = 0 ).
write text.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("omg");
  });

  it("replace with offset, 1", async () => {
    const code = `DATA str TYPE string.
    str = 'abcdefg'.
    str = replace(
      val = str
      off = 2
      len = 1
      with = \`\` ).
    WRITE str.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("abdefg");
  });

  it("replace with offset, 2", async () => {
    const code = `DATA str TYPE string.
    str = 'abcdefg'.
    str = replace(
      val = str
      off = 2
      len = 1
      with = \`qqqq\` ).
    WRITE str.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("abqqqqdefg");
  });

  it("replace(), regex character class 'punct'", async () => {
    const code = `
DATA plain_text TYPE string.
DATA result TYPE string.
plain_text = |H-\\{\\}[...]ello, Wo:,rld!?.();'|.
result = replace( val = plain_text regex = '[[:punct:]]' with = ' ' occ = 0 ).
WRITE result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("Hello World");
  });

  it("newlines", async () => {
    const code = `
  DATA foo TYPE string.
  DATA newl TYPE c LENGTH 2.
  newl = |\\n|.
  foo = 'abc\\ndef\\nbar'.
  WRITE / strlen( foo ).
  foo = replace(
    val = foo
    sub = '\\n'
    with = newl
    occ = 0 ).
  WRITE / strlen( foo ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("13\n11");
  });

  it("more punct", async () => {
    const code = `
    DATA str TYPE string.
    str = '@1%!'.
    str = replace( val   = str
                   regex = '[[:punct:]]'
                   with  = ' '
                   occ   = 0 ).
    WRITE str.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("replace quotes", async () => {
    const code = `
    DATA rv_escaped TYPE string.

    rv_escaped = '"'.

    rv_escaped = replace(
      val = rv_escaped
      sub = '"'
      with = '\\"'
      occ = 0 ).

    ASSERT rv_escaped = '\\"'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("replace newline", async () => {
    const code = `
    DATA rv_escaped TYPE string.

    rv_escaped = |\\n|.

    rv_escaped = replace(
      val = rv_escaped
      sub = |\\n|
      with = '\\n'
      occ = 0 ).

    ASSERT rv_escaped = '\\n'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("replace slash", async () => {
    const code = `
    DATA rv_escaped TYPE string.

    rv_escaped = '\\'.

    rv_escaped = replace(
      val = rv_escaped
      sub = '\\'
      with = '\\\\'
      occ = 0 ).

    ASSERT rv_escaped = '\\\\'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("replace CR", async () => {
    const code = `
    DATA rv_escaped TYPE string.

    rv_escaped = |\\r|.

    rv_escaped = replace(
      val = rv_escaped
      sub = |\\r|
      with = '\\r'
      occ = 0 ).

    ASSERT rv_escaped = '\\r'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("replace slash in CR", async () => {
    const code = `
    DATA rv_escaped TYPE string.

    rv_escaped = |\\r|.

    rv_escaped = replace(
      val = rv_escaped
      sub = |\\\\|
      with = '\\'
      occ = 0 ).

    ASSERT rv_escaped = |\\r|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("sub = star", async () => {
    const code = `
DATA val TYPE string.
DATA result TYPE string.
val = 'h*e*l*l*o'.
result = replace( val = val    sub = '*' with = '_' occ = 0 ).
ASSERT result = 'h_e_l_l_o'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("replace newline with space", async () => {
    const code = `
DATA out TYPE string.
out = replace(
  val = |foo\\nbar|
  sub = |\\n|
  with = \` \` ).
ASSERT out = |foo bar|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("replace newline with space char", async () => {
    const code = `
DATA out TYPE string.
out = replace(
  val = |foo\\nbar|
  sub = |\\n|
  with = ' ' ).
ASSERT out = |foobar|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("char overflow", async () => {
    const code = `
DATA lv_string TYPE string.
DATA lv_char TYPE c LENGTH 5.
lv_char = 'aaaaa'.
lv_char = replace( val  = lv_char
                   sub  = |a|
                   with = |bb|
                   occ  = 0 ).
ASSERT lv_char = 'bbbbb'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("char overflow, into str", async () => {
    const code = `
DATA lv_string TYPE string.
DATA lv_char TYPE c LENGTH 5.
lv_char = 'aaaaa'.
lv_string = replace( val  = lv_char
                     sub  = |a|
                     with = |bb|
                     occ  = 0 ).
ASSERT lv_string = 'bbbbbbbbbb'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("char overflow, sub as char", async () => {
    const code = `
DATA lv_string TYPE string.
DATA lv_char TYPE c LENGTH 5.
DATA lv_sub TYPE c LENGTH 2.
lv_char = 'aaaaa'.
lv_sub = |a|.
lv_string = replace( val  = lv_char
                     sub  = lv_sub
                     with = |bb|
                     occ  = 0 ).
ASSERT lv_string = 'bbbbbbbbbb'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("replace, string vs char", async () => {
    const code = `
DATA lv_string TYPE string.
DATA lv_char TYPE c LENGTH 20.
lv_char = 'lars'.
lv_string = |'{ replace( val  = lv_char
                         sub  = |a|
                         with = |bb|
                         occ  = 0 ) }'|.
ASSERT lv_string = |'lbbrs'|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("replace, field symbols to character", async () => {
    const code = `
DATA lv_string TYPE string.
DATA lv_char TYPE c LENGTH 20.
DATA lv_sub TYPE c LENGTH 2.
DATA lv_with TYPE c LENGTH 3.
FIELD-SYMBOLS <lv_char> TYPE c.
FIELD-SYMBOLS <lv_sub> TYPE c.
FIELD-SYMBOLS <lv_with> TYPE c.
lv_char = 'lars'.
lv_sub = |a|.
lv_with = |bb|.
ASSIGN lv_char TO <lv_char>.
ASSIGN lv_sub TO <lv_sub>.
ASSIGN lv_with TO <lv_with>.
lv_string = |'{ replace( val  = <lv_char>
                         sub  = <lv_sub>
                         with = <lv_with>
                         occ  = 0 ) }'|.
ASSERT lv_string = |'lbbrs'|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("replace, slash dash", async () => {
    const code = `
DATA res TYPE string.
DATA input TYPE string.
input = 'foo-bar-moo'.
res = replace( val = input sub = '-' with = '/' ).
ASSERT res = 'foo/bar-moo'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("off and len from nmin, two digits", async () => {
    const code = `
DATA res TYPE string.
res = replace( val = 'abcdefghijklmnop' off = nmin( val1 = 12 val2 = 30 ) len = nmin( val1 = 2 val2 = 30 ) with = 'XX' ).
ASSERT res = 'abcdefghijklXXop'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  for (const [val, sub, wi, expected] of [
    ["a{b", "{", "\\{", "a\\{b"],
    ["axb", "x", "$&", "a$&b"],
    ["axb", "x", "$$", "a$$b"],
    ["axb", "x", "$1", "a$1b"],
  ]) {
    it(`replace( sub = '${sub}' with = '${wi}' ) inserts the text as it is`, async () => {
      const out = await output(`
WRITE / replace( val = \`${val}\` sub = \`${sub}\` with = \`${wi}\` occ = 0 ).
WRITE / replace( val = \`${val}\` sub = \`${sub}\` with = \`${wi}\` ).`);
      expect(out).to.equal(expected + "\n" + expected);
    });
  }

  it("replace( regex = ... ) still reads $1", async () => {
    const out = await output(`WRITE replace( val = 'abc' regex = '(b)' with = '[$1]' occ = 0 ).`);
    expect(out).to.equal("a[b]c");
  });

  it("replace(), pcre, the replacement reads $0 and a backslash", async () => {
    const code = `
DATA result TYPE string.
result = replace( val = 'a.b' pcre = '([.])' with = '\\\\$1' occ = 0 ).
WRITE / result.
result = replace( val = 'a.b' pcre = '[.]' with = '<$0>' occ = 0 ).
WRITE / result.
result = replace( val = 'a.b' pcre = '[.]' with = '\\$' occ = 0 ).
WRITE / result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("a\\.b\na<.>b\na$b");
  });

  it("replace, occ = 1, the first occurrence", async () => {
    const code = `
    DATA result TYPE string.
    result = replace( val = \`a-b-a\` sub = \`a\` with = \`x\` occ = 1 ).
    WRITE result.`;
    expect(await output(code)).to.equal("x-b-a");
  });

  it("replace, occ = 2, the second occurrence", async () => {
    const code = `
    DATA result TYPE string.
    result = replace( val = \`a-b-a-a\` sub = \`a\` with = \`x\` occ = 2 ).
    WRITE result.`;
    expect(await output(code)).to.equal("a-b-x-a");
  });

  it("replace, occ = -1, the last occurrence", async () => {
    const code = `
    DATA result TYPE string.
    result = replace( val = \`a-b-a-a\` sub = \`a\` with = \`x\` occ = -1 ).
    WRITE result.`;
    expect(await output(code)).to.equal("a-b-a-x");
  });

  it("replace, occ = -2, the second occurrence from the end", async () => {
    const code = `
    DATA result TYPE string.
    result = replace( val = \`a-b-a-a\` sub = \`a\` with = \`x\` occ = -2 ).
    WRITE result.`;
    expect(await output(code)).to.equal("a-b-x-a");
  });

  it("replace, occ beyond the occurrences, the value as it is", async () => {
    const code = `
    DATA result TYPE string.
    result = replace( val = \`a-b-a\` sub = \`a\` with = \`x\` occ = 3 ).
    WRITE result.`;
    expect(await output(code)).to.equal("a-b-a");
  });

  it("replace, occ = 2 with regex and a group", async () => {
    const code = `
    DATA result TYPE string.
    result = replace( val = \`k1=v1;k2=v2\` regex = \`(\\w)(\\d)\` with = \`$2$1\` occ = 2 ).
    WRITE result.`;
    expect(await output(code)).to.equal("k1=1v;k2=v2");
  });

  it("replace, occ = -1 with regex and $0", async () => {
    const code = `
    DATA result TYPE string.
    result = replace( val = \`ab-cd-ef\` regex = \`[a-z]+\` with = \`<$0>\` occ = -1 ).
    WRITE result.`;
    expect(await output(code)).to.equal("ab-cd-<ef>");
  });

  it("replace, occ = 2, the with text is not read as a pattern", async () => {
    const code = `
    DATA result TYPE string.
    result = replace( val = \`a.a.a\` sub = \`.\` with = \`$&\` occ = 2 ).
    WRITE result.`;
    expect(await output(code)).to.equal("a.a$&a");
  });

});
