import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string, skipVersionCheck = false) {
  return runFiles(abap, [{filename: "zfoobar_conv.prog.abap", contents}], {skipVersionCheck});
}

describe("Running expressions - CONV", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("basic", async () => {
    const code = `
DATA int TYPE i.
int = CONV i( '123' ).
WRITE / int.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("123");
  });

  it("inferred", async () => {
    const code = `
DATA int TYPE i.
int = CONV #( '123' ).
WRITE / int.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("123");
  });

  it("type reference", async () => {
    const code = `
TYPES ty TYPE i.
DATA int TYPE i.
int = CONV ty( '123' ).
WRITE / int.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("123");
  });

  it("inline declaration in FORM", async () => {
    const code = `
FORM run.
  DATA(sdf) = CONV decfloat34( 1 ).
  WRITE / sdf.
ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("invalid float conversion raises", async () => {
    const code = `
DATA value TYPE f.
value = CONV f( 'abc' ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail("expected CX_SY_CONVERSION_NO_NUMBER");
    } catch (e) {
      expect(e.toString()).to.contain("CX_SY_CONVERSION_NO_NUMBER");
    }
  });

  it("partial float conversion raises", async () => {
    const code = `
DATA value TYPE f.
value = CONV f( '12abc' ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail("expected CX_SY_CONVERSION_NO_NUMBER");
    } catch (e) {
      expect(e.toString()).to.contain("CX_SY_CONVERSION_NO_NUMBER");
    }
  });

// todo: LET
// todo: test concat and arithmetics


  it("CONV with LET", async () => {
    const code = `
DATA lv TYPE string.
lv = CONV string( LET a = \`y\` IN a ).
WRITE / lv.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("y");
  });

  it("CONV with LET, two bindings and a conversion", async () => {
    const code = `
DATA lv TYPE i.
lv = CONV i( LET a = \`4\` b = 3 IN a + b ).
WRITE / lv.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("7");
  });

  it("CONV with LET, a field symbol on a table row", async () => {
    const code = `
TYPES ty_t TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA lt TYPE ty_t.
DATA lv TYPE i.
lt = VALUE #( ( 2 ) ( 5 ) ).
lv = CONV i( LET <c> = lt[ 2 ] IN <c> + 1 ).
WRITE / lv.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("6");
  });

  it("CONV with LET, a field symbol and a field, a component of the row", async () => {
    const code = `
TYPES: BEGIN OF ty_s,
         name TYPE string,
         num  TYPE i,
       END OF ty_s.
TYPES ty_t TYPE STANDARD TABLE OF ty_s WITH EMPTY KEY.
DATA lt TYPE ty_t.
DATA lv TYPE string.
lt = VALUE #( ( name = \`a\` num = 1 ) ( name = \`b\` num = 2 ) ).
lv = CONV string( LET <r> = lt[ name = \`b\` ] n = <r>-num * 10 IN |{ <r>-name }{ n }| ).
WRITE / lv.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("b20");
  });

});
