import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Running statements - DESCRIBE", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("OUTPUT-LENGTH is the display width, separate from the byte length", async () => {
    const code = `
    DATA num TYPE i.
    DATA raw TYPE x LENGTH 4.
    DATA bytes TYPE i.
    DATA width TYPE i.
    DATA kind TYPE c.
    FIELD-SYMBOLS <field> TYPE any.
    ASSIGN num TO <field>.
    DESCRIBE FIELD <field> TYPE kind OUTPUT-LENGTH width LENGTH bytes IN BYTE MODE.
    ASSERT kind = 'I'.
    ASSERT width = 11.
    ASSERT bytes = 4.
    DESCRIBE FIELD raw LENGTH bytes IN BYTE MODE OUTPUT-LENGTH width.
    ASSERT bytes = 4.
    ASSERT width = 8.`;
    const js = await run(code);
    await new AsyncFunction("abap", js)(abap);
  });

  it("OUTPUT-LENGTH of elementary fields", async () => {
    const code = `
    DATA width TYPE i.
    DATA big TYPE int8.
    DATA amount TYPE p LENGTH 8 DECIMALS 2.
    DATA whole TYPE p LENGTH 3 DECIMALS 0.
    DATA binary_float TYPE f.
    DATA short_float TYPE decfloat16.
    DATA long_float TYPE decfloat34.
    DATA chars TYPE c LENGTH 10.
    DATA digits TYPE n LENGTH 6.
    DATA day TYPE d.
    DATA clock TYPE t.
    DATA text TYPE string.
    DESCRIBE FIELD big OUTPUT-LENGTH width.
    ASSERT width = 20.
    DESCRIBE FIELD amount OUTPUT-LENGTH width.
    ASSERT width = 17.
    DESCRIBE FIELD whole OUTPUT-LENGTH width.
    ASSERT width = 6.
    DESCRIBE FIELD binary_float OUTPUT-LENGTH width.
    ASSERT width = 24.
    DESCRIBE FIELD short_float OUTPUT-LENGTH width.
    ASSERT width = 24.
    DESCRIBE FIELD long_float OUTPUT-LENGTH width.
    ASSERT width = 46.
    DESCRIBE FIELD chars OUTPUT-LENGTH width.
    ASSERT width = 10.
    DESCRIBE FIELD digits OUTPUT-LENGTH width.
    ASSERT width = 6.
    DESCRIBE FIELD day OUTPUT-LENGTH width.
    ASSERT width = 8.
    DESCRIBE FIELD clock OUTPUT-LENGTH width.
    ASSERT width = 6.
    DESCRIBE FIELD text OUTPUT-LENGTH width.
    ASSERT width = 0.`;
    const js = await run(code);
    await new AsyncFunction("abap", js)(abap);
  });

  it("DESCRIBE with field symbol", async () => {
    const code = `
    DATA lv_length TYPE i.
    DATA bar TYPE c LENGTH 10.
    FIELD-SYMBOLS <line> TYPE any.
    ASSIGN bar TO <line>.
    DESCRIBE FIELD <line> LENGTH lv_length IN CHARACTER MODE.
    WRITE lv_length.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("10");
  });

  it("more DESCRIBE", async () => {
    const code = `
    DATA lv_type TYPE c LENGTH 1.
    DESCRIBE FIELD lv_type TYPE lv_type.
    WRITE / lv_type.

    DATA lv_string TYPE string.
    DESCRIBE FIELD lv_string TYPE lv_type.
    WRITE / lv_type.

    DATA lt_tab TYPE STANDARD TABLE OF string.
    DESCRIBE FIELD lt_tab TYPE lv_type.
    WRITE / lv_type.

    DATA ref TYPE REF TO object.
    DESCRIBE FIELD ref TYPE lv_type.
    WRITE / lv_type.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("C\ng\nh\nr");
  });

  it("DESCRIBE, direct character string", async () => {
    const code = `
  DATA lv_type TYPE c LENGTH 1.
  DESCRIBE FIELD 'moo' TYPE lv_type.
  ASSERT lv_type = 'C'.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DESCRIBE FIELD table", async () => {
    const code = `
  DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
  DATA type TYPE c LENGTH 1.
  DESCRIBE FIELD tab TYPE type.
  WRITE type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("h");
  });

  it("DESCRIBE FIELD hashed table", async () => {
    const code = `
DATA tab TYPE HASHED TABLE OF i WITH UNIQUE KEY table_line.
DATA type TYPE c LENGTH 1.
DESCRIBE FIELD tab TYPE type.
WRITE type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("h");
  });

  it("DESCRIBE FIELD 1", async () => {
    const code = `
  DATA f TYPE c LENGTH 4.
  DATA l TYPE i.
  DESCRIBE FIELD f LENGTH l IN CHARACTER MODE.
  WRITE l.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4");
  });

  it("DESCRIBE FIELD 2", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
    DATA bar TYPE string.
    DATA type TYPE c LENGTH 1.
    APPEND 'foo' TO tab.
    READ TABLE tab INDEX 1 INTO bar.
    DESCRIBE FIELD bar TYPE type.
    ASSERT type = 'g'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("appending character to string table should give string", async () => {
    const code = `
  DATA tab TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
  FIELD-SYMBOLS <bar> TYPE any.
  DATA type TYPE c LENGTH 1.
  APPEND 'foo' TO tab.
  READ TABLE tab INDEX 1 ASSIGNING <bar>.
  DESCRIBE FIELD <bar> TYPE type.
  ASSERT type = 'g'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DESCRIBE FIELD, fs and structure", async () => {
    const code = `
TYPES: BEGIN OF ty_bar,
         foo TYPE i,
       END OF ty_bar.
DATA bar TYPE ty_bar.
DATA lv_type TYPE c.
FIELD-SYMBOLS <struc> TYPE any.
ASSIGN bar TO <struc>.
DESCRIBE FIELD <struc> TYPE lv_type.
WRITE / lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("u");
  });

  it("DESCRIBE FIELD, deep structure is v, flat is u", async () => {
    const code = `
TYPES: BEGIN OF ty_deep,
         name TYPE string,
         n    TYPE i,
       END OF ty_deep.
TYPES: BEGIN OF ty_flat,
         a TYPE i,
         b TYPE c LENGTH 2,
       END OF ty_flat.
DATA ls_deep TYPE ty_deep.
DATA ls_flat TYPE ty_flat.
DATA lv_type TYPE c.
FIELD-SYMBOLS <struc> TYPE any.
DESCRIBE FIELD ls_deep TYPE lv_type.
WRITE / lv_type.
DESCRIBE FIELD ls_flat TYPE lv_type.
WRITE / lv_type.
ASSIGN ls_deep TO <struc>.
DESCRIBE FIELD <struc> TYPE lv_type.
WRITE / lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("v\nu\nv");
  });

  it("DESCRIBE FIELD, ref to data", async () => {
    const code = `
  DATA lv_type TYPE c.
  DATA bar TYPE REF TO data.
  DESCRIBE FIELD bar TYPE lv_type.
  WRITE lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("l");
  });

  it("DESCRIBE FIELD, integer", async () => {
    const code = `
  DATA lv_type TYPE c.
  DATA bar TYPE i.
  DESCRIBE FIELD bar TYPE lv_type.
  WRITE lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("I");
  });

  it("DESCRIBE FIELD, float", async () => {
    const code = `
  DATA lv_type TYPE c.
  DATA bar TYPE f.
  DESCRIBE FIELD bar TYPE lv_type.
  WRITE lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("F");
  });

  it("DESCRIBE FIELD, numeric", async () => {
    const code = `
  DATA lv_type TYPE c.
  DATA bar TYPE n.
  DESCRIBE FIELD bar TYPE lv_type.
  WRITE lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("N");
  });

  it("DESCRIBE FIELD, hex", async () => {
    const code = `
  DATA lv_type TYPE c.
  DATA bar TYPE x.
  DESCRIBE FIELD bar TYPE lv_type.
  WRITE lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("X");
  });

  it("DESCRIBE FIELD, xstring", async () => {
    const code = `
  DATA lv_type TYPE c.
  DATA bar TYPE xstring.
  DESCRIBE FIELD bar TYPE lv_type.
  WRITE lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("y");
  });

  it("DESCRIBE FIELD, packed", async () => {
    const code = `
  DATA lv_type TYPE c.
  DATA bar TYPE p.
  DESCRIBE FIELD bar TYPE lv_type.
  WRITE lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("P");
  });

  it("DESCRIBE FIELD, date", async () => {
    const code = `
  DATA lv_type TYPE c.
  DATA bar TYPE d.
  DESCRIBE FIELD bar TYPE lv_type.
  WRITE lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("D");
  });

  it("DESCRIBE FIELD, time", async () => {
    const code = `
  DATA lv_type TYPE c.
  DATA bar TYPE T.
  DESCRIBE FIELD bar TYPE lv_type.
  WRITE lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("T");
  });

  it("DESCRIBE FIELD, decfloat34", async () => {
    const code = `
    DATA foo TYPE decfloat34.
    DATA lv_bar TYPE c LENGTH 1.
    DESCRIBE FIELD foo TYPE lv_bar.
    WRITE lv_bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("e");
  });

  it("DESCRIBE FIELD, decfloat16", async () => {
    const code = `
    DATA foo TYPE decfloat16.
    DATA lv_bar TYPE c LENGTH 1.
    DESCRIBE FIELD foo TYPE lv_bar.
    WRITE lv_bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("a");
  });

  it("DESCRIBE FIELD LENGTH IN BYTE MODE, decfloat16 and decfloat34", async () => {
    const code = `
TYPES: BEGIN OF ty_dec16,
         x TYPE x LENGTH 1,
         d TYPE decfloat16,
       END OF ty_dec16.
DATA d16 TYPE decfloat16.
DATA d34 TYPE decfloat34.
DATA dec16 TYPE ty_dec16.
DATA len TYPE i.
DESCRIBE FIELD d16 LENGTH len IN BYTE MODE.
WRITE / len.
DESCRIBE FIELD d34 LENGTH len IN BYTE MODE.
WRITE / len.
DESCRIBE FIELD dec16 LENGTH len IN BYTE MODE.
WRITE / len.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("8\n16\n16");
  });

  it("DESCRIBE TABLE, LINES", async () => {
    const code = `
  DATA tab TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
  DATA l TYPE i.
  APPEND 'sdf' TO tab.
  DESCRIBE TABLE tab LINES l.
  ASSERT l = 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DESCRIBE TABLE, set tfill", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF i.
    APPEND INITIAL LINE TO tab.
    DESCRIBE TABLE tab.
    WRITE sy-tfill.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("DESCRIBE TABLE, IN BYTE MODE", async () => {
    const code = `
    DATA binary TYPE x LENGTH 10.
    DATA len TYPE i.
    DESCRIBE FIELD binary LENGTH len IN BYTE MODE.
    WRITE len.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("10");
  });

  it("DESCRIBE, packed IN BYTE MODE", async () => {
    const code = `
    DATA foo         TYPE p LENGTH 3 DECIMALS 1.
    DATA lv_length   TYPE i.
    DATA lv_decimals TYPE i.
    DESCRIBE FIELD foo LENGTH lv_length IN BYTE MODE DECIMALS lv_decimals.
    WRITE / lv_length.
    WRITE / lv_decimals.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3\n1");
  });

  it("DESCRIBE FIELD, int8", async () => {
    const code = `
  DATA lv_type TYPE c.
  DATA bar TYPE int8.
  DESCRIBE FIELD bar TYPE lv_type.
  WRITE lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("8");
  });

  it("DESCRIBE LENGTH, numc", async () => {
    const code = `
    DATA foo TYPE n LENGTH 10.
    DATA len TYPE i.
    DESCRIBE FIELD foo LENGTH len IN CHARACTER MODE.
    WRITE len.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("10");
  });

  it("DESCRIBE FIELD LENGTH in byte and character mode, structures with alignment", async () => {
    const code = `
TYPES: BEGIN OF ty,
         c TYPE c LENGTH 1,
         i TYPE i,
       END OF ty.
DATA text TYPE c LENGTH 5.
DATA date TYPE d.
DATA int TYPE i.
DATA struc TYPE ty.
DATA len TYPE i.
DESCRIBE FIELD text LENGTH len IN BYTE MODE.
WRITE / len.
DESCRIBE FIELD text LENGTH len IN CHARACTER MODE.
WRITE / len.
DESCRIBE FIELD date LENGTH len IN CHARACTER MODE.
WRITE / len.
DESCRIBE FIELD int LENGTH len IN BYTE MODE.
WRITE / len.
DESCRIBE FIELD struc LENGTH len IN BYTE MODE.
WRITE / len.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("10\n5\n8\n4\n8");
  });

  it("DESCRIBE FIELD LENGTH IN BYTE MODE, structures with deep components and decfloat34", async () => {
    const code = `
TYPES: BEGIN OF ty_str,
         c TYPE c LENGTH 1,
         s TYPE string,
       END OF ty_str.
TYPES: BEGIN OF ty_ref,
         c TYPE c LENGTH 1,
         r TYPE REF TO i,
         d TYPE c LENGTH 1,
       END OF ty_ref.
TYPES: BEGIN OF ty_tab,
         c TYPE c LENGTH 1,
         t TYPE STANDARD TABLE OF i WITH DEFAULT KEY,
         d TYPE c LENGTH 1,
       END OF ty_tab.
TYPES: BEGIN OF ty_dec,
         x TYPE x LENGTH 1,
         d TYPE decfloat34,
       END OF ty_dec.
DATA str TYPE ty_str.
DATA ref TYPE ty_ref.
DATA tab TYPE ty_tab.
DATA dec TYPE ty_dec.
DATA len TYPE i.
DESCRIBE FIELD str LENGTH len IN BYTE MODE.
WRITE / len.
DESCRIBE FIELD ref LENGTH len IN BYTE MODE.
WRITE / len.
DESCRIBE FIELD tab LENGTH len IN BYTE MODE.
WRITE / len.
DESCRIBE FIELD dec LENGTH len IN BYTE MODE.
WRITE / len.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("12\n16\n24\n32");
  });

});