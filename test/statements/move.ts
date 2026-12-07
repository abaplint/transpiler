import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";
import {UnknownTypesEnum} from "../../packages/transpiler/src/types";

let abap: ABAP;

async function run(contents: string, skipVersionCheck = false) {
  return runFiles(abap, [{filename: "zfoobar_move.prog1.abap", contents}], {skipVersionCheck});
}

describe("Running statements - MOVE", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("MOVE - integer to integer", async () => {
    const code = `
        data lv_int1 type i value 1.
        data lv_int2 type i value 2.
        move lv_int1 to lv_int2.
        write lv_int2.
    `;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("MOVE - integer to string", async () => {
    const code = `
        data lv_int1 type i value 1.
        data lv_string type string value ''.
        move lv_int1 to lv_string.
        write lv_string.
    `;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1 ");
  });

  it("Chained assignment", async () => {
    const code = `
    DATA foo TYPE i.
    DATA bar TYPE i.
    foo = bar = 2.
    WRITE foo.
    WRITE bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("22");
  });

  it("Chained assignment, truncating", async () => {
    const code = `
DATA foo1 TYPE c LENGTH 10.
DATA foo2 TYPE c LENGTH 5.
DATA foo3 TYPE c LENGTH 10.

foo3 = 'HELLOWORLD'.

foo1 = foo2 = foo3.
WRITE / foo1.
WRITE / foo2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("HELLO     \nHELLO");
  });

  it("namespaced field", async () => {
    const code = `
DATA: BEGIN OF foo,
        /bar/moo TYPE i,
      END OF foo.
foo-/bar/moo = 2.
WRITE foo-/bar/moo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("move structured into basic", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field1 TYPE c LENGTH 2,
         field2 TYPE c LENGTH 2,
       END OF ty.
DATA foo TYPE ty.
DATA char TYPE c LENGTH 1.
foo-field1 = 'HE'.
char = foo.
WRITE char.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("H");
  });

  it("move structured field symbol into basic", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field1 TYPE c LENGTH 2,
         field2 TYPE c LENGTH 2,
       END OF ty.
DATA foo TYPE ty.
DATA char TYPE c LENGTH 1.
FIELD-SYMBOLS <fs> TYPE ty.
ASSIGN foo TO <fs>.
foo-field1 = 'HE'.
char = <fs>.
WRITE char.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("H");
  });

  it.skip("MOVE - integer to integer structure", async () => {
    const code = `
        TYPES:
        BEGIN OF ts_str,
        comp_one TYPE i,
        END OF ts_str.
    DATA lv_int1 TYPE i VALUE 1.
    DATA lv_str TYPE ts_str.

    FIELD-SYMBOLS <ls_str> type any.
    ASSIGN lv_str to <ls_str>.
    MOVE lv_int1 TO <ls_str>.
    WRITE <ls_str>.
    `;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);

    expect(await f(abap)).to.throw();
  });

  it.skip("MOVE - string to integer structure", async () => {
    const code = `
    TYPES: BEGIN OF ts_str,
             comp_one TYPE i,
           END OF ts_str.
    DATA lv_int1 TYPE i VALUE 1.
    DATA lv_str TYPE ts_str.

    FIELD-SYMBOLS <ls_str> type any.
    ASSIGN lv_str to <ls_str>.
    MOVE lv_int1 TO <ls_str>.
    WRITE <ls_str>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);

    expect(await f(abap)).to.throw();
  });

  it("move +=", async () => {
    const code = `
data foo type i.
foo = 1.
foo += 2.
write foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3");
  });

  it("move -=", async () => {
    const code = `
data foo type i.
foo = 5.
foo -= 1.
write foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4");
  });

  it("move /=", async () => {
    const code = `
data foo type i.
foo = 4.
foo /= 2.
write foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("move *=", async () => {
    const code = `
data foo type i.
foo = 4.
foo *= 2.
write foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("8");
  });

  it("move &&=", async () => {
    const code = `
data foo type string.
foo = 'hello'.
foo &&= 'world'.
write foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("helloworld");
  });

  it("move with basic inline declaration on target", async () => {
    const code = `
FORM foo.
  DATA(sdf) = 2.
  WRITE sdf.
ENDFORM.

START-OF-SELECTION.
  PERFORM foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("partial match", async () => {
    const code = `
TYPES: BEGIN OF ty1,
         field1 TYPE i,
         field2 TYPE i,
       END OF ty1.
TYPES: BEGIN OF ty2,
         field1 TYPE i,
         extra  TYPE i,
         field2 TYPE i,
       END OF ty2.
DATA out TYPE ty1.
DATA row TYPE ty2.
row-field1 = 2.
row-field2 = 5.
out = row.
WRITE / out-field1.
WRITE / out-field2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2\n0");
  });

  it("partial match 2", async () => {
    const code = `
TYPES: BEGIN OF ty1,
         foo    TYPE i,
         field2 TYPE i,
       END OF ty1.
TYPES: BEGIN OF ty2,
         bar    TYPE i,
         extra  TYPE i,
         field2 TYPE i,
       END OF ty2.
DATA out TYPE ty1.
DATA row TYPE ty2.
row-bar = 1.
row-extra = 2.
row-field2 = 3.
out = row.
WRITE / out-foo.
WRITE / out-field2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2");
  });

  it("opposite names", async () => {
    const code = `
TYPES: BEGIN OF ty1,
         foo TYPE i,
         bar TYPE i,
       END OF ty1.
TYPES: BEGIN OF ty2,
         bar TYPE i,
         foo TYPE i,
       END OF ty2.
DATA out TYPE ty1.
DATA row TYPE ty2.
row-bar = 1.
row-foo = 2.
out = row.
WRITE / out-foo.
WRITE / out-bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2");
  });

  it("BIT-AND and CONV", async () => {
    const code = `
DATA binary_code TYPE x LENGTH 2.
DATA binary_zero TYPE x LENGTH 2.
DATA sdf TYPE x LENGTH 2.
sdf = binary_code BIT-AND CONV xstring( 16 ).
WRITE / sdf.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0000");
  });

  it("negated method call", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS get_five RETURNING VALUE(rs) TYPE i.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD get_five.
    rs = 5.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lv_neg TYPE i.
  lv_neg = - lcl=>get_five( ).
  WRITE lv_neg.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("-5");
  });

  it("text into a time field, trailing blanks are kept and the rest is filled with 0", async () => {
    const code = `
DATA text TYPE c LENGTH 3.
DATA time TYPE t.
text = '12'.
time = text.
WRITE / time.
time = '1234'.
WRITE / time.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("12 000\n123400");
  });

  it("the label of a selection screen field is assigned without a screen", async () => {
    const code = `
PARAMETERS p_prog TYPE i.
%_p_prog_%_app_%-text = 'Program'.
WRITE 'ran'.`;
    const js = await run(code, true);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ran");
  });

  it("a NEW of an unknown class as a method parameter is valid JavaScript", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS run IMPORTING io TYPE REF TO object RETURNING VALUE(rv) TYPE i.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD run.
    rv = 1.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  WRITE 'before'.
  DATA result TYPE i.
  result = lcl=>run( io = NEW zcl_not_there( ) ).`;
    const js = await runFiles(abap, [{filename: "zfoobar_move.prog2.abap", contents: code}],
                              {skipVersionCheck: false, unknownTypes: UnknownTypesEnum.runtimeError, ignoreSyntaxCheck: true});
    const f = new AsyncFunction("abap", js);
    let message = "";
    try {
      await f(abap);
    } catch (e) {
      message = String(e);
    }
    expect(message).to.include("Void type: ZCL_NOT_THERE");
  });

});