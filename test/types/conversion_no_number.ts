import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src/";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

const cxroot = `
CLASS cx_root DEFINITION PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.`;

const cxconv = `
CLASS cx_sy_conversion_no_number DEFINITION PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_sy_conversion_no_number IMPLEMENTATION.
ENDCLASS.`;

async function run(contents: string) {
  // the program first: runFiles evaluates the first object only, so the
  // exception classes are in the registry for the syntax check and stand in
  // as plain JavaScript classes at run time
  const js = await runFiles(abap, [
    {filename: "zfoobar.prog.abap", contents},
    {filename: "cx_root.clas.abap", contents: cxroot},
    {filename: "cx_sy_conversion_no_number.clas.abap", contents: cxconv}]);
  abap.Classes["CX_ROOT"] = class CxRoot {};
  abap.Classes["CX_SY_CONVERSION_NO_NUMBER"] = class CxSyConversionNoNumber extends abap.Classes["CX_ROOT"] {};
  const f = new AsyncFunction("abap", js);
  await f(abap);
}

// A conversion that raises CX_SY_CONVERSION_NO_NUMBER leaves its target initial on a system:
// the handler sees the target cleared, not the value it held before
describe("Running Examples - a failed conversion clears its target", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  for (const type of ["i", "int8", "p LENGTH 8 DECIMALS 2", "f"]) {
    it(`TYPE ${type}, from a string`, async () => {
      await run(`
DATA target TYPE ${type}.
DATA text TYPE string VALUE 'seven'.
target = 5.
TRY.
    target = text.
  CATCH cx_sy_conversion_no_number.
    WRITE 'caught'.
ENDTRY.
IF target IS INITIAL.
  WRITE / 'initial'.
ENDIF.`);
      expect(abap.console.get()).to.equal("caught\ninitial");
    });
  }

  it("TYPE i, from a character field", async () => {
    await run(`
DATA target TYPE i.
DATA text TYPE c LENGTH 5 VALUE 'abc'.
target = 5.
TRY.
    target = text.
  CATCH cx_sy_conversion_no_number.
ENDTRY.
WRITE target.`);
    expect(abap.console.get()).to.equal("0");
  });

  it("a conversion that succeeds still sets the value", async () => {
    await run(`
DATA target TYPE i.
DATA text TYPE string VALUE '12'.
target = 5.
target = text.
WRITE target.`);
    expect(abap.console.get()).to.equal("12");
  });

});

// On a system the kernel converts the RETURNING value of a functional method into its receiver as
// the method returns: a conversion failing there is the runtime error CONVT_NO_NUMBER, no CATCH
// handles it. From an attribute behind a call it is the catchable exception
const methodResultClass = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA attr TYPE string VALUE 'X'.
    CLASS-METHODS text RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS number RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS get RETURNING VALUE(ro) TYPE REF TO lcl.
    METHODS inst RETURNING VALUE(rv) TYPE string.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD text.
    rv = 'X'.
  ENDMETHOD.
  METHOD number.
    rv = '12'.
  ENDMETHOD.
  METHOD get.
    CREATE OBJECT ro.
  ENDMETHOD.
  METHOD inst.
    rv = 'X'.
  ENDMETHOD.
ENDCLASS.

DATA target TYPE i.
DATA lo TYPE REF TO lcl.
FIELD-SYMBOLS <fs> TYPE any.
ASSIGN target TO <fs>.
CREATE OBJECT lo.
`;

describe("Running Examples - converting the result of a functional method", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  const runtimeErrors: {[name: string]: string} = {
    "assignment": "target = lcl=>text( ).",
    "field symbol": "<fs> = lcl=>text( ).",
    "instance method in a chain": "target = lcl=>get( )->inst( ).",
    "CALL METHOD, RECEIVING": "CALL METHOD lcl=>text RECEIVING rv = target.",
    "method call, RECEIVING": "lo->inst( RECEIVING rv = target ).",
  };
  for (const name of Object.keys(runtimeErrors)) {
    it(`${name}: a runtime error, not the exception`, async () => {
      let error: any = undefined;
      try {
        await run(methodResultClass + `
TRY.
    ${runtimeErrors[name]}
  CATCH cx_sy_conversion_no_number.
    WRITE 'caught'.
ENDTRY.`);
      } catch (e) {
        error = e;
      }
      expect(abap.console.get()).to.equal("");
      expect(error?.message).to.equal("CONVT_NO_NUMBER");
    });
  }

  const catchable: {[name: string]: string} = {
    "an attribute behind a call": "target = lcl=>get( )->attr.",
  };
  for (const name of Object.keys(catchable)) {
    it(`${name}: the exception`, async () => {
      await run(methodResultClass + `
TRY.
    ${catchable[name]}
  CATCH cx_sy_conversion_no_number.
    WRITE 'caught'.
ENDTRY.`);
      expect(abap.console.get()).to.equal("caught");
    });
  }

  it("a conversion that succeeds still sets the value", async () => {
    await run(methodResultClass + `
target = lcl=>number( ).
WRITE target.
CALL METHOD lcl=>number RECEIVING rv = target.
WRITE / target.`);
    expect(abap.console.get()).to.equal("12\n12");
  });

});

// A character-like operand of an arithmetic expression is converted to the calculation type:
// text that is no number raises CX_SY_CONVERSION_NO_NUMBER, measured on a system
describe("Running Examples - a character operand that is no number", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  const program = `
TYPES ty_c TYPE c LENGTH 10.
DATA lt_in TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
DATA lv_c TYPE ty_c.
DATA lv_s TYPE string.
DATA lv_i TYPE i.
DATA lv_f TYPE f.
DATA lv_p TYPE p LENGTH 10 DECIMALS 2.
DATA lv_r TYPE string.
APPEND \`X\` TO lt_in.
APPEND \`1X\` TO lt_in.
APPEND \`\` TO lt_in.
APPEND \` \` TO lt_in.
APPEND \`1.5\` TO lt_in.
APPEND \`12-\` TO lt_in.
APPEND \`-12\` TO lt_in.
APPEND \`+3\` TO lt_in.
APPEND \` 7 \` TO lt_in.
APPEND \`0x1\` TO lt_in.
APPEND \`.5\` TO lt_in.
APPEND \`1,5\` TO lt_in.
LOOP AT lt_in INTO lv_s.
  lv_c = lv_s.
  lv_r = |[{ lv_s }]|.
  TRY.
      lv_i = lv_c + 1.
      lv_r = |{ lv_r } c+1->i={ lv_i }|.
    CATCH cx_sy_conversion_no_number.
      lv_r = |{ lv_r } c+1->i=NO_NUMBER|.
  ENDTRY.
  TRY.
      lv_i = lv_s + 1.
      lv_r = |{ lv_r } s+1->i={ lv_i }|.
    CATCH cx_sy_conversion_no_number.
      lv_r = |{ lv_r } s+1->i=NO_NUMBER|.
  ENDTRY.
  TRY.
      lv_f = lv_c * 2.
      lv_r = |{ lv_r } c*2->f={ lv_f }|.
    CATCH cx_sy_conversion_no_number.
      lv_r = |{ lv_r } c*2->f=NO_NUMBER|.
  ENDTRY.
  TRY.
      lv_p = 1 - lv_s.
      lv_r = |{ lv_r } 1-s->p={ lv_p }|.
    CATCH cx_sy_conversion_no_number.
      lv_r = |{ lv_r } 1-s->p=NO_NUMBER|.
  ENDTRY.
  TRY.
      lv_i = lv_c + lv_s.
      lv_r = |{ lv_r } c+s->i={ lv_i }|.
    CATCH cx_sy_conversion_no_number.
      lv_r = |{ lv_r } c+s->i=NO_NUMBER|.
  ENDTRY.
  WRITE / lv_r.
ENDLOOP.
TRY.
    lv_i = 'X' + 1.
    WRITE / |literal: { lv_i }|.
  CATCH cx_sy_conversion_no_number.
    WRITE / 'literal: NO_NUMBER'.
ENDTRY.`;

  it("c and string operands, as on a system", async () => {
    await run(program);
    const nn = "NO_NUMBER";
    expect(abap.console.get()).to.equal([
      `[X] c+1->i=${nn} s+1->i=${nn} c*2->f=${nn} 1-s->p=${nn} c+s->i=${nn}`,
      `[1X] c+1->i=${nn} s+1->i=${nn} c*2->f=${nn} 1-s->p=${nn} c+s->i=${nn}`,
      "[] c+1->i=1 s+1->i=1 c*2->f=0 1-s->p=1.00 c+s->i=0",
      "[ ] c+1->i=1 s+1->i=1 c*2->f=0 1-s->p=1.00 c+s->i=0",
      "[1.5] c+1->i=3 s+1->i=3 c*2->f=3 1-s->p=-0.50 c+s->i=3",
      "[12-] c+1->i=-11 s+1->i=-11 c*2->f=-24 1-s->p=13.00 c+s->i=-24",
      "[-12] c+1->i=-11 s+1->i=-11 c*2->f=-24 1-s->p=13.00 c+s->i=-24",
      "[+3] c+1->i=4 s+1->i=4 c*2->f=6 1-s->p=-2.00 c+s->i=6",
      "[ 7 ] c+1->i=8 s+1->i=8 c*2->f=14 1-s->p=-6.00 c+s->i=14",
      `[0x1] c+1->i=${nn} s+1->i=${nn} c*2->f=${nn} 1-s->p=${nn} c+s->i=${nn}`,
      "[.5] c+1->i=2 s+1->i=2 c*2->f=1 1-s->p=0.50 c+s->i=1",
      `[1,5] c+1->i=${nn} s+1->i=${nn} c*2->f=${nn} 1-s->p=${nn} c+s->i=${nn}`,
      `literal: ${nn}`].join("\n"));
  });
});
