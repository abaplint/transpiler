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
