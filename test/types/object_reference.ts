import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src/";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

async function expectError(code: string, error: string) {
  const js = await run(code);
  const f = new AsyncFunction("abap", js);
  try {
    await f(abap);
    expect.fail();
  } catch(e) {
    expect(e.toString()).to.contain(error);
  }
}

describe("Running Examples - Object reference", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("from a field symbol holding an object reference", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA mv TYPE i VALUE 2.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA lo_lcl TYPE REF TO lcl.
  DATA lo_obj TYPE REF TO object.
  FIELD-SYMBOLS <any> TYPE any.
  lo_lcl = NEW #( ).
  ASSIGN lo_lcl TO <any>.
  lo_obj = <any>.
  lo_lcl ?= lo_obj.
  WRITE / lo_lcl->mv.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("from a field symbol holding a data reference", async () => {
    await expectError(`
DATA lr_data TYPE REF TO data.
DATA lo_obj TYPE REF TO object.
FIELD-SYMBOLS <any> TYPE any.
CREATE DATA lr_data TYPE string.
ASSIGN lr_data TO <any>.
lo_obj = <any>.`, "OBJECTS_MOVE_NOT_SUPPORTED");
  });

  it("from a field symbol holding a data reference, CATCH cx_root does not run", async () => {
    await expectError(`
DATA lr_data TYPE REF TO data.
DATA lo_obj TYPE REF TO object.
FIELD-SYMBOLS <any> TYPE any.
CREATE DATA lr_data TYPE string.
ASSIGN lr_data TO <any>.
TRY.
    lo_obj = <any>.
    cl_abap_typedescr=>describe_by_object_ref( lo_obj ).
  CATCH cx_root.
    WRITE / 'caught'.
ENDTRY.`, "OBJECTS_MOVE_NOT_SUPPORTED");
  });

  it("from a field symbol holding an integer", async () => {
    await expectError(`
DATA int TYPE i.
DATA lo_obj TYPE REF TO object.
FIELD-SYMBOLS <any> TYPE any.
ASSIGN int TO <any>.
lo_obj = <any>.`, "OBJECTS_MOVE_NOT_SUPPORTED");
  });

  it("from an unassigned field symbol", async () => {
    await expectError(`
DATA lo_obj TYPE REF TO object.
FIELD-SYMBOLS <any> TYPE any.
lo_obj = <any>.`, "GETWA_NOT_ASSIGNED");
  });

});
