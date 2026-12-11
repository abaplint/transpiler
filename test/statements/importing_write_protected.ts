import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

// An IMPORTING parameter passed by reference is read-only in its method. On a system the
// protection goes along with every field symbol and data reference derived from it, also after
// the method has returned: a write through one is the runtime error MOVE_TO_LIT_NOTALLOWED_NODATA,
// which no CATCH handles, and passing one as a CHANGING actual raises CX_SY_DYN_CALL_ILLEGAL_TYPE
const exceptionClasses = `
CLASS cx_root DEFINITION ABSTRACT PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.

CLASS cx_dynamic_check DEFINITION ABSTRACT PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_dynamic_check IMPLEMENTATION.
ENDCLASS.

CLASS cx_sy_dyn_call_illegal_type DEFINITION PUBLIC INHERITING FROM cx_dynamic_check.
ENDCLASS.
CLASS cx_sy_dyn_call_illegal_type IMPLEMENTATION.
ENDCLASS.`;

const lcl = `
CLASS lcl_obj DEFINITION.
  PUBLIC SECTION.
    DATA attr TYPE i.
ENDCLASS.
CLASS lcl_obj IMPLEMENTATION.
ENDCLASS.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty,
             a TYPE i,
             b TYPE string,
           END OF ty.
    CLASS-METHODS comp_ref IMPORTING is_data TYPE any RETURNING VALUE(rr) TYPE REF TO data.
    CLASS-METHODS typed_comp_ref IMPORTING is_data TYPE ty RETURNING VALUE(rr) TYPE REF TO data.
    CLASS-METHODS whole_ref IMPORTING iv TYPE i RETURNING VALUE(rr) TYPE REF TO data.
    CLASS-METHODS ref_expr IMPORTING iv TYPE i RETURNING VALUE(rr) TYPE REF TO i.
    CLASS-METHODS by_value IMPORTING VALUE(iv) TYPE i RETURNING VALUE(rr) TYPE REF TO data.
    CLASS-METHODS deref IMPORTING ir TYPE REF TO data RETURNING VALUE(rr) TYPE REF TO data.
    CLASS-METHODS attr_ref IMPORTING io TYPE REF TO lcl_obj RETURNING VALUE(rr) TYPE REF TO data.
    CLASS-METHODS set_value CHANGING value TYPE any.
    CLASS-METHODS row_ref IMPORTING it TYPE STANDARD TABLE RETURNING VALUE(rr) TYPE REF TO data.
    CLASS-METHODS struct_ref IMPORTING is_data TYPE ty RETURNING VALUE(rr) TYPE REF TO data.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD comp_ref.
    FIELD-SYMBOLS <comp> TYPE any.
    ASSIGN COMPONENT 'A' OF STRUCTURE is_data TO <comp>.
    GET REFERENCE OF <comp> INTO rr.
  ENDMETHOD.
  METHOD typed_comp_ref.
    FIELD-SYMBOLS <comp> TYPE any.
    ASSIGN is_data-a TO <comp>.
    GET REFERENCE OF <comp> INTO rr.
  ENDMETHOD.
  METHOD whole_ref.
    GET REFERENCE OF iv INTO rr.
  ENDMETHOD.
  METHOD ref_expr.
    rr = REF #( iv ).
  ENDMETHOD.
  METHOD by_value.
    FIELD-SYMBOLS <fs> TYPE i.
    ASSIGN iv TO <fs>.
    <fs> = 3.
    GET REFERENCE OF iv INTO rr.
  ENDMETHOD.
  METHOD deref.
    FIELD-SYMBOLS <fs> TYPE any.
    ASSIGN ir->* TO <fs>.
    GET REFERENCE OF <fs> INTO rr.
  ENDMETHOD.
  METHOD attr_ref.
    FIELD-SYMBOLS <fs> TYPE any.
    ASSIGN io->attr TO <fs>.
    GET REFERENCE OF <fs> INTO rr.
  ENDMETHOD.
  METHOD set_value.
    value = 7.
  ENDMETHOD.
  METHOD struct_ref.
    GET REFERENCE OF is_data INTO rr.
  ENDMETHOD.
  METHOD row_ref.
    FIELD-SYMBOLS <row> TYPE any.
    ASSIGN it[ 1 ] TO <row>.
    GET REFERENCE OF <row> INTO rr.
  ENDMETHOD.
ENDCLASS.`;

async function run(contents: string) {
  const js = await runFiles(abap, [{filename: "zfoobar.prog.abap", contents: exceptionClasses + lcl + contents}]);
  const f = new AsyncFunction("abap", js);
  await f(abap);
}

async function runtimeError(contents: string): Promise<string> {
  try {
    await run(contents);
  } catch (e) {
    return (e as Error).message;
  }
  return "no runtime error";
}

describe("Running statements - IMPORTING by reference, derived field symbols and references are write-protected", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("write through a field symbol on the dereferenced result, runtime error", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA ls TYPE lcl=>ty.
  FIELD-SYMBOLS <v> TYPE any.
  lr = lcl=>comp_ref( ls ).
  ASSIGN lr->* TO <v>.
  TRY.
      <v> = 5.
    CATCH cx_root.
      WRITE / 'caught'.
  ENDTRY.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
    expect(abap.console.get()).to.equal("");
  });

  it("the caller's own variable is not changed", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA ls TYPE lcl=>ty.
  FIELD-SYMBOLS <v> TYPE any.
  lr = lcl=>comp_ref( ls ).
  ASSIGN lr->* TO <v>.
  <v> = 5.
  WRITE / ls-a.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
    expect(abap.console.get()).to.equal("");
  });

  it("write through the data reference, runtime error", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA ls TYPE lcl=>ty.
  lr = lcl=>comp_ref( ls ).
  lr->* = 6.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
  });

  it("CHANGING actual, CX_SY_DYN_CALL_ILLEGAL_TYPE", async () => {
    await run(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA ls TYPE lcl=>ty.
  FIELD-SYMBOLS <v> TYPE any.
  lr = lcl=>comp_ref( ls ).
  ASSIGN lr->* TO <v>.
  TRY.
      lcl=>set_value( CHANGING value = <v> ).
      WRITE / 'not caught'.
    CATCH cx_sy_dyn_call_illegal_type.
      WRITE / 'caught'.
  ENDTRY.
  WRITE / ls-a.`);
    expect(abap.console.get()).to.equal("caught\n0");
  });

  it("CHANGING actual, the dereferenced reference, CX_SY_DYN_CALL_ILLEGAL_TYPE", async () => {
    await run(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA ls TYPE lcl=>ty.
  lr = lcl=>comp_ref( ls ).
  TRY.
      lcl=>set_value( CHANGING value = lr->* ).
      WRITE / 'not caught'.
    CATCH cx_sy_dyn_call_illegal_type.
      WRITE / 'caught'.
  ENDTRY.
  WRITE / ls-a.`);
    expect(abap.console.get()).to.equal("caught\n0");
  });

  it("typed parameter, ASSIGN of a component, runtime error", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA ls TYPE lcl=>ty.
  lr = lcl=>typed_comp_ref( ls ).
  lr->* = 6.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
  });

  it("GET REFERENCE OF the parameter, runtime error", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA lv TYPE i.
  lr = lcl=>whole_ref( lv ).
  lr->* = 6.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
  });

  it("REF #( ) of the parameter, runtime error", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lr TYPE REF TO i.
  DATA lv TYPE i.
  lr = lcl=>ref_expr( lv ).
  lr->* = 6.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
  });

  it("a copy of the reference keeps the protection", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA lr2 TYPE REF TO data.
  DATA lv TYPE i.
  lr = lcl=>whole_ref( lv ).
  lr2 = lr.
  lr2->* = 6.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
  });

  it("ASSIGN of a protected field symbol keeps the protection", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA lv TYPE i.
  FIELD-SYMBOLS <v> TYPE any.
  FIELD-SYMBOLS <w> TYPE any.
  lr = lcl=>whole_ref( lv ).
  ASSIGN lr->* TO <v>.
  ASSIGN <v> TO <w>.
  <w> = 6.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
  });

  it("GET REFERENCE OF a protected field symbol keeps the protection", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA lr2 TYPE REF TO data.
  DATA lv TYPE i.
  FIELD-SYMBOLS <v> TYPE any.
  lr = lcl=>whole_ref( lv ).
  ASSIGN lr->* TO <v>.
  GET REFERENCE OF <v> INTO lr2.
  lr2->* = 6.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
  });

  it("CLEAR through a protected field symbol, runtime error", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA lv TYPE i VALUE 2.
  FIELD-SYMBOLS <v> TYPE any.
  lr = lcl=>whole_ref( lv ).
  ASSIGN lr->* TO <v>.
  CLEAR <v>.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
  });

  it("ASSIGN COMPONENT of a protected field symbol keeps the protection", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA ls TYPE lcl=>ty.
  FIELD-SYMBOLS <s> TYPE any.
  FIELD-SYMBOLS <c> TYPE any.
  lr = lcl=>struct_ref( ls ).
  ASSIGN lr->* TO <s>.
  ASSIGN COMPONENT 'B' OF STRUCTURE <s> TO <c>.
  WRITE / 'assigned'.
  <c> = 'changed'.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
    expect(abap.console.get()).to.equal("assigned");
  });

  it("ASSIGN COMPONENT of the caller's own structure stays writable", async () => {
    await run(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA ls TYPE lcl=>ty.
  FIELD-SYMBOLS <c> TYPE any.
  lr = lcl=>struct_ref( ls ).
  ASSIGN COMPONENT 'B' OF STRUCTURE ls TO <c>.
  <c> = 'changed'.
  WRITE / ls-b.`);
    expect(abap.console.get()).to.equal("changed");
  });

  it("table expression on the parameter, runtime error", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA lt TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
  APPEND 1 TO lt.
  lr = lcl=>row_ref( lt ).
  lr->* = 6.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
  });

  it("reading through the protected field symbol and reference", async () => {
    await run(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA ls TYPE lcl=>ty.
  FIELD-SYMBOLS <v> TYPE any.
  ls-a = 4.
  lr = lcl=>comp_ref( ls ).
  ASSIGN lr->* TO <v>.
  WRITE / <v>.
  WRITE / lr->*.
  IF lr->* = 4.
    WRITE / 'equal'.
  ENDIF.`);
    expect(abap.console.get()).to.equal("4\n4\nequal");
  });

  it("IMPORTING VALUE( ), a writable copy", async () => {
    await run(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA lv TYPE i VALUE 2.
  lr = lcl=>by_value( lv ).
  lr->* = 6.
  WRITE / lr->*.
  WRITE / lv.`);
    expect(abap.console.get()).to.equal("6\n2");
  });

  it("field symbol on the caller's own variable stays writable", async () => {
    await run(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA ls TYPE lcl=>ty.
  FIELD-SYMBOLS <v> TYPE any.
  lr = lcl=>comp_ref( ls ).
  ASSIGN lr->* TO <v>.
  ASSIGN ls-a TO <v>.
  <v> = 5.
  WRITE / ls-a.`);
    expect(abap.console.get()).to.equal("5");
  });

  it("reference to the caller's own variable stays writable", async () => {
    await run(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA lv TYPE i.
  lr = lcl=>whole_ref( lv ).
  GET REFERENCE OF lv INTO lr.
  lr->* = 5.
  WRITE / lv.`);
    expect(abap.console.get()).to.equal("5");
  });

  it("IMPORTING a data reference, the data it points to stays writable", async () => {
    await run(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA lr2 TYPE REF TO data.
  DATA lv TYPE i.
  GET REFERENCE OF lv INTO lr.
  lr2 = lcl=>deref( lr ).
  lr2->* = 5.
  WRITE / lv.`);
    expect(abap.console.get()).to.equal("5");
  });

  it("IMPORTING an object reference, its attributes stay writable", async () => {
    await run(`
START-OF-SELECTION.
  DATA lr TYPE REF TO data.
  DATA lo TYPE REF TO lcl_obj.
  CREATE OBJECT lo.
  lr = lcl=>attr_ref( lo ).
  lr->* = 5.
  WRITE / lo->attr.`);
    expect(abap.console.get()).to.equal("5");
  });

  it("CHANGING actual, the caller's own variable", async () => {
    await run(`
START-OF-SELECTION.
  DATA ls TYPE lcl=>ty.
  FIELD-SYMBOLS <v> TYPE any.
  ASSIGN ls-a TO <v>.
  lcl=>set_value( CHANGING value = <v> ).
  WRITE / ls-a.`);
    expect(abap.console.get()).to.equal("7");
  });

});
