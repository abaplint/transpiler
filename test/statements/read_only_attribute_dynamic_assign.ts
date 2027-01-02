import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

// A READ-ONLY attribute can be read outside its class, not changed. On a system a dynamic ASSIGN
// of it from outside gives a write-protected field symbol: a write through it is the runtime
// error MOVE_TO_LIT_NOTALLOWED_NODATA, which no CATCH handles. In its class, its subclasses and
// its friends the field symbol stays writable
const classes = `
CLASS cx_root DEFINITION ABSTRACT PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.

CLASS lcl_friend DEFINITION DEFERRED.

CLASS lcl DEFINITION FRIENDS lcl_friend.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty,
             a TYPE i,
           END OF ty.
    DATA mv_ro TYPE i READ-ONLY.
    DATA mv_rw TYPE i.
    DATA ms_ro TYPE ty READ-ONLY.
    DATA mr_ro TYPE REF TO i READ-ONLY.
    METHODS constructor.
    METHODS set_own IMPORTING iv_name TYPE string.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD constructor.
    CREATE DATA mr_ro.
  ENDMETHOD.
  METHOD set_own.
    FIELD-SYMBOLS <fs> TYPE any.
    ASSIGN me->(iv_name) TO <fs>.
    <fs> = 7.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_sub DEFINITION INHERITING FROM lcl.
  PUBLIC SECTION.
    METHODS set_inherited.
ENDCLASS.
CLASS lcl_sub IMPLEMENTATION.
  METHOD set_inherited.
    FIELD-SYMBOLS <fs> TYPE any.
    ASSIGN me->('MV_RO') TO <fs>.
    <fs> = 8.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_friend DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS set IMPORTING io TYPE REF TO lcl.
ENDCLASS.
CLASS lcl_friend IMPLEMENTATION.
  METHOD set.
    FIELD-SYMBOLS <fs> TYPE any.
    ASSIGN io->('MV_RO') TO <fs>.
    <fs> = 9.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_base DEFINITION.
  PUBLIC SECTION.
    METHODS restore IMPORTING iv_name TYPE string.
ENDCLASS.
CLASS lcl_base IMPLEMENTATION.
  METHOD restore.
    FIELD-SYMBOLS <fs> TYPE any.
    ASSIGN me->(iv_name) TO <fs>.
    <fs> = 3.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_derived DEFINITION INHERITING FROM lcl_base.
  PUBLIC SECTION.
    DATA mv_derived_ro TYPE i READ-ONLY.
ENDCLASS.
CLASS lcl_derived IMPLEMENTATION.
ENDCLASS.`;

async function run(contents: string) {
  const js = await runFiles(abap, [{filename: "zfoobar.prog.abap", contents: classes + contents}]);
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

describe("Running statements - READ-ONLY attribute through a dynamic ASSIGN", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("outside the class, full dynamic name, runtime error", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  FIELD-SYMBOLS <fs> TYPE any.
  CREATE OBJECT lo.
  ASSIGN ('LO->MV_RO') TO <fs>.
  TRY.
      <fs> = 5.
    CATCH cx_root.
      WRITE / 'caught'.
  ENDTRY.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
    expect(abap.console.get()).to.equal("");
  });

  it("outside the class, dynamic component, runtime error and the attribute keeps its value", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  DATA lv_name TYPE string VALUE 'MV_RO'.
  FIELD-SYMBOLS <fs> TYPE any.
  CREATE OBJECT lo.
  ASSIGN lo->(lv_name) TO <fs>.
  WRITE / <fs>.
  <fs> = 5.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
    expect(abap.console.get()).to.equal("0");
  });

  it("a superclass writing a READ-ONLY attribute of its subclass, runtime error", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lo TYPE REF TO lcl_derived.
  CREATE OBJECT lo.
  lo->restore( 'MV_DERIVED_RO' ).`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
  });

  it("component of a READ-ONLY structure attribute, runtime error", async () => {
    const message = await runtimeError(`
START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  FIELD-SYMBOLS <fs> TYPE any.
  CREATE OBJECT lo.
  ASSIGN ('LO->MS_RO-A') TO <fs>.
  <fs> = 5.`);
    expect(message).to.contain("MOVE_TO_LIT_NOTALLOWED_NODATA");
  });

  it("reading is allowed", async () => {
    await run(`
START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  FIELD-SYMBOLS <fs> TYPE any.
  CREATE OBJECT lo.
  ASSIGN ('LO->MV_RO') TO <fs>.
  WRITE / <fs>.`);
    expect(abap.console.get()).to.equal("0");
  });

  it("an attribute without READ-ONLY stays writable", async () => {
    await run(`
START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  FIELD-SYMBOLS <fs> TYPE any.
  CREATE OBJECT lo.
  ASSIGN ('LO->MV_RW') TO <fs>.
  <fs> = 5.
  WRITE / lo->mv_rw.`);
    expect(abap.console.get()).to.equal("5");
  });

  it("the data a READ-ONLY reference attribute points to stays writable", async () => {
    await run(`
START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  FIELD-SYMBOLS <fs> TYPE any.
  CREATE OBJECT lo.
  ASSIGN ('LO->MR_RO->*') TO <fs>.
  <fs> = 5.
  WRITE / lo->mr_ro->*.`);
    expect(abap.console.get()).to.equal("5");
  });

  it("inside its class, writable", async () => {
    await run(`
START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lo->set_own( 'MV_RO' ).
  WRITE / lo->mv_ro.`);
    expect(abap.console.get()).to.equal("7");
  });

  it("in a subclass, writable", async () => {
    await run(`
START-OF-SELECTION.
  DATA lo TYPE REF TO lcl_sub.
  CREATE OBJECT lo.
  lo->set_inherited( ).
  WRITE / lo->mv_ro.`);
    expect(abap.console.get()).to.equal("8");
  });

  it("in a friend, writable", async () => {
    await run(`
START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lcl_friend=>set( lo ).
  WRITE / lo->mv_ro.`);
    expect(abap.console.get()).to.equal("9");
  });
});
