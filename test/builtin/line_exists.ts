import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar_line_exists.prog.abap", contents}]);
}

describe("Builtin functions - line_exists", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("positive", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH EMPTY KEY.
INSERT VALUE #( ) INTO TABLE tab.
IF line_exists( tab[ 1 ] ).
  WRITE / 'yes'.
ELSE.
  WRITE / 'no'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`yes`);
  });

  it("negative", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH EMPTY KEY.
IF line_exists( tab[ 1 ] ).
  WRITE / 'yes'.
ELSE.
  WRITE / 'no'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`no`);
  });

  it("negated negative", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH EMPTY KEY.
IF NOT line_exists( tab[ 1 ] ).
  WRITE / 'yes'.
ELSE.
  WRITE / 'no'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`yes`);
  });

  it("call method", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS run.
    CLASS-METHODS foo RETURNING VALUE(int) TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    TYPES: BEGIN OF ty,
             field TYPE i,
           END OF ty.
    DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
    INSERT VALUE #( field = 2 ) INTO TABLE tab.
    IF line_exists( tab[ field = lcl=>foo( ) ] ).
      WRITE / 'yes'.
    ENDIF.
  ENDMETHOD.

  METHOD foo.
    int = 2.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`yes`);
  });

  it("field symbol of a table, key with a value", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         name TYPE string,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA tab TYPE ty_rows.
DATA lv_name TYPE string VALUE 'B'.
FIELD-SYMBOLS <rows> TYPE ty_rows.
ASSIGN tab TO <rows>.
INSERT VALUE #( name = 'A' ) INTO TABLE <rows>.
INSERT VALUE #( name = 'B' ) INTO TABLE <rows>.
IF line_exists( <rows>[ name = lv_name ] ).
  WRITE / 'yes'.
ELSE.
  WRITE / 'no'.
ENDIF.
IF line_exists( <rows>[ name = 'C' ] ).
  WRITE / 'yes'.
ELSE.
  WRITE / 'no'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("yes\nno");
  });

});
