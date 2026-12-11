import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string, skipVersionCheck = false) {
  return runFiles(abap, [{filename: "zfoobar_if.prog.abap", contents}], {skipVersionCheck});
}

describe("Running statements - IF", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("IF, lower case", async () => {
    const code = `
    DATA lv_text TYPE string.
    if lv_text is initial.
    endif.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("OR, lower case", async () => {
    const code = `
    data i_amount_format type c length 2.
    if not ( i_amount_format is initial or i_amount_format+1(1) is initial ).
    endif.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("lower case not", async () => {
    const code = `
DATA: lv_equal_offset     TYPE i,
      lv_semicolon_offset TYPE i.
lv_equal_offset = 2.
lv_semicolon_offset = 0.
IF lv_equal_offset NE 0 AND not ( lv_semicolon_offset NE 0 AND lv_semicolon_offset LT lv_equal_offset ).
  WRITE 'yup'.
ENDIF.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("yup");
  });

  it("method conditional", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS conditional RETURNING VALUE(val) TYPE abap_bool.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD conditional.
    val = abap_true.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  IF lcl=>conditional( ).
    WRITE 'yes'.
  ENDIF.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("yes");
  });

  it("method conditional, integer", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS conditional RETURNING VALUE(val) TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD conditional.
    val = 1.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  IF lcl=>conditional( ).
    WRITE 'yes'.
  ENDIF.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("yes");
  });

  it("method conditional, negated", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS conditional RETURNING VALUE(val) TYPE abap_bool.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD conditional.
    val = abap_false.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  IF NOT lcl=>conditional( ).
    WRITE 'yes'.
  ENDIF.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("yes");
  });

  it("method conditional, negated integer", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS conditional RETURNING VALUE(val) TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD conditional.
    val = 0.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  IF NOT lcl=>conditional( ).
    WRITE 'yes'.
  ENDIF.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("yes");
  });

  it("builtin matches predicate", async () => {
    const code = `
IF matches( val = 'hello' regex = 'hello' ).
  WRITE 'yes'.
ENDIF.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("yes");
  });

  it("builtin contains predicate negative", async () => {
    const code = `
IF contains( val = 'ab' regex = 'aaaa' ).
ELSE.
  WRITE 'works'.
ENDIF.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("works");
  });

  it("not custom predicate", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS foo RETURNING VALUE(val) TYPE i.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD foo.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  IF NOT lcl=>foo( ).
    WRITE / 'yes'.
  ENDIF.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("yes");
  });

  it("IF and conv", async () => {
    const code = `
data binary_code type x length 2.
data binary_zero type x length 2.
IF binary_code BIT-AND CONV xstring( 16 ) > binary_zero.
ENDIF.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("comparing internal tables, more rows first, then the first different row", async () => {
    const code = `
DATA a TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA b TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
APPEND 9 TO a.
APPEND 9 TO a.
APPEND 1 TO b.
APPEND 1 TO b.
APPEND 1 TO b.
IF a < b.
  WRITE / 'fewer rows is smaller'.
ENDIF.
DELETE b INDEX 3.
IF a > b.
  WRITE / 'first different row decides'.
ENDIF.
IF a >= a.
  WRITE / 'same'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("fewer rows is smaller\nfirst different row decides\nsame");
  });

  it("EQUIV, truth table", async () => {
    const code = `
DATA a TYPE i.
DATA b TYPE i.
DO 2 TIMES.
  a = sy-index - 1.
  DO 2 TIMES.
    b = sy-index - 1.
    IF a = 1 EQUIV b = 1.
      WRITE / |{ a }{ b }: true|.
    ELSE.
      WRITE / |{ a }{ b }: false|.
    ENDIF.
  ENDDO.
ENDDO.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("00: true\n01: false\n10: false\n11: true");
  });

  it("EQUIV, lowest precedence: (a AND b) EQUIV (c OR d)", async () => {
    const code = `
DATA a TYPE i VALUE 1.
DATA b TYPE i VALUE 0.
DATA c TYPE i VALUE 0.
DATA d TYPE i VALUE 1.
IF a = 1 AND b = 1 EQUIV c = 1 OR d = 1.
  WRITE / 'true'.
ELSE.
  WRITE / 'false'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("false");
  });

  it("EQUIV with NOT and in xsdbool( )", async () => {
    const code = `
DATA a TYPE i VALUE 1.
DATA b TYPE i VALUE 2.
DATA result TYPE abap_bool.
result = xsdbool( NOT a = 1 EQUIV b = 1 ).
WRITE / result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("X");
  });

});
