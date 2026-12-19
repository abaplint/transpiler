import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";
import {tabl_t100xml, zt100_ttyp} from "../_data";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Running statements - CREATE DATA", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("CREATE DATA, check INITIAL", async () => {
    const code = `
DATA foo TYPE REF TO i.
ASSERT foo IS INITIAL.
CREATE DATA foo.
ASSERT foo IS NOT INITIAL.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, assign value and write", async () => {
    const code = `
    DATA foo TYPE REF TO i.
    CREATE DATA foo.
    foo->* = 2.
    WRITE foo->*.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("CREATE DATA, structure", async () => {
    const code = `
TYPES: BEGIN OF ty_structure,
         field TYPE string,
       END OF ty_structure.
DATA ls_data TYPE REF TO ty_structure.
CREATE DATA ls_data.
ls_data->field = 'hello'.
WRITE ls_data->field.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("CREATE DATA, LIKE LINE OF", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA ref TYPE REF TO data.
FIELD-SYMBOLS <tab> TYPE ANY TABLE.
FIELD-SYMBOLS <row> TYPE any.
ASSIGN tab TO <tab>.
CREATE DATA ref LIKE LINE OF <tab>.
ASSIGN ref->* TO <row>.
INSERT <row> INTO TABLE <tab>.
WRITE / lines( <tab> ).
WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n1");
  });

  it("CREATE DATA, LIKE", async () => {
    const code = `
DATA ip_value TYPE t.
DATA lo_value TYPE REF TO data.
FIELD-SYMBOLS <fs_value> TYPE simple.
ip_value = '115555'.
CREATE DATA lo_value LIKE ip_value.
ASSIGN lo_value->* TO <fs_value>.
<fs_value> = ip_value.
WRITE <fs_value>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("115555");
  });

  it("CREATE DATA, LIKE takes the type, not the content", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
         text  TYPE string,
       END OF ty.
DATA val TYPE i.
DATA struc TYPE ty.
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA ref TYPE REF TO data.
FIELD-SYMBOLS <fs> TYPE any.
FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.

val = 42.
struc-field = 2.
struc-text = 'hello'.
APPEND 1 TO tab.
APPEND 2 TO tab.

CREATE DATA ref LIKE val.
ASSIGN ref->* TO <fs>.
WRITE / <fs>.

CREATE DATA ref LIKE struc.
ASSIGN ref->* TO <fs>.
ASSERT <fs> IS INITIAL.

CREATE DATA ref LIKE tab.
ASSIGN ref->* TO <tab>.
WRITE / lines( <tab> ).
WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n0\n2");
  });

  it("CREATE DATA, LIKE a field symbol pointing at a filled table", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA ref TYPE REF TO data.
FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
FIELD-SYMBOLS <new> TYPE STANDARD TABLE.

APPEND 1 TO tab.
APPEND 2 TO tab.
APPEND 3 TO tab.
ASSIGN tab TO <tab>.

CREATE DATA ref LIKE <tab>.
ASSIGN ref->* TO <new>.
WRITE / lines( <new> ).
APPEND 4 TO <new>.
WRITE / lines( <new> ).
WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n1\n3");
  });

  it("CREATE DATA, LIKE STANDARD TABLE OF a filled row, initial line", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA row TYPE ty.
DATA dref TYPE REF TO data.
FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
FIELD-SYMBOLS <line> TYPE ty.

row-field = 5.
CREATE DATA dref LIKE STANDARD TABLE OF row.
ASSIGN dref->* TO <tab>.
APPEND INITIAL LINE TO <tab> ASSIGNING <line>.
WRITE / <line>-field.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0");
  });

  it("CREATE DATA, LENGTH", async () => {
    const code = `
DATA ref TYPE REF TO data.
DATA lv_len TYPE i.
FIELD-SYMBOLS <fs> TYPE any.
lv_len = 2.
CREATE DATA ref TYPE c LENGTH lv_len.
ASSIGN ref->* TO <fs>.
<fs> = '123'.
WRITE <fs>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("12");
  });

  it("CREATE DATA, date", async () => {
    const code = `
DATA dref TYPE REF TO data.
FIELD-SYMBOLS <fs> TYPE any.
CREATE DATA dref TYPE d.
ASSIGN dref->* TO <fs>.
WRITE <fs>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("00000000");
  });

  it("CREATE DATA, str fs and refs", async () => {
    const code = `
DATA ref TYPE REF TO data.
DATA lv_type TYPE c LENGTH 1.
FIELD-SYMBOLS <foo> TYPE any.
FIELD-SYMBOLS <sub> TYPE any.
ASSIGN ref TO <foo>.
CREATE DATA <foo> TYPE string.
ASSIGN <foo>->* TO <sub>.
DESCRIBE FIELD <sub> TYPE lv_type.
WRITE lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("g");
  });

  it("CREATE DATA, more str fs and refs", async () => {
    const code = `
DATA ref TYPE REF TO data.
DATA lv_type TYPE c LENGTH 1.
FIELD-SYMBOLS <foo> TYPE any.
FIELD-SYMBOLS <sub> TYPE any.
ASSIGN ref TO <foo>.
CREATE DATA <foo> TYPE string.
ASSIGN ref->* TO <sub>.
DESCRIBE FIELD <sub> TYPE lv_type.
WRITE lv_type.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("g");
  });

  it("CREATE DATA, TYPE T100", async () => {
    const code = `
    DATA foo type ref to data.
    CREATE DATA foo TYPE T100.
    ASSERT foo IS NOT INITIAL.`;
    const js = await runFiles(abap, [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}]);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, TYPE t100", async () => {
    const code = `
    DATA foo type ref to data.
    CREATE DATA foo TYPE t100.
    ASSERT foo IS NOT INITIAL.`;
    const js = await runFiles(abap, [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}]);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, TYPE dynamic T100", async () => {
    const code = `
    DATA foo type ref to data.
    CREATE DATA foo TYPE ('T100').
    ASSERT foo IS NOT INITIAL.`;
    const js = await runFiles(abap, [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}]);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, TYPE dynamic t100 in lower case", async () => {
    const code = `
    DATA foo type ref to data.
    CREATE DATA foo TYPE ('t100').
    ASSERT foo IS NOT INITIAL.`;
    const js = await runFiles(abap, [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}]);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, TYPE dynamic T100 space", async () => {
    const code = `
    DATA foo type ref to data.
    CREATE DATA foo TYPE ('T100 ').
    ASSERT foo IS NOT INITIAL.`;
    const js = await runFiles(abap, [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}]);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, TYPE dynamic var", async () => {
    const code = `
    DATA lv_name TYPE c LENGTH 10.
    DATA foo TYPE REF TO data.
    lv_name = 'T100'.
    CREATE DATA foo TYPE (lv_name).
    ASSERT foo IS NOT INITIAL.`;
    const js = await runFiles(abap, [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}]);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, TYPE T100 dynamic table spaces", async () => {
    const code = `
    DATA foo type ref to data.
    CREATE DATA foo TYPE TABLE OF ('T100 ').
    ASSERT foo IS NOT INITIAL.`;
    const js = await runFiles(abap, [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}]);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, references", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS foo CHANGING foo TYPE REF TO data.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    CREATE DATA foo TYPE i.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA bar TYPE REF TO data.
  FIELD-SYMBOLS <any> TYPE any.
  lcl=>foo( CHANGING foo = bar ).
  ASSIGN bar->* TO <any>.
  WRITE <any>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0");
  });

  it("CREATE DATA, ABAP_BOOL", async () => {
    const code = `
DATA lo_data  TYPE REF TO data.
CREATE DATA lo_data TYPE ('ABAP_BOOL').`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, STRING", async () => {
    const code = `
DATA parameter_value TYPE REF TO data.
CREATE DATA parameter_value TYPE ('STRING').`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, I", async () => {
    const code = `
DATA parameter_value TYPE REF TO data.
CREATE DATA parameter_value TYPE ('I').`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, lower case type names", async () => {
    // a type name is not case-sensitive on a system
    const code = `
DATA lr TYPE REF TO data.
CREATE DATA lr TYPE ('utclong').
ASSERT lr IS BOUND.
CREATE DATA lr TYPE ('string').
ASSERT lr IS BOUND.
CREATE DATA lr TYPE ('int8 ').
ASSERT lr IS BOUND.
CREATE DATA lr TYPE ('abap_bool').
ASSERT lr IS BOUND.
WRITE 'OK'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("OK");
  });

  it("CREATE DATA, STRING 2", async () => {
    const code = `
DATA parameter_value TYPE REF TO data.
DATA foo TYPE c LENGTH 60.
foo = 'STRING'.
CREATE DATA parameter_value TYPE (foo).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, T", async () => {
    const code = `
DATA val TYPE REF TO data.
DATA foo TYPE c LENGTH 60.
foo = 'T'.
CREATE DATA val TYPE (foo).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, TYPE LINE OF", async () => {
    const code = `
  DATA ref TYPE REF TO data.
  DATA lv_type TYPE c LENGTH 1.
  FIELD-SYMBOLS <line> TYPE any.

  CREATE DATA ref TYPE LINE OF ('ZT100_TTYP').
  ASSIGN ref->* TO <line>.
  DESCRIBE FIELD <line> TYPE lv_type.
  WRITE lv_type.`;
    const js = await runFiles(abap, [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zt100_ttyp.ttyp.xml", contents: zt100_ttyp},
    ]);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("u");
  });

  it("CREATE DATA, INT8, dynamic", async () => {
    const code = `
DATA ref_int8 TYPE REF TO data.
FIELD-SYMBOLS <value> TYPE simple.
CREATE DATA ref_int8 TYPE ('INT8').
ASSIGN ref_int8->* TO <value>.
<value> = 123.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, INT8, static", async () => {
    const code = `
DATA ref_int8 TYPE REF TO data.
FIELD-SYMBOLS <value> TYPE simple.
CREATE DATA ref_int8 TYPE INT8.
ASSIGN ref_int8->* TO <value>.
<value> = 123.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE DATA, like and inputs and field symbols", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS set_cell IMPORTING ip_value TYPE simple OPTIONAL.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD set_cell.
    DATA lo_value TYPE REF TO data.
    FIELD-SYMBOLS <fs_value> TYPE simple.

    CREATE DATA lo_value LIKE ip_value.
    ASSIGN lo_value->* TO <fs_value>.
    <fs_value> = ip_value.
    WRITE / <fs_value>.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lo->set_cell( 2 ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("CREATE DATA, empty name", async () => {
    const code = `
DATA rdata TYPE REF TO data.
CREATE DATA rdata TYPE ('').`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch(e) {
      expect(e.toString()).to.contain("CX_SY_CREATE_DATA_ERROR");
    }
  });

  it("CREATE DATA, decfloat34", async () => {
    const code = `
DATA dref TYPE REF TO data.
FIELD-SYMBOLS <fs> TYPE any.
CREATE DATA dref TYPE decfloat34.
ASSIGN dref->* TO <fs>.
<fs> = '1.5'.
WRITE <fs>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1,5");
  });

  it("CREATE DATA, dynamic decfloat34", async () => {
    const code = `
DATA name TYPE c LENGTH 15 VALUE 'decfloat34'.
DATA dref TYPE REF TO data.
FIELD-SYMBOLS <value> TYPE any.
CREATE DATA dref TYPE (name).
ASSIGN dref->* TO <value>.
ASSERT <value> IS INITIAL.
<value> = '1.234567890123456789012345678901234'.
WRITE |{ <value> }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1.234567890123456789012345678901234");
  });

  it("CREATE DATA, like standard table of", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA row TYPE ty.
DATA dref TYPE REF TO data.
FIELD-SYMBOLS <fs> TYPE ANY TABLE.

CREATE DATA dref LIKE STANDARD TABLE OF row.
ASSIGN dref->* TO <fs>.
WRITE / lines( <fs> ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0");
  });

  it("CREATE DATA, TYPE REF TO data", async () => {
    // the created data object is itself a data reference, so the value can be
    // reached through two dereferences
    const code = `
DATA outer TYPE REF TO data.
DATA inner TYPE REF TO data.
DATA val TYPE i.
FIELD-SYMBOLS <ref> TYPE any.
FIELD-SYMBOLS <val> TYPE any.

CREATE DATA outer TYPE REF TO data.
ASSERT outer IS NOT INITIAL.

val = 42.
GET REFERENCE OF val INTO inner.

ASSIGN outer->* TO <ref>.
ASSERT <ref> IS ASSIGNED.
<ref> = inner.

ASSIGN <ref>->* TO <val>.
ASSERT <val> IS ASSIGNED.
WRITE <val>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("42");
  });

  it("CREATE DATA, dynamic TYPE REF TO (name), generic", async () => {
    const code = `
DATA dref TYPE REF TO data.
DATA name TYPE string.
FIELD-SYMBOLS <ref> TYPE any.

name = 'DATA'.
CREATE DATA dref TYPE REF TO (name).
ASSERT dref IS NOT INITIAL.
ASSIGN dref->* TO <ref>.
ASSERT <ref> IS ASSIGNED.
WRITE 'ok'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ok");
  });

  it("CREATE DATA, TYPE (name) SYST, the structure of sy, initial", async () => {
    const code = `
DATA ref TYPE REF TO data.
FIELD-SYMBOLS <syst> TYPE any.
FIELD-SYMBOLS <comp> TYPE any.
CREATE DATA ref TYPE ('SYST').
ASSIGN ref->* TO <syst>.
ASSIGN COMPONENT 'DATUM' OF STRUCTURE <syst> TO <comp>.
ASSERT sy-subrc = 0.
ASSERT <comp> IS INITIAL.
ASSIGN COMPONENT 'ABCDE' OF STRUCTURE <syst> TO <comp>.
ASSERT sy-subrc = 0.
ASSERT <comp> IS INITIAL.
ASSERT sy-abcde = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'.
CREATE DATA ref TYPE (\`syst\`).
ASSIGN ref->* TO <syst>.
ASSIGN COMPONENT 'SUBRC' OF STRUCTURE <syst> TO <comp>.
ASSERT sy-subrc = 0.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

});
