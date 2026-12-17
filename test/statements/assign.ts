import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string, skipVersionCheck = false) {
  return runFiles(abap, [{filename: "zfoobar_assign.prog.abap", contents}], {skipVersionCheck});
}

describe("Running statements - ASSIGN", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  for (const type of ["decfloat16", "decfloat34"]) {
    it("ASSIGN " + type + " to a generic decfloat field symbol", async () => {
      const code = `
        DATA lv TYPE ${type}.
        FIELD-SYMBOLS <df> TYPE decfloat.
        ASSIGN lv TO <df>.
        <df> = '1.5'.
        WRITE / |{ lv }|.`;
      const js = await run(code);
      const f = new AsyncFunction("abap", js);
      await f(abap);
      expect(abap.console.get()).to.equal("1.5");
    });
  }

  it("ASSIGN an integer via TYPE any to a generic decfloat field symbol", async () => {
    const code = `
      DATA lv TYPE i.
      FIELD-SYMBOLS <any> TYPE any.
      FIELD-SYMBOLS <df> TYPE decfloat.
      ASSIGN lv TO <any>.
      ASSIGN <any> TO <df>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
    } catch(e) {
      expect(e.toString()).to.contain("ASSIGN_TYPE_CONFLICT");
      return;
    }
    expect.fail("assignment should fail");
  });

  it("basic ASSIGN COMPONENT", async () => {
    const code = `
      TYPES: BEGIN OF ty_stru,
              bar TYPE string,
            END OF ty_stru.
      DATA: ls_stru TYPE ty_stru.
      FIELD-SYMBOLS <lv_val> TYPE any.
      ls_stru-bar = 'foo'.
      ASSIGN COMPONENT 'BAR' OF STRUCTURE ls_stru TO <lv_val>.
      WRITE <lv_val>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foo");
  });

  it("basic ASSIGN COMPONENT, space", async () => {
    const code = `
      TYPES: BEGIN OF ty_stru,
              bar TYPE string,
            END OF ty_stru.
      DATA: ls_stru TYPE ty_stru.
      FIELD-SYMBOLS <lv_val> TYPE any.
      ls_stru-bar = 'foo'.
      ASSIGN COMPONENT 'BAR ' OF STRUCTURE ls_stru TO <lv_val>.
      WRITE <lv_val>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foo");
  });

  it("ASSIGN fs TO fs", async () => {
    const code = `
      FIELD-SYMBOLS <fs1> TYPE i.
      FIELD-SYMBOLS <fs2> TYPE i.
      DATA data TYPE i.
      data = 42.
      ASSIGN data TO <fs1>.
      ASSIGN <fs1> TO <fs2>.
      ASSERT <fs2> IS ASSIGNED.
      WRITE <fs2>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("42");
  });

  it("ASSIGN fs TO fs, 2", async () => {
    const code = `
      DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
      FIELD-SYMBOLS <fs1> TYPE i.
      FIELD-SYMBOLS <fs2> TYPE i.
      DO 3 TIMES.
        APPEND sy-index TO tab.
      ENDDO.
      LOOP AT tab ASSIGNING <fs1>.
        IF <fs2> IS NOT ASSIGNED.
          ASSIGN <fs1> TO <fs2>.
        ENDIF.
      ENDLOOP.
      ASSERT <fs1> = 3.
      ASSERT <fs2> = 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("more ASSIGNing", async () => {
    const code = `
      TYPES: BEGIN OF ty_structure,
              field1 TYPE i,
              field2 TYPE i,
            END OF ty_structure.
      DATA tab TYPE STANDARD TABLE OF ty_structure WITH DEFAULT KEY.
      FIELD-SYMBOLS <fs1> TYPE ty_structure.
      FIELD-SYMBOLS <fs2> TYPE ty_structure.
      DO 2 TIMES.
        APPEND INITIAL LINE TO tab ASSIGNING <fs1>.
        <fs1>-field1 = sy-tabix.
      ENDDO.
      LOOP AT tab ASSIGNING <fs1>.
        IF <fs2> IS ASSIGNED.
          <fs2>-field2 = sy-tabix.
        ENDIF.
        ASSIGN <fs1> TO <fs2>.
      ENDLOOP.
      LOOP AT tab ASSIGNING <fs1>.
        WRITE / <fs1>-field1.
        WRITE / <fs1>-field2.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2\n2\n0");
  });

  it("assign with field symbol source", async () => {
    const code = `
TYPES: BEGIN OF ts_test,
         a TYPE c LENGTH 4,
       END OF ts_test.
DATA lt_test TYPE STANDARD TABLE OF ts_test WITH DEFAULT KEY.
DATA ls_test LIKE LINE OF lt_test.
FIELD-SYMBOLS <ls> LIKE LINE OF lt_test.
FIELD-SYMBOLS <lv> TYPE any.

ls_test-a = 'asd'.
APPEND ls_test TO lt_test.
LOOP AT lt_test ASSIGNING <ls> .
  ASSIGN COMPONENT 'A' OF STRUCTURE <ls> TO <lv>.
  WRITE <lv>.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("asd ");
  });

  it("ASSIGN by number", async () => {
    const code = `
      TYPES:
        BEGIN OF ts_test,
          a TYPE c LENGTH 4,
        END OF ts_test.
      DATA ls_test type ts_test.
      ls_test-a = 'ABCD'.
      FIELD-SYMBOLS <lv> TYPE any.
      ASSIGN COMPONENT 1 OF STRUCTURE ls_test TO <lv>.
      WRITE <lv>.
    `;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ABCD");
  });

  it("ASSIGN by with field symbol", async () => {
    const code = `
      DATA lv_test TYPE string VALUE 'ABCD'.
      DATA lv_test_ref TYPE REF TO data.
      GET REFERENCE OF lv_test INTO lv_test_ref.
      FIELD-SYMBOLS <lv_test> TYPE string.
      ASSIGN lv_test_ref->* TO <lv_test>.
      WRITE: / <lv_test>.
    `;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ABCD");
  });

  it("ASSIGN CASTING", async () => {
    const code = `
  DATA lv_x TYPE x LENGTH 2 VALUE '0000'.
  FIELD-SYMBOLS <lv_y> TYPE c.
  ASSIGN lv_x TO <lv_y> CASTING.
  WRITE strlen( <lv_y> ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("ASSIGN CASTING, 2", async () => {
    const code = `
TYPES:
  tv_char_4 TYPE c LENGTH 5,
  BEGIN OF ts_test,
    a TYPE tv_char_4,
  END OF ts_test.
DATA ls_test TYPE ts_test.
FIELD-SYMBOLS <lv> TYPE tv_char_4.
ls_test-a = '1234'.
ASSIGN COMPONENT 'A' OF STRUCTURE ls_test TO <lv> CASTING.
WRITE <lv>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1234 ");
  });

  it("ASSIGN CASTING, 3", async () => {
// note, this ABAP code doesnt actually test the right thing?
    const code = `
DATA lv_c   TYPE c LENGTH 1.
DATA lv_out TYPE x LENGTH 2.
DATA lv_x   TYPE x LENGTH 4 VALUE '00000000'.
FIELD-SYMBOLS <lv_y> TYPE c.
ASSIGN lv_x TO <lv_y> CASTING.
lv_c = <lv_y>.
lv_out = lv_c.
WRITE lv_out.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0000");
  });

  it("ASSIGN CASTING, 4", async () => {
    const code = `
    DATA lv_c TYPE c LENGTH 1.
    FIELD-SYMBOLS <lv_x> TYPE x.
    lv_c = 'A'.
    ASSIGN lv_c TO <lv_x> CASTING.
    ASSERT <lv_x> = '4100'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN CASTING, character field to structure", async () => {
    const code = `
TYPES: BEGIN OF ty_code,
         country TYPE c LENGTH 2,
         number  TYPE c LENGTH 4,
       END OF ty_code.
DATA gv_code TYPE c LENGTH 6 VALUE 'DK1234'.
FIELD-SYMBOLS <ls_code> TYPE ty_code.
ASSIGN gv_code TO <ls_code> CASTING.
WRITE / <ls_code>-country.
WRITE / <ls_code>-number.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("DK\n1234");
  });

  it("ASSIGN CASTING, structure to structure", async () => {
    const code = `
TYPES: BEGIN OF ty_src,
         a TYPE c LENGTH 3,
         b TYPE c LENGTH 3,
       END OF ty_src.
TYPES: BEGIN OF ty_tgt,
         x TYPE c LENGTH 2,
         y TYPE c LENGTH 4,
       END OF ty_tgt.
DATA ls_src TYPE ty_src.
FIELD-SYMBOLS <ls_tgt> TYPE ty_tgt.
ls_src-a = 'ABC'.
ls_src-b = 'DEF'.
ASSIGN ls_src TO <ls_tgt> CASTING.
WRITE / <ls_tgt>-x.
WRITE / <ls_tgt>-y.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("AB\nCDEF");
  });

  it("ASSIGN CASTING, structure written back to character field", async () => {
    const code = `
TYPES: BEGIN OF ty_code,
         country TYPE c LENGTH 2,
         number  TYPE c LENGTH 4,
       END OF ty_code.
DATA gv_code TYPE c LENGTH 6 VALUE 'DK1234'.
DATA ls_new TYPE ty_code.
FIELD-SYMBOLS <ls_code> TYPE ty_code.
ASSIGN gv_code TO <ls_code> CASTING.
ls_new-country = 'SE'.
ls_new-number = '9876'.
<ls_code> = ls_new.
WRITE gv_code.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("SE9876");
  });

  it("ASSIGN COMPONENT of non STRUCTURE, should set subrc", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA bar TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
ENDCLASS.

FORM run.
  DATA ref TYPE REF TO lcl.
  FIELD-SYMBOLS <fs> TYPE any.
  CREATE OBJECT ref.
  ASSIGN COMPONENT 'BAR' OF STRUCTURE ref TO <fs>.
  ASSERT sy-subrc = 4.
ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN dynamic, class attribute", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA bar TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
ENDCLASS.

FORM run.
  DATA ref TYPE REF TO lcl.
  DATA attribute_name TYPE string.
  FIELD-SYMBOLS <fs> TYPE any.
  CREATE OBJECT ref.
  CONCATENATE 'ref->' 'bar' INTO attribute_name.
  ASSIGN (attribute_name) TO <fs>.
  ASSERT sy-subrc = 0.
  WRITE <fs>.
ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0");
  });

  it("ASSIGN dynamic, checks the resolved type before binding the field symbol", async () => {
    abap.Classes["ZCL_TEST"] = {attr: new abap.types.String()};
    for (const [source, target, name] of [
      ["string", "i", "LV"],
      ["decfloat16", "decfloat34", "LV"],
      ["decfloat34", "decfloat16", "LV"],
      ["string", "i", "ZCL_TEST=>ATTR"],
    ]) {
      const code = `
        DATA lv TYPE ${source}.
        DATA lv_name TYPE string VALUE '${name}'.
        FIELD-SYMBOLS <fs> TYPE ${target}.
        ASSIGN (lv_name) TO <fs>.`;
      const js = await run(code);
      const f = new AsyncFunction("abap", js);
      let thrown = "";
      try {
        await f(abap);
      } catch(e) {
        thrown = e.toString();
      }
      expect(thrown, name + ": " + source + " to " + target).to.contain("ASSIGN_TYPE_CONFLICT");
    }
  });

  it("ASSIGN dynamic, writes through a matching type and returns 4 for a missing name", async () => {
    const code = `
      DATA lv TYPE i.
      FIELD-SYMBOLS <fs> TYPE i.
      ASSIGN ('LV') TO <fs>.
      ASSERT sy-subrc = 0.
      <fs> = 2.
      ASSERT lv = 2.
      ASSIGN ('MISSING') TO <fs>.
      ASSERT sy-subrc = 4.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN dynamic, ok", async () => {
    const code = `
DATA foo TYPE i.
FIELD-SYMBOLS <fs> TYPE any.
ASSIGN ('FOO') TO <fs>.
ASSERT sy-subrc = 0.
ASSERT <fs> IS ASSIGNED.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN dynamic, ok, text based", async () => {
    const code = `
DATA foo TYPE i.
DATA text TYPE string.
FIELD-SYMBOLS <fs> TYPE any.
text = 'FOO'.
ASSIGN (text) TO <fs>.
ASSERT sy-subrc = 0.
ASSERT <fs> IS ASSIGNED.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN dynamic, set subrc", async () => {
    const code = `
FIELD-SYMBOLS <fs> TYPE any.
ASSIGN ('SDFDSFS') TO <fs>.
ASSERT sy-subrc = 4.
ASSERT <fs> IS NOT ASSIGNED.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN another test", async () => {
    const code = `
DATA: BEGIN OF stru,
        bar TYPE i,
      END OF stru.
DATA lv TYPE c LENGTH 1.
FIELD-SYMBOLS <stru> TYPE any.
FIELD-SYMBOLS <field> TYPE simple.
ASSIGN stru TO <stru>.
ASSIGN COMPONENT 'BAR' OF STRUCTURE <stru> TO <field>.
ASSERT sy-subrc = 0.
DESCRIBE FIELD <field> TYPE lv.
WRITE lv.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("I");
  });

  it("ASSIGN float CASTING TYPE x", async () => {
// javascript / open-abap is little endian
    const code = `
    DATA lv_f TYPE f.
    FIELD-SYMBOLS <lv_hex> TYPE x.
    lv_f = 2.
    ASSIGN lv_f TO <lv_hex> CASTING TYPE x.
    WRITE <lv_hex>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0000000000000040");
  });

  it("ASSIGN float CASTING TYPE x, assign", async () => {
// javascript / open-abap is little endian
    const code = `
    DATA lv_f TYPE f.
    FIELD-SYMBOLS <lv_hex> TYPE x.
    ASSIGN lv_f TO <lv_hex> CASTING TYPE x.
    <lv_hex> = '0000000000000040'.
    ASSERT lv_f = 2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("recursion and field symbols", async () => {
    const code = `
CLASS lcl_font DEFINITION.
  PUBLIC SECTION.
    DATA bold TYPE c LENGTH 1.
ENDCLASS.

CLASS lcl_font IMPLEMENTATION.
ENDCLASS.

CLASS lcl_style DEFINITION.
  PUBLIC SECTION.
    DATA font TYPE REF TO lcl_font.
    METHODS constructor.
    CLASS-METHODS run1.
    CLASS-METHODS run2 IMPORTING foo TYPE any.
ENDCLASS.

CLASS lcl_style IMPLEMENTATION.
  METHOD constructor.
    CREATE OBJECT font.
  ENDMETHOD.

  METHOD run2.
    FIELD-SYMBOLS <attribute> TYPE any.
    ASSIGN ('foo->bold') TO <attribute>.
    ASSERT sy-subrc = 0.
    <attribute> = abap_true.
  ENDMETHOD.

  METHOD run1.
    DATA style TYPE REF TO lcl_style.
    FIELD-SYMBOLS <attribute> TYPE any.
    CREATE OBJECT style.
    ASSIGN ('style->font') TO <attribute>.
    run2( <attribute> ).
    WRITE style->font->bold.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl_style=>run1( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("X");
  });

  it("ASSIGN tab CASTING TYPE x", async () => {
    const code = `
  TYPES hex TYPE x LENGTH 10.
  DATA tab TYPE STANDARD TABLE OF hex WITH HEADER LINE.
  DATA len TYPE i.
  FIELD-SYMBOLS <binary> TYPE x.
  ASSIGN COMPONENT 1 OF STRUCTURE tab TO <binary> TYPE 'X'.
  ASSERT sy-subrc = 4.
  ASSIGN COMPONENT 0 OF STRUCTURE tab TO <binary> TYPE 'X'.
  ASSERT sy-subrc = 0.
  DESCRIBE FIELD <binary> LENGTH len IN BYTE MODE.
  WRITE len.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("10");
  });

  it("ASSIGN tab", async () => {
    const code = `
    TYPES char TYPE c LENGTH 10.
    DATA tab TYPE STANDARD TABLE OF char WITH DEFAULT KEY.
    FIELD-SYMBOLS <any> TYPE any.

    ASSIGN COMPONENT 1 OF STRUCTURE tab TO <any>.
    WRITE / sy-subrc.
    ASSIGN COMPONENT 0 OF STRUCTURE tab TO <any>.
    WRITE / sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4\n0");
  });

  it("ASSIGN dynamic", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA foo TYPE REF TO ty.
FIELD-SYMBOLS <field> TYPE any.
CREATE DATA foo.
ASSIGN foo->('FIELD') TO <field>.
<field> = 2.
WRITE foo->field.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("ASSIGN dynamic 2", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA foo TYPE REF TO ty.
DATA: BEGIN OF symb,
        name TYPE string,
      END OF symb.
FIELD-SYMBOLS <field> TYPE any.
CREATE DATA foo.
symb-name = 'FIELD'.
ASSIGN foo->(symb-name) TO <field>.
<field> = 2.
WRITE foo->field.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("ASSIGN dynamic attribute through structure object reference", async () => {
    const code = `
CLASS lcl_main DEFINITION.
  PUBLIC SECTION.
    DATA attr_1 TYPE i.
    METHODS run.
ENDCLASS.

CLASS lcl_main IMPLEMENTATION.
  METHOD run.
    TYPES: BEGIN OF ty_struct,
             o_main TYPE REF TO lcl_main,
           END OF ty_struct.
    DATA(ls_struct) = VALUE ty_struct( o_main = NEW #( ) ).
    FIELD-SYMBOLS <attr_1> TYPE any.
    ASSIGN ls_struct-o_main->('attr_1') TO <attr_1>.
    ASSERT sy-subrc = 0.
    <attr_1> = 42.
    WRITE ls_struct-o_main->attr_1.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl_main.
  CREATE OBJECT lo.
  lo->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("42");
  });

  it("ASSIGN dynamic private attribute through structure object reference, friend", async () => {
    const code = `
CLASS lcl_friend DEFINITION DEFERRED.

CLASS lcl_main DEFINITION FRIENDS lcl_friend.
  PRIVATE SECTION.
    DATA attr_1 TYPE i.
ENDCLASS.

CLASS lcl_main IMPLEMENTATION.
ENDCLASS.

CLASS lcl_friend DEFINITION.
  PUBLIC SECTION.
    METHODS run.
ENDCLASS.

CLASS lcl_friend IMPLEMENTATION.
  METHOD run.
    TYPES: BEGIN OF ty_struct,
             o_main TYPE REF TO lcl_main,
           END OF ty_struct.
    DATA(ls_struct) = VALUE ty_struct( o_main = NEW #( ) ).
    FIELD-SYMBOLS <attr_1> TYPE any.
    ASSIGN ls_struct-o_main->('attr_1') TO <attr_1>.
    ASSERT sy-subrc = 0.
    <attr_1> = 42.
    WRITE ls_struct-o_main->attr_1.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  NEW lcl_friend( )->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("42");
  });

  it("ASSIGN unassigned deref data reference", async () => {
    const code = `
DATA ref TYPE REF TO data.
FIELD-SYMBOLS <table> TYPE ANY TABLE.

ASSIGN ref->* TO <table>.
WRITE sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4");
  });

  it("unassigned fs", async () => {
    const code = `
    FIELD-SYMBOLS <table1> TYPE ANY TABLE.
    FIELD-SYMBOLS <table2> TYPE ANY TABLE.
    ASSIGN <table1> TO <table2>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch(e) {
      expect(e.toString()).to.contain("GETWA_NOT_ASSIGNED");
    }
  });

  it("wrong type", async () => {
    const code = `
DATA dref TYPE REF TO data.
FIELD-SYMBOLS <table> TYPE ANY TABLE.
CREATE DATA dref TYPE i.
ASSIGN dref->* TO <table>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch(e) {
      expect(e.toString()).to.contain("ASSIGN_TYPE_CONFLICT");
    }
  });

  it("value from namespaced intf", async () => {
    const code = `
INTERFACE /foo/if.
  DATA int TYPE i.
ENDINTERFACE.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES /foo/if.
    METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    DATA lv_str TYPE string.
    FIELD-SYMBOLS <fs> TYPE i.
    lv_str = '/FOO/IF~INT'.
    ASSIGN (lv_str) TO <fs>.
    WRITE sy-subrc.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lo->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0");
  });

  it("spaces in dynname", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA vart TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  FIELD-SYMBOLS <fs> TYPE i.
  CREATE OBJECT lo.
  ASSIGN ('LO->VART   ') TO <fs>.
  ASSERT sy-subrc = 0.
  <fs> = 2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("spaces in dynname, another example", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA vari TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  FIELD-SYMBOLS <fs> TYPE i.
  CREATE OBJECT lo.
  ASSIGN lo->('VARI   ') TO <fs>.
  ASSERT sy-subrc = 0.
  <fs> = 2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("dynamic assign ME->", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA foo TYPE i.
    METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    FIELD-SYMBOLS <fs1> TYPE any.
    FIELD-SYMBOLS <fs2> TYPE any.
    ASSIGN ('me->FOO') TO <fs1>.
    WRITE / sy-subrc.
    <fs1> = 2.
    ASSIGN ('ME->FOO') TO <fs2>.
    WRITE / sy-subrc.
    WRITE / <fs2>.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lo->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("0\n0\n2");
  });

  it("dynamic assign ME->, another case", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA foo TYPE i.
    METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    DATA lv_name TYPE c LENGTH 10.
    FIELD-SYMBOLS <fs1> TYPE any.
    lv_name = 'FOO'.
    ASSIGN me->(lv_name) TO <fs1>.
    WRITE / sy-subrc.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lo->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("0");
  });

  it("dynamic assign ME->, another case, upper", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA foo TYPE i.
    METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    DATA lv_name TYPE c LENGTH 10.
    FIELD-SYMBOLS <fs1> TYPE any.
    lv_name = 'FOO'.
    ASSIGN ME->(lv_name) TO <fs1>.
    WRITE / sy-subrc.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lo->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("0");
  });

  it("dynamic assign ref deep", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA: BEGIN OF foo,
            field TYPE i,
          END OF foo.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA lo_ref TYPE REF TO lcl.
  FIELD-SYMBOLS <any> TYPE any.
  CREATE OBJECT lo_ref.
  lo_ref->foo-field = 2.
  ASSIGN ('LO_REF->FOO-FIELD') TO <any>.
  WRITE / sy-subrc.
  WRITE / <any>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("0\n2");
  });

  it("component deep", async () => {
    const code = `
FIELD-SYMBOLS <test> TYPE data.
DATA: BEGIN OF foo,
        BEGIN OF bar,
          baz TYPE string,
        END OF bar,
      END OF foo.

ASSIGN COMPONENT 'BAR-BAZ' OF STRUCTURE foo TO <test>.
IF sy-subrc <> 0.
  WRITE / 'BUG'.
ELSE.
  WRITE / 'OK'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("OK");
  });

  it("component deep, missing step", async () => {
    const code = `
FIELD-SYMBOLS <test> TYPE data.
DATA: BEGIN OF foo,
        BEGIN OF bar,
          baz TYPE string,
        END OF bar,
      END OF foo.

ASSIGN COMPONENT 'NOPE-BAZ' OF STRUCTURE foo TO <test>.
WRITE / sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("4");
  });

  it("fs", async () => {
    const code = `
CLASS lcl_attribute DEFINITION.
  PUBLIC SECTION.
    DATA foo TYPE i.
ENDCLASS.
CLASS lcl_attribute IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl_attribute.
  FIELD-SYMBOLS <any> TYPE REF TO lcl_attribute.
  FIELD-SYMBOLS <feld> TYPE any.
  CREATE OBJECT ref.
  ASSIGN ref TO <any>.
  ASSIGN <any>->('FOO') TO <feld>.
  WRITE <feld>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("0");
  });

  it("dynamic name, a reference typed with an interface reaches only that interface's components", async () => {
    // as on an ABAP Platform system: an interface reference reaches the components of its
    // interface, a class or OBJECT reference every component of the dynamic type
    const code = `
INTERFACE lif_inner.
  DATA inner TYPE i.
ENDINTERFACE.

INTERFACE lif_outer.
  INTERFACES lif_inner.
  DATA outer TYPE i.
ENDINTERFACE.

CLASS lcl_super DEFINITION.
  PUBLIC SECTION.
    DATA base TYPE i.
ENDCLASS.
CLASS lcl_super IMPLEMENTATION.
ENDCLASS.

CLASS lcl_impl DEFINITION INHERITING FROM lcl_super.
  PUBLIC SECTION.
    INTERFACES lif_outer.
    DATA own TYPE i.
    DATA ref TYPE REF TO lif_outer.
ENDCLASS.
CLASS lcl_impl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA li TYPE REF TO lif_outer.
  DATA lo_super TYPE REF TO lcl_super.
  DATA lo_obj TYPE REF TO object.
  DATA lo_impl TYPE REF TO lcl_impl.
  DATA lt_names TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
  DATA lv_name TYPE string.
  FIELD-SYMBOLS <any> TYPE any.

  CREATE OBJECT lo_impl.
  lo_impl->ref = lo_impl.
  li = lo_impl.
  lo_super = lo_impl.
  lo_obj = lo_impl.

  APPEND 'LI->OUTER' TO lt_names.
  APPEND 'li->outer' TO lt_names.
  APPEND 'LI->LIF_OUTER~OUTER' TO lt_names.
  APPEND 'LI->LIF_INNER~INNER' TO lt_names.
  APPEND 'LI->INNER' TO lt_names.
  APPEND 'LI->LIF_OUTER~INNER' TO lt_names.
  APPEND 'LI->OWN' TO lt_names.
  APPEND 'LI->BASE' TO lt_names.
  APPEND 'LO_SUPER->OWN' TO lt_names.
  APPEND 'LO_SUPER->LIF_OUTER~OUTER' TO lt_names.
  APPEND 'LO_SUPER->OUTER' TO lt_names.
  APPEND 'LO_OBJ->OWN' TO lt_names.
  APPEND 'LO_OBJ->LIF_INNER~INNER' TO lt_names.
  APPEND 'LO_OBJ->REF->OUTER' TO lt_names.
  APPEND 'LO_OBJ->REF->OWN' TO lt_names.
  LOOP AT lt_names INTO lv_name.
    UNASSIGN <any>.
    ASSIGN (lv_name) TO <any>.
    WRITE / |{ lv_name } { sy-subrc }|.
  ENDLOOP.

  ASSIGN li->('OWN') TO <any>.
  WRITE / |li->('OWN') { sy-subrc }|.
  ASSIGN li->('OUTER') TO <any>.
  WRITE / |li->('OUTER') { sy-subrc }|.
  ASSIGN lo_super->('OWN') TO <any>.
  WRITE / |lo_super->('OWN') { sy-subrc }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal(`LI->OUTER 0
li->outer 0
LI->LIF_OUTER~OUTER 0
LI->LIF_INNER~INNER 0
LI->INNER 4
LI->LIF_OUTER~INNER 4
LI->OWN 4
LI->BASE 4
LO_SUPER->OWN 0
LO_SUPER->LIF_OUTER~OUTER 0
LO_SUPER->OUTER 4
LO_OBJ->OWN 0
LO_OBJ->LIF_INNER~INNER 0
LO_OBJ->REF->OUTER 0
LO_OBJ->REF->OWN 4
li->('OWN') 4
li->('OUTER') 0
lo_super->('OWN') 0`);
  });

  it("dynamic name, an IMPORTING parameter typed REF TO object reaches every component, also when the actual is an interface reference", async () => {
    const code = `
INTERFACE lif_inner.
  DATA inner TYPE i.
ENDINTERFACE.

INTERFACE lif_intf.
  INTERFACES lif_inner.
  DATA outer TYPE i.
ENDINTERFACE.

CLASS lcl_impl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_intf.
    DATA own TYPE i.
    CLASS-METHODS by_ref IMPORTING obj TYPE REF TO object.
    CLASS-METHODS inner IMPORTING obj TYPE REF TO lif_inner.
    CLASS-METHODS by_value IMPORTING VALUE(obj) TYPE REF TO object.
    CLASS-METHODS changing CHANGING obj TYPE REF TO object.
ENDCLASS.
CLASS lcl_impl IMPLEMENTATION.
  METHOD by_ref.
    FIELD-SYMBOLS <any> TYPE any.
    ASSIGN obj->('OWN') TO <any>.
    WRITE / |by_ref { sy-subrc }|.
  ENDMETHOD.
  METHOD inner.
    FIELD-SYMBOLS <any> TYPE any.
    ASSIGN obj->('INNER') TO <any>.
    WRITE / |inner { sy-subrc }|.
    ASSIGN obj->('OWN') TO <any>.
    WRITE / |inner own { sy-subrc }|.
  ENDMETHOD.
  METHOD by_value.
    FIELD-SYMBOLS <any> TYPE any.
    ASSIGN obj->('OWN') TO <any>.
    WRITE / |by_value { sy-subrc }|.
  ENDMETHOD.
  METHOD changing.
    FIELD-SYMBOLS <any> TYPE any.
    ASSIGN obj->('OWN') TO <any>.
    WRITE / |changing { sy-subrc }|.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA li TYPE REF TO lif_intf.
  DATA lo TYPE REF TO object.
  FIELD-SYMBOLS <li> TYPE any.
  CREATE OBJECT li TYPE lcl_impl.
  lcl_impl=>by_ref( li ).
  ASSIGN li TO <li>.
  lcl_impl=>by_ref( <li> ).
  lcl_impl=>inner( li ).
  lcl_impl=>by_value( li ).
  lo = li.
  lcl_impl=>changing( CHANGING obj = lo ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal(`by_ref 0
by_ref 0
inner 0
inner own 4
by_value 0
changing 0`);
  });

  it("interfaced field name", async () => {
    const code = `
INTERFACE lif_intf.
  DATA field TYPE i.
ENDINTERFACE.

CLASS lcl_impl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_intf.
ENDCLASS.
CLASS lcl_impl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA lo_foo TYPE REF TO lcl_impl.
  DATA lv_name TYPE string.
  FIELD-SYMBOLS <any> TYPE any.

  CREATE OBJECT lo_foo.
  lv_name = 'LIF_INTF~FIELD'.

  ASSIGN lo_foo->('LIF_INTF~FIELD') TO <any>.
  ASSERT sy-subrc = 0.
  ASSIGN lo_foo->(lv_name) TO <any>.
  ASSERT sy-subrc = 0.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("dynamic dereference", async () => {
    const code = `
CLASS lcl_foo DEFINITION.
  PUBLIC SECTION.
    DATA foo TYPE REF TO i.
    METHODS constructor.
ENDCLASS.

CLASS lcl_foo IMPLEMENTATION.
  METHOD constructor.
    CREATE DATA foo.
    foo->* = 5.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo_foo TYPE REF TO lcl_foo.
  FIELD-SYMBOLS <int> TYPE i.
  CREATE OBJECT lo_foo.
  ASSIGN lo_foo->('FOO->*') TO <int>.
  ASSERT sy-subrc = 0.
  WRITE / <int>.
  <int> = 2.
  WRITE / lo_foo->foo->*.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("5\n2");
  });

  it("assign arrow obj", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS bar IMPORTING i_source TYPE any.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD bar.
    FIELD-SYMBOLS <attribute> TYPE any.
    DATA attribute_name TYPE string.
    attribute_name = 'i_source->DFSDF'.
    ASSIGN (attribute_name) TO <attribute>.
    WRITE / sy-subrc.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  FIELD-SYMBOLS <fs> TYPE REF TO lcl.
  DATA obj TYPE REF TO lcl.
  ASSIGN obj TO <fs>.
  lcl=>bar( <fs> ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("4");
  });

  it("assign inline and ref", async () => {
    const code = `
FORM foo.
  DATA max_val TYPE REF TO i.
  GET REFERENCE OF 1 INTO max_val.
  ASSIGN max_val->* TO FIELD-SYMBOL(<max>).
  WRITE / <max>.
ENDFORM.

START-OF-SELECTION.
  PERFORM foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("1");
  });

  it("concatenated component", async () => {
    const code = `
DATA: BEGIN OF stru,
        foobar TYPE i,
      END OF stru.
FIELD-SYMBOLS <lv_quantity> TYPE i.
ASSIGN COMPONENT 'FOO' && 'BAR' OF STRUCTURE stru TO <lv_quantity>.
WRITE / <lv_quantity>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("0");
  });

  it("ASSIGN, field with namespace", async () => {
    const code = `
TYPES: BEGIN OF ty_namespace,
         /namespace/field TYPE string,
       END OF ty_namespace.

DATA: ls_data   TYPE ty_namespace,
var type string,
      lv_result TYPE string.

FIELD-SYMBOLS: <fs> TYPE any.

ls_data-/namespace/field = 'hello'.
var = '/namespace/field'.

" This triggers the bug: ASSIGN with a namespaced component name
ASSIGN ls_data-(var) TO <fs>.   " dynamic assign by name

IF sy-subrc = 0.
  lv_result = <fs>.
  WRITE: / lv_result.
ELSE.
  WRITE: / 'ASSIGN failed (subrc=4)'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("hello");
  });

  it("ASSIGN, table line dynamic", async () => {
    const code = `
TYPES: lty_tab TYPE STANDARD TABLE OF string WITH DEFAULT KEY.

DATA: lt      TYPE lty_tab,
      lr      TYPE REF TO data,
      lv_name TYPE string VALUE 'TABLE_LINE',
      lr2     TYPE REF TO data.

FIELD-SYMBOLS: <fs> TYPE any.

GET REFERENCE OF lt INTO lr.
ASSIGN lr->(lv_name) TO <fs>.
ASSERT sy-subrc = 4.
ASSERT <fs> IS NOT ASSIGNED.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN, table dynamic non-component", async () => {
    const code = `
DATA lt_values TYPE STANDARD TABLE OF string WITH EMPTY KEY.
DATA lr_data   TYPE REF TO data.
DATA component TYPE string VALUE 'NOT_A_COMPONENT'.
FIELD-SYMBOLS <value> TYPE any.
GET REFERENCE OF lt_values INTO lr_data.
ASSIGN lr_data->(component) TO <value>.
ASSERT sy-subrc = 4.
ASSERT <value> IS NOT ASSIGNED.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN CASTING preserves date arithmetic", async () => {
    const code = `
DATA lv_date TYPE d.
FIELD-SYMBOLS <fs_date> TYPE d.
lv_date = sy-datum + 2.
ASSIGN lv_date TO <fs_date> CASTING.
ASSERT 2 = <fs_date> - sy-datum.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN CASTING date stays linked across reads and writes", async () => {
    const code = `
DATA lv_date TYPE d VALUE '20240228'.
DATA lv_start TYPE d VALUE '20240228'.
FIELD-SYMBOLS <fs_date> TYPE d.
ASSIGN lv_date TO <fs_date> CASTING.
ASSERT <fs_date> = lv_start.
lv_date = lv_date + 2.
ASSERT <fs_date> = '20240301'.
ASSERT 2 = <fs_date> - lv_start.
ASSERT -2 = lv_start - <fs_date>.
<fs_date> = <fs_date> + 1.
ASSERT lv_date = '20240302'.
CLEAR <fs_date>.
ASSERT lv_date IS INITIAL.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN, data reference namespaced component", async () => {
    const code = `
TYPES:
  BEGIN OF ty_data,
    /foo/test TYPE string,
  END OF ty_data.
DATA structure      TYPE ty_data.
DATA data_reference TYPE REF TO data.
DATA component_name TYPE string VALUE '/FOO/TEST'.
FIELD-SYMBOLS <value> TYPE any.
structure-/foo/test = 'TEST'.
GET REFERENCE OF structure INTO data_reference.
ASSIGN data_reference->(component_name) TO <value>.
ASSERT sy-subrc = 0.
ASSERT <value> = 'TEST'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN, table expression should not throw", async () => {
    const code = `
TYPES: BEGIN OF ty,
         code TYPE i,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
FIELD-SYMBOLS <fs> LIKE LINE OF tab.
INSERT VALUE #( code = 1 ) INTO TABLE tab.
ASSIGN tab[ code = 1 ] TO <fs>.
WRITE / sy-subrc.
ASSIGN tab[ code = 2 ] TO <fs>.
WRITE / sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("0\n4");
  });

  it("ASSIGN dynamic, dereference after a component that does not exist", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA ref TYPE REF TO i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
ENDCLASS.

FORM run.
  DATA obj TYPE REF TO lcl.
  FIELD-SYMBOLS <fs> TYPE any.
  CREATE OBJECT obj.
  GET REFERENCE OF 42 INTO obj->ref.

  ASSIGN ('OBJ->REF->*') TO <fs>.
  WRITE / sy-subrc.
  WRITE / <fs>.

  ASSIGN ('OBJ->NOT_THERE->*') TO <fs>.
  WRITE / sy-subrc.
ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("0\n42\n4");
  });

  it("ASSIGN, a static data object does not set sy-subrc", async () => {
    // as measured on a 7.58 system, sy-subrc is 4 from the READ TABLE before each ASSIGN
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA mv_attr TYPE i VALUE 7.
    DATA mo_obj TYPE REF TO object.
    METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    DATA lt_empty TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
    DATA lv_i TYPE i VALUE 1.
    DATA lv_c TYPE c LENGTH 5 VALUE 'abcde'.
    DATA lr TYPE REF TO i.
    DATA lt_i TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
    DATA: BEGIN OF ls,
            a TYPE i,
            b TYPE i,
          END OF ls.
    FIELD-SYMBOLS <fs> TYPE any.

    lr = REF #( lv_i ).
    APPEND 1 TO lt_i.
    mo_obj = me.

    READ TABLE lt_empty INDEX 1 TRANSPORTING NO FIELDS.
    ASSIGN lv_i TO <fs>.
    WRITE / sy-subrc.

    READ TABLE lt_empty INDEX 1 TRANSPORTING NO FIELDS.
    ASSIGN me->mv_attr TO <fs>.
    WRITE / sy-subrc.

    READ TABLE lt_empty INDEX 1 TRANSPORTING NO FIELDS.
    ASSIGN mo_obj TO <fs>.
    WRITE / sy-subrc.

    READ TABLE lt_empty INDEX 1 TRANSPORTING NO FIELDS.
    ASSIGN lv_c+1(2) TO <fs>.
    WRITE / sy-subrc.

    READ TABLE lt_empty INDEX 1 TRANSPORTING NO FIELDS.
    ASSIGN ('ME->MV_ATTR') TO <fs>.
    WRITE / sy-subrc.

    READ TABLE lt_empty INDEX 1 TRANSPORTING NO FIELDS.
    ASSIGN lr->* TO <fs>.
    WRITE / sy-subrc.

    READ TABLE lt_empty INDEX 1 TRANSPORTING NO FIELDS.
    ASSIGN lt_i[ 1 ] TO <fs>.
    WRITE / sy-subrc.

    READ TABLE lt_empty INDEX 1 TRANSPORTING NO FIELDS.
    ASSIGN COMPONENT 1 OF STRUCTURE ls TO <fs>.
    WRITE / sy-subrc.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  NEW lcl( )->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("4\n4\n4\n4\n0\n0\n0\n0");
  });

  it("ASSIGN of a sorted table to a STANDARD TABLE field symbol is a type conflict", async () => {
    const code = `
DATA st TYPE SORTED TABLE OF i WITH UNIQUE KEY table_line.
FIELD-SYMBOLS <t> TYPE STANDARD TABLE.
ASSIGN st TO <t>.
WRITE sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail("expected ASSIGN_TYPE_CONFLICT");
    } catch(e) {
      expect(e.toString()).to.contain("ASSIGN_TYPE_CONFLICT");
    }
  });

  it("ASSIGN, the table kind of the field symbol against the kind of the source", async () => {
    const cases: [string, string, boolean][] = [
      ["HASHED", "STANDARD TABLE", true],
      ["STANDARD", "SORTED TABLE", true],
      ["STANDARD", "HASHED TABLE", true],
      ["SORTED", "HASHED TABLE", true],
      ["HASHED", "INDEX TABLE", true],
      ["STANDARD", "STANDARD TABLE", false],
      ["SORTED", "SORTED TABLE", false],
      ["HASHED", "HASHED TABLE", false],
      ["STANDARD", "INDEX TABLE", false],
      ["SORTED", "INDEX TABLE", false],
      ["STANDARD", "ANY TABLE", false],
      ["SORTED", "ANY TABLE", false],
      ["HASHED", "ANY TABLE", false],
    ];
    for (const [source, target, conflict] of cases) {
      const key = source === "STANDARD" ? "WITH DEFAULT KEY" : "WITH UNIQUE KEY table_line";
      const code = `
DATA tab TYPE ${source} TABLE OF i ${key}.
FIELD-SYMBOLS <t> TYPE ${target}.
ASSIGN tab TO <t>.
WRITE sy-subrc.`;
      const js = await run(code);
      const f = new AsyncFunction("abap", js);
      abap = new ABAP({console: new MemoryConsole()});
      let thrown = "";
      try {
        await f(abap);
      } catch(e) {
        thrown = e.toString();
      }
      if (conflict) {
        expect(thrown, source + " to " + target).to.contain("ASSIGN_TYPE_CONFLICT");
      } else {
        expect(thrown, source + " to " + target).to.equal("");
        expect(abap.console.get(), source + " to " + target).to.equal("0");
      }
    }
  });

  it("ASSIGN of a dereferenced string to a TYPE i field symbol is a type conflict", async () => {
    const code = `
DATA r TYPE REF TO data.
FIELD-SYMBOLS <i> TYPE i.
CREATE DATA r TYPE string.
ASSIGN r->* TO <i>.
WRITE sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    let thrown = "";
    try {
      await f(abap);
    } catch(e) {
      thrown = e.toString();
    }
    expect(thrown).to.contain("ASSIGN_TYPE_CONFLICT");
  });

  it("ASSIGN of a dereferenced string to a TYPE any field symbol, and with CASTING, and the same type", async () => {
    const code = `
DATA r TYPE REF TO data.
DATA c TYPE c LENGTH 4.
FIELD-SYMBOLS <a> TYPE any.
FIELD-SYMBOLS <i> TYPE i.
FIELD-SYMBOLS <s> TYPE string.
CREATE DATA r TYPE string.
ASSIGN r->* TO <a>.
WRITE / sy-subrc.
ASSIGN r->* TO <s>.
WRITE / sy-subrc.
ASSIGN c TO <i> CASTING.
IF <i> IS ASSIGNED.
  WRITE / 'casting'.
ENDIF.
CREATE DATA r TYPE i.
ASSIGN r->* TO <i>.
WRITE / sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n0\ncasting\n0");
  });


  it("ASSIGN COMPONENT of a c LENGTH 4 to a TYPE string field symbol is a type conflict, #417", async () => {
    const code = `
TYPES:
  BEGIN OF ts_test,
    a TYPE c LENGTH 4,
  END OF ts_test.
DATA ls_test TYPE ts_test.
FIELD-SYMBOLS <lv> TYPE string.
ASSIGN COMPONENT 'A' OF STRUCTURE ls_test TO <lv>.
WRITE <lv>.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    let thrown = "";
    try {
      await f(abap);
    } catch(e) {
      thrown = e.toString();
    }
    expect(thrown).to.contain("ASSIGN_TYPE_CONFLICT");
  });

  it("ASSIGN COMPONENT, by name and by index, of another elementary type is a type conflict", async () => {
    const cases: [string, string, string][] = [
      ["string", "i", "'A'"],
      ["string", "i", "1"],
      ["i", "string", "'A'"],
      ["c LENGTH 4", "string", "1"],
      ["d", "t", "'A'"],
      ["f", "int8", "'A'"],
    ];
    for (const [source, target, component] of cases) {
      const code = `
TYPES: BEGIN OF ty, a TYPE ${source}, END OF ty.
DATA ls TYPE ty.
FIELD-SYMBOLS <fs> TYPE ${target}.
ASSIGN COMPONENT ${component} OF STRUCTURE ls TO <fs>.
WRITE sy-subrc.`;
      const js = await run(code);
      const f = new AsyncFunction("abap", js);
      abap = new ABAP({console: new MemoryConsole()});
      let thrown = "";
      try {
        await f(abap);
      } catch(e) {
        thrown = e.toString();
      }
      expect(thrown, source + " to " + target + " by " + component).to.contain("ASSIGN_TYPE_CONFLICT");
    }
  });

  it("ASSIGN COMPONENT of the same type, to a generic field symbol, and through a field symbol", async () => {
    const code = `
TYPES: BEGIN OF ty,
         c TYPE c LENGTH 4,
         s TYPE string,
         i TYPE i,
       END OF ty.
DATA ls TYPE ty.
FIELD-SYMBOLS <stru> TYPE any.
FIELD-SYMBOLS <s> TYPE string.
FIELD-SYMBOLS <i> TYPE i.
FIELD-SYMBOLS <any> TYPE any.
FIELD-SYMBOLS <simple> TYPE simple.
FIELD-SYMBOLS <c> TYPE c.
ASSIGN COMPONENT 'S' OF STRUCTURE ls TO <s>.
<s> = 'hello'.
WRITE / ls-s.
ASSIGN COMPONENT 3 OF STRUCTURE ls TO <i>.
<i> = 42.
WRITE / ls-i.
ASSIGN COMPONENT 'C' OF STRUCTURE ls TO <any>.
WRITE / sy-subrc.
ASSIGN COMPONENT 'C' OF STRUCTURE ls TO <simple>.
WRITE / sy-subrc.
ASSIGN COMPONENT 'C' OF STRUCTURE ls TO <c>.
WRITE / sy-subrc.
ASSIGN ls TO <stru>.
ASSIGN COMPONENT 'I' OF STRUCTURE <stru> TO <i>.
WRITE / <i>.
ASSIGN COMPONENT 'NOPE' OF STRUCTURE ls TO <i>.
WRITE / sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("hello\n42\n0\n0\n0\n42\n4");
  });

  it("ASSIGN COMPONENT through a field symbol to another elementary type is a type conflict", async () => {
    const code = `
TYPES: BEGIN OF ty, a TYPE c LENGTH 4, END OF ty.
DATA ls TYPE ty.
FIELD-SYMBOLS <stru> TYPE any.
FIELD-SYMBOLS <i> TYPE i.
ASSIGN ls TO <stru>.
ASSIGN COMPONENT 'A' OF STRUCTURE <stru> TO <i>.
WRITE sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    let thrown = "";
    try {
      await f(abap);
    } catch(e) {
      thrown = e.toString();
    }
    expect(thrown).to.contain("ASSIGN_TYPE_CONFLICT");
  });


  it("ASSIGN INCREMENT, RANGE and sy-subrc, flat structure of integers", async () => {
    const code = `
DATA: BEGIN OF s,
        a TYPE i VALUE 1,
        b TYPE i VALUE 2,
        c TYPE i VALUE 3,
        d TYPE i VALUE 4,
      END OF s.
DATA lv TYPE i VALUE 7.
FIELD-SYMBOLS <i> TYPE i.
ASSIGN s-a INCREMENT 1 TO <i>.
ASSERT sy-subrc = 4.
ASSERT <i> IS NOT ASSIGNED.
ASSIGN s-a INCREMENT 0 TO <i>.
ASSERT sy-subrc = 0.
ASSERT <i> = 1.
ASSIGN s-a INCREMENT 3 TO <i> RANGE s.
ASSERT sy-subrc = 0.
ASSERT <i> = 4.
ASSIGN s-a INCREMENT 4 TO <i> RANGE s.
ASSERT sy-subrc = 4.
ASSERT <i> = 4.
ASSIGN s-b INCREMENT -1 TO <i> RANGE s.
ASSERT sy-subrc = 0.
ASSERT <i> = 1.
UNASSIGN <i>.
ASSIGN s-a INCREMENT -1 TO <i> RANGE s.
ASSERT sy-subrc = 4.
ASSERT <i> IS NOT ASSIGNED.
ASSIGN s-a INCREMENT 1 TO <i> RANGE s.
<i> = 99.
ASSERT s-b = 99.
ASSIGN lv INCREMENT 0 TO <i>.
ASSERT sy-subrc = 0.
ASSERT <i> = 7.
UNASSIGN <i>.
ASSIGN lv INCREMENT 1 TO <i>.
ASSERT sy-subrc = 4.
ASSERT <i> IS NOT ASSIGNED.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN INCREMENT, character components, write through the field symbol", async () => {
    const code = `
DATA: BEGIN OF t,
        x TYPE c LENGTH 2 VALUE 'ab',
        y TYPE c LENGTH 2 VALUE 'cd',
        z TYPE c LENGTH 2 VALUE 'ef',
      END OF t.
DATA inc TYPE i.
FIELD-SYMBOLS <c> TYPE c.
ASSIGN t-x INCREMENT 1 TO <c> RANGE t.
ASSERT sy-subrc = 0.
ASSERT <c> = 'cd'.
ASSIGN t-x INCREMENT 2 TO <c> RANGE t.
ASSERT sy-subrc = 0.
ASSERT <c> = 'ef'.
UNASSIGN <c>.
ASSIGN t-x INCREMENT 3 TO <c> RANGE t.
ASSERT sy-subrc = 4.
ASSERT <c> IS NOT ASSIGNED.
DO 3 TIMES.
  inc = sy-index - 1.
  ASSIGN t-x INCREMENT inc TO <c> RANGE t.
  <c> = |{ sy-index }|.
ENDDO.
ASSERT t-x = '1'.
ASSERT t-y = '2'.
ASSERT t-z = '3'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN INCREMENT, include, nested structure, strings and a field symbol as data object", async () => {
    const code = `
TYPES: BEGIN OF ty_in,
         p TYPE i,
         q TYPE i,
       END OF ty_in.
DATA: BEGIN OF s,
        a TYPE i VALUE 1,
        b TYPE i VALUE 2.
        INCLUDE TYPE ty_in.
DATA:   n    TYPE ty_in,
        str1 TYPE string VALUE \`s1\`,
        str2 TYPE string VALUE \`s2\`,
      END OF s.
FIELD-SYMBOLS <i> TYPE i.
FIELD-SYMBOLS <s> TYPE string.
FIELD-SYMBOLS <a> TYPE any.
s-p = 3.
s-q = 4.
s-n-p = 5.
s-n-q = 6.
ASSIGN s-a INCREMENT 2 TO <i> RANGE s.
ASSERT sy-subrc = 0.
ASSERT <i> = 3.
ASSIGN s-a INCREMENT 5 TO <i> RANGE s.
ASSERT sy-subrc = 0.
ASSERT <i> = 6.
ASSIGN s-str1 INCREMENT 1 TO <s> RANGE s.
ASSERT sy-subrc = 0.
ASSERT <s> = \`s2\`.
ASSIGN s-b TO <a>.
ASSIGN <a> INCREMENT 1 TO <i> RANGE s.
ASSERT sy-subrc = 0.
ASSERT <i> = 3.
ASSIGN s-n-p INCREMENT 1 TO <i> RANGE s-n.
ASSERT sy-subrc = 0.
ASSERT <i> = 6.
UNASSIGN <i>.
ASSIGN s-n-p INCREMENT 2 TO <i> RANGE s-n.
ASSERT sy-subrc = 4.
ASSERT <i> IS NOT ASSIGNED.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ASSIGN INCREMENT, an area of another type is ASSIGN_TYPE_CONFLICT, after the range check", async () => {
    const code = `
DATA: BEGIN OF struc,
        word TYPE c LENGTH 4 VALUE 'abcd',
        int1 TYPE i          VALUE 111,
        int2 TYPE i          VALUE 222,
        stri TYPE string     VALUE \`efgh\`,
      END OF struc.
FIELD-SYMBOLS <int> TYPE i.
ASSIGN struc-word INCREMENT 100 TO <int> RANGE struc.
ASSERT sy-subrc = 4.
ASSIGN struc-word INCREMENT 1 TO <int> RANGE struc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail("expected ASSIGN_TYPE_CONFLICT");
    } catch(e) {
      expect(e.toString()).to.contain("ASSIGN_TYPE_CONFLICT");
    }
  });

});
