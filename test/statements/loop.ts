import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string, skipVersionCheck = false) {
  return runFiles(abap, [{filename: "zfoobar_loop.prog.abap", contents}], {skipVersionCheck});
}

describe("Running statements - LOOP", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("LOOP AT pass by value", async () => {
    const code = `
      data tab type table of i.
      data val type i.
      append 2 to tab.
      loop at tab into val.
        write / val.
        val = 1.
      endloop.
      loop at tab into val.
        write / val.
      endloop.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2\n2");
  });

  it("LOOP at assigning", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
    FIELD-SYMBOLS <row> TYPE i.
    APPEND 1 TO tab.
    LOOP AT tab ASSIGNING <row>.
      <row> = 2.
    ENDLOOP.
    LOOP AT tab ASSIGNING <row>.
      WRITE <row>.
    ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("LOOP, should set sy-tabix", async () => {
    const code = `
      DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
      DO 3 TIMES.
        APPEND 1 TO tab.
      ENDDO.
      DATA sdf TYPE i.
      LOOP AT tab INTO sdf.
        WRITE / sy-tabix.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2\n3");
  });

  it("LOOP AT WHERE", async () => {
    const code = `
      DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
      DATA line LIKE LINE OF tab.
      DO 5 TIMES.
        APPEND sy-index TO tab.
      ENDDO.
      LOOP AT tab INTO line WHERE table_line <> 3.
        WRITE / line.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2\n4\n5");
  });

  it("LOOP AT nothing with CONTINUE and EXIT", async () => {
    const code = `
      DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
      DATA row LIKE LINE OF tab.
      LOOP AT tab INTO row.
        CONTINUE.
      ENDLOOP.
      LOOP AT tab INTO row.
        EXIT.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("LOOPing and DELETE in same table", async () => {
    const code = `
      DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
      DATA row LIKE LINE OF tab.
      DO 4 TIMES.
        APPEND sy-index TO tab.
      ENDDO.
      ASSERT lines( tab ) = 4.
      LOOP AT tab INTO row.
        WRITE / sy-tabix.
        WRITE / row.
        DELETE tab INDEX 2.
      ENDLOOP.
      ASSERT lines( tab ) = 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n1\n2\n3\n2\n4");
  });

  it("LOOPing FROM and TO", async () => {
    const code = `
      DATA tab TYPE STANDARD TABLE OF i.
      DATA line TYPE i.
      DO 10 TIMES.
        APPEND sy-index TO tab.
      ENDDO.
      LOOP AT tab FROM 8 INTO line.
        WRITE line.
      ENDLOOP.
      WRITE / ''.
      LOOP AT tab TO 3 INTO line.
        WRITE line.
      ENDLOOP.
      WRITE / ''.
      LOOP AT tab FROM 5 TO 6 INTO line.
        WRITE line.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("8910\n 123\n 56");
  });

  it("LOOPing FROM and TO with var and fs", async () => {
    const code = `
      DATA tab TYPE STANDARD TABLE OF i.
      DATA line TYPE i.
      DATA from TYPE i.
      FIELD-SYMBOLS <to> TYPE i.
      DO 10 TIMES.
        APPEND sy-index TO tab.
      ENDDO.
      from = 4.
      ASSIGN 7 TO <to>.
      LOOP AT tab FROM from TO <to> INTO line.
        WRITE line.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4567");
  });

  it("LOOPing FROM and TO and WHERE", async () => {
    const code = `
      TYPES:
        BEGIN OF ty_struct,
          foo TYPE i,
          bar TYPE i,
        END OF ty_struct.
      DATA tab TYPE STANDARD TABLE OF ty_struct.
      DATA line TYPE ty_struct.
      DO 10 TIMES.
        line-foo = sy-index.
        line-bar = sy-index MOD 3.
        APPEND line TO tab.
        line-foo = sy-index * 3.
        line-bar = line-foo MOD 7 + 1.
        APPEND line TO tab.
      ENDDO.
      SORT tab BY foo bar.
      LOOP AT tab FROM 7 TO 13 INTO line WHERE foo < 8.
        WRITE |{ line-foo }-{ line-bar }.|.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("6-0.6-7.7-1.");
  });

  it("LOOPing FROM and TO, out of bounds", async () => {
    const code = `
      DATA tab TYPE STANDARD TABLE OF i.
      DATA line TYPE i.
      DO 5 TIMES.
        APPEND sy-index TO tab.
      ENDDO.
      LOOP AT tab FROM -3 TO 17 INTO line.
        WRITE line.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("12345");
  });

  it("LOOP AT <fs1> ASSIGNING <fs2>", async () => {
    const code = `
      TYPES:
        BEGIN OF ty_tabtab,
          index TYPE i,
          str_tab TYPE TABLE OF string,
        END OF ty_tabtab.
      DATA tabtab TYPE ty_tabtab.
      DATA foo TYPE TABLE OF ty_tabtab.
      tabtab-index = 1.
      APPEND 'foo' TO tabtab-str_tab.
      APPEND 'bar' TO tabtab-str_tab.
      APPEND tabtab TO foo.
      tabtab-index = 3.
      CLEAR tabtab-str_tab[].
      APPEND 'meh' TO tabtab-str_tab.
      APPEND tabtab TO foo.
      FIELD-SYMBOLS <foo> TYPE ty_tabtab.
      FIELD-SYMBOLS <bar> TYPE string.
      LOOP AT foo ASSIGNING <foo>.
        LOOP AT <foo>-str_tab ASSIGNING <bar>.
          WRITE <bar>.
        ENDLOOP.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foobarmeh");
  });

  it("LOOP with multiple conditions", async () => {
    const code = `
      TYPES:
        BEGIN OF ty_struct,
          foo TYPE i,
          bar TYPE i,
        END OF ty_struct.
      DATA tab TYPE STANDARD TABLE OF ty_struct.
      DATA line TYPE ty_struct.
      DO 10 TIMES.
        line-foo = sy-index.
        line-bar = sy-index MOD 3.
        APPEND line TO tab.
        line-foo = sy-index * 3.
        line-bar = line-foo MOD 7 + 1.
        APPEND line TO tab.
      ENDDO.
      SORT tab BY foo bar.
      LOOP AT tab INTO line WHERE foo < 10 AND bar >= 2.
        WRITE |{ line-foo }-{ line-bar }.|.
      ENDLOOP.
      WRITE / ''.
      LOOP AT tab INTO line WHERE foo > 25 OR bar = 7.
        WRITE |{ line-foo }-{ line-bar }.|.
      ENDLOOP.
      WRITE / ''.
      LOOP AT tab INTO line WHERE foo = 18 OR ( foo > 23 AND foo <= 30 ).
        WRITE |{ line-foo }-{ line-bar }.|.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2-2.3-4.5-2.6-7.8-2.9-3.\n 6-7.27-7.30-3.\n 18-5.24-4.27-7.30-3.");
  });

  it("LOOP should set sy-subrc", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
    APPEND 2 TO tab.
    LOOP AT tab TRANSPORTING NO FIELDS WHERE table_line = 1.
    ENDLOOP.
    WRITE / sy-subrc.
    LOOP AT tab TRANSPORTING NO FIELDS WHERE table_line = 2.
    ENDLOOP.
    WRITE / sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4\n0");
  });

  it("LOOP, sy-subrc empty table", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.
LOOP AT tab INTO row.
  WRITE 'hello'.
ENDLOOP.
IF sy-subrc <> 0.
  WRITE 'bye'.
ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("bye");
  });

  it("LOOP, sy-subrc and EXIT first row", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
    DATA row LIKE LINE OF tab.
    APPEND 1 TO tab.
    sy-subrc = 4.
    LOOP AT tab INTO row.
      EXIT.
    ENDLOOP.
    IF sy-subrc = 0.
      WRITE 'entered'.
    ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("entered");
  });

  it("LOOP, REFERENCE INTO", async () => {
    const code = `
TYPES: BEGIN OF ty_node,
         value TYPE i,
       END OF ty_node.
DATA tab TYPE STANDARD TABLE OF ty_node WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.
DATA ref TYPE REF TO ty_node.

APPEND row TO tab.

LOOP AT tab REFERENCE INTO ref.
  ref->value = 4.
ENDLOOP.
LOOP AT tab REFERENCE INTO ref.
  WRITE ref->value.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4");
  });

  it("LOOP and APPEND INITIl ASSIGNING", async () => {
    const code = `
  DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
  FIELD-SYMBOLS <row> LIKE LINE OF tab.
  APPEND INITIAL LINE TO tab ASSIGNING <row>.
  <row> = 1.
  APPEND INITIAL LINE TO tab ASSIGNING <row>.
  <row> = 2.
  LOOP AT tab ASSIGNING <row>.
    WRITE / <row>.
  ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2");
  });

  it("LOOP refs", async () => {
    const code = `
TYPES: BEGIN OF ty_data,
         field TYPE i,
       END OF ty_data.
DATA data TYPE ty_data.
DATA ref TYPE REF TO ty_data.
DATA tab TYPE STANDARD TABLE OF REF TO ty_data.

GET REFERENCE OF data INTO ref.
INSERT ref INTO tab INDEX 1.
ref->field = 2.

LOOP AT tab INTO ref.
  WRITE ref->field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("LOOP refs", async () => {
    const code = `
TYPES: BEGIN OF ty_data,
         field TYPE i,
       END OF ty_data.
DATA data TYPE ty_data.
DATA ref TYPE REF TO ty_data.
DATA tab TYPE STANDARD TABLE OF REF TO ty_data.

GET REFERENCE OF data INTO ref.
INSERT ref INTO tab INDEX 1.
ref->field = 2.

LOOP AT tab INTO ref.
  ref->field = 3.
ENDLOOP.

LOOP AT tab INTO ref.
  WRITE ref->field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3");
  });

  it("LOOP fs", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
    DATA row LIKE LINE OF tab.
    FIELD-SYMBOLS <tab> LIKE tab.
    APPEND 'hello' TO tab.
    ASSIGN tab TO <tab>.
    LOOP AT <tab> INTO row.
      WRITE / row.
    ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("LOOP condition with paren", async () => {
    const code = `
TYPES: BEGIN OF ty_cell,
         row_from TYPE i,
         col_from TYPE i,
       END OF ty_cell.
DATA cells TYPE STANDARD TABLE OF ty_cell WITH DEFAULT KEY.
LOOP AT cells TRANSPORTING NO FIELDS
  WHERE ( row_from <= 1 ) AND ( col_from <= 2 ).
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("variable i exists", async () => {
    const code = `
DATA basket TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA row LIKE LINE OF basket.
DATA i TYPE i.
APPEND 2 TO basket.
LOOP AT basket INTO row WHERE table_line = i.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("LOOP condition with method call", async () => {
    const code = `
CLASS lcl_sub DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS foo RETURNING VALUE(foo) TYPE i.
ENDCLASS.

CLASS lcl_sub IMPLEMENTATION.
  METHOD foo.
    foo = 2.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
  DATA row LIKE LINE OF tab.
  APPEND 1 TO tab.
  APPEND 2 TO tab.
  LOOP AT tab INTO row WHERE table_line = lcl_sub=>foo( ).
    WRITE row.
  ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("LOOP USING secondary KEY, non-unique", async () => {
    const code = `
TYPES: BEGIN OF ty_node,
         name  TYPE string,
         index TYPE i,
       END OF ty_node.

DATA nodes TYPE SORTED TABLE OF ty_node
  WITH UNIQUE KEY name
  WITH NON-UNIQUE SORTED KEY array_index COMPONENTS index.
DATA row LIKE LINE OF nodes.

row-name = 'a'.
row-index = 2.
INSERT row INTO TABLE nodes.

row-name = 'b'.
row-index = 1.
INSERT row INTO TABLE nodes.

LOOP AT nodes INTO row USING KEY array_index.
  WRITE / row-name.
ENDLOOP.
LOOP AT nodes INTO row.
  WRITE / row-name.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("b\na\na\nb");
  });

  it("LOOP USING secondary KEY, dynamic hardcoded", async () => {
    const code = `
TYPES: BEGIN OF ty_node,
         name  TYPE string,
         index TYPE i,
       END OF ty_node.

DATA nodes TYPE SORTED TABLE OF ty_node
  WITH UNIQUE KEY name
  WITH NON-UNIQUE SORTED KEY array_index COMPONENTS index.
DATA row LIKE LINE OF nodes.

row-name = 'a'.
row-index = 2.
INSERT row INTO TABLE nodes.

row-name = 'b'.
row-index = 1.
INSERT row INTO TABLE nodes.

LOOP AT nodes INTO row USING KEY ('ARRAY_INDEX').
  WRITE / row-name.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("b\na");
  });

  it("LOOP USING secondary KEY, dynamic dynamic", async () => {
    const code = `
TYPES: BEGIN OF ty_node,
         name  TYPE string,
         index TYPE i,
       END OF ty_node.

DATA nodes TYPE SORTED TABLE OF ty_node
  WITH UNIQUE KEY name
  WITH NON-UNIQUE SORTED KEY array_index COMPONENTS index.
DATA row LIKE LINE OF nodes.

row-name = 'a'.
row-index = 2.
INSERT row INTO TABLE nodes.

row-name = 'b'.
row-index = 1.
INSERT row INTO TABLE nodes.

DATA name TYPE string.
name = 'ARRAY_INDEX'.
LOOP AT nodes INTO row USING KEY (name).
  WRITE / row-name.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("b\na");
  });

  it("LOOP, ASSIGNING KEY WHERE", async () => {
    const code = `
TYPES: BEGIN OF ty_node,
         name  TYPE string,
         index TYPE i,
       END OF ty_node.

DATA nodes TYPE HASHED TABLE OF ty_node
WITH UNIQUE KEY index
WITH NON-UNIQUE SORTED KEY array_name COMPONENTS name.
DATA row LIKE LINE OF nodes.
FIELD-SYMBOLS <n> LIKE LINE OF nodes.

row-name = 'a'.
row-index = 1.
INSERT row INTO TABLE nodes.

row-name = 'b'.
row-index = 2.
INSERT row INTO TABLE nodes.

DATA lv_tab_key TYPE string.
lv_tab_key = 'array_name'.
LOOP AT nodes ASSIGNING <n> USING KEY (lv_tab_key) WHERE name = 'a'.
  WRITE / <n>-name.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("a");
  });

  it("LOOP, ASSIGNING KEY WHERE hello, single occurrences", async () => {
    const code = `
FORM run.

  TYPES: BEGIN OF ty_node,
           path  TYPE string,
           name  TYPE string,
           index TYPE i,
           order TYPE i,
         END OF ty_node.

  TYPES:
    ty_nodes_ts TYPE SORTED TABLE OF ty_node WITH UNIQUE KEY path name
      WITH NON-UNIQUE SORTED KEY foobar COMPONENTS path index.

  DATA table TYPE ty_nodes_ts.
  DATA numc TYPE n LENGTH 2.
  FIELD-SYMBOLS <n> LIKE LINE OF table.
  DATA row LIKE LINE OF table.
  DATA lv_found TYPE i.

  DO 20 TIMES.
    numc = sy-index.
    row-path = 'hello' && numc.
    INSERT row INTO TABLE table.
  ENDDO.

  DO 20 TIMES.
    lv_found = 0.
    numc = sy-index.
    LOOP AT table ASSIGNING <n> USING KEY foobar WHERE path = 'hello' && numc.
      lv_found = lv_found + 1.
    ENDLOOP.
    ASSERT lv_found = 1.
  ENDDO.

ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("LOOP, ASSIGNING KEY WHERE hello, double occurrences", async () => {
    const code = `
FORM run.

  TYPES: BEGIN OF ty_node,
           path  TYPE string,
           name  TYPE string,
           index TYPE i,
           order TYPE i,
         END OF ty_node.

  TYPES:
    ty_nodes_ts TYPE SORTED TABLE OF ty_node WITH NON-UNIQUE KEY path name
      WITH NON-UNIQUE SORTED KEY foobar COMPONENTS path index.

  DATA table TYPE ty_nodes_ts.
  DATA numc TYPE n LENGTH 2.
  FIELD-SYMBOLS <n> LIKE LINE OF table.
  DATA row LIKE LINE OF table.
  DATA lv_found TYPE i.

  DO 9 TIMES.
    numc = sy-index.
    row-path = 'hello' && numc.
    INSERT row INTO TABLE table.
    INSERT row INTO TABLE table.
  ENDDO.

  DO 9 TIMES.
    lv_found = 0.
    numc = sy-index.
    LOOP AT table ASSIGNING <n> USING KEY foobar WHERE path = 'hello' && numc.
      lv_found = lv_found + 1.
    ENDLOOP.
    ASSERT lv_found = 2.
  ENDDO.

ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("AT FIRST, AT LAST", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.
APPEND 2 TO tab.
LOOP AT tab INTO row.
  AT FIRST.
    WRITE 1.
  ENDAT.
  WRITE row.
  AT LAST.
    WRITE 3.
  ENDAT.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("123");
  });

  it("AT FIRST, AT LAST, empty", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.
LOOP AT tab INTO row.
  AT FIRST.
    WRITE 1.
  ENDAT.
  WRITE row.
  AT LAST.
    WRITE 3.
  ENDAT.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("");
  });

  it("AT LAST with inline DATA and EXIT", async () => {
    const code = `
TYPES: BEGIN OF ty,
         foo TYPE c LENGTH 10,
       END OF ty.
DATA itab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
INSERT VALUE #( ) INTO TABLE itab.
LOOP AT itab INTO DATA(sdfsd).
  AT LAST.
    WRITE / 'last'.
    EXIT.
  ENDAT.
  WRITE / 'bar'.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("last");
  });

  it("AT NEW", async () => {
    const code = `
TYPES: BEGIN OF ty,
         obj_name TYPE string,
       END OF ty.
DATA lt_status TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row LIKE LINE OF lt_status.
FIELD-SYMBOLS <ls_status> LIKE LINE OF lt_status.

row-obj_name = 'foo'.
APPEND row TO lt_status.
APPEND row TO lt_status.
row-obj_name = 'bar'.
APPEND row TO lt_status.

LOOP AT lt_status ASSIGNING <ls_status>.
  AT NEW obj_name.
    WRITE / 'new'.
  ENDAT.
  WRITE / |middle { <ls_status>-obj_name }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`new
middle foo
middle foo
new
middle bar`);
  });

  it("AT END", async () => {
    const code = `
TYPES: BEGIN OF ty,
         obj_name TYPE string,
       END OF ty.
DATA lt_status TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row LIKE LINE OF lt_status.
FIELD-SYMBOLS <ls_status> LIKE LINE OF lt_status.

row-obj_name = 'foo'.
APPEND row TO lt_status.
APPEND row TO lt_status.
row-obj_name = 'bar'.
APPEND row TO lt_status.

LOOP AT lt_status ASSIGNING <ls_status>.
  WRITE / |middle { <ls_status>-obj_name }|.
  AT END OF obj_name.
    WRITE / 'end'.
  ENDAT.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`middle foo
middle foo
end
middle bar
end`);
  });

  it("AT NEW, AT END", async () => {
    const code = `
TYPES: BEGIN OF ty,
         obj_name TYPE string,
       END OF ty.
DATA lt_status TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row LIKE LINE OF lt_status.
FIELD-SYMBOLS <ls_status> LIKE LINE OF lt_status.

row-obj_name = 'foo'.
APPEND row TO lt_status.
APPEND row TO lt_status.
row-obj_name = 'bar'.
APPEND row TO lt_status.

LOOP AT lt_status ASSIGNING <ls_status>.
  AT NEW obj_name.
    WRITE / 'new'.
  ENDAT.
  WRITE / |middle { <ls_status>-obj_name }|.
  AT END OF obj_name.
    WRITE / 'end'.
  ENDAT.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`new
middle foo
middle foo
end
new
middle bar
end`);
  });

  it("insert into standard table during loop", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.
DATA lv_str TYPE string.
lv_str = |foo|.
INSERT lv_str INTO TABLE tab.

LOOP AT tab INTO row.
  IF lines( tab ) = 1.
    lv_str = |bar|.
    INSERT lv_str INTO TABLE tab.
  ENDIF.
  WRITE / row.
ENDLOOP.

WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foo\nbar\n2");
  });

  it("insert into hashed table during loop", async () => {
    const code = `
DATA tab TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
DATA row LIKE LINE OF tab.
DATA lv_str TYPE string.
lv_str = |foo|.
INSERT lv_str INTO TABLE tab.

LOOP AT tab INTO row.
  IF lines( tab ) = 1.
    lv_str = |bar|.
    INSERT lv_str INTO TABLE tab.
  ENDIF.
  WRITE / row.
ENDLOOP.

WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foo\nbar\n2");
  });

  it("LOOP, char sub", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE c LENGTH 10,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.

row-field = |World|.
INSERT row INTO TABLE tab.
row-field = |Hello|.
INSERT row INTO TABLE tab.

LOOP AT tab INTO row WHERE field(1) = 'W'.
  WRITE / row-field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("World");
  });

  it("LOOP, dynamic where", async () => {
    const code = `
TYPES: BEGIN OF ty,
         BEGIN OF admin,
           id    TYPE i,
           state TYPE i,
         END OF admin,
       END OF ty.
DATA lt_data TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA ls_where TYPE ty-admin.
DATA lv_where TYPE string.
FIELD-SYMBOLS <ls_data> LIKE LINE OF lt_data.
FIELD-SYMBOLS <ls_where> LIKE ls_where.

lv_where = 'ADMIN-ID EQ <LS_WHERE>-ID AND ADMIN-STATE EQ <LS_WHERE>-STATE'.
ls_where-id = 123.
ASSIGN ls_where TO <ls_where>.
INSERT INITIAL LINE INTO TABLE lt_data.

LOOP AT lt_data ASSIGNING <ls_data> WHERE (lv_where).
  WRITE / 'found'.
ENDLOOP.
WRITE / sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("4");
  });

  it("LOOP, method call source", async () => {
    const code = `
TYPES ty_list TYPE STANDARD TABLE OF i WITH DEFAULT KEY.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS list RETURNING VALUE(list) TYPE ty_list.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD list.
    INSERT 2 INTO TABLE list.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA val TYPE i.
  LOOP AT lcl=>list( ) INTO val.
    WRITE / val.
  ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("2");
  });

  it("LOOP in FORM with inline DATA declarations", async () => {
    const code = `
FORM foo.
  DATA tab1 TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
  DATA tab2 TYPE STANDARD TABLE OF i WITH DEFAULT KEY.

  INSERT 1 INTO TABLE tab1.
  INSERT 2 INTO TABLE tab2.

  LOOP AT tab1 INTO DATA(val1).
    LOOP AT tab2 INTO DATA(val2).
      WRITE: / val1, val2.
    ENDLOOP.
  ENDLOOP.
ENDFORM.

START-OF-SELECTION.
  PERFORM foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("12");
  });

  it("LOOP in METHOD with inline DATA declarations", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS foo.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    DATA tab1 TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
    DATA tab2 TYPE STANDARD TABLE OF i WITH DEFAULT KEY.

    INSERT 1 INTO TABLE tab1.
    INSERT 2 INTO TABLE tab2.

    LOOP AT tab1 INTO DATA(val1).
      LOOP AT tab2 INTO DATA(val2).
        WRITE: / val1, val2.
      ENDLOOP.
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>foo( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("12");
  });

  it("LOOP dynamic WHERE IN, no hit", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA range TYPE RANGE OF i.
DATA dynamic TYPE string.
DATA tab TYPE STANDARD TABLE OF ty.
DATA row LIKE LINE OF tab.

dynamic = 'field in range'.
LOOP AT tab INTO row WHERE (dynamic).
  WRITE / row-field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("LOOP dynamic WHERE IN, hit two", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA range TYPE RANGE OF i.
DATA dynamic TYPE string.
DATA tab TYPE STANDARD TABLE OF ty.
DATA row LIKE LINE OF tab.

INSERT VALUE #( field = 2 ) INTO TABLE tab.
INSERT VALUE #( low = 2 option = 'EQ' sign = 'I' ) INTO TABLE range.
dynamic = 'field in range'.
LOOP AT tab INTO row WHERE (dynamic).
  WRITE / row-field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("2");
  });

  it("LOOP dynamic WHERE IN, upper case", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA range TYPE RANGE OF i.
DATA dynamic TYPE string.
DATA tab TYPE STANDARD TABLE OF ty.
DATA row LIKE LINE OF tab.

INSERT VALUE #( field = 2 ) INTO TABLE tab.
INSERT VALUE #( field = 3 ) INTO TABLE tab.
INSERT VALUE #( low = 2 option = 'EQ' sign = 'I' ) INTO TABLE range.
dynamic = 'FIELD IN RANGE'.
LOOP AT tab INTO row WHERE (dynamic).
  WRITE / row-field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("2");
  });

  it("LOOP WHERE, a component whose name starts with NOT is not negated", async () => {
    const code = `
TYPES: BEGIN OF ty,
         notif TYPE string,
         noted TYPE REF TO object,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row TYPE ty.
row-notif = '1'. APPEND row TO tab.
row-notif = '2'. APPEND row TO tab.
row-notif = ''. APPEND row TO tab.
LOOP AT tab INTO row WHERE notif = '1'.
  WRITE / row-notif.
ENDLOOP.
WRITE / 'initial'.
LOOP AT tab INTO row WHERE notif IS INITIAL.
  WRITE / sy-tabix.
ENDLOOP.
WRITE / 'bound'.
LOOP AT tab INTO row WHERE noted IS BOUND.
  WRITE / sy-tabix.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\ninitial\n3\nbound");
  });

  it("LOOP WHERE NOT, a component whose name starts with NOT", async () => {
    const code = `
TYPES: BEGIN OF ty,
         notif TYPE string,
         noted TYPE REF TO object,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row TYPE ty.
row-notif = '1'. APPEND row TO tab.
row-notif = '2'. APPEND row TO tab.
row-notif = ''. APPEND row TO tab.
LOOP AT tab INTO row WHERE NOT notif = '1'.
  WRITE / sy-tabix.
ENDLOOP.
WRITE / 'initial'.
LOOP AT tab INTO row WHERE NOT notif IS INITIAL.
  WRITE / sy-tabix.
ENDLOOP.
WRITE / 'not initial'.
LOOP AT tab INTO row WHERE notif IS NOT INITIAL.
  WRITE / sy-tabix.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2\n3\ninitial\n1\n2\nnot initial\n1\n2");
  });

  it("LOOP dynamic WHERE NOT IN", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA range TYPE RANGE OF i.
DATA dynamic TYPE string.
DATA tab TYPE STANDARD TABLE OF ty.
DATA row LIKE LINE OF tab.

INSERT VALUE #( field = 2 ) INTO TABLE tab.
INSERT VALUE #( field = 3 ) INTO TABLE tab.
INSERT VALUE #( low = 2 option = 'EQ' sign = 'I' ) INTO TABLE range.
dynamic = 'FIELD NOT IN RANGE'.
LOOP AT tab INTO row WHERE (dynamic).
  WRITE / row-field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("3");
  });

  it("LOOP dynamic WHERE IN, field symbol range", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA range TYPE RANGE OF i.
DATA dynamic TYPE string.
DATA tab TYPE STANDARD TABLE OF ty.
DATA row LIKE LINE OF tab.
FIELD-SYMBOLS <range> LIKE range.

INSERT VALUE #( field = 2 ) INTO TABLE tab.
INSERT VALUE #( field = 3 ) INTO TABLE tab.
INSERT VALUE #( low = 2 option = 'EQ' sign = 'I' ) INTO TABLE range.
ASSIGN range TO <range>.
dynamic = 'FIELD IN <RANGE>'.
LOOP AT tab INTO row WHERE (dynamic).
  WRITE / row-field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("2");
  });

  it("LOOP dynamic WHERE, the condition is not run as code", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.
DATA dynamic TYPE string.
APPEND 1 TO tab.
dynamic = 'table_line EQ table_line OR (globalThis.dynamicWhereProbe = 1)'.
LOOP AT tab INTO row WHERE (dynamic).
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch (e) {
      expect(e.toString()).to.contain("CX_SY_ITAB_DYN_LOOP");
    }
    expect((globalThis as any).dynamicWhereProbe).to.equal(undefined);
  });

  it("LOOP dynamic WHERE, unknown component", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.
DATA dynamic TYPE string.
APPEND VALUE #( field = 1 ) TO tab.
dynamic = 'nothing = 1'.
LOOP AT tab INTO row WHERE (dynamic).
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch (e) {
      expect(e.toString()).to.contain("CX_SY_ITAB_DYN_LOOP");
    }
  });

  it("LOOP dynamic WHERE, literals, NOT, OR and parentheses", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
         name  TYPE c LENGTH 10,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.
DATA dynamic TYPE string.
APPEND VALUE #( field = 1 name = 'A' ) TO tab.
APPEND VALUE #( field = 2 name = 'B' ) TO tab.
APPEND VALUE #( field = 3 name = 'C' ) TO tab.
APPEND VALUE #( field = 4 name = 'D' ) TO tab.
APPEND VALUE #( field = 5 name = 'E' ) TO tab.
dynamic = |( field > 1 AND field < 5 ) AND NOT field = 3 OR name = 'E'|.
LOOP AT tab INTO row WHERE (dynamic).
  WRITE / row-field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("2\n4\n5");
  });

  it("LOOP dynamic WHERE, BETWEEN and IS INITIAL", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
         name  TYPE string,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.
DATA dynamic TYPE string.
APPEND VALUE #( field = 1 name = \`x\` ) TO tab.
APPEND VALUE #( field = 2 name = \`x\` ) TO tab.
APPEND VALUE #( field = 7 ) TO tab.
APPEND VALUE #( field = 9 name = \`x\` ) TO tab.
dynamic = 'field BETWEEN 2 AND 3 OR name IS INITIAL'.
LOOP AT tab INTO row WHERE (dynamic).
  WRITE / row-field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("2\n7");
  });

  it("sy-tabix is restored when an inner loop ends", async () => {
    // ABAP hands sy-tabix back the way it found it. Without that an inner
    // loop rewrites the row number the outer loop is standing on, and the
    // outer body reads the inner loop's last index as its own.
    const code = `
DATA lt_outer TYPE STANDARD TABLE OF string WITH EMPTY KEY.
DATA lt_inner TYPE STANDARD TABLE OF string WITH EMPTY KEY.
DATA lv_out TYPE string.
APPEND 'a' TO lt_outer.
APPEND 'b' TO lt_outer.
APPEND 'c' TO lt_outer.
APPEND 'x' TO lt_inner.
APPEND 'y' TO lt_inner.
APPEND 'z' TO lt_inner.
LOOP AT lt_outer INTO DATA(lv_o).
  LOOP AT lt_inner INTO DATA(lv_i).
  ENDLOOP.
  lv_out = lv_out && |{ sy-tabix }|.
ENDLOOP.
WRITE / lv_out.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("123");
  });

  it("sy-tabix is restored when an inner loop is left with EXIT", async () => {
    const code = `
DATA lt_outer TYPE STANDARD TABLE OF string WITH EMPTY KEY.
DATA lt_inner TYPE STANDARD TABLE OF string WITH EMPTY KEY.
DATA lv_out TYPE string.
APPEND 'a' TO lt_outer.
APPEND 'b' TO lt_outer.
APPEND 'x' TO lt_inner.
APPEND 'y' TO lt_inner.
APPEND 'z' TO lt_inner.
LOOP AT lt_outer INTO DATA(lv_o).
  LOOP AT lt_inner INTO DATA(lv_i).
    IF lv_i = 'z'.
      EXIT.
    ENDIF.
  ENDLOOP.
  lv_out = lv_out && |{ sy-tabix }|.
ENDLOOP.
WRITE / lv_out.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("12");
  });

  it("sy-tabix survives a method that loops, called from a loop", async () => {
    // the shape this was found in: a registry lookup in the loop body, and a
    // separator that depends on sy-tabix after it
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-DATA gt TYPE STANDARD TABLE OF string WITH EMPTY KEY.
    CLASS-METHODS class_constructor.
    CLASS-METHODS find IMPORTING iv TYPE string RETURNING VALUE(rv) TYPE string.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD class_constructor.
    APPEND 'p' TO gt.
    APPEND 'q' TO gt.
    APPEND 'r' TO gt.
  ENDMETHOD.
  METHOD find.
    LOOP AT gt INTO DATA(lv).
      IF lv = 'r'.
        rv = lv.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
DATA lt_ids TYPE STANDARD TABLE OF string WITH EMPTY KEY.
DATA lv_parts TYPE string.
" the registry is filled by a class constructor, and when that runs relative
" to this program is a separate question from the one under test: warm it
" first, so the only thing the loop below can read is its own row number
lcl=>find( 'warm' ).
APPEND 'a' TO lt_ids.
APPEND 'b' TO lt_ids.
APPEND 'c' TO lt_ids.
LOOP AT lt_ids INTO DATA(lv_id).
  DATA(lv_found) = lcl=>find( lv_id ).
  IF sy-tabix > 1.
    lv_parts = lv_parts && |,|.
  ENDIF.
  lv_parts = lv_parts && lv_id.
ENDLOOP.
WRITE / lv_parts.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("a,b,c");
  });

  it("sy-tabix is 0 in a loop over a hashed table", async () => {
    // a hashed table has no row number to report, and ABAP says so by
    // leaving sy-tabix at 0 rather than by inventing a position. Handing out
    // 1, 2, 3 there looks helpful and is a lie the caller cannot detect.
    const code = `
TYPES: BEGIN OF ty,
         id TYPE string,
       END OF ty.
DATA lt TYPE HASHED TABLE OF ty WITH UNIQUE KEY id.
DATA lv_out TYPE string.
INSERT VALUE #( id = 'a' ) INTO TABLE lt.
INSERT VALUE #( id = 'b' ) INTO TABLE lt.
INSERT VALUE #( id = 'c' ) INTO TABLE lt.
LOOP AT lt INTO DATA(ls).
  lv_out = lv_out && |{ sy-tabix }|.
ENDLOOP.
WRITE / lv_out.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("000");
  });

  it("sy-tabix is still the row number in a loop over a sorted table", async () => {
    const code = `
TYPES: BEGIN OF ty,
         id TYPE string,
       END OF ty.
DATA lt TYPE SORTED TABLE OF ty WITH UNIQUE KEY id.
DATA lv_out TYPE string.
INSERT VALUE #( id = 'a' ) INTO TABLE lt.
INSERT VALUE #( id = 'b' ) INTO TABLE lt.
LOOP AT lt INTO DATA(ls).
  lv_out = lv_out && |{ sy-tabix }|.
ENDLOOP.
WRITE / lv_out.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("12");
  });

  it("LOOP GROUP BY", async () => {
    const code = `
TYPES:
  BEGIN OF ty_customer,
    customer TYPE c length 20,
    name     TYPE c length 20,
    city     TYPE c length 20,
    route    TYPE c length 20,
  END   OF ty_customer.
TYPES tt_customers TYPE SORTED TABLE OF ty_customer WITH UNIQUE KEY customer.

DATA(t_customres) = VALUE tt_customers(
  ( customer = 'C0001' name = 'Test Customer 1' city = 'NY' route = 'R0001' )
  ( customer = 'C0002' name = 'Customer 2'      city = 'LA' route = 'R0003' )
  ( customer = 'C0003' name = 'Good Customer 3' city = 'DFW' route = 'R0001' )
  ( customer = 'C0004' name = 'Best Customer 4' city = 'CH' route = 'R0003' )
  ( customer = 'C0005' name = 'So So Customer 5' city = 'NY' route = 'R0001' ) ).

LOOP AT t_customres INTO DATA(ls_cust_2)
    GROUP BY ( route = ls_cust_2-route )
    ASCENDING
    WITHOUT MEMBERS
    REFERENCE INTO DATA(route_group_2).
  WRITE / route_group_2->route.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("R0001\nR0003");
  });

  it("LOOP GROUP BY, structured key with GROUP SIZE, LOOP AT GROUP, and a simple key", async () => {
    const code = `
TYPES: BEGIN OF ty, k1 TYPE c LENGTH 3, k2 TYPE i, v TYPE i, END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
tab = VALUE #( ( k1 = 'A' k2 = 1 v = 10 ) ( k1 = 'A' k2 = 1 v = 11 ) ( k1 = 'B' k2 = 2 v = 20 ) ).

LOOP AT tab INTO DATA(row) GROUP BY ( k1 = row-k1 k2 = row-k2 size = GROUP SIZE ) INTO DATA(grp).
  WRITE / |{ grp-k1 } { grp-k2 } size { grp-size }|.
  LOOP AT GROUP grp INTO DATA(member).
    WRITE / |  { member-v }|.
  ENDLOOP.
ENDLOOP.
LOOP AT tab INTO DATA(row2) GROUP BY row2-k2 INTO DATA(grp2).
  WRITE / |simple { grp2 }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("A 1 size 2\n  10\n  11\nB 2 size 1\n  20\nsimple 1\nsimple 2");
  });

  it("LOOP GROUP BY, ASCENDING, GROUP SIZE and GROUP INDEX, ASSIGNING the group", async () => {
    const code = `
TYPES: BEGIN OF ty, k TYPE c LENGTH 1, v TYPE i, END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
DATA keys TYPE string.
DATA sizes TYPE string.
DATA idx TYPE string.
DATA tabix TYPE string.
tab = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ( k = 'C' v = 4 ) ).
LOOP AT tab ASSIGNING FIELD-SYMBOL(<r>) GROUP BY ( k = <r>-k s = GROUP SIZE i = GROUP INDEX ) ASCENDING ASSIGNING FIELD-SYMBOL(<g>).
  keys = keys && <g>-k.
  sizes = sizes && <g>-s.
  idx = idx && <g>-i.
  tabix = tabix && sy-tabix.
ENDLOOP.
ASSERT keys = 'ABC'.
ASSERT sizes = '121'.
ASSERT idx = '213'.
ASSERT tabix = '123'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("LOOP GROUP BY without group target, the representative and LOOP AT GROUP of it", async () => {
    const code = `
TYPES: BEGIN OF ty, k TYPE c LENGTH 1, v TYPE i, END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
DATA out TYPE string.
tab = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
LOOP AT tab INTO DATA(rep) GROUP BY rep-k.
  out = out && |{ rep-k }{ rep-v }@{ sy-tabix }:|.
  LOOP AT GROUP rep INTO DATA(m).
    out = out && |{ m-v }@{ sy-tabix }|.
  ENDLOOP.
  out = out && \` \`.
ENDLOOP.
ASSERT out = \`B1@1:1@13@3 A2@2:2@2 \`.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("LOOP GROUP BY REFERENCE INTO, LOOP AT GROUP ASSIGNING WHERE changes the rows", async () => {
    const code = `
TYPES: BEGIN OF ty, k TYPE c LENGTH 1, v TYPE i, END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
DATA out TYPE string.
tab = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
LOOP AT tab REFERENCE INTO DATA(rr) GROUP BY rr->k REFERENCE INTO DATA(gref).
  LOOP AT GROUP gref ASSIGNING FIELD-SYMBOL(<m>) WHERE v > 1.
    <m>-v = <m>-v * 10.
  ENDLOOP.
  out = out && gref->*.
ENDLOOP.
ASSERT out = \`BA\`.
ASSERT tab[ 1 ]-v = 1.
ASSERT tab[ 2 ]-v = 20.
ASSERT tab[ 3 ]-v = 30.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("LOOP GROUP BY WITHOUT MEMBERS, and LOOP AT GROUP with its own GROUP BY", async () => {
    const code = `
TYPES: BEGIN OF ty, a TYPE c LENGTH 1, b TYPE i, END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
DATA out TYPE string.
DATA cnt TYPE i.
tab = VALUE #( ( a = 'X' b = 1 ) ( a = 'X' b = 2 ) ( a = 'Y' b = 1 ) ( a = 'X' b = 1 ) ).
LOOP AT tab INTO DATA(row) GROUP BY row-a WITHOUT MEMBERS INTO DATA(ga).
  cnt = cnt + 1.
ENDLOOP.
ASSERT cnt = 2.
LOOP AT tab INTO row GROUP BY row-a INTO ga.
  LOOP AT GROUP ga INTO DATA(inner) GROUP BY inner-b ASCENDING INTO DATA(gb).
    out = out && |{ ga }{ gb }|.
  ENDLOOP.
  out = out && \` \`.
ENDLOOP.
ASSERT out = \`X1X2 Y1 \`.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("LOOP GROUP BY in a method, inline group and member variables", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty, k TYPE i, v TYPE i, END OF ty.
    TYPES tt TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
    CLASS-METHODS sums IMPORTING tab TYPE tt RETURNING VALUE(r) TYPE string.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD sums.
    LOOP AT tab INTO DATA(row) GROUP BY ( k = row-k ) INTO DATA(grp).
      DATA(sum) = 0.
      LOOP AT GROUP grp INTO DATA(m).
        sum = sum + m-v.
      ENDLOOP.
      r = r && |{ grp-k }={ sum };|.
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA(res) = lcl=>sums( VALUE #( ( k = 2 v = 1 ) ( k = 1 v = 5 ) ( k = 2 v = 3 ) ) ).
  ASSERT res = \`2=4;1=5;\`.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });


  it("LOOP USING KEY (name) WHERE with OR, the OR side outside the key is not dropped", async () => {
    // statically, USING KEY k WHERE a = 1 OR b = 2 is a syntax error, a secondary key needs
    // an optimizable WHERE; with the key name dynamic it runs, and every row matching either side is looped
    const code = `
TYPES: BEGIN OF ty, a TYPE i, b TYPE i, END OF ty.
DATA t TYPE STANDARD TABLE OF ty WITH NON-UNIQUE KEY a b
       WITH NON-UNIQUE SORTED KEY k COMPONENTS a.
DATA r TYPE ty.
DATA name TYPE string VALUE 'K'.
t = VALUE #( ( a = 1 b = 0 ) ( a = 2 b = 0 ) ( a = 3 b = 2 ) ).
LOOP AT t INTO r USING KEY (name) WHERE a = 1 OR b = 2.
  WRITE / |{ r-a }/{ r-b }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1/0\n3/2");
  });

  it("LOOP USING KEY WHERE, key over a component of a substructure", async () => {
    const code = `
TYPES: BEGIN OF ts, x TYPE i, END OF ts.
TYPES: BEGIN OF ty, s TYPE ts, b TYPE i, END OF ty.
DATA t TYPE STANDARD TABLE OF ty WITH EMPTY KEY
       WITH NON-UNIQUE SORTED KEY k COMPONENTS s-x.
DATA r TYPE ty.
t = VALUE #( ( s = VALUE #( x = 1 ) b = 0 ) ( s = VALUE #( x = 2 ) b = 2 ) ( s = VALUE #( x = 1 ) b = 2 ) ).
LOOP AT t INTO r USING KEY k WHERE s-x = 1 AND b = 2.
  WRITE / |{ r-s-x }/{ r-b }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1/2");
  });

  it("LOOP USING KEY primary_key, DELETE in the body", async () => {
    const code = `
TYPES: BEGIN OF ty, a TYPE i, b TYPE i, END OF ty.
DATA s TYPE SORTED TABLE OF ty WITH NON-UNIQUE KEY a.
DATA r TYPE ty.
s = VALUE #( ( a = 1 b = 1 ) ( a = 1 b = 2 ) ( a = 2 b = 3 ) ).
LOOP AT s INTO r USING KEY primary_key.
  WRITE / |{ r-a }/{ r-b }|.
  IF lines( s ) = 3.
    DELETE s INDEX 3.
  ENDIF.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1/2\n1/1");
  });

  it("LOOP USING KEY (name) WHERE, name primary_key, DELETE in the body", async () => {
    const code = `
TYPES: BEGIN OF ty, a TYPE i, b TYPE i, END OF ty.
DATA s TYPE SORTED TABLE OF ty WITH NON-UNIQUE KEY a.
DATA r TYPE ty.
DATA name TYPE string VALUE 'primary_key'.
s = VALUE #( ( a = 1 b = 1 ) ( a = 1 b = 2 ) ( a = 2 b = 3 ) ).
LOOP AT s INTO r USING KEY (name) WHERE a = 1.
  WRITE / |{ r-a }/{ r-b }|.
  IF lines( s ) = 3.
    DELETE s INDEX 3.
  ENDIF.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1/2\n1/1");
  });
  it("LOOP USING KEY (name) WHERE, DELETE a row still ahead in the WHERE range", async () => {
    const code = `
TYPES: BEGIN OF ty, a TYPE i, b TYPE i, END OF ty.
DATA s TYPE SORTED TABLE OF ty WITH NON-UNIQUE KEY a.
DATA r TYPE ty.
DATA name TYPE string VALUE 'primary_key'.
s = VALUE #( ( a = 1 b = 1 ) ( a = 1 b = 2 ) ( a = 2 b = 3 ) ).
LOOP AT s INTO r USING KEY (name) WHERE a = 1.
  WRITE / |{ r-a }/{ r-b }|.
  IF lines( s ) = 3.
    DELETE s INDEX 2.
  ENDIF.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1/2");
  });

  it("LOOP USING KEY (name), name in upper case PRIMARY_KEY", async () => {
    const code = `
TYPES: BEGIN OF ty, a TYPE i, b TYPE i, END OF ty.
DATA s TYPE SORTED TABLE OF ty WITH NON-UNIQUE KEY a.
DATA r TYPE ty.
DATA name TYPE string VALUE 'PRIMARY_KEY'.
s = VALUE #( ( a = 1 b = 1 ) ( a = 1 b = 2 ) ( a = 2 b = 3 ) ).
LOOP AT s INTO r USING KEY (name) WHERE a = 1.
  WRITE / |{ r-a }/{ r-b }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1/2\n1/1");
  });

  it("LOOP USING KEY, non-unique sorted secondary key, the later duplicate comes first", async () => {
    const code = `
TYPES: BEGIN OF ts, x TYPE i, END OF ts.
TYPES: BEGIN OF ty, s TYPE ts, b TYPE i, END OF ty.
DATA t TYPE STANDARD TABLE OF ty WITH EMPTY KEY
       WITH NON-UNIQUE SORTED KEY k COMPONENTS s-x.
DATA r TYPE ty.
t = VALUE #( ( s = VALUE #( x = 1 ) b = 0 ) ( s = VALUE #( x = 2 ) b = 2 ) ( s = VALUE #( x = 1 ) b = 2 ) ).
LOOP AT t INTO r USING KEY k.
  WRITE / |{ r-s-x }/{ r-b }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1/2\n1/0\n2/2");
  });

  it("LOOP USING KEY, non-unique sorted secondary key, three duplicates, reversed", async () => {
    const code = `
TYPES: BEGIN OF ts, x TYPE i, END OF ts.
TYPES: BEGIN OF ty, s TYPE ts, b TYPE i, END OF ty.
DATA t TYPE STANDARD TABLE OF ty WITH EMPTY KEY
       WITH NON-UNIQUE SORTED KEY k COMPONENTS s-x.
DATA r TYPE ty.
t = VALUE #( ( s = VALUE #( x = 1 ) b = 1 ) ( s = VALUE #( x = 1 ) b = 2 ) ( s = VALUE #( x = 1 ) b = 3 ) ).
LOOP AT t INTO r USING KEY k.
  WRITE / |{ r-s-x }/{ r-b }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1/3\n1/2\n1/1");
  });

  it("LOOP AT a table with header line, no target, fills the header line", async () => {
    const code = `
    DATA gt TYPE STANDARD TABLE OF i WITH HEADER LINE.
    DATA gr TYPE RANGE OF i WITH HEADER LINE.
    gt = 1. APPEND gt. gt = 2. APPEND gt.
    LOOP AT gt.
      WRITE / gt.
    ENDLOOP.
    gr-low = 5. APPEND gr. gr-low = 6. APPEND gr.
    LOOP AT gr WHERE low > 5.
      WRITE / gr-low.
    ENDLOOP.
    LOOP AT gt TRANSPORTING NO FIELDS WHERE table_line = 1.
      WRITE / gt.
    ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2\n6\n2");
  });

  it("LOOP WHERE on the first field of a sorted primary key: the block, sy-tabix, and the rows around it", async () => {
    const code = `
TYPES: BEGIN OF ty, path TYPE string, name TYPE string, n TYPE i, END OF ty.
DATA t TYPE SORTED TABLE OF ty WITH UNIQUE KEY path name.
DATA r TYPE ty.
t = VALUE #( ( path = 'a' name = '1' ) ( path = 'a' name = '2' ) ( path = 'b' name = '1' n = 1 )
             ( path = 'b' name = '2' n = 2 ) ( path = 'b' name = '3' n = 3 ) ( path = 'c' name = '1' ) ).
LOOP AT t INTO r WHERE path = 'b'.
  WRITE / |{ r-path }{ r-name } { sy-tabix }|.
ENDLOOP.
LOOP AT t INTO r WHERE path = 'bb'.
  WRITE / 'never'.
ENDLOOP.
WRITE / sy-subrc.
LOOP AT t INTO r WHERE path = 'b' AND n > 1.
  WRITE / |{ r-path }{ r-name }|.
ENDLOOP.
LOOP AT t INTO r WHERE path = 'b' OR name = '1'.
  WRITE / |{ r-path }{ r-name }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("b1 3\nb2 4\nb3 5\n4\nb2\nb3\na1\nb1\nb2\nb3\nc1");
  });

  it("LOOP WHERE on a sorted primary key: a row the body inserts into the block is visited", async () => {
    const code = `
TYPES: BEGIN OF ty, path TYPE string, name TYPE string, END OF ty.
DATA t TYPE SORTED TABLE OF ty WITH UNIQUE KEY path name.
DATA r TYPE ty.
t = VALUE #( ( path = 'a' name = '1' ) ( path = 'b' name = '1' ) ( path = 'b' name = '2' ) ( path = 'c' name = '1' ) ).
LOOP AT t INTO r WHERE path = 'b'.
  WRITE / |{ r-path }{ r-name }|.
  IF r-name = '1'.
    INSERT VALUE #( path = 'b' name = '4' ) INTO TABLE t.
    INSERT VALUE #( path = 'b' name = '0' ) INTO TABLE t.
  ENDIF.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("b1\nb2\nb4");
  });

  it("LOOP USING KEY PRIMARY_KEY, the name in upper case", async () => {
    const code = `
TYPES: BEGIN OF ty, a TYPE i, b TYPE i, END OF ty.
DATA t TYPE STANDARD TABLE OF ty WITH NON-UNIQUE KEY a b
       WITH NON-UNIQUE SORTED KEY k COMPONENTS a.
DATA r TYPE ty.
DATA name TYPE string VALUE 'PRIMARY_KEY'.
t = VALUE #( ( a = 2 b = 0 ) ( a = 1 b = 0 ) ).
LOOP AT t INTO r USING KEY PRIMARY_KEY.
  WRITE / r-a.
ENDLOOP.
LOOP AT t INTO r USING KEY (name).
  WRITE / r-a.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2\n1\n2\n1");
  });

  it("LOOP USING KEY (name), the name in a c field, padded with blanks", async () => {
    const code = `
TYPES: BEGIN OF ty, a TYPE i, b TYPE i, END OF ty.
DATA t TYPE STANDARD TABLE OF ty WITH NON-UNIQUE KEY a b
       WITH NON-UNIQUE SORTED KEY k COMPONENTS a.
DATA r TYPE ty.
DATA key TYPE c LENGTH 20 VALUE 'K'.
DATA primary TYPE c LENGTH 20 VALUE 'primary_key'.
t = VALUE #( ( a = 2 b = 0 ) ( a = 1 b = 0 ) ).
LOOP AT t INTO r USING KEY (key).
  WRITE / r-a.
ENDLOOP.
LOOP AT t INTO r USING KEY (primary).
  WRITE / r-a.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2\n2\n1");
  });

  it("LOOP USING KEY primary_key visits a row the body appends, as a LOOP without USING KEY does", async () => {
    const code = `
DATA t TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA v TYPE i.
APPEND 1 TO t.
LOOP AT t INTO v USING KEY primary_key.
  WRITE / v.
  IF v < 3.
    DATA(n) = v + 1.
    APPEND n TO t.
  ENDIF.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2\n3");
  });

  it("a hashed secondary key over a REF TO data component", async () => {
    // a reference cannot be a component of a sorted key (it has no order a program
    // could rely on), only of a hashed one; the runtime keeps a hashed secondary key
    // as a sorted index too, so it needs an order the sort and the search agree on.
    // READ TABLE ... WITH TABLE KEY k answered sy-subrc 8 for r1 before
    const code = `
TYPES: BEGIN OF ty, id TYPE i, ref TYPE REF TO data, END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH UNIQUE HASHED KEY k COMPONENTS ref.
DATA ls TYPE ty.
DATA r1 TYPE REF TO i.
DATA r2 TYPE REF TO i.
DATA r3 TYPE REF TO i.
CREATE DATA r1.
CREATE DATA r2.
CREATE DATA r3.
ls-id = 1. ls-ref = r1. INSERT ls INTO TABLE tab.
ls-id = 2. ls-ref = r2. INSERT ls INTO TABLE tab.
ls-id = 3. ls-ref = r3. INSERT ls INTO TABLE tab.
LOOP AT tab INTO ls WHERE ref = r2.
  WRITE / ls-id.
ENDLOOP.
READ TABLE tab INTO ls WITH TABLE KEY k COMPONENTS ref = r2.
WRITE / sy-subrc.
WRITE / ls-id.
READ TABLE tab INTO ls WITH TABLE KEY k COMPONENTS ref = r1.
WRITE / sy-subrc.
WRITE / ls-id.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2\n0\n2\n0\n1");
  });

  it("a hashed secondary key over a REF TO object component", async () => {
    const code = `
CLASS lcl DEFINITION.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  TYPES: BEGIN OF ty, id TYPE i, ref TYPE REF TO lcl, END OF ty.
  DATA tab TYPE STANDARD TABLE OF ty WITH UNIQUE HASHED KEY k COMPONENTS ref.
  DATA ls TYPE ty.
  DATA r1 TYPE REF TO lcl.
  DATA r2 TYPE REF TO lcl.
  CREATE OBJECT r1.
  CREATE OBJECT r2.
  ls-id = 1. ls-ref = r1. INSERT ls INTO TABLE tab.
  ls-id = 2. ls-ref = r2. INSERT ls INTO TABLE tab.
  LOOP AT tab INTO ls WHERE ref = r2.
    WRITE / ls-id.
  ENDLOOP.
  READ TABLE tab INTO ls WITH TABLE KEY k COMPONENTS ref = r2.
  WRITE / sy-subrc.
  WRITE / ls-id.
  READ TABLE tab INTO ls WITH TABLE KEY k COMPONENTS ref = r1.
  WRITE / sy-subrc.
  WRITE / ls-id.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2\n0\n2\n0\n1");
  });

  it("LOOP ... TO reads TO again in every pass", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA row TYPE i.
DATA last TYPE i VALUE 2.
DO 5 TIMES.
  APPEND sy-index TO tab.
ENDDO.
LOOP AT tab INTO row TO last.
  WRITE row.
  IF row = 2.
    last = 4.
  ENDIF.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1234");
  });

  it("LOOP GROUP BY ASCENDING and DESCENDING AS TEXT", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF string WITH EMPTY KEY.
DATA out TYPE string.
tab = VALUE #( ( |b| ) ( |B| ) ( |a| ) ( |ä| ) ( |Z| ) ( |a| ) ( |ä| ) ).
LOOP AT tab INTO DATA(row) GROUP BY row ASCENDING AS TEXT INTO DATA(grp).
  out = out && |[{ grp }]|.
ENDLOOP.
out = out && |/|.
LOOP AT tab INTO row GROUP BY row DESCENDING AS TEXT INTO grp.
  out = out && |[{ grp }]|.
ENDLOOP.
out = out && |/|.
LOOP AT tab INTO row GROUP BY row ASCENDING INTO grp.
  out = out && |[{ grp }]|.
ENDLOOP.
out = out && |/|.
LOOP AT tab INTO row GROUP BY row DESCENDING AS TEXT.
  out = out && |[{ row }{ sy-tabix }]|.
ENDLOOP.
ASSERT out = |[a][ä][b][B][Z]/[Z][B][b][ä][a]/[B][Z][a][b][ä]/[Z5][B2][b1][ä4][a3]|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("LOOP GROUP BY structured key AS TEXT, GROUP SIZE is not compared", async () => {
    const code = `
TYPES: BEGIN OF ty,
         k TYPE c LENGTH 3,
         n TYPE i,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
DATA out TYPE string.
tab = VALUE #( ( k = 'b' n = 1 ) ( k = 'Ä' n = 1 ) ( k = 'b' n = 1 ) ( k = 'a' n = 2 ) ( k = 'a' n = 1 ) ).
LOOP AT tab INTO DATA(row) GROUP BY ( k = row-k n = row-n size = GROUP SIZE ) DESCENDING AS TEXT INTO DATA(grp).
  out = out && |{ grp-k }{ grp-n }{ grp-size },|.
ENDLOOP.
out = out && |/|.
LOOP AT tab INTO row GROUP BY ( k = row-k n = row-n size = GROUP SIZE ) ASCENDING AS TEXT INTO grp.
  out = out && |{ grp-k }{ grp-n }{ grp-size },|.
ENDLOOP.
out = out && |/|.
LOOP AT tab INTO row GROUP BY ( k = row-k n = row-n size = GROUP SIZE ) DESCENDING INTO grp.
  out = out && |{ grp-k }{ grp-n }{ grp-size },|.
ENDLOOP.
ASSERT out = |b12,Ä11,a21,a11,/a11,a21,Ä11,b12,/Ä11,b12,a21,a11,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("LOOP WHERE, components with a namespace", async () => {
    const code = `
TYPES: BEGIN OF ty_sub,
         /foo/comp TYPE i,
       END OF ty_sub.
TYPES: BEGIN OF ty_row,
         /foo/comp TYPE i,
         /foo/two  TYPE i,
         plain     TYPE i,
         sub       TYPE ty_sub,
       END OF ty_row.
DATA lt TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.
DATA ls TYPE ty_row.
DATA lv TYPE i VALUE 2.
ls-/foo/comp = 1. ls-/foo/two = 10. ls-plain = 100. ls-sub-/foo/comp = 7. APPEND ls TO lt.
ls-/foo/comp = 2. ls-/foo/two = 20. ls-plain = 200. ls-sub-/foo/comp = 8. APPEND ls TO lt.
ls-/foo/comp = 3. ls-/foo/two = 30. ls-plain = 300. ls-sub-/foo/comp = 9. APPEND ls TO lt.
CLEAR ls.
LOOP AT lt INTO ls WHERE /foo/comp = lv.
  WRITE / ls-plain.
ENDLOOP.
WRITE / sy-subrc.
LOOP AT lt INTO ls WHERE /foo/comp >= lv AND /foo/two < 30 OR sub-/foo/comp = 9.
  WRITE / ls-plain.
ENDLOOP.
LOOP AT lt INTO ls WHERE /foo/comp IS INITIAL.
  WRITE / ls-plain.
ENDLOOP.
WRITE / sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("200\n0\n200\n300\n4");
  });

  async function runError(code: string): Promise<string> {
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
    } catch (e) {
      return String(e);
    }
    return "no error";
  }

  const reassignHead = `
TYPES: BEGIN OF ty,
         a TYPE i,
       END OF ty.
DATA lt_from TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_keep TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA ls TYPE ty.
FIELD-SYMBOLS <line> TYPE ty.
FIELD-SYMBOLS <other> TYPE ty.
ls-a = 1. APPEND ls TO lt_from.
ls-a = 2. APPEND ls TO lt_from.`;

  it("LOOP ASSIGNING, INSERT ... ASSIGNING the loop field symbol is ITAB_ILLEGAL_REG", async () => {
    const code = reassignHead + `
LOOP AT lt_from ASSIGNING <line>.
  WRITE / <line>-a.
  INSERT <line> INTO TABLE lt_keep ASSIGNING <line>.
  WRITE / 'reached'.
ENDLOOP.`;
    expect(await runError(code)).to.include("ITAB_ILLEGAL_REG");
    expect(abap.console.get()).to.equal("1");
  });

  it("LOOP ASSIGNING, APPEND ... ASSIGNING the loop field symbol is ITAB_ILLEGAL_REG", async () => {
    const code = reassignHead + `
LOOP AT lt_from ASSIGNING <line>.
  APPEND <line> TO lt_keep ASSIGNING <line>.
ENDLOOP.`;
    expect(await runError(code)).to.include("ITAB_ILLEGAL_REG");
  });

  it("LOOP ASSIGNING, READ TABLE ... ASSIGNING the loop field symbol is ITAB_ILLEGAL_REG", async () => {
    const code = reassignHead + `
APPEND ls TO lt_keep.
LOOP AT lt_from ASSIGNING <line>.
  READ TABLE lt_keep INDEX 1 ASSIGNING <line>.
ENDLOOP.`;
    expect(await runError(code)).to.include("ITAB_ILLEGAL_REG");
  });

  it("LOOP ASSIGNING, ASSIGN ... TO the loop field symbol is ITAB_ILLEGAL_REG", async () => {
    const code = reassignHead + `
LOOP AT lt_from ASSIGNING <line>.
  ASSIGN ls TO <line>.
ENDLOOP.`;
    expect(await runError(code)).to.include("ITAB_ILLEGAL_REG");
  });

  it("LOOP ASSIGNING, UNASSIGN the loop field symbol is ITAB_ILLEGAL_REG", async () => {
    const code = reassignHead + `
LOOP AT lt_from ASSIGNING <line>.
  UNASSIGN <line>.
ENDLOOP.`;
    expect(await runError(code)).to.include("ITAB_ILLEGAL_REG");
  });

  it("LOOP ASSIGNING, ITAB_ILLEGAL_REG in a nested loop over another field symbol", async () => {
    const code = reassignHead + `
LOOP AT lt_from ASSIGNING <line>.
  LOOP AT lt_from ASSIGNING <other>.
    UNASSIGN <line>.
  ENDLOOP.
ENDLOOP.`;
    expect(await runError(code)).to.include("ITAB_ILLEGAL_REG");
  });

  it("LOOP ASSIGNING, ITAB_ILLEGAL_REG is not caught by CATCH cx_root", async () => {
    const code = `
CLASS cx_root DEFINITION ABSTRACT PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.
START-OF-SELECTION.` + reassignHead + `
TRY.
    LOOP AT lt_from ASSIGNING <line>.
      UNASSIGN <line>.
    ENDLOOP.
  CATCH cx_root.
    WRITE / 'caught'.
ENDTRY.`;
    expect(await runError(code)).to.include("ITAB_ILLEGAL_REG");
    expect(abap.console.get()).to.equal("");
  });

  it("LOOP REFERENCE INTO, CLEAR the reference is MOVE_TO_LOOP_REF", async () => {
    const code = reassignHead + `
DATA dref TYPE REF TO ty.
LOOP AT lt_from REFERENCE INTO dref.
  CLEAR dref.
ENDLOOP.`;
    expect(await runError(code)).to.include("MOVE_TO_LOOP_REF");
  });

  it("LOOP REFERENCE INTO, moving another reference into it is MOVE_TO_LOOP_REF", async () => {
    const code = reassignHead + `
DATA dref TYPE REF TO ty.
DATA dref2 TYPE REF TO ty.
GET REFERENCE OF ls INTO dref2.
LOOP AT lt_from REFERENCE INTO dref.
  dref = dref2.
ENDLOOP.`;
    expect(await runError(code)).to.include("MOVE_TO_LOOP_REF");
  });

  it("LOOP REFERENCE INTO, GET REFERENCE INTO it is MOVE_TO_LOOP_REF", async () => {
    const code = reassignHead + `
LOOP AT lt_from REFERENCE INTO DATA(dref).
  GET REFERENCE OF ls INTO dref.
ENDLOOP.`;
    expect(await runError(code)).to.include("MOVE_TO_LOOP_REF");
  });

  it("LOOP ASSIGNING, the legitimate reassignments run", async () => {
    const code = reassignHead + `
DATA dref TYPE REF TO ty.
" another field symbol, and the loop field symbol as the source
LOOP AT lt_from ASSIGNING <line>.
  ASSIGN <line> TO <other>.
  INSERT <line> INTO TABLE lt_keep ASSIGNING <other>.
  <other>-a = <other>-a + 10.
  LOOP AT lt_keep ASSIGNING <other>.
  ENDLOOP.
  " INTO: the work area is free
  LOOP AT lt_keep INTO ls.
    CLEAR ls.
    READ TABLE lt_from INDEX 1 INTO ls.
  ENDLOOP.
ENDLOOP.
" after ENDLOOP
ASSIGN ls TO <line>.
UNASSIGN <line>.
" after EXIT, and the same field symbol in the next loop
LOOP AT lt_from ASSIGNING <line>.
  EXIT.
ENDLOOP.
UNASSIGN <line>.
LOOP AT lt_keep ASSIGNING <line>.
  WRITE / <line>-a.
ENDLOOP.
READ TABLE lt_from INDEX 2 ASSIGNING <line>.
WRITE / <line>-a.
LOOP AT lt_from REFERENCE INTO dref.
ENDLOOP.
CLEAR dref.
WRITE / 'done'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("11\n12\n2\ndone");
  });

  it("LOOP ASSIGNING, the field symbol is released when an exception leaves the loop", async () => {
    const code = `
CLASS cx_root DEFINITION ABSTRACT PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.
CLASS lcx DEFINITION INHERITING FROM cx_root.
ENDCLASS.
CLASS lcx IMPLEMENTATION.
ENDCLASS.
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS first IMPORTING it TYPE STANDARD TABLE RETURNING VALUE(rv) TYPE i.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD first.
    FIELD-SYMBOLS <row> TYPE any.
    LOOP AT it ASSIGNING <row>.
      rv = <row>.
      RETURN.
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.
START-OF-SELECTION.
  DATA lt TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
  DATA lv TYPE i.
  FIELD-SYMBOLS <i> TYPE i.
  APPEND 7 TO lt.
  TRY.
      LOOP AT lt ASSIGNING <i>.
        RAISE EXCEPTION TYPE lcx.
      ENDLOOP.
    CATCH lcx.
      WRITE / 'caught'.
  ENDTRY.
  ASSIGN lv TO <i>.
  UNASSIGN <i>.
  LOOP AT lt ASSIGNING <i>.
    lv = lcl=>first( lt ).
  ENDLOOP.
  WRITE / lv.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("caught\n7");
  });

  it("LOOP WHERE, sorted table with a namespaced key component", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         /foo/comp TYPE i,
         plain     TYPE i,
       END OF ty_row.
DATA lt TYPE SORTED TABLE OF ty_row WITH UNIQUE KEY /foo/comp.
DATA ls TYPE ty_row.
DATA lv TYPE i VALUE 2.
ls-/foo/comp = 3. ls-plain = 300. INSERT ls INTO TABLE lt.
ls-/foo/comp = 1. ls-plain = 100. INSERT ls INTO TABLE lt.
ls-/foo/comp = 2. ls-plain = 200. INSERT ls INTO TABLE lt.
CLEAR ls.
LOOP AT lt INTO ls WHERE /foo/comp = lv.
  WRITE / ls-plain.
ENDLOOP.
WRITE / sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("200\n0");
  });

  it("LOOP FROM and TO, int8", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA row TYPE i.
DATA from TYPE int8 VALUE 2.
DATA to TYPE int8 VALUE 4.
FIELD-SYMBOLS <to> TYPE int8.
DO 6 TIMES.
  APPEND sy-index TO tab.
ENDDO.
LOOP AT tab INTO row FROM from TO to.
  WRITE row.
ENDLOOP.
WRITE /.
LOOP AT tab INTO row FROM from.
  WRITE row.
ENDLOOP.
WRITE /.
ASSIGN to TO <to>.
LOOP AT tab INTO row TO <to>.
  WRITE row.
ENDLOOP.
WRITE /.
to = 3000000000.
LOOP AT tab INTO row FROM from TO to WHERE table_line > 4.
  WRITE row.
ENDLOOP.
WRITE /.
from = -1.
to = 3.
LOOP AT tab INTO row FROM from TO to.
  to = 2.
  WRITE row.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("234\n23456\n1234\n56\n12");
  });

  it("LOOP USING KEY of a sorted secondary key, FROM and TO are row numbers of its index", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         id   TYPE i,
         sort TYPE i,
       END OF ty_row.
DATA tab TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY WITH NON-UNIQUE SORTED KEY by_sort COMPONENTS sort.
DATA row TYPE ty_row.
row-id = 1. row-sort = 30. APPEND row TO tab.
row-id = 2. row-sort = 20. APPEND row TO tab.
row-id = 3. row-sort = 10. APPEND row TO tab.
LOOP AT tab INTO row USING KEY by_sort FROM 2.
  WRITE: / row-sort, sy-tabix.
ENDLOOP.
WRITE / 'to'.
LOOP AT tab INTO row USING KEY by_sort FROM 2 TO 2.
  WRITE: / row-sort, sy-tabix.
ENDLOOP.
WRITE / 'first'.
LOOP AT tab INTO row USING KEY by_sort FROM 0 TO 1.
  WRITE: / row-sort, sy-tabix.
ENDLOOP.
WRITE / 'where'.
LOOP AT tab INTO row USING KEY by_sort FROM 3 WHERE sort >= 20.
  WRITE: / row-sort, sy-tabix.
ENDLOOP.
LOOP AT tab INTO row USING KEY by_sort FROM 4.
  WRITE / 'not reached'.
ENDLOOP.
WRITE / sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("202\n303\nto\n202\nfirst\n101\nwhere\n303\n4");
  });

  it("LOOP AT USING KEY, alias of the primary key", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE SORTED TABLE OF ty_row WITH NON-UNIQUE KEY primary_key ALIAS pk COMPONENTS k.
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'C' v = 3 ) ).
LOOP AT rows INTO DATA(row) USING KEY pk.
  result = result && |{ sy-tabix }/{ row-v },|.
ENDLOOP.
ASSERT result = |1/2,2/1,3/3,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("LOOP AT USING KEY, alias of a secondary key", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY
  WITH NON-UNIQUE SORTED KEY sk ALIAS other COMPONENTS k.
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'C' v = 3 ) ).
LOOP AT rows INTO DATA(row) USING KEY other.
  result = result && |{ sy-tabix }/{ row-v },|.
ENDLOOP.
ASSERT result = |1/2,2/1,3/3,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

});
