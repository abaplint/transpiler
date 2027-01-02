import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Running statements - DELETE internal", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("Basic delete internal", async () => {
    const code = `
      DATA table TYPE STANDARD TABLE OF i.
      APPEND 1 TO table.
      APPEND 2 TO table.
      DELETE table WHERE table_line = 1.
      ASSERT lines( table ) = 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DELETE WHERE sets sy-subrc", async () => {
    const code = `
      DATA table TYPE STANDARD TABLE OF i.
      APPEND 1 TO table.
      APPEND 2 TO table.
      DELETE table WHERE table_line = 1.
      ASSERT sy-subrc = 0.
      DELETE table WHERE table_line = 1.
      ASSERT sy-subrc = 4.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DELETE from table INDEX 1", async () => {
    const code = `
      DATA foo TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
      APPEND 2 TO foo.
      APPEND 3 TO foo.
      DELETE foo INDEX 1.
      ASSERT lines( foo ) = 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DELETE from table INDEX 2", async () => {
    const code = `
      DATA foo TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
      APPEND 2 TO foo.
      APPEND 3 TO foo.
      DELETE foo INDEX 2.
      ASSERT lines( foo ) = 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Basic delete ADJACENT DUPLICATES, no deleted", async () => {
    const code = `
      DATA table TYPE STANDARD TABLE OF i.
      APPEND 1 TO table.
      APPEND 2 TO table.
      DELETE ADJACENT DUPLICATES FROM table.
      ASSERT lines( table ) = 2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Basic delete ADJACENT DUPLICATES, one deleted", async () => {
    const code = `
      DATA table TYPE STANDARD TABLE OF i.
      APPEND 1 TO table.
      APPEND 2 TO table.
      APPEND 2 TO table.
      DELETE ADJACENT DUPLICATES FROM table.
      ASSERT lines( table ) = 2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DELETE table FROM index", async () => {
    const code = `
      DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
      DATA row LIKE LINE OF tab.
      DO 4 TIMES.
        APPEND sy-index TO tab.
      ENDDO.
      DELETE tab FROM 2.
      LOOP AT tab INTO row.
        WRITE / row.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("DELETE table FROM index TO index", async () => {
    const code = `
TYPES integer_table TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA numbers TYPE integer_table.
numbers = VALUE integer_table( ( 1 ) ( 2 ) ( 3 ) ).
DELETE numbers FROM 1 TO 2.
ASSERT lines( numbers ) = 1.
ASSERT numbers[ 1 ] = 3.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DELETE INITIAL where IS INITIAL", async () => {
    const code = `
      DATA lt_keywords TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
      APPEND '' TO lt_keywords.
      ASSERT lines( lt_keywords ) = 1.
      DELETE lt_keywords WHERE table_line IS INITIAL.
      ASSERT lines( lt_keywords ) = 0.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("delete internal tab with object references", async () => {
    const code = `
      CLASS lcl_foo DEFINITION.
      ENDCLASS.
      CLASS lcl_foo IMPLEMENTATION.
      ENDCLASS.

      DATA tab TYPE STANDARD TABLE OF REF TO lcl_foo.
      DATA ref1 TYPE REF TO lcl_foo.
      DATA ref2 TYPE REF TO lcl_foo.
      CREATE OBJECT ref1.
      APPEND ref1 TO tab.
      CREATE OBJECT ref2.
      APPEND ref2 TO tab.

      DELETE tab INDEX 2.
      ASSERT sy-subrc = 0.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DELETE ADJACENT DUPLICATES COMPARING, 1", async () => {
    const code = `
      TYPES:
        BEGIN OF ty_foo,
          bar TYPE i,
          baz TYPE i,
        END OF ty_foo.
      DATA foo TYPE ty_foo.
      DATA footab TYPE TABLE OF ty_foo.
      DO 8 TIMES.
        foo-bar = sy-index DIV 2.
        foo-baz = sy-index MOD 4.
        APPEND foo TO footab.
      ENDDO.
      SORT footab BY baz.
      DELETE ADJACENT DUPLICATES FROM footab COMPARING baz.
      LOOP AT footab INTO foo.
        WRITE / |{ foo-bar }{ foo-baz }|.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("20\n01\n12\n13");
  });

  it("DELETE ADJACENT DUPLICATES COMPARING, 2", async () => {
    const code = `
      TYPES:
        BEGIN OF ty_foo,
          bar TYPE i,
          baz TYPE i,
        END OF ty_foo.
      DATA foo TYPE ty_foo.
      DATA footab TYPE TABLE OF ty_foo.
      DO 8 TIMES.
        foo-bar = sy-index MOD 2.
        foo-baz = sy-index DIV 4.
        APPEND foo TO footab.
      ENDDO.
      SORT footab BY bar.
      DELETE ADJACENT DUPLICATES FROM footab COMPARING bar baz.
      LOOP AT footab INTO foo.
        WRITE / |{ foo-bar }{ foo-baz }|.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("00\n01\n02\n10\n11");
  });

  it("DELETE ADJACENT DUPLICATES COMPARING ALL FIELDS", async () => {
    const code = `
      TYPES:
        BEGIN OF ty_foo,
          bar TYPE i,
          baz TYPE i,
        END OF ty_foo.
      DATA foo TYPE ty_foo.
      DATA footab TYPE TABLE OF ty_foo.
      DO 8 TIMES.
        foo-bar = sy-index MOD 2.
        foo-baz = sy-index DIV 4.
        APPEND foo TO footab.
      ENDDO.
      SORT footab BY bar.
      DELETE ADJACENT DUPLICATES FROM footab COMPARING ALL FIELDS.
      LOOP AT footab INTO foo.
        WRITE / |{ foo-bar }{ foo-baz }|.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("00\n01\n02\n10\n11");
  });

  it("DELETE ADJACENT DUPLICATES, default key is the character-like and byte-like components", async () => {
    const code = `
      TYPES:
        BEGIN OF ty_row,
          c    TYPE c LENGTH 2,
          n    TYPE n LENGTH 2,
          d    TYPE d,
          t    TYPE t,
          x    TYPE x LENGTH 1,
          str  TYPE string,
          xstr TYPE xstring,
          i    TYPE i,
          i8   TYPE int8,
          p    TYPE p LENGTH 8 DECIMALS 2,
          f    TYPE f,
          df   TYPE decfloat34,
        END OF ty_row.
      DATA tab TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.
      DATA row TYPE ty_row.
      DATA names TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
      DATA name TYPE string.
      FIELD-SYMBOLS <field> TYPE any.
      SPLIT 'C N D T X STR XSTR I I8 P F DF' AT space INTO TABLE names.
      LOOP AT names INTO name.
        CLEAR tab.
        CLEAR row.
        APPEND row TO tab.
        ASSIGN COMPONENT name OF STRUCTURE row TO <field>.
        <field> = '11'.
        APPEND row TO tab.
        DELETE ADJACENT DUPLICATES FROM tab.
        WRITE / |{ name } { lines( tab ) }|.
      ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("C 2\nN 2\nD 2\nT 2\nX 2\nSTR 2\nXSTR 2\nI 1\nI8 1\nP 1\nF 1\nDF 1");
  });

  it("DELETE ADJACENT DUPLICATES, default key of nested structure", async () => {
    const code = `
      TYPES:
        BEGIN OF ty_sub,
          c TYPE c LENGTH 2,
          i TYPE i,
        END OF ty_sub.
      TYPES:
        BEGIN OF ty_row,
          k   TYPE c LENGTH 2,
          sub TYPE ty_sub,
          tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY,
          ref TYPE REF TO i,
        END OF ty_row.
      DATA tab TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.
      DATA row TYPE ty_row.
      DO 4 TIMES.
        CLEAR tab.
        CLEAR row.
        APPEND row TO tab.
        CASE sy-index.
          WHEN 1.
            row-sub-c = 'A'.
          WHEN 2.
            row-sub-i = 1.
          WHEN 3.
            APPEND 1 TO row-tab.
          WHEN 4.
            CREATE DATA row-ref.
        ENDCASE.
        APPEND row TO tab.
        DELETE ADJACENT DUPLICATES FROM tab.
        WRITE / lines( tab ).
      ENDDO.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2\n1\n1\n1");
  });

  it("DELETE ADJACENT DUPLICATES, empty key deletes nothing", async () => {
    const code = `
      TYPES:
        BEGIN OF ty_row,
          i TYPE i,
          p TYPE p LENGTH 8 DECIMALS 2,
        END OF ty_row.
      DATA numeric TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.
      DATA empty TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
      DATA row TYPE ty_row.
      APPEND row TO numeric.
      APPEND row TO numeric.
      DELETE ADJACENT DUPLICATES FROM numeric.
      WRITE / lines( numeric ).
      APPEND row TO empty.
      APPEND row TO empty.
      DELETE ADJACENT DUPLICATES FROM empty.
      WRITE / lines( empty ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2\n2");
  });

  it("DELETE ADJACENT DUPLICATES, table without key definition uses default key", async () => {
    const code = `
      TYPES:
        BEGIN OF ty_row,
          c TYPE c LENGTH 2,
          i TYPE i,
        END OF ty_row.
      DATA tab TYPE TABLE OF ty_row.
      DATA row TYPE ty_row.
      APPEND row TO tab.
      row-i = 7.
      APPEND row TO tab.
      DELETE ADJACENT DUPLICATES FROM tab.
      WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("DELETE ADJACENT DUPLICATES, user defined key", async () => {
    const code = `
      TYPES:
        BEGIN OF ty_row,
          c TYPE c LENGTH 2,
          n TYPE n LENGTH 2,
          i TYPE i,
        END OF ty_row.
      DATA standard TYPE STANDARD TABLE OF ty_row WITH NON-UNIQUE KEY i.
      DATA sorted TYPE SORTED TABLE OF ty_row WITH NON-UNIQUE KEY c.
      DATA whole TYPE STANDARD TABLE OF ty_row WITH NON-UNIQUE KEY table_line.
      DATA row TYPE ty_row.
      APPEND row TO standard.
      row-c = 'AB'.
      APPEND row TO standard.
      row-i = 5.
      APPEND row TO standard.
      DELETE ADJACENT DUPLICATES FROM standard.
      WRITE / lines( standard ).
      CLEAR row.
      INSERT row INTO TABLE sorted.
      row-n = '01'.
      INSERT row INTO TABLE sorted.
      row-c = 'B'.
      INSERT row INTO TABLE sorted.
      DELETE ADJACENT DUPLICATES FROM sorted.
      WRITE / lines( sorted ).
      CLEAR row.
      APPEND row TO whole.
      row-i = 1.
      APPEND row TO whole.
      APPEND row TO whole.
      DELETE ADJACENT DUPLICATES FROM whole.
      WRITE / lines( whole ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2\n2\n2");
  });

  it("DELETE ADJACENT DUPLICATES, DDIC table type with key table_line", async () => {
    const ttyp = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TTYP" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD40V>
    <TYPENAME>ZTTYP_ROW</TYPENAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <ROWTYPE>ZSROW</ROWTYPE>
    <ROWKIND>S</ROWKIND>
    <DATATYPE>STRU</DATATYPE>
    <ACCESSMODE>T</ACCESSMODE>
    <KEYDEF>T</KEYDEF>
    <KEYKIND>N</KEYKIND>
   </DD40V>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const tabl = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>ZSROW</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>INTTAB</TABCLASS>
    <EXCLASS>1</EXCLASS>
   </DD02V>
   <DD03P_TABLE>
    <DD03P>
     <FIELDNAME>C</FIELDNAME>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000004</INTLEN>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000002</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
    <DD03P>
     <FIELDNAME>I</FIELDNAME>
     <INTTYPE>X</INTTYPE>
     <INTLEN>000004</INTLEN>
     <DATATYPE>INT4</DATATYPE>
     <LENG>000010</LENG>
     <MASK>  INT4</MASK>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const code = `
      DATA tab TYPE zttyp_row.
      DATA row TYPE zsrow.
      APPEND row TO tab.
      row-i = 1.
      APPEND row TO tab.
      APPEND row TO tab.
      DELETE ADJACENT DUPLICATES FROM tab.
      WRITE / lines( tab ).`;
    const js = await runFiles(abap, [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zttyp_row.ttyp.xml", contents: ttyp},
      {filename: "zsrow.tabl.xml", contents: tabl}]);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("DELETE WHERE method_call( ), check it compiles to valid JS", async () => {
    const code = `
CLASS lcl_bar DEFINITION.
  PUBLIC SECTION.
    METHODS run.
    METHODS get_selected_commit RETURNING VALUE(val) TYPE string.
ENDCLASS.

CLASS lcl_bar IMPLEMENTATION.
  METHOD run.
    TYPES: BEGIN OF ty_commit,
             sha1 TYPE string,
           END OF ty_commit.
    DATA lt_commits TYPE STANDARD TABLE OF ty_commit WITH DEFAULT KEY.
    DELETE lt_commits WHERE sha1 = get_selected_commit( ).
  ENDMETHOD.
  METHOD get_selected_commit.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA bar TYPE REF TO lcl_bar.
  CREATE OBJECT bar.
  bar->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DELETE from table line", async () => {
    const code = `
DATA ignore TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
DATA lv_name TYPE string.
APPEND 'foo' TO ignore.
lv_name = 'foo'.
DELETE TABLE ignore FROM lv_name.
ASSERT lines( ignore ) = 0.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("TO index", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i.
DATA int TYPE i.
DO 5 TIMES.
  APPEND sy-index TO tab.
ENDDO.
DELETE tab TO 3.
LOOP AT tab INTO int.
  WRITE / int.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4\n5");
  });

  it("DELETE fs INDEX", async () => {
    const code = `
DATA chain_tokens TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
FIELD-SYMBOLS <tokens> TYPE STANDARD TABLE.
ASSIGN chain_tokens TO <tokens>.
DELETE <tokens> INDEX 1.
WRITE sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4");
  });

  it("DELETE WHERE, a component whose name starts with NOT is not negated", async () => {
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
DELETE tab WHERE notif = '1'.
LOOP AT tab INTO row.
  WRITE / |[{ row-notif }]|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("[2]\n[]");
  });

  it("DELETE WHERE NOT IN", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA bar TYPE RANGE OF i.
FIELD-SYMBOLS <moo> LIKE LINE OF bar.
APPEND INITIAL LINE TO bar ASSIGNING <moo>.
<moo>-sign = 'I'.
<moo>-option = 'EQ'.
<moo>-low = 2.

DO 4 TIMES.
  APPEND sy-index TO tab.
ENDDO.
DELETE tab WHERE table_line NOT IN bar.

ASSERT lines( tab ) = 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DELETE WHERE IN", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA bar TYPE RANGE OF i.
FIELD-SYMBOLS <moo> LIKE LINE OF bar.
APPEND INITIAL LINE TO bar ASSIGNING <moo>.
<moo>-sign = 'I'.
<moo>-option = 'EQ'.
<moo>-low = 2.

DO 4 TIMES.
  APPEND sy-index TO tab.
ENDDO.
DELETE tab WHERE table_line IN bar.

ASSERT lines( tab ) = 3.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DELETE more IN", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA bar TYPE RANGE OF i.
FIELD-SYMBOLS <moo> LIKE LINE OF bar.
APPEND INITIAL LINE TO bar ASSIGNING <moo>.
<moo>-sign = 'I'.
<moo>-option = 'EQ'.
<moo>-low = 2.
APPEND INITIAL LINE TO bar ASSIGNING <moo>.
<moo>-sign = 'I'.
<moo>-option = 'EQ'.
<moo>-low = 4.

DO 4 TIMES.
  APPEND sy-index TO tab.
ENDDO.
DELETE tab WHERE table_line NOT IN bar.

ASSERT lines( tab ) = 2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DELETE TO", async () => {
    const code = `
DATA lt_dists TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA lv_val LIKE LINE OF lt_dists.
DO 10 TIMES.
  APPEND sy-index TO lt_dists.
ENDDO.
DELETE lt_dists TO 5.
ASSERT lines( lt_dists ) = 5.
READ TABLE lt_dists INDEX 1 INTO lv_val.
WRITE lv_val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("6");
  });

  it("DELETE HASHED WHERE", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field1 TYPE c LENGTH 2,
         field2 TYPE c LENGTH 2,
       END OF ty.
DATA tab TYPE HASHED TABLE OF ty WITH UNIQUE KEY field1 field2.
DATA row LIKE LINE OF tab.

row-field1 = 'AA'.
INSERT row INTO TABLE tab.

DELETE tab WHERE field1 = 'AA'.

WRITE lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0");
  });

  it("DELETE, implicit index", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.

row-field = 6.
INSERT row INTO TABLE tab.
row-field = 3.
INSERT row INTO TABLE tab.
row-field = 10.
INSERT row INTO TABLE tab.

LOOP AT tab TRANSPORTING NO FIELDS WHERE field <= 5.
  DELETE tab.
  EXIT.
ENDLOOP.

LOOP AT tab INTO row.
  WRITE / row-field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("6\n10");
  });

  it("DELETE, implicit index, early exit", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.

row-field = 6.
INSERT row INTO TABLE tab.
row-field = 3.
INSERT row INTO TABLE tab.
row-field = 3.
INSERT row INTO TABLE tab.
row-field = 10.
INSERT row INTO TABLE tab.

LOOP AT tab TRANSPORTING NO FIELDS WHERE field <= 5.
  DELETE tab.
  EXIT.
ENDLOOP.

LOOP AT tab INTO row.
  WRITE / row-field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("6\n3\n10");
  });

  it("DELETE, messing with sy-tabix", async () => {
    const code = `
TYPES: BEGIN OF ty,
         field TYPE i,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row LIKE LINE OF tab.

row-field = 6.
INSERT row INTO TABLE tab.
row-field = 3.
INSERT row INTO TABLE tab.
row-field = 3.
INSERT row INTO TABLE tab.
row-field = 10.
INSERT row INTO TABLE tab.

LOOP AT tab TRANSPORTING NO FIELDS WHERE field <= 5.
  sy-tabix = 1.
  DELETE tab.
  EXIT.
ENDLOOP.

LOOP AT tab INTO row.
  WRITE / row-field.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("6\n3\n10");
  });

  it("DELETE, with table key", async () => {
    const code = `
TYPES: BEGIN OF ty,
         foobar TYPE i,
       END OF ty.
TYPES ty_tt TYPE HASHED TABLE OF ty WITH UNIQUE KEY foobar.

DATA itab TYPE ty_tt.
DATA row LIKE LINE OF itab.

row-foobar = 1.
INSERT row INTO TABLE itab.
row-foobar = 2.
INSERT row INTO TABLE itab.
row-foobar = 3.
INSERT row INTO TABLE itab.

DELETE TABLE itab WITH TABLE KEY foobar = 2.

LOOP AT itab INTO row.
  WRITE / row-foobar.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n3");
  });

  it("DELETE, with awaited statement", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS get_column_index RETURNING VALUE(index) TYPE i.
    METHODS foo.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD get_column_index.
  ENDMETHOD.

  METHOD foo.
    TYPES:
      BEGIN OF mty_s_hashed_column,
        column_index TYPE i,
        column       TYPE REF TO object,
      END OF mty_s_hashed_column,
      mty_ts_hashed_column TYPE HASHED TABLE OF mty_s_hashed_column WITH UNIQUE KEY column_index.

    DATA columns_hashed TYPE mty_ts_hashed_column.

    DELETE TABLE columns_hashed WITH TABLE KEY column_index = get_column_index( ).
  ENDMETHOD.
ENDCLASS.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    // just test its valid syntax
  });

  it("DELETE ranges and ADJACENT DUPLICATES set sy-subrc", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DO 5 TIMES.
  APPEND sy-index TO tab.
ENDDO.
DELETE tab FROM 4 TO 2.
WRITE / sy-subrc.
DELETE tab FROM 9 TO 10.
WRITE / sy-subrc.
DELETE tab FROM 4 TO 99.
WRITE / sy-subrc.
WRITE / lines( tab ).
DELETE ADJACENT DUPLICATES FROM tab.
WRITE / sy-subrc.
APPEND 3 TO tab.
DELETE ADJACENT DUPLICATES FROM tab.
WRITE / sy-subrc.
WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4\n4\n0\n3\n4\n0\n3");
  });

  it("DELETE TABLE FROM wa deletes only the first row with that key", async () => {
    const code = `
TYPES: BEGIN OF ty,
         name TYPE c LENGTH 3,
         amount TYPE i,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row TYPE ty.
row-name = 'A'. row-amount = 1. APPEND row TO tab.
row-name = 'B'. row-amount = 2. APPEND row TO tab.
row-name = 'B'. row-amount = 3. APPEND row TO tab.
row-name = 'B'. row-amount = 9.
DELETE TABLE tab FROM row.
WRITE / sy-subrc.
LOOP AT tab INTO row.
  WRITE / row-amount.
ENDLOOP.
row-name = 'C'.
DELETE TABLE tab FROM row.
WRITE / sy-subrc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n1\n3\n4");
  });

  it("DELETE TABLE FROM wa, an empty key deletes the first row", async () => {
    const code = `
TYPES: BEGIN OF ty,
         amount TYPE i,
         price TYPE p LENGTH 8 DECIMALS 2,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA row TYPE ty.
row-amount = 1. APPEND row TO tab.
row-amount = 2. APPEND row TO tab.
row-amount = 2.
DELETE TABLE tab FROM row.
LOOP AT tab INTO row.
  WRITE / row-amount.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("DELETE TABLE WITH TABLE KEY deletes only the first row found", async () => {
    const code = `
TYPES: BEGIN OF ty,
         name TYPE c LENGTH 3,
         amount TYPE i,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH NON-UNIQUE KEY name.
DATA row TYPE ty.
row-name = 'B'. row-amount = 1. APPEND row TO tab.
row-name = 'B'. row-amount = 2. APPEND row TO tab.
DELETE TABLE tab WITH TABLE KEY name = 'B'.
LOOP AT tab INTO row.
  WRITE / row-amount.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("DELETE itab. inside a LOOP and DELETE itab FROM n. in a program", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA row TYPE i.
DO 5 TIMES.
  APPEND sy-index TO tab.
ENDDO.
LOOP AT tab INTO row.
  IF row = 2.
    DELETE tab.
  ENDIF.
ENDLOOP.
DELETE tab FROM 4.
LOOP AT tab INTO row.
  WRITE / row.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n3\n4");
  });

  it("DELETE WHERE and DELETE TABLE WITH TABLE KEY, components with a namespace", async () => {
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
DELETE lt WHERE /foo/comp = lv.
WRITE / sy-subrc.
DELETE lt WHERE sub-/foo/comp = 9.
WRITE / lines( lt ).
DATA lt_sorted TYPE SORTED TABLE OF ty_row WITH UNIQUE KEY /foo/comp.
INSERT LINES OF lt INTO TABLE lt_sorted.
DELETE TABLE lt_sorted WITH TABLE KEY /foo/comp = 1.
WRITE / sy-subrc.
WRITE / lines( lt_sorted ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n1\n0\n0");
  });
  it("DELETE TABLE WITH TABLE KEY, two components, both are compared", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         other TYPE i,
         plain TYPE i,
         third TYPE i,
       END OF ty_row.
DATA lt TYPE STANDARD TABLE OF ty_row WITH NON-UNIQUE KEY other plain.
DATA ls TYPE ty_row.
ls-other = 0. ls-plain = 100. ls-third = 1. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 200. ls-third = 2. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 300. ls-third = 3. INSERT ls INTO TABLE lt.
ls-other = 1. ls-plain = 300. ls-third = 4. INSERT ls INTO TABLE lt.
DELETE TABLE lt WITH TABLE KEY other = 0 plain = 300.
WRITE / sy-subrc.
LOOP AT lt INTO ls.
  WRITE / ls-third.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n1\n2\n4");
  });

  it("DELETE TABLE WITH TABLE KEY, two components, no row has both", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         other TYPE i,
         plain TYPE i,
         third TYPE i,
       END OF ty_row.
DATA lt TYPE STANDARD TABLE OF ty_row WITH NON-UNIQUE KEY other plain.
DATA ls TYPE ty_row.
ls-other = 0. ls-plain = 100. ls-third = 1. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 200. ls-third = 2. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 300. ls-third = 3. INSERT ls INTO TABLE lt.
ls-other = 1. ls-plain = 300. ls-third = 4. INSERT ls INTO TABLE lt.
DELETE TABLE lt WITH TABLE KEY other = 0 plain = 999.
WRITE / sy-subrc.
LOOP AT lt INTO ls.
  WRITE / ls-third.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4\n1\n2\n3\n4");
  });

  it("DELETE TABLE WITH TABLE KEY, three components, sorted table", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         other TYPE i,
         plain TYPE i,
         third TYPE i,
       END OF ty_row.
DATA lt TYPE SORTED TABLE OF ty_row WITH UNIQUE KEY other plain third.
DATA ls TYPE ty_row.
ls-other = 0. ls-plain = 100. ls-third = 1. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 200. ls-third = 2. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 300. ls-third = 3. INSERT ls INTO TABLE lt.
ls-other = 1. ls-plain = 300. ls-third = 4. INSERT ls INTO TABLE lt.
DELETE TABLE lt WITH TABLE KEY other = 0 plain = 300 third = 9.
WRITE / sy-subrc.
DELETE TABLE lt WITH TABLE KEY other = 0 plain = 300 third = 3.
WRITE / sy-subrc.
LOOP AT lt INTO ls.
  WRITE / ls-third.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4\n0\n1\n2\n4");
  });

  it("DELETE TABLE WITH TABLE KEY, two components, hashed table", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         other TYPE i,
         plain TYPE i,
         third TYPE i,
       END OF ty_row.
DATA lt TYPE HASHED TABLE OF ty_row WITH UNIQUE KEY other plain.
DATA ls TYPE ty_row.
ls-other = 0. ls-plain = 100. ls-third = 1. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 200. ls-third = 2. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 300. ls-third = 3. INSERT ls INTO TABLE lt.
ls-other = 1. ls-plain = 300. ls-third = 4. INSERT ls INTO TABLE lt.
DELETE TABLE lt WITH TABLE KEY other = 0 plain = 999.
WRITE / sy-subrc.
DELETE TABLE lt WITH TABLE KEY plain = 300 other = 0.
WRITE / sy-subrc.
LOOP AT lt INTO ls.
  WRITE / ls-third.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4\n0\n1\n2\n4");
  });

  it("DELETE TABLE WITH TABLE KEY name COMPONENTS, two components", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         other TYPE i,
         plain TYPE i,
         third TYPE i,
       END OF ty_row.
DATA lt TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY WITH NON-UNIQUE SORTED KEY k COMPONENTS other plain.
DATA ls TYPE ty_row.
ls-other = 0. ls-plain = 100. ls-third = 1. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 200. ls-third = 2. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 300. ls-third = 3. INSERT ls INTO TABLE lt.
ls-other = 1. ls-plain = 300. ls-third = 4. INSERT ls INTO TABLE lt.
DELETE TABLE lt WITH TABLE KEY k COMPONENTS other = 0 plain = 300.
WRITE / sy-subrc.
LOOP AT lt INTO ls.
  WRITE / ls-third.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n1\n2\n4");
  });

  it("DELETE TABLE WITH TABLE KEY, two components, values from a calculation and a method call", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS three_hundred RETURNING VALUE(rv_value) TYPE i.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD three_hundred.
    rv_value = 300.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
TYPES: BEGIN OF ty_row,
         other TYPE i,
         plain TYPE i,
         third TYPE i,
       END OF ty_row.
DATA lt TYPE STANDARD TABLE OF ty_row WITH NON-UNIQUE KEY other plain.
DATA ls TYPE ty_row.
ls-other = 0. ls-plain = 100. ls-third = 1. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 200. ls-third = 2. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 300. ls-third = 3. INSERT ls INTO TABLE lt.
ls-other = 1. ls-plain = 300. ls-third = 4. INSERT ls INTO TABLE lt.
DATA lv TYPE i VALUE 1.
DELETE TABLE lt WITH TABLE KEY other = lv - 1 plain = lcl=>three_hundred( ).
WRITE / sy-subrc.
LOOP AT lt INTO ls.
  WRITE / ls-third.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n1\n2\n4");
  });

  it("DELETE TABLE FROM wa, hashed table, row found, sy-subrc 0", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         other TYPE i,
         plain TYPE i,
         third TYPE i,
       END OF ty_row.
DATA lt TYPE HASHED TABLE OF ty_row WITH UNIQUE KEY other plain.
DATA ls TYPE ty_row.
ls-other = 0. ls-plain = 100. ls-third = 1. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 200. ls-third = 2. INSERT ls INTO TABLE lt.
ls-other = 1. ls-plain = 200. ls-third = 3. INSERT ls INTO TABLE lt.
CLEAR ls.
ls-other = 0. ls-plain = 200.
sy-subrc = 4.
DELETE TABLE lt FROM ls.
WRITE / sy-subrc.
LOOP AT lt INTO ls.
  WRITE / ls-third.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n1\n3");
  });

  it("DELETE TABLE FROM wa, hashed table, no row found, sy-subrc 4", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         other TYPE i,
         plain TYPE i,
         third TYPE i,
       END OF ty_row.
DATA lt TYPE HASHED TABLE OF ty_row WITH UNIQUE KEY other plain.
DATA ls TYPE ty_row.
ls-other = 0. ls-plain = 100. ls-third = 1. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 200. ls-third = 2. INSERT ls INTO TABLE lt.
ls-other = 1. ls-plain = 200. ls-third = 3. INSERT ls INTO TABLE lt.
CLEAR ls.
ls-other = 0. ls-plain = 999.
sy-subrc = 0.
DELETE TABLE lt FROM ls.
WRITE / sy-subrc.
LOOP AT lt INTO ls.
  WRITE / ls-third.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4\n1\n2\n3");
  });

  it("DELETE TABLE FROM wa, hashed table, same row twice", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         other TYPE i,
         plain TYPE i,
         third TYPE i,
       END OF ty_row.
DATA lt TYPE HASHED TABLE OF ty_row WITH UNIQUE KEY other plain.
DATA ls TYPE ty_row.
ls-other = 0. ls-plain = 100. ls-third = 1. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 200. ls-third = 2. INSERT ls INTO TABLE lt.
ls-other = 1. ls-plain = 200. ls-third = 3. INSERT ls INTO TABLE lt.
CLEAR ls.
ls-other = 0. ls-plain = 200.
DELETE TABLE lt FROM ls.
WRITE / sy-subrc.
DELETE TABLE lt FROM ls.
WRITE / sy-subrc.
LOOP AT lt INTO ls.
  WRITE / ls-third.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n4\n1\n3");
  });

  it("DELETE TABLE FROM wa, hashed table, key table_line, sy-subrc", async () => {
    const code = `
DATA lt TYPE HASHED TABLE OF i WITH UNIQUE KEY table_line.
DATA lv TYPE i.
INSERT 10 INTO TABLE lt.
INSERT 20 INTO TABLE lt.
INSERT 30 INTO TABLE lt.
lv = 20.
sy-subrc = 4.
DELETE TABLE lt FROM lv.
WRITE / sy-subrc.
lv = 99.
DELETE TABLE lt FROM lv.
WRITE / sy-subrc.
LOOP AT lt INTO lv.
  WRITE / lv.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n4\n10\n30");
  });

  it("DELETE TABLE FROM in LOOP, hashed table", async () => {
    const code = `
DATA lt TYPE HASHED TABLE OF i WITH UNIQUE KEY table_line.
DATA lv TYPE i.
INSERT 10 INTO TABLE lt.
INSERT 20 INTO TABLE lt.
INSERT 30 INTO TABLE lt.
LOOP AT lt INTO lv.
  IF lv = 20.
    DELETE TABLE lt FROM lv.
  ENDIF.
ENDLOOP.
WRITE / lines( lt ).
LOOP AT lt INTO lv.
  WRITE / lv.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2\n10\n30");
  });

  it("DELETE TABLE FROM in LOOP, hashed table, structured key, every row", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         other TYPE i,
         plain TYPE c LENGTH 1,
         value TYPE i,
       END OF ty_row.
DATA lt TYPE HASHED TABLE OF ty_row WITH UNIQUE KEY other plain.
DATA ls LIKE LINE OF lt.
DATA lv_seen TYPE i.
ls-other = 1. ls-plain = 'a'. ls-value = 5. INSERT ls INTO TABLE lt.
ls-other = 1. ls-plain = 'b'. ls-value = 6. INSERT ls INTO TABLE lt.
ls-other = 2. ls-plain = 'a'. ls-value = 7. INSERT ls INTO TABLE lt.
LOOP AT lt INTO ls.
  lv_seen = lv_seen + 1.
  DELETE TABLE lt FROM ls.
ENDLOOP.
WRITE / lv_seen.
WRITE / lines( lt ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3\n0");
  });

  it("DELETE WHERE, hashed table, a secondary key read before sees the row gone", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE i,
         s TYPE i,
       END OF ty_row.
DATA lt TYPE HASHED TABLE OF ty_row WITH UNIQUE KEY k
  WITH NON-UNIQUE SORTED KEY sk COMPONENTS s.
DATA ls LIKE LINE OF lt.
ls-k = 1. ls-s = 30. INSERT ls INTO TABLE lt.
ls-k = 2. ls-s = 10. INSERT ls INTO TABLE lt.
ls-k = 3. ls-s = 20. INSERT ls INTO TABLE lt.
LOOP AT lt INTO ls USING KEY sk.
  WRITE / ls-k.
ENDLOOP.
DELETE lt WHERE k = 2.
LOOP AT lt INTO ls USING KEY sk.
  WRITE / ls-k.
ENDLOOP.
DELETE TABLE lt WITH TABLE KEY k = 1.
LOOP AT lt INTO ls USING KEY sk.
  WRITE / ls-k.
ENDLOOP.
WRITE / lines( lt ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2\n3\n1\n3\n1\n3\n1");
  });

  it("DELETE TABLE FROM field symbol, hashed table, sy-subrc", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         other TYPE i,
         plain TYPE i,
         third TYPE i,
       END OF ty_row.
DATA lt TYPE HASHED TABLE OF ty_row WITH UNIQUE KEY other plain.
DATA ls TYPE ty_row.
ls-other = 0. ls-plain = 100. ls-third = 1. INSERT ls INTO TABLE lt.
ls-other = 0. ls-plain = 200. ls-third = 2. INSERT ls INTO TABLE lt.
ls-other = 1. ls-plain = 200. ls-third = 3. INSERT ls INTO TABLE lt.
CLEAR ls.
FIELD-SYMBOLS <ls> TYPE ty_row.
ASSIGN ls TO <ls>.
ls-other = 0. ls-plain = 200.
sy-subrc = 4.
DELETE TABLE lt FROM <ls>.
WRITE / sy-subrc.
ls-plain = 999.
DELETE TABLE lt FROM <ls>.
WRITE / sy-subrc.
LOOP AT lt INTO ls.
  WRITE / ls-third.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n4\n1\n3");
  });

  it("DELETE TABLE FROM a field symbol, hashed table with key table_line over a structure", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         a TYPE i,
         b TYPE c LENGTH 2,
       END OF ty_row.
DATA lt TYPE HASHED TABLE OF ty_row WITH UNIQUE KEY table_line.
DATA ls TYPE ty_row.
FIELD-SYMBOLS <ls> TYPE ty_row.
ls-a = 1. ls-b = 'x'. INSERT ls INTO TABLE lt.
ls-a = 2. ls-b = 'y'. INSERT ls INTO TABLE lt.
ls-a = 1. ls-b = 'x'.
ASSIGN ls TO <ls>.
DELETE TABLE lt FROM <ls>.
WRITE / sy-subrc.
DELETE TABLE lt FROM <ls>.
WRITE / sy-subrc.
LOOP AT lt INTO ls.
  WRITE / ls-a.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n4\n2");
  });

  it("DELETE FROM idx1 TO idx2 WHERE, only rows in the range are checked", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA row TYPE i.
DO 6 TIMES.
  APPEND sy-index TO tab.
ENDDO.
DELETE tab FROM 2 TO 4 WHERE table_line > 2.
WRITE / sy-subrc.
LOOP AT tab INTO row.
  WRITE / row.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n1\n2\n5\n6");
  });

  it("DELETE FROM idx WHERE, rows before idx are kept", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA row TYPE i.
DO 6 TIMES.
  APPEND sy-index TO tab.
ENDDO.
DELETE tab FROM 3 WHERE table_line < 5.
LOOP AT tab INTO row.
  WRITE / row.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2\n5\n6");
  });

  it("DELETE TO idx WHERE, rows after idx are kept", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA row TYPE i.
DO 6 TIMES.
  APPEND sy-index TO tab.
ENDDO.
DELETE tab TO 3 WHERE table_line > 1.
LOOP AT tab INTO row.
  WRITE / row.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n4\n5\n6");
  });

  it("DELETE FROM TO WHERE, the range is taken from the rows before the deletion", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA row TYPE i.
DO 6 TIMES.
  APPEND sy-index TO tab.
ENDDO.
DELETE tab FROM 2 TO 4 WHERE table_line <> 0.
LOOP AT tab INTO row.
  WRITE / row.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n5\n6");
  });

  it("DELETE FROM TO WHERE, no row matches", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DO 6 TIMES.
  APPEND sy-index TO tab.
ENDDO.
DELETE tab FROM 2 TO 3 WHERE table_line > 10.
WRITE / sy-subrc.
WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4\n6");
  });

  it("DELETE ADJACENT DUPLICATES COMPARING table_line, elementary rows", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH EMPTY KEY.
tab = VALUE #( ( 1 ) ( 1 ) ( 2 ) ( 3 ) ( 3 ) ( 3 ) ).
DELETE ADJACENT DUPLICATES FROM tab COMPARING table_line.
WRITE / sy-subrc.
LOOP AT tab INTO DATA(row).
  WRITE / row.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n1\n2\n3");
  });

  it("DELETE ADJACENT DUPLICATES COMPARING table_line, nothing deleted", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF string WITH EMPTY KEY.
tab = VALUE #( ( |a| ) ( |b| ) ( |a| ) ).
DELETE ADJACENT DUPLICATES FROM tab COMPARING table_line.
WRITE / sy-subrc.
WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4\n3");
  });

  it("DELETE ADJACENT DUPLICATES COMPARING table_line, structured rows compare the whole row", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         key TYPE i,
         val TYPE i,
       END OF ty_row.
DATA tab TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
tab = VALUE #( ( key = 1 val = 1 ) ( key = 1 val = 1 ) ( key = 1 val = 2 ) ).
DELETE ADJACENT DUPLICATES FROM tab COMPARING table_line.
WRITE / sy-subrc.
WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n2");
  });

});
