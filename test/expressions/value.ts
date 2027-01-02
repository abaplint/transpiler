import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";
import {tabl_t100xml} from "../_data";

let abap: ABAP;

async function run(contents: string, skipVersionCheck = false) {
  return runFiles(abap, [{filename: "zfoobar_value.prog.abap", contents}], {skipVersionCheck});
}

describe("Running expressions - VALUE", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("basic, single field", async () => {
    const code = `
TYPES: BEGIN OF ty,
         bar TYPE i,
       END OF ty.
DATA val TYPE ty.
val = VALUE #( bar = 2 ).
WRITE val-bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("basic, two fields", async () => {
    const code = `
TYPES: BEGIN OF ty,
         bar TYPE i,
         baz TYPE i,
       END OF ty.
DATA val TYPE ty.
val = VALUE #( bar = 2 baz = 3 ).
WRITE val-bar.
WRITE val-baz.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("23");
  });

  it("basic, table rows", async () => {
    const code = `
TYPES: BEGIN OF ty,
         foo TYPE i,
       END OF ty.
TYPES tty TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA tab TYPE tty.
tab = VALUE #( ( foo = 1 ) ( foo = 2) ).
WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("table rows, sorted", async () => {
    const code = `
TYPES: BEGIN OF ty,
         foo TYPE i,
       END OF ty.
TYPES tty TYPE SORTED TABLE OF ty WITH UNIQUE KEY foo.
DATA tab TYPE tty.
DATA row LIKE LINE OF tab.
tab = VALUE #( ( foo = 2 ) ( foo = 1 ) ).
LOOP AT tab INTO row.
  WRITE / row-foo.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2");
  });

  it("LINES OF method call, inline DATA", async () => {
    const code = `
TYPES ty_tt TYPE STANDARD TABLE OF i WITH DEFAULT KEY.

CLASS lcl_foo DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS method RETURNING VALUE(rt) TYPE ty_tt.
ENDCLASS.

CLASS lcl_foo IMPLEMENTATION.
  METHOD method.
    rt = VALUE #( ( 1 ) ( 2 ) ).
  ENDMETHOD.
ENDCLASS.

FORM run.
  DATA(tab) = VALUE ty_tt( ( LINES OF lcl_foo=>method( ) ) ).
  LOOP AT tab INTO DATA(row).
    WRITE / row.
  ENDLOOP.
ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2");
  });

  it("LINES OF mixed with rows, FROM TO", async () => {
    const code = `
TYPES ty_tt TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
FORM run.
  DATA(src) = VALUE ty_tt( ( 1 ) ( 2 ) ( 3 ) ( 4 ) ).
  DATA(tab) = VALUE ty_tt( ( 0 ) ( LINES OF src FROM 2 TO 3 ) ( 9 ) ).
  LOOP AT tab INTO DATA(row).
    WRITE / row.
  ENDLOOP.
ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n2\n3\n9");
  });

  it("table rows, hashed", async () => {
    const code = `
TYPES: BEGIN OF ty,
         foo TYPE i,
       END OF ty.
TYPES tty TYPE HASHED TABLE OF ty WITH UNIQUE KEY foo.
DATA tab TYPE tty.
DATA row LIKE LINE OF tab.
tab = VALUE #( ( foo = 2 ) ( foo = 1 ) ).
WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("table rows, hashed, no named type", async () => {
    const code = `
TYPES: BEGIN OF ty,
         foo TYPE i,
       END OF ty.
DATA tab TYPE HASHED TABLE OF ty WITH UNIQUE KEY foo.
DATA row LIKE LINE OF tab.
tab = VALUE #( ( foo = 2 ) ( foo = 1 ) ).
WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("row defaults kind of thing", async () => {
    const code = `
DATA tab TYPE RANGE OF i.
tab = VALUE #( sign   = 'I'
               option = 'EQ'
               ( low = 1 )
               ( low = 2 )
               ( low = 3 ) ).
WRITE / lines( tab ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3");
  });

  it("VALUE DDIC table typed", async () => {
    const code = `
FORM foo.
  DATA(foo) = VALUE t100( ).
ENDFORM.`;
    const js = await runFiles(abap, [
      {filename: "zfoobar_value.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}], {skipDatabaseSetup: true});
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE referring class type", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES tty TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA sdf TYPE lcl=>tty.
  sdf = VALUE lcl=>tty( ( 1 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE referring interface type", async () => {
    const code = `
INTERFACE lif.
  TYPES tty TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
ENDINTERFACE.

START-OF-SELECTION.
  DATA sdf TYPE lif=>tty.
  sdf = VALUE lif=>tty( ( 1 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE empty", async () => {
    const code = `
    DATA val TYPE i.
    val = VALUE #( ).
    WRITE / val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0");
  });

  it("VALUE BASE structure", async () => {
    const code = `
TYPES: BEGIN OF ty,
         foo TYPE i,
         bar TYPE i,
       END OF ty.
DATA val1 TYPE ty.
DATA val2 TYPE ty.
val2-foo = 1.
val1 = VALUE #( BASE val2 bar = 2 ).
WRITE / val1-foo.
WRITE / val1-bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2");
  });

  it("VALUE BASE table with FOR keeps base rows", async () => {
    const code = `
DATA base TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA extra TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE STANDARD TABLE OF i WITH EMPTY KEY.
INSERT 1 INTO TABLE base.
INSERT 2 INTO TABLE base.
INSERT 3 INTO TABLE extra.
result = VALUE #( BASE base FOR x IN extra ( x ) ).
WRITE / lines( result ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3");
  });

  it("VALUE BASE table with empty FOR keeps base rows", async () => {
    const code = `
DATA base TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA extra TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE STANDARD TABLE OF i WITH EMPTY KEY.
INSERT 1 INTO TABLE base.
INSERT 2 INTO TABLE base.
result = VALUE #( BASE base FOR x IN extra ( x ) ).
WRITE / lines( result ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("VALUE nested structure", async () => {
    const code = `
TYPES: BEGIN OF ty,
         BEGIN OF body,
           foo TYPE i,
           bar TYPE i,
         END OF body,
       END OF ty.
DATA foo TYPE ty.
foo = VALUE #( body-foo = 1 body-bar = 2 ).
WRITE / foo-body-foo.
WRITE / foo-body-bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2");
  });

  it("VALUE FOR IN, field symbol", async () => {
    const code = `
TYPES: BEGIN OF ty,
         val TYPE string,
       END OF ty.
DATA input TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
DATA vals TYPE STANDARD TABLE OF string WITH EMPTY KEY.

INSERT VALUE #( val = 'hello' ) INTO TABLE input.
vals = VALUE #( FOR <input> IN input ( <input>-val ) ).
WRITE / lines( vals ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("VALUE FOR IN, variable", async () => {
    const code = `
TYPES: BEGIN OF ty,
         val TYPE string,
       END OF ty.
DATA input TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
DATA vals TYPE STANDARD TABLE OF string WITH EMPTY KEY.

INSERT VALUE #( val = 'hello' ) INTO TABLE input.
vals = VALUE #( FOR row IN input ( row-val ) ).
WRITE / lines( vals ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("VALUE FOR IN, LET", async () => {
    const code = `
FORM bar.
  TYPES tty TYPE RANGE OF i.
  DATA list TYPE STANDARD TABLE OF i WITH EMPTY KEY.
  INSERT 1 INTO TABLE list.
  DATA(foo) = VALUE tty( FOR row IN list
                                LET s = 'I' o = 'EQ'
                                IN ( low = row
                                    sign   = s
                                    option = o ) ).
  WRITE / lines( foo ).
ENDFORM.

START-OF-SELECTION.
  PERFORM bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("VALUE FOR IN, LET IN", async () => {
    const code = `
FORM bar.
  TYPES tty TYPE RANGE OF i.
  DATA list TYPE STANDARD TABLE OF i WITH EMPTY KEY.
  INSERT 1 INTO TABLE list.
  DATA(foo) = VALUE tty( FOR row IN list
                                LET s = 'I' o = 'EQ'
                                IN  sign   = s
                                    option = o
                                  ( low = row ) ).
  WRITE / lines( foo ).
ENDFORM.

START-OF-SELECTION.
  PERFORM bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("VALUE OPTIONAL, dont crash", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA row LIKE LINE OF tab.
row = VALUE #( tab[ 1 ] OPTIONAL ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE DEFAULT", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA row LIKE LINE OF tab.
row = VALUE #( tab[ 1 ] DEFAULT 2 ).
WRITE / row.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("VALUE DEFAULT, existing row wins over default", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE i,
         v TYPE i,
       END OF ty_row.
DATA lt TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA rv TYPE i.
lt = VALUE #( ( k = 1 v = 42 ) ).
rv = VALUE #( lt[ k = 1 ]-v DEFAULT 99 ).
WRITE / rv.
rv = VALUE #( lt[ k = 2 ]-v DEFAULT 99 ).
WRITE / rv.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("42\n99");
  });

  it("FOR WHERE", async () => {
    const code = `
FORM run.
  TYPES: BEGIN OF ty,
           number TYPE c LENGTH 10,
         END OF ty.
  TYPES tytt TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.

  DATA gt TYPE tytt.

  INSERT VALUE #( number = 2 ) INTO TABLE gt.
  INSERT VALUE #( number = 3 ) INTO TABLE gt.

  DATA(result) = VALUE tytt(
    FOR row IN gt WHERE ( number = 2 )
    ( CORRESPONDING #( row ) ) ).

  WRITE / lines( result ).

ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("FOR UNTIL", async () => {
    const code = `
TYPES tytab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA new_data TYPE tytab.
new_data = VALUE tytab( FOR i = 0 UNTIL i = 10 ( i ) ).
ASSERT lines( new_data ) = 10.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("FOR THEN UNTIL", async () => {
    const code = `
TYPES tytab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA new_data TYPE tytab.
new_data = VALUE tytab( FOR i = 0 THEN i + 2 UNTIL i = 10 ( i ) ).
ASSERT lines( new_data ) = 5.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE LET FOR UNTIL with table expressions", async () => {
    const code = `
TYPES integer_table TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA lt_matrix TYPE integer_table.
DATA result TYPE integer_table.
DATA index TYPE i VALUE 2.
DATA lv_columns TYPE i VALUE 3.
lt_matrix = VALUE #( ( 1 ) ( 2 ) ( 3 ) ( 4 ) ( 5 ) ( 6 ) ).
result = VALUE #( LET lv_start = ( index - 1 ) * lv_columns + 1 IN
                      FOR i = lv_start UNTIL i > lv_start + lv_columns - 1 ( lt_matrix[ i ] ) ).
ASSERT lines( result ) = 3.
ASSERT result[ 1 ] = 4.
ASSERT result[ 2 ] = 5.
ASSERT result[ 3 ] = 6.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE FOR LET IN", async () => {
    const code = `
FORM run.
  TYPES: BEGIN OF ty,
           letter TYPE c,
           number TYPE i,
         END OF ty.
  TYPES tty TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
  DATA legacy_data TYPE tty.

  INSERT VALUE #( ) INTO TABLE legacy_Data.

  DATA(new_data) = VALUE tty(
               FOR legacy IN legacy_data
               LET str = 'A'
               IN ( letter = str
                    number = legacy-number ) ).

  WRITE / lines( new_data ).

ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("VALUE FOR FOR LET IN", async () => {
    const code = `
FORM run.
  TYPES: BEGIN OF ty,
           letter TYPE c,
           number TYPE i,
         END OF ty.
  TYPES tty TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
  DATA legacy_data TYPE tty.

  INSERT VALUE #( ) INTO TABLE legacy_Data.

  DATA(new_data) = VALUE tty(
               FOR legacy IN legacy_data
               FOR i = 0 UNTIL i = 3
               LET str = 'A'
               IN ( letter = str
                    number = legacy-number ) ).

  WRITE / lines( new_data ).

ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3");
  });

  it("INDEX INTO", async () => {
    const code = `
FORM run.
  TYPES: BEGIN OF ty,
           letter TYPE c,
           number TYPE i,
         END OF ty.
  TYPES tty TYPE STANDARD TABLE OF ty WITH EMPTY KEY.
  DATA legacy_data TYPE tty.

  INSERT VALUE #( ) INTO TABLE legacy_data.
  INSERT VALUE #( ) INTO TABLE legacy_data.

  DATA(new_data) = VALUE tty( FOR legacy IN legacy_data INDEX INTO i ( number = i ) ).

  LOOP AT new_data INTO DATA(neww).
    WRITE / neww-number.
  ENDLOOP.
ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2");
  });

  it("INDEX INTO, WHERE", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i WHERE ( v > 1 ) ( i ) ).
ASSERT result = VALUE ty_numbers( ( 2 ) ( 3 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, LET", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i LET x = i IN ( x ) ).
ASSERT result = VALUE ty_numbers( ( 1 ) ( 2 ) ( 3 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, LET and WHERE", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i WHERE ( v > 1 ) LET x = i IN ( x ) ).
ASSERT result = VALUE ty_numbers( ( 2 ) ( 3 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, nested FOR", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = VALUE #( FOR outer IN rows INDEX INTO i WHERE ( v > 1 )
  FOR inner IN rows INDEX INTO j WHERE ( k = 'B' ) ( i * 10 + j ) ).
ASSERT result = VALUE ty_numbers( ( 21 ) ( 23 ) ( 31 ) ( 33 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, nested FOR with UNTIL", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i WHERE ( v > 1 )
  FOR p = 1 UNTIL p > i ( i * 10 + p ) ).
ASSERT result = VALUE ty_numbers( ( 21 ) ( 22 ) ( 31 ) ( 32 ) ( 33 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, field symbol", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = VALUE #( FOR <row> IN rows INDEX INTO i WHERE ( k = 'B' ) ( i ) ).
ASSERT result = VALUE ty_numbers( ( 1 ) ( 3 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, sorted table", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE SORTED TABLE OF ty_row WITH NON-UNIQUE KEY k.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i WHERE ( k = 'B' ) ( i ) ).
ASSERT result = VALUE ty_numbers( ( 2 ) ( 3 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, hashed table", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE HASHED TABLE OF ty_row WITH UNIQUE KEY v.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i ( i ) ).
ASSERT result = VALUE ty_numbers( ( 0 ) ( 0 ) ( 0 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, USING KEY, sorted key", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY
  WITH NON-UNIQUE SORTED KEY sk COMPONENTS k
  WITH UNIQUE HASHED KEY hk COMPONENTS v.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'C' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i USING KEY sk ( i * 10 + row-v ) ).
ASSERT result = VALUE ty_numbers( ( 12 ) ( 21 ) ( 33 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, USING KEY, sorted key and WHERE", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY
  WITH NON-UNIQUE SORTED KEY sk COMPONENTS k
  WITH UNIQUE HASHED KEY hk COMPONENTS v.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'C' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i USING KEY sk WHERE ( k >= 'B' ) ( i * 10 + row-v ) ).
ASSERT result = VALUE ty_numbers( ( 21 ) ( 33 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, USING KEY, hashed key", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY
  WITH NON-UNIQUE SORTED KEY sk COMPONENTS k
  WITH UNIQUE HASHED KEY hk COMPONENTS v.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i USING KEY hk WHERE ( v = 2 ) ( i * 10 + row-v ) ).
ASSERT result = VALUE ty_numbers( ( 2 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, USING KEY, name in a variable", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY
  WITH NON-UNIQUE SORTED KEY sk COMPONENTS k
  WITH UNIQUE HASHED KEY hk COMPONENTS v.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
DATA name TYPE string.
name = 'SK'.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'C' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i USING KEY (name) ( i * 10 + row-v ) ).
ASSERT result = VALUE ty_numbers( ( 12 ) ( 21 ) ( 33 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, USING KEY, name in a literal", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY
  WITH NON-UNIQUE SORTED KEY sk COMPONENTS k
  WITH UNIQUE HASHED KEY hk COMPONENTS v.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'C' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i USING KEY ('PRIMARY_KEY') ( i * 10 + row-v ) ).
ASSERT result = VALUE ty_numbers( ( 11 ) ( 22 ) ( 33 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("FOR USING KEY without INDEX INTO", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY
  WITH NON-UNIQUE SORTED KEY sk COMPONENTS k
  WITH UNIQUE HASHED KEY hk COMPONENTS v.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'C' v = 3 ) ).
result = VALUE #( FOR row IN rows USING KEY sk ( row-v ) ).
ASSERT result = VALUE ty_numbers( ( 2 ) ( 1 ) ( 3 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE FOR assigns derived decfloat34 fields", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty_source,
             count TYPE i,
           END OF ty_source,
           BEGIN OF ty_result,
             count      TYPE i,
             percentage TYPE decfloat34,
             rounded    TYPE p LENGTH 8 DECIMALS 2,
           END OF ty_result.
    TYPES ty_sources TYPE STANDARD TABLE OF ty_source WITH EMPTY KEY.
    TYPES ty_results TYPE STANDARD TABLE OF ty_result WITH EMPTY KEY.
    CLASS-METHODS build RETURNING VALUE(result) TYPE ty_results.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD build.
    DATA sources TYPE ty_sources.
    sources = VALUE #( ( count = 1 ) ( count = 2 ) ).
    result = VALUE #(
      FOR source IN sources
      ( count = source-count
        percentage = CONV decfloat34( source-count * 100 / 3 )
        rounded = CONV decfloat34( source-count * 100 / 3 ) ) ).
  ENDMETHOD.
ENDCLASS.
START-OF-SELECTION.
DATA results TYPE lcl=>ty_results.
DATA row TYPE lcl=>ty_result.
results = lcl=>build( ).
LOOP AT results INTO row.
  WRITE / row-percentage.
  WRITE / row-rounded.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("33,333333333333336\n33,33\n66,66666666666667\n66,67");
  });

  it("VALUE #( ) of a sorted table type handed straight to a method is sorted", async () => {
    const code = `
TYPES: BEGIN OF ty, a TYPE i, END OF ty.
TYPES ty_sorted TYPE SORTED TABLE OF ty WITH NON-UNIQUE KEY a.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS show IMPORTING it TYPE ty_sorted.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD show.
    DATA r TYPE ty.
    LOOP AT it INTO r.
      WRITE / r-a.
    ENDLOOP.
    READ TABLE it WITH TABLE KEY a = 5 TRANSPORTING NO FIELDS.
    WRITE / sy-subrc.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>show( VALUE ty_sorted( ( a = 5 ) ( a = 4 ) ( a = 3 ) ( a = 2 ) ( a = 1 ) ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2\n3\n4\n5\n0");
  });

  it("VALUE #( ) of a sorted table, non-unique key, a duplicate goes in front", async () => {
    const code = `
TYPES: BEGIN OF ty, a TYPE i, b TYPE i, END OF ty.
DATA s TYPE SORTED TABLE OF ty WITH NON-UNIQUE KEY a.
DATA r TYPE ty.
s = VALUE #( ( a = 1 b = 1 ) ( a = 1 b = 2 ) ( a = 2 b = 3 ) ).
LOOP AT s INTO r.
  WRITE / |{ r-a }/{ r-b }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1/2\n1/1\n2/3");
  });
  it("VALUE #( ) of a sorted table, non-unique key, three duplicates, each goes in front", async () => {
    const code = `
TYPES: BEGIN OF ty, a TYPE i, b TYPE i, END OF ty.
DATA s TYPE SORTED TABLE OF ty WITH NON-UNIQUE KEY a.
DATA r TYPE ty.
s = VALUE #( ( a = 1 b = 1 ) ( a = 1 b = 2 ) ( a = 1 b = 3 ) ).
LOOP AT s INTO r.
  WRITE / |{ r-a }/{ r-b }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1/3\n1/2\n1/1");
  });


  it("VALUE, LET without FOR, rows", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         name TYPE string,
         qty  TYPE i,
       END OF ty_row.
TYPES ty_t_row TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA lt TYPE ty_t_row.
DATA ls TYPE ty_row.
lt = VALUE #( LET s = \`x\` IN ( name = s qty = 1 ) ( name = \`y\` qty = 2 ) ( name = s qty = 3 ) ).
LOOP AT lt INTO ls.
  WRITE / |{ ls-name }{ ls-qty }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("x1\ny2\nx3");
  });

  it("VALUE, LET without FOR, structure", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         name TYPE string,
         qty  TYPE i,
       END OF ty_row.
DATA ls TYPE ty_row.
ls = VALUE #( LET s = \`x\` n = 2 IN name = s qty = n ).
WRITE / |{ ls-name }{ ls-qty }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("x2");
  });

  it("VALUE, LET without FOR, shared prefix", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         name TYPE string,
         qty  TYPE i,
       END OF ty_row.
TYPES ty_t_row TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA lt TYPE ty_t_row.
DATA ls TYPE ty_row.
lt = VALUE #( LET s = \`x\` IN name = s ( qty = 1 ) ( qty = 2 ) ).
LOOP AT lt INTO ls.
  WRITE / |{ ls-name }{ ls-qty }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("x1\nx2");
  });

  it("VALUE, LET without FOR, the binding does not leak into the next statement", async () => {
    const code = `
TYPES ty_t TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA lt TYPE ty_t.
DATA lv TYPE i.
lt = VALUE #( LET s = 1 IN ( s ) ).
lt = VALUE #( LET s = 2 IN BASE lt ( s ) ).
LOOP AT lt INTO lv.
  WRITE / lv.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2");
  });

  it("VALUE, FOR GROUPS, field symbol member, WITHOUT MEMBERS, range rows", async () => {
    const code = `
TYPES: BEGIN OF ty_upload,
         category TYPE c LENGTH 4,
         amount   TYPE i,
       END OF ty_upload.
TYPES ty_uploads TYPE STANDARD TABLE OF ty_upload WITH EMPTY KEY.
TYPES ty_range TYPE RANGE OF ty_upload-category.
DATA lt_upload TYPE ty_uploads.
DATA lt_unique TYPE ty_range.
DATA ls_unique LIKE LINE OF lt_unique.
lt_upload = VALUE #(
  ( category = 'AAAA' amount = 1 )
  ( category = 'BBBB' amount = 2 )
  ( category = 'AAAA' amount = 3 )
  ( category = 'CCCC' amount = 4 )
  ( category = 'BBBB' amount = 5 ) ).
lt_unique = VALUE #(
  FOR GROUPS category OF <ls_line> IN lt_upload
  GROUP BY <ls_line>-category WITHOUT MEMBERS ( sign = 'I' option = 'EQ' low = category ) ).
WRITE / lines( lt_unique ).
LOOP AT lt_unique INTO ls_unique.
  WRITE / |{ ls_unique-sign }{ ls_unique-option }{ ls_unique-low }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3\nIEQAAAA\nIEQBBBB\nIEQCCCC");
  });

  it("VALUE, FOR GROUPS, field symbol member, used inside a method", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty_row,
             key   TYPE c LENGTH 2,
             value TYPE i,
           END OF ty_row.
    TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
    TYPES ty_keys TYPE STANDARD TABLE OF ty_row-key WITH EMPTY KEY.
    CLASS-METHODS run
      IMPORTING it_rows        TYPE ty_rows
      RETURNING VALUE(rt_keys) TYPE ty_keys.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    rt_keys = VALUE #(
      FOR GROUPS grp OF <ls_row> IN it_rows
      GROUP BY <ls_row>-key WITHOUT MEMBERS ( grp ) ).
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lv_key TYPE c LENGTH 2.
  LOOP AT lcl=>run( VALUE #( ( key = 'XY' value = 1 ) ( key = 'AB' value = 2 ) ( key = 'XY' value = 3 ) ) ) INTO lv_key.
    WRITE / lv_key.
  ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("XY\nAB");
  });

  it("VALUE, FOR GROUPS, field member, with members", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         id TYPE i,
       END OF ty_row.
DATA lt_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA lt_ids TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA lv_id TYPE i.
lt_rows = VALUE #( ( id = 3 ) ( id = 1 ) ( id = 3 ) ( id = 2 ) ( id = 1 ) ).
lt_ids = VALUE #( FOR GROUPS grp OF row IN lt_rows GROUP BY row-id ( grp ) ).
LOOP AT lt_ids INTO lv_id.
  WRITE / lv_id.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3\n1\n2");
  });

  it("VALUE, FOR GROUPS, ASCENDING and DESCENDING", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         id TYPE i,
       END OF ty_row.
DATA lt_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA lt_ids TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA lv_id TYPE i.
lt_rows = VALUE #( ( id = 3 ) ( id = 1 ) ( id = 3 ) ( id = 2 ) ( id = 1 ) ).
lt_ids = VALUE #( FOR GROUPS grp OF <row> IN lt_rows GROUP BY <row>-id ASCENDING WITHOUT MEMBERS ( grp ) ).
LOOP AT lt_ids INTO lv_id.
  WRITE / lv_id.
ENDLOOP.
lt_ids = VALUE #( FOR GROUPS grp OF <row> IN lt_rows GROUP BY <row>-id DESCENDING ( grp ) ).
LOOP AT lt_ids INTO lv_id.
  WRITE / lv_id.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2\n3\n3\n2\n1");
  });

  it("VALUE, FOR GROUPS, group key used in a structure row", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         name  TYPE string,
         value TYPE i,
       END OF ty_row.
TYPES: BEGIN OF ty_out,
         name TYPE string,
         flag TYPE c LENGTH 1,
       END OF ty_out.
DATA lt_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA lt_out TYPE STANDARD TABLE OF ty_out WITH EMPTY KEY.
DATA ls_out TYPE ty_out.
lt_rows = VALUE #( ( name = \`foo\` value = 1 ) ( name = \`bar\` value = 2 ) ( name = \`foo\` value = 3 ) ).
lt_out = VALUE #( FOR GROUPS g OF <r> IN lt_rows GROUP BY <r>-name WITHOUT MEMBERS ( name = g flag = 'X' ) ).
LOOP AT lt_out INTO ls_out.
  WRITE / |{ ls_out-name }{ ls_out-flag }|.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("fooX\nbarX");
  });

  it("VALUE, FOR GROUPS, WHERE", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA ks TYPE STANDARD TABLE OF ty_row-k WITH EMPTY KEY.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
ks = VALUE #( FOR GROUPS g OF r IN rows WHERE ( v > 1 ) GROUP BY r-k ( g ) ).
ASSERT concat_lines_of( ks ) = 'AB'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR GROUPS, WHERE without hit", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA ks TYPE STANDARD TABLE OF ty_row-k WITH EMPTY KEY.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
ks = VALUE #( FOR GROUPS g OF r IN rows WHERE ( v > 9 ) GROUP BY r-k ( g ) ).
ASSERT lines( ks ) = 0.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR GROUPS, WHERE, field symbol member", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA ks TYPE STANDARD TABLE OF ty_row-k WITH EMPTY KEY.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
ks = VALUE #( FOR GROUPS g OF <r> IN rows WHERE ( v > 1 ) GROUP BY <r>-k ( g ) ).
ASSERT concat_lines_of( ks ) = 'AB'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR GROUPS, FROM", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA ks TYPE STANDARD TABLE OF ty_row-k WITH EMPTY KEY.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
ks = VALUE #( FOR GROUPS g OF r IN rows FROM 2 GROUP BY r-k ( g ) ).
ASSERT concat_lines_of( ks ) = 'AB'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR GROUPS, TO", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA ks TYPE STANDARD TABLE OF ty_row-k WITH EMPTY KEY.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
ks = VALUE #( FOR GROUPS g OF r IN rows TO 1 GROUP BY r-k ( g ) ).
ASSERT concat_lines_of( ks ) = 'B'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR GROUPS, FROM, TO and WHERE", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA ks TYPE STANDARD TABLE OF ty_row-k WITH EMPTY KEY.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
ks = VALUE #( FOR GROUPS g OF r IN rows FROM 2 TO 3 WHERE ( k = 'B' ) GROUP BY r-k ( g ) ).
ASSERT concat_lines_of( ks ) = 'B'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR GROUPS, USING KEY", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY
  WITH NON-UNIQUE SORTED KEY sk COMPONENTS k.
DATA ks TYPE STANDARD TABLE OF ty_row-k WITH EMPTY KEY.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
ks = VALUE #( FOR GROUPS g OF r IN rows USING KEY sk GROUP BY r-k ( g ) ).
ASSERT concat_lines_of( ks ) = 'AB'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR GROUPS, WHERE with an instance attribute", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS run.
  PRIVATE SECTION.
    DATA n TYPE i VALUE 1.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD run.
    TYPES: BEGIN OF ty_row,
             k TYPE c LENGTH 1,
             v TYPE i,
           END OF ty_row.
    DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
    DATA ks TYPE STANDARD TABLE OF ty_row-k WITH EMPTY KEY.
    rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
    ks = VALUE #( FOR GROUPS g OF r IN rows WHERE ( v > n ) GROUP BY r-k ( g ) ).
    ASSERT concat_lines_of( ks ) = 'AB'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lo->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, nested VALUE # for structure component in table row", async () => {
    const code = `
TYPES: BEGIN OF ty_inner,
         value TYPE i,
       END OF ty_inner.
TYPES: BEGIN OF ty_row,
         c1 TYPE ty_inner,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.
DATA lt_rows TYPE ty_rows.
DATA ls_row TYPE ty_row.

lt_rows = VALUE #( ( c1 = VALUE #( value = 1 ) ) ).
LOOP AT lt_rows INTO ls_row.
  WRITE / ls_row-c1-value.
ENDLOOP.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("FOR USING KEY, alias of the primary key", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE SORTED TABLE OF ty_row WITH NON-UNIQUE KEY primary_key ALIAS pk COMPONENTS k.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'C' v = 3 ) ).
result = VALUE #( FOR row IN rows USING KEY pk ( row-v ) ).
ASSERT result = VALUE ty_numbers( ( 2 ) ( 1 ) ( 3 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, USING KEY, alias of the primary key of a hashed table", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE HASHED TABLE OF ty_row WITH UNIQUE KEY primary_key ALIAS pk COMPONENTS k.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'C' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i USING KEY pk ( i * 10 + row-v ) ).
ASSERT result = VALUE ty_numbers( ( 1 ) ( 2 ) ( 3 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("FOR USING KEY, alias of the primary key in a variable", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE SORTED TABLE OF ty_row WITH NON-UNIQUE KEY primary_key ALIAS pk COMPONENTS k.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'C' v = 3 ) ).
DATA name TYPE string.
name = 'PK'.
result = VALUE #( FOR row IN rows USING KEY (name) ( row-v ) ).
ASSERT result = VALUE ty_numbers( ( 2 ) ( 1 ) ( 3 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, USING KEY, alias of a secondary key", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY
  WITH NON-UNIQUE SORTED KEY sk ALIAS other COMPONENTS k.
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA result TYPE ty_numbers.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'C' v = 3 ) ).
result = VALUE #( FOR row IN rows INDEX INTO i USING KEY other ( i * 10 + row-v ) ).
ASSERT result = VALUE ty_numbers( ( 12 ) ( 21 ) ( 33 ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });


  it("VALUE, FOR IN GROUP, simple and structured key", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
TYPES ty_ints TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA rows TYPE ty_rows.
DATA ints TYPE ty_ints.
DATA result TYPE string.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
LOOP AT rows INTO DATA(row) GROUP BY row-k INTO DATA(key).
  ints = VALUE #( FOR member IN GROUP key ( member-v ) ).
  result = result && |{ key }{ lines( ints ) },|.
ENDLOOP.
ASSERT result = |B2,A1,|.
CLEAR result.
LOOP AT rows INTO row GROUP BY ( k = row-k size = GROUP SIZE ) INTO DATA(group).
  ints = VALUE #( FOR member IN GROUP group ( member-v ) ).
  ASSERT lines( ints ) = group-size.
  result = result && |{ group-k }:|.
  LOOP AT ints INTO DATA(int).
    result = result && |{ int },|.
  ENDLOOP.
ENDLOOP.
ASSERT result = |B:1,3,A:2,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR IN GROUP, INDEX INTO, WHERE and LET", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
TYPES ty_ints TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA rows TYPE ty_rows.
DATA ints TYPE ty_ints.
DATA result TYPE string.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
LOOP AT rows INTO DATA(row) GROUP BY row-k INTO DATA(group).
  ints = VALUE #( FOR member IN GROUP group INDEX INTO idx WHERE ( v >= 2 )
    LET size = lines( VALUE ty_rows( FOR r IN rows ( r ) ) ) IN ( idx * 10 + size ) ).
  LOOP AT ints INTO DATA(int).
    result = result && |{ int },|.
  ENDLOOP.
ENDLOOP.
ASSERT result = |33,23,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR IN GROUP, group REFERENCE INTO", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
TYPES ty_ints TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA rows TYPE ty_rows.
DATA ints TYPE ty_ints.
DATA result TYPE string.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
LOOP AT rows REFERENCE INTO DATA(row) GROUP BY row->k REFERENCE INTO DATA(group).
  ints = VALUE #( FOR member IN GROUP group ( member-v ) ).
  LOOP AT ints INTO DATA(int).
    result = result && |{ int },|.
  ENDLOOP.
ENDLOOP.
ASSERT result = |1,3,2,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR IN GROUP, group loop without group target", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
TYPES ty_ints TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA rows TYPE ty_rows.
DATA ints TYPE ty_ints.
DATA result TYPE string.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
LOOP AT rows INTO DATA(row) GROUP BY row-k.
  ints = VALUE #( FOR member IN GROUP row ( member-v ) ).
  LOOP AT ints INTO DATA(int).
    result = result && |{ int },|.
  ENDLOOP.
ENDLOOP.
ASSERT result = |1,3,2,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR IN GROUP, nested group loops", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA rows TYPE ty_rows.
DATA result TYPE string.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
LOOP AT rows INTO DATA(row) GROUP BY row-k INTO DATA(outer).
  LOOP AT GROUP outer INTO DATA(member) GROUP BY member-v INTO DATA(inner).
    result = result && |{ lines( VALUE ty_rows( FOR o IN GROUP outer ( o ) ) ) }|
      && |{ lines( VALUE ty_rows( FOR i IN GROUP inner ( i ) ) ) },|.
  ENDLOOP.
  result = result && |{ lines( VALUE ty_rows( FOR p IN GROUP outer ( p ) ) ) };|.
ENDLOOP.
ASSERT result = |21,21,2;11,1;|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR IN GROUP together with FOR IN itab", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
TYPES ty_ints TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA rows TYPE ty_rows.
DATA ints TYPE ty_ints.
DATA result TYPE string.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
ints = VALUE #( ( 10 ) ( 20 ) ).
LOOP AT rows INTO DATA(row) GROUP BY row-k INTO DATA(group).
  LOOP AT VALUE ty_ints( FOR a IN ints FOR b IN ints FOR member IN GROUP group ( a + b + member-v ) ) INTO DATA(sum).
    result = result && |{ sum },|.
  ENDLOOP.
ENDLOOP.
ASSERT result = |21,23,31,33,31,33,41,43,22,32,32,42,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR IN GROUP of FOR GROUPS, in the row", async () => {
    const code = `
TYPES ty_numbers TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA numbers TYPE ty_numbers.
numbers = VALUE #( ( 1 ) ( 1 ) ( 2 ) ).
DATA(sizes) = VALUE ty_numbers( FOR GROUPS g OF r IN numbers GROUP BY r
  ( lines( VALUE ty_numbers( FOR m IN GROUP g ( m ) ) ) ) ).
ASSERT lines( sizes ) = 2.
ASSERT sizes[ 1 ] = 2.
ASSERT sizes[ 2 ] = 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE, FOR IN GROUP of FOR GROUPS, in the same FOR chain", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
TYPES ty_ints TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA rows TYPE ty_rows.
DATA ints TYPE ty_ints.
DATA result TYPE string.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
ints = VALUE #( FOR GROUPS g OF <r> IN rows GROUP BY <r>-k ASCENDING
  FOR <m> IN GROUP g INDEX INTO idx ( idx ) ).
LOOP AT ints INTO DATA(int).
  result = result && |{ int },|.
ENDLOOP.
ASSERT result = |2,1,3,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

});
