import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string, skipVersionCheck = false) {
  return runFiles(abap, [{filename: "zfoobar_reduce.prog.abap", contents}], {skipVersionCheck});
}

describe("Running expressions - REDUCE", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("basic, nothing found", async () => {
    const code = `
TYPES: BEGIN OF ty,
         type TYPE c LENGTH 1,
         val  TYPE string,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lv_count TYPE i.

lv_count = REDUCE i( INIT x = 0 FOR wa IN tab WHERE ( type = 'E' ) NEXT x = x + 1 ).
WRITE / lv_count.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0");
  });

  it("basic, one row matched", async () => {
    const code = `
TYPES: BEGIN OF ty,
         type TYPE c LENGTH 1,
         val  TYPE string,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lv_count TYPE i.

INSERT VALUE #( type = 'E' ) INTO TABLE tab.

lv_count = REDUCE i( INIT x = 0 FOR wa IN tab WHERE ( type = 'E' ) NEXT x = x + 1 ).
WRITE / lv_count.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("basic, two rows matched", async () => {
    const code = `
TYPES: BEGIN OF ty,
         type TYPE c LENGTH 1,
         val  TYPE string,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lv_count TYPE i.

INSERT VALUE #( type = 'E' val = 'Test' ) INTO TABLE tab.
INSERT VALUE #( type = 'E' val = 'Test2' ) INTO TABLE tab.

lv_count = REDUCE i( INIT x = 0 FOR wa IN tab WHERE ( type = 'E' ) NEXT x = x + 1 ).
WRITE / lv_count.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("basic, mix", async () => {
    const code = `
TYPES: BEGIN OF ty,
         type TYPE c LENGTH 1,
         val  TYPE string,
       END OF ty.
DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lv_count TYPE i.

INSERT VALUE #( type = 'E' val = 'Test' ) INTO TABLE tab.
INSERT VALUE #( type = 'I' val = 'Test2' ) INTO TABLE tab.

lv_count = REDUCE i( INIT x = 0 FOR wa IN tab WHERE ( type = 'E' ) NEXT x = x + 1 ).
WRITE / lv_count.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("with field symbol in FOR", async () => {
    const code = `
FORM run.
  TYPES: BEGIN OF ty,
           count TYPE i,
         END OF ty.
  DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
  INSERT VALUE #( count = 1 ) INTO TABLE tab.
  INSERT VALUE #( count = 2 ) INTO TABLE tab.
  DATA(lv_count) = REDUCE #( INIT val = 0 FOR <wa> IN tab NEXT val = val + <wa>-count ).
  WRITE / lv_count.
ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3");
  });

  it("with FILTER source", async () => {
    const code = `
FORM run.
  TYPES: BEGIN OF ty,
           count TYPE i,
         END OF ty.
  DATA tab TYPE SORTED TABLE OF ty WITH NON-UNIQUE KEY count.
  INSERT VALUE #( count = 1 ) INTO TABLE tab.
  INSERT VALUE #( count = 2 ) INTO TABLE tab.
  DATA(lv_count) = REDUCE #( INIT val = 0 FOR <wa> IN FILTER #( tab WHERE count < 5 ) NEXT val = val + <wa>-count ).
  WRITE / lv_count.
ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3");
  });

  it("divided by lines()", async () => {
    const code = `
TYPES ty_ints TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA it TYPE ty_ints.
DATA rv TYPE i.
APPEND 10 TO it.
APPEND 20 TO it.
APPEND 30 TO it.
rv = REDUCE i( INIT s = 0 FOR x IN it NEXT s = s + x ) / lines( it ).
WRITE / rv.`;
    const js = await run(code);
    expect(js).to.not.contain("this.lines");
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("20");
  });

  it("index based FOR with WHILE", async () => {
    const code = `
DATA rv TYPE string.
DATA iv_times TYPE i.
iv_times = 3.
rv = REDUCE string( INIT text = \`\`
                    FOR i = 1 WHILE i <= iv_times
                    NEXT text = COND #( WHEN i = 1 THEN \`x\` ELSE |{ text }-x| ) ).
WRITE / rv.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("x-x-x");
  });

  it("index based FOR with UNTIL", async () => {
    const code = `
DATA sum TYPE i.
sum = REDUCE i( INIT s = 0 FOR j = 1 UNTIL j > 5 NEXT s = s + j ).
WRITE / sum.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("15");
  });

  it("index based FOR with THEN step", async () => {
    const code = `
DATA sum TYPE i.
sum = REDUCE i( INIT s = 0 FOR k = 0 THEN k + 2 WHILE k <= 6 NEXT s = s + k ).
WRITE / sum.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("12");
  });

  it("assigns INIT and returns the first INIT field", async () => {
    const code = `
TYPES ints TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA input TYPE ints.
DATA result TYPE i.
input = VALUE ints( ( 2 ) ( 3 ) ).
result = REDUCE i( INIT sum = 10 count = 40
                         FOR value IN input
                         NEXT sum = sum + value count = count + 1 ).
WRITE / result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("15");
  });

  it("outer LET", async () => {
    const code = `
TYPES ints TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA input TYPE ints.
DATA result TYPE i.
input = VALUE ints( ( 2 ) ).
result = REDUCE i( LET base = 5 IN
                         INIT sum = base
                         FOR value IN input
                         NEXT sum = sum + value ).
WRITE / result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("7");
  });

  it("multiple nested FOR clauses", async () => {
    const code = `
TYPES ints TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA input TYPE ints.
DATA result TYPE i.
input = VALUE ints( ( 1 ) ( 2 ) ).
result = REDUCE i( INIT sum = 0
                         FOR left IN input
                         FOR right IN input
                         NEXT sum += left * right ).
WRITE / result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("9");
  });

  it("table iteration FROM and TO", async () => {
    const code = `
TYPES ints TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA input TYPE ints.
DATA result TYPE i.
input = VALUE ints( ( 1 ) ( 2 ) ( 3 ) ( 4 ) ).
result = REDUCE i( INIT sum = 0
                         FOR value IN input FROM 2 TO 3
                         NEXT sum = sum + value ).
WRITE / result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("5");
  });

  it("FOR LET and INDEX INTO", async () => {
    const code = `
TYPES ints TYPE STANDARD TABLE OF i WITH EMPTY KEY.
DATA input TYPE ints.
DATA result TYPE i.
input = VALUE ints( ( 2 ) ( 3 ) ).
result = REDUCE i( INIT sum = 0
                         FOR value IN input INDEX INTO index
                           LET weighted = value * index IN
                         NEXT sum = sum + weighted ).
WRITE / result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("8");
  });

  it("INDEX INTO, WHERE", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT s = || FOR row IN rows INDEX INTO i WHERE ( v > 1 ) NEXT s = s && |{ i },| ).
ASSERT result = |2,3,|.`;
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
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT s = || FOR row IN rows INDEX INTO i WHERE ( v > 1 ) LET x = i IN NEXT s = s && |{ x },| ).
ASSERT result = |2,3,|.`;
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
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT s = || FOR outer IN rows INDEX INTO i WHERE ( v > 1 )
  FOR inner IN rows INDEX INTO j WHERE ( k = 'B' ) NEXT s = s && |{ i * 10 + j },| ).
ASSERT result = |21,23,31,33,|.`;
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
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT s = || FOR <row> IN rows INDEX INTO i WHERE ( k = 'B' ) NEXT s = s && |{ i },| ).
ASSERT result = |1,3,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, FROM", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT s = || FOR row IN rows INDEX INTO i FROM 2 NEXT s = s && |{ i },| ).
ASSERT result = |2,3,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("INDEX INTO, FROM, TO and WHERE", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT s = || FOR row IN rows INDEX INTO i FROM 2 TO 3 WHERE ( k = 'B' ) NEXT s = s && |{ i },| ).
ASSERT result = |3,|.`;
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
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT s = || FOR row IN rows INDEX INTO i WHERE ( k = 'B' ) NEXT s = s && |{ i },| ).
ASSERT result = |2,3,|.`;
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
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT s = || FOR row IN rows INDEX INTO i NEXT s = s && |{ i },| ).
ASSERT result = |0,0,0,|.`;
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
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT s = || FOR row IN rows INDEX INTO i USING KEY sk WHERE ( k = 'B' ) NEXT s = s && |{ i },| ).
ASSERT result = |2,3,|.`;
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
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT s = || FOR row IN rows INDEX INTO i USING KEY hk WHERE ( v = 2 ) NEXT s = s && |{ i },| ).
ASSERT result = |0,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("GROUPS iteration", async () => {
    const code = `
TYPES: BEGIN OF row_type,
         id TYPE i,
       END OF row_type.
DATA input TYPE STANDARD TABLE OF row_type WITH EMPTY KEY.
DATA result TYPE i.
input = VALUE #( ( id = 1 ) ( id = 1 ) ( id = 2 ) ).
result = REDUCE i( INIT sum = 0
                   FOR GROUPS group OF row IN input GROUP BY row-id
                   NEXT sum = sum + group ).
WRITE / result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3");
  });

  it("GROUPS iteration, field symbol member, WITHOUT MEMBERS", async () => {
    const code = `
TYPES: BEGIN OF row_type,
         id TYPE i,
       END OF row_type.
DATA input TYPE STANDARD TABLE OF row_type WITH EMPTY KEY.
DATA result TYPE i.
input = VALUE #( ( id = 5 ) ( id = 1 ) ( id = 5 ) ( id = 2 ) ).
result = REDUCE i( INIT sum = 0
                   FOR GROUPS group OF <row> IN input GROUP BY <row>-id WITHOUT MEMBERS
                   NEXT sum = sum + group ).
WRITE / result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("8");
  });

  it("GROUPS iteration, ASCENDING AS TEXT and DESCENDING AS TEXT", async () => {
    const code = `
TYPES: BEGIN OF row_type,
         k TYPE c LENGTH 3,
         s TYPE string,
       END OF row_type.
DATA input TYPE STANDARD TABLE OF row_type WITH EMPTY KEY.
DATA result TYPE string.
input = VALUE #( ( k = 'b' s = |x| ) ( k = 'B' s = |y| ) ( k = 'a' s = |Y| )
  ( k = 'ä' s = |x| ) ( k = 'A' s = |x| ) ( k = 'a' s = |y| ) ).
result = REDUCE string( INIT x = ||
                        FOR GROUPS g OF w IN input GROUP BY w-k ASCENDING AS TEXT
                        NEXT x = x && g && |,| ).
ASSERT result = |a,A,ä,b,B,|.
result = REDUCE string( INIT x = ||
                        FOR GROUPS h OF v IN input GROUP BY v-s DESCENDING AS TEXT
                        NEXT x = x && h && |,| ).
ASSERT result = |Y,y,x,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("GROUPS iteration, WHERE", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA result TYPE string.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT x = ||
                        FOR GROUPS g OF r IN rows WHERE ( v > 1 ) GROUP BY r-k
                        NEXT x = x && g ).
ASSERT result = |AB|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("GROUPS iteration, WHERE without hit", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA result TYPE string.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT x = ||
                        FOR GROUPS g OF r IN rows WHERE ( v > 9 ) GROUP BY r-k
                        NEXT x = x && g ).
ASSERT result = ||.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("GROUPS iteration, WHERE, field symbol member", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
DATA rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA result TYPE string.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT x = ||
                        FOR GROUPS g OF <r> IN rows WHERE ( k = 'B' ) GROUP BY <r>-k
                        NEXT x = x && g ).
ASSERT result = |B|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("FOR GROUPS, USING KEY, alias of the primary key", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE SORTED TABLE OF ty_row WITH NON-UNIQUE KEY primary_key ALIAS pk COMPONENTS k.
DATA result TYPE string.
DATA rows TYPE ty_rows.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'C' v = 3 ) ).
result = REDUCE string( INIT s = || FOR GROUPS g OF row IN rows USING KEY pk GROUP BY row-k NEXT s = s && |{ g },| ).
ASSERT result = |A,B,C,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });


  it("FOR IN GROUP, group ASSIGNING, field symbol member, INDEX INTO and WHERE", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA rows TYPE ty_rows.
DATA result TYPE string.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
LOOP AT rows ASSIGNING FIELD-SYMBOL(<row>) GROUP BY <row>-k ASSIGNING FIELD-SYMBOL(<group>).
  result = result && REDUCE i( INIT sum = 0 FOR <member> IN GROUP <group> INDEX INTO idx WHERE ( v > 1 )
    NEXT sum = sum + <member>-v * 10 + idx ) && |,|.
ENDLOOP.
ASSERT result = |33,22,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("FOR IN GROUP of FOR GROUPS, in the same FOR chain", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         k TYPE c LENGTH 1,
         v TYPE i,
       END OF ty_row.
TYPES ty_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
DATA rows TYPE ty_rows.
DATA result TYPE string.
rows = VALUE #( ( k = 'B' v = 1 ) ( k = 'A' v = 2 ) ( k = 'B' v = 3 ) ).
result = REDUCE string( INIT s = ||
  FOR GROUPS g OF r IN rows GROUP BY r-k FOR m IN GROUP g
  NEXT s = s && g && m-v && |,| ).
ASSERT result = |B1,B3,A2,|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

});
