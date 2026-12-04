import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string, skipVersionCheck = false) {
  return runFiles(abap, [{filename: "zfoobar_string_templates.prog.abap", contents}], {skipVersionCheck});
}

describe("Running expressions - String templates", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("Output TIMESTAMP = ISO", async () => {
    const code = `
    CONSTANTS lc_epoch TYPE p VALUE '19700101000000'.
    WRITE |{ lc_epoch TIMESTAMP = ISO }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1970-01-01T00:00:00");
  });

  it("Output DATE = ISO", async () => {
    const code = `
    CONSTANTS date TYPE d VALUE '20210321'.
    WRITE |{ date DATE = ISO }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2021-03-21");
  });

  it("Output TIME = ISO", async () => {
    const code = `
    CONSTANTS time TYPE t VALUE '112233'.
    WRITE |{ time TIME = ISO }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("11:22:33");
  });

  it("Output WIDTH, add spaces", async () => {
    const code = `
    DATA row TYPE c LENGTH 1.
    DATA result TYPE string.
    result = |{ row WIDTH = 10 }|.
    WRITE strlen( result ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("10");
  });

  it("Output WIDTH, nothing to add", async () => {
    const code = `
    DATA row TYPE string.
    DATA result TYPE string.
    row = 'abcde'.
    result = |{ row WIDTH = 2 }|.
    WRITE result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("abcde");
  });

  it("More output WIDTH", async () => {
    const code = `
    DATA row TYPE c LENGTH 255.
    DATA width TYPE i.
    width = 2.
    row(1) = 'a'.
    DATA result TYPE string.
    result = |{ row WIDTH = width }|.
    WRITE strlen( result ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("WIDTH, keep trailing newline and spaces", async () => {
    const code = `
    DATA ch TYPE c LENGTH 1.
    ch = |\\n|.
    ASSERT |{ ch WIDTH = 1 }| = |\\n|.
    ASSERT |{ \`a \` WIDTH = 1 }| = \`a \`.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("integer DECIMALS", async () => {
    const code = `
    DATA out TYPE string.
    DATA n TYPE i.
    n = 5.
    out = |n = { n DECIMALS = 2 }|.
    WRITE / out.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("n = 5.00");
  });

  it("int8 DECIMALS preserves all integer digits", async () => {
    const code = `
    DATA n TYPE int8 VALUE -1234.
    DATA places TYPE i VALUE 2.
    WRITE / |{ n DECIMALS = places }|.
    WRITE / |{ n DECIMALS = 0 }|.
    n = '9007199254740993'.
    WRITE / |{ n DECIMALS = 14 }|.
    WRITE / |{ n STYLE = SCIENTIFIC DECIMALS = 2 }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("-1234.00\n-1234\n9007199254740993.00000000000000\n9.01E+15");
  });

  it("int8 DECIMALS scales and rounds for a negative count", async () => {
    const code = `
    DATA n TYPE int8.
    DATA places TYPE i VALUE -1.
    n = '-90071992547409935'.
    WRITE / |{ n DECIMALS = places }|.
    places = -20.
    WRITE / |{ n DECIMALS = places }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("-9007199254740994\n0");
  });

  it("int8 DECIMALS rejects more than 14 places", async () => {
    const code = `
    DATA n TYPE int8.
    DATA places TYPE i VALUE 15.
    WRITE |{ n DECIMALS = places }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch (e) {
      expect(e).to.be.instanceOf(RangeError);
    }
  });

  it("float DECIMALS", async () => {
    const code = `
    DATA f TYPE f.
    DATA out TYPE string.
    f = '10.239'.
    out = |f = { f DECIMALS = 2 }|.
    WRITE / out.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("f = 10.24");
  });

  it("basic float", async () => {
    const code = `
    DATA f TYPE f.
    DATA out TYPE string.
    f = '10.239'.
    out = |f = { f }|.
    WRITE / out.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    // 17 significant digits without trailing zeros, as on a system, #2185
    expect(abap.console.get()).to.equal("f = 10.239000000000001");
  });

  it("basic float, integer", async () => {
    const code = `
    DATA f TYPE f.
    DATA out TYPE string.
    f = '10'.
    out = |f = { f }|.
    WRITE / out.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("f = 10");
  });

  it("float DECIMALS, zeros", async () => {
    const code = `
    DATA f TYPE f.
    DATA out TYPE string.
    f = '10.200'.
    out = |f = { f DECIMALS = 2 }|.
    WRITE / out.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("f = 10.20");
  });

  it("DECIMALS = 0", async () => {
    const code = `
    DATA f TYPE f VALUE '922.9649'.
    DATA p TYPE p LENGTH 8 DECIMALS 2 VALUE '922.96'.
    DATA n TYPE i VALUE 5.
    DATA dec TYPE i VALUE 0.
    WRITE / |{ f DECIMALS = 0 }|.
    WRITE / |{ p DECIMALS = dec }|.
    WRITE / |{ n DECIMALS = 0 }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("923\n923\n5");
  });

  it("decfloat34 DECIMALS", async () => {
    // a decimal number rounds its decimal digits: 2.675 is 2.68, the nearest
    // binary float of 2.675 would give 2.67
    const code = `
    DATA d TYPE decfloat34 VALUE '0.829029134'.
    WRITE / |{ d DECIMALS = 3 }|.
    d = '2.675'.
    WRITE / |{ d DECIMALS = 2 }|.
    d = '-2.675'.
    WRITE / |{ d DECIMALS = 2 }|.
    d = '5'.
    WRITE / |{ d DECIMALS = 2 }|.
    d = '922.5'.
    WRITE / |{ d DECIMALS = 0 }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0.829\n2.68\n-2.68\n5.00\n923");
  });

  it("WIDTH and PAD", async () => {
    const code = `
  data h type i value 2.
  data m type i value 5.
  write / |{ h WIDTH = 2 }:{ m PAD = '0' }|.
  write / |{ h WIDTH = 2 PAD = '0' }:{ m }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2 :5\n20:5");
  });

  it("WIDTH and PAD and Align", async () => {
    const code = `
    data result type string.
    data hours type i.
    result = |{ hours PAD = '0' WIDTH = 2 ALIGN = RIGHT }|.
    write result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("00");
  });

  it("more WIDTH and PAD and Align", async () => {
    const code = `
    DATA result TYPE string.
    DATA hours TYPE i.
    DATA minutes TYPE i.
    hours = 2.
    minutes = 2.
    result = |{ hours PAD = '0' WIDTH = 2 ALIGN = RIGHT }:{ minutes PAD = '0' WIDTH = 2 ALIGN = RIGHT }|.
    WRITE result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("02:02");
  });

  it("packed and DECIMALS", async () => {
    const code = `
TYPES lty_dec2 TYPE p DECIMALS 2.
DATA cost TYPE lty_dec2.
cost = 2.
WRITE |Your sign costs { cost DECIMALS = 2 }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("Your sign costs 2.00");
  });

  it("packed and DECIMALS, 2", async () => {
    const code = `
TYPES lty_dec2 TYPE p DECIMALS 2.
DATA cost TYPE lty_dec2.
DATA result TYPE string.
cost = 20.
cost = cost + strlen( \`sdfs\` ) * 2 .
result = |blah { cost DECIMALS = 2 }|.
WRITE result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("blah 28.00");
  });

  it("return structured field to string template", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty_structure,
             field TYPE string,
           END OF ty_structure.
    CLASS-METHODS run.
    CLASS-METHODS method RETURNING VALUE(structure) TYPE ty_structure.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    WRITE |{ method( )-field } world|.
  ENDMETHOD.
  METHOD method.
    structure-field = 'hello'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello world");
  });

  it("char out", async () => {
    const code = `
DATA lv_str TYPE string.
lv_str = |{ 'sdf   ' }ABC|.
WRITE lv_str.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("sdfABC");
  });

  it("char out, spaces", async () => {
    const code = `
DATA lv_key TYPE c LENGTH 120.
DATA lv_str TYPE string.
lv_key = 'ESHORT               001'.
lv_str = |{ lv_key(10) }ABC|.
WRITE lv_str.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ESHORTABC");
  });

  it("output field symbol", async () => {
    const code = `
DATA char TYPE c LENGTH 2.
FIELD-SYMBOLS <fs> TYPE any.
char = 'hi'.
ASSIGN char TO <fs>.
WRITE |{ <fs> }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hi");
  });

  it("Output long TIMESTAMP = ISO", async () => {
    const code = `
    DATA ts TYPE p LENGTH 11 DECIMALS 7.
    ts = '19700101000000'.
    WRITE |{ ts TIMESTAMP = ISO }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1970-01-01T00:00:00,0000000");
  });

  it("Output STYLE = SCIENTIFIC", async () => {
    const code = `
DATA lv_value TYPE f.
lv_value = 1.
DO 25 TIMES.
  lv_value = lv_value / 10.
ENDDO.
WRITE |{ lv_value STYLE = SCIENTIFIC }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1.0000000000000002E-25");
  });

  it("Output STYLE = SCIENTIFIC, negative", async () => {
    const code = `
DATA lv_value TYPE f.
lv_value = -1.
DO 25 TIMES.
  lv_value = lv_value / 10.
ENDDO.
WRITE |{ lv_value STYLE = SCIENTIFIC }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("-1.0000000000000002E-25");
  });

  it("Output STYLE = SCIENTIFIC, fifty", async () => {
    const code = `
DATA lv_value TYPE f.
lv_value = 50.
WRITE |{ lv_value STYLE = SCIENTIFIC }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("5E+01");
  });

  it("Output STYLE = SCIENTIFIC, five", async () => {
    const code = `
DATA lv_value TYPE f.
lv_value = 5.
WRITE |{ lv_value STYLE = SCIENTIFIC }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("5E+00");
  });

  it("ALPHA OUT formatting", async () => {
    const code = `
DATA lv_value TYPE n LENGTH 5.
lv_value = 5.
WRITE |[{ lv_value ALPHA = OUT }]|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("[5    ]");
  });

  it("ALPHA OUT keeps the length of the source, all zeros give 0", async () => {
    const code = `
DATA lv_n TYPE n LENGTH 5.
DATA lv_n1 TYPE n LENGTH 1.
DATA lv_c TYPE c LENGTH 5.
DATA lv_s TYPE string.
FIELD-SYMBOLS <lv_any> TYPE any.
lv_n = '00123'.
WRITE / |[{ lv_n ALPHA = OUT }]|.
WRITE / |[{ lv_n ALPHA = OUT WIDTH = 8 }]|.
WRITE / |[{ lv_n ALPHA = OUT WIDTH = 2 }]|.
ASSIGN lv_n TO <lv_any>.
WRITE / |[{ <lv_any> ALPHA = OUT }]|.
lv_n = '10020'.
WRITE / |[{ lv_n ALPHA = OUT }]|.
lv_n = '00000'.
WRITE / |[{ lv_n ALPHA = OUT }]|.
WRITE / |[{ lv_n ALPHA = OUT WIDTH = 2 }]|.
lv_n1 = '0'.
WRITE / |[{ lv_n1 ALPHA = OUT }]|.
lv_c = '00000'.
WRITE / |[{ lv_c ALPHA = OUT }]|.
lv_c = ' 0012'.
WRITE / |[{ lv_c ALPHA = OUT }]|.
lv_c = '00A1'.
WRITE / |[{ lv_c ALPHA = OUT }]|.
lv_c = ''.
WRITE / |[{ lv_c ALPHA = OUT }]|.
lv_s = |00123|.
WRITE / |[{ lv_s ALPHA = OUT }]|.
WRITE / |[{ lv_s ALPHA = OUT WIDTH = 7 }]|.
lv_s = ||.
WRITE / |[{ lv_s ALPHA = OUT }]|.
WRITE / |[{ '00012' ALPHA = OUT }]|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal([
      "[123  ]",
      "[123     ]",
      "[123]",
      "[123  ]",
      "[10020]",
      "[0    ]",
      "[0 ]",
      "[0]",
      "[0    ]",
      "[12   ]",
      "[00A1 ]",
      "[     ]",
      "[123  ]",
      "[123    ]",
      "[]",
      "[12   ]"].join("\n"));
  });

  it("ALPHA IN formatting", async () => {
    const code = `
DATA val TYPE c LENGTH 10.
DATA input TYPE c VALUE 5.
val = |{ input ALPHA = IN }|.
WRITE / val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0000000005");
  });

  it("ALPHA IN formatting, string input", async () => {
    const code = `
DATA val TYPE c LENGTH 10.
DATA input TYPE string VALUE '5'.
val = |{ input ALPHA = IN }|.
WRITE / val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0000000005");
  });

  it("ALPHA IN formatting, string output", async () => {
    const code = `
DATA val TYPE string.
DATA input TYPE c LENGTH 5 VALUE '5'.
val = |{ input ALPHA = IN }|.
WRITE / val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("00005");
  });

  it("ALPHA IN formatting, string input and output", async () => {
    const code = `
DATA val TYPE string.
DATA input TYPE string VALUE '5'.
val = |{ input ALPHA = IN }|.
WRITE / val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("5");
  });

  it("ALPHA IN formatting, CONV typed", async () => {
    const code = `
FORM foo.
  TYPES ty TYPE c LENGTH 10.
  DATA val TYPE string VALUE '5'.
  DATA(sdf) = CONV ty( |{ val ALPHA = IN }| ).
  WRITE / sdf.
ENDFORM.

START-OF-SELECTION.
  PERFORM foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0000000005");
  });

  it("ALPHA IN in APPEND inferred", async () => {
    const code = `
TYPES: BEGIN OF row,
         orderid TYPE c LENGTH 10,
       END OF row.
DATA val TYPE c LENGTH 5 VALUE '23'.
DATA lt_items TYPE STANDARD TABLE OF row WITH DEFAULT KEY.
APPEND VALUE #( orderid = |{ val ALPHA = IN }| ) TO lt_items.
WRITE / lt_items[ 1 ]-orderid.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0000000023");
  });

  it("ALPHA IN, partial templated", async () => {
    const code = `
DATA mv_objnr TYPE c LENGTH 20.
DATA no TYPE c LENGTH 10.
no = '1'.
mv_objnr = |OR{ no ALPHA = IN }|.
WRITE / mv_objnr.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get().trimEnd()).to.equal("OR0000000001");
  });

  it("ALPHA IN, initial", async () => {
    const code = `DATA lv_upper_sscc TYPE c LENGTH 20.
lv_upper_sscc = |{ lv_upper_sscc ALPHA = IN }|.
ASSERT lv_upper_sscc IS INITIAL.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("ALPHA IN, WIDTH, string literal", async () => {
    const code = `
DATA(lv_text) = |{ \`12345\` ALPHA = IN WIDTH = 10 }|.
WRITE lv_text.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0000012345");
  });

  it("SIGN, p and i", async () => {
    const code = `
DATA lv_p TYPE p LENGTH 8 DECIMALS 2 VALUE '1.5'.
DATA lv_i TYPE i VALUE 15.
WRITE / |{ lv_p SIGN = LEFTPLUS } { lv_i SIGN = LEFTPLUS }|.
WRITE / |{ lv_p SIGN = RIGHTPLUS } { lv_i SIGN = RIGHTPLUS }|.
WRITE / |{ lv_p SIGN = RIGHT } { lv_i SIGN = RIGHT }|.
lv_p = '-1.5'.
lv_i = -15.
WRITE / |{ lv_p SIGN = LEFTPLUS } { lv_i SIGN = LEFTPLUS }|.
WRITE / |{ lv_p SIGN = RIGHTPLUS } { lv_i SIGN = RIGHTPLUS }|.
WRITE / |{ lv_p SIGN = RIGHT } { lv_i SIGN = RIGHT }|.
WRITE / |{ lv_p SIGN = LEFT } { lv_i SIGN = LEFT }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("+1.50 +15\n1.50+ 15+\n1.50 15\n-1.50 -15\n1.50- 15-\n1.50- 15-\n-1.50 -15");
  });

  it("SIGN = RIGHT, int8", async () => {
    const code = `
DATA lv_a TYPE int8 VALUE -1234.
WRITE / |{ lv_a SIGN = RIGHT }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1234-");
  });

  it("ALIGN with WIDTH, p, i, int8 and n", async () => {
    const code = `
DATA lv_p TYPE p LENGTH 8 DECIMALS 2 VALUE '-1.5'.
DATA lv_i TYPE i VALUE -15.
DATA lv_a TYPE int8 VALUE -1234.
DATA lv_n TYPE n LENGTH 5 VALUE '00123'.
DATA lv_n3 TYPE n LENGTH 3 VALUE '012'.
WRITE / |[{ lv_p WIDTH = 8 ALIGN = RIGHT }] [{ lv_i WIDTH = 8 ALIGN = RIGHT }]|.
WRITE / |[{ lv_p WIDTH = 8 ALIGN = CENTER }]|.
WRITE / |[{ lv_a WIDTH = 8 ALIGN = RIGHT }]|.
WRITE / |[{ lv_n ALIGN = RIGHT WIDTH = 8 }]|.
WRITE / |[{ lv_n3 ALIGN = CENTER WIDTH = 7 }]|.
WRITE / |[{ lv_i WIDTH = 8 ALIGN = LEFT }] [{ lv_i WIDTH = 8 }]|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("[   -1.50] [     -15]\n[ -1.50  ]\n[   -1234]\n[   00123]\n[  012  ]\n[-15     ] [-15     ]");
  });

  it("ALIGN = CENTER with PAD", async () => {
    const code = `
DATA lv_i TYPE i VALUE 7.
WRITE / |{ lv_i WIDTH = 4 ALIGN = CENTER PAD = '*' }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("*7**");
  });

  it("SIGN and DECIMALS with WIDTH and ALIGN, i", async () => {
    const code = `
DATA lv_i TYPE i VALUE -15.
WRITE / |[{ lv_i SIGN = RIGHT WIDTH = 6 ALIGN = RIGHT }]|.
WRITE / |[{ lv_i DECIMALS = 2 WIDTH = 8 ALIGN = RIGHT }]|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("[   15-]\n[  -15.00]");
  });

  it("STYLE = SCIENTIFIC, p, i and int8", async () => {
    const code = `
DATA lv_p TYPE p LENGTH 8 DECIMALS 2 VALUE '1234567.89'.
DATA lv_i TYPE i VALUE 1234567.
DATA lv_a TYPE int8 VALUE -1234.
DATA lv_small TYPE p LENGTH 8 DECIMALS 3 VALUE '0.05'.
DATA lv_zero TYPE i.
WRITE / |{ lv_p STYLE = SCIENTIFIC } { lv_i STYLE = SCIENTIFIC }|.
WRITE / |{ lv_a STYLE = SCIENTIFIC }|.
WRITE / |{ lv_small STYLE = SCIENTIFIC } { lv_zero STYLE = SCIENTIFIC }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1.23456789E+06 1.234567E+06\n-1.234E+03\n5E-02 0E+00");
  });

});