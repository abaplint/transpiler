import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src/";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Running Examples - Hex type", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("distinguishes a zero byte length from an omitted length", () => {
    expect(new abap.types.Hex().get()).to.equal("00");
    const empty = new abap.types.Hex({length: 0});
    expect(empty.getLength()).to.equal(0);
    empty.set("FF");
    expect(empty.get()).to.equal("");
    expect(empty.getOffset({offset: 0, length: 0}).get()).to.equal("");
    expect(empty.clone().getLength()).to.equal(0);
    empty.clear();
    expect(empty.get()).to.equal("");
  });

  it("Hex, from character, takes the leading hexadecimal digits only", async () => {
    const code = `
  DATA lv_hex TYPE x LENGTH 4.
  DATA lv_c6 TYPE c LENGTH 6.
  DATA lv_str TYPE string.
  lv_str = 'ABG1'.
  lv_hex = lv_str.
  WRITE / lv_hex.
  lv_str = 'AB CD'.
  lv_hex = lv_str.
  WRITE / lv_hex.
  lv_str = '0a1B'.
  lv_hex = lv_str.
  WRITE / lv_hex.
  lv_str = '12ab'.
  lv_hex = lv_str.
  WRITE / lv_hex.
  lv_str = 'A'.
  lv_hex = lv_str.
  WRITE / lv_hex.
  lv_c6 = 'AB'.
  lv_hex = lv_c6.
  WRITE / lv_hex.
  lv_str = '1234567890AB'.
  lv_hex = lv_str.
  WRITE / lv_hex.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    // as a 7.5x system answers
    expect(abap.console.get()).to.equal("AB000000\nAB000000\n00000000\n12000000\nA0000000\nAB000000\n12345678");
  });

  it("Hex, initial value", async () => {
    const code = `
  DATA lv_hex TYPE x LENGTH 1.
  WRITE lv_hex.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("00");
  });

  it("Hex Calculation, MOD has precedence", async () => {
    const code = `
    DATA lv_hex    TYPE x LENGTH 1.
    DATA lv_type   TYPE i.
    DATA lv_length TYPE i.
    lv_type = 2.
    lv_length = 123.
    lv_hex = lv_hex + lv_type + lv_length MOD 16.
    WRITE lv_hex.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0D"); // 13 in decimal
  });

  it("Hex, constant", async () => {
    const code = `
    CONSTANTS lc_mask TYPE x VALUE 112.
    WRITE lc_mask.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("70");
  });

  it("Hex, compare with integers", async () => {
    const code = `
  DATA hex TYPE x VALUE '30'.
  ASSERT hex = 48.

  CASE hex.
    WHEN 48.
      WRITE 'ok'.
    WHEN OTHERS.
      WRITE 'fail'.
  ENDCASE.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ok");
  });

  it("Hex, compare with string", async () => {
    const code = `
  DATA hex TYPE x VALUE '30'.
  ASSERT hex = |30|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("float into hex", async () => {
    const code = `
    DATA float TYPE f.
    DATA hex TYPE x LENGTH 4.
    float = '2.1'.
    hex = float.
    WRITE / hex.
    float = '2.5'.
    hex = float.
    WRITE / hex.
    float = '2.9'.
    hex = float.
    WRITE / hex.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`00000002
00000003
00000003`);
  });

  it("Hex, offset", async () => {
    const code = `
    DATA lv_pass TYPE xstring.
    DATA lv_rd2  TYPE x LENGTH 7.
    lv_pass = '5345435245543031'.
    lv_rd2 = lv_pass+7.
    WRITE lv_rd2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`31000000000000`);
  });

  it("Hex, bad values", async () => {
    const code = `
  DATA foo TYPE x LENGTH 2.
  foo = 'QWER'.
  ASSERT foo = '0000'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Hex, assert initial", async () => {
    const code = `
    DATA foo TYPE x LENGTH 16.
    ASSERT foo IS INITIAL.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Hex, assert not initial", async () => {
    const code = `
    DATA foo TYPE x LENGTH 16.
    foo = 1.
    ASSERT foo IS NOT INITIAL.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Hex, to integer, two complement", async () => {
    const code = `
    DATA crc TYPE x LENGTH 4.
    DATA int TYPE i.
    crc = '8F001100'.
    int = crc.
    WRITE int.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`-1895821056`);
  });

  it("Hex and xstring to integer, the last four bytes", async () => {
    const code = `
    DATA lv_xs TYPE xstring.
    DATA lv_x5 TYPE x LENGTH 5.
    DATA lv_x1 TYPE x LENGTH 1.
    DATA lv_int TYPE i.
    lv_int = 7.
    lv_int = lv_xs.
    WRITE / lv_int.
    lv_xs = '0100000002'.
    lv_int = lv_xs.
    WRITE / lv_int.
    lv_x5 = '0100000002'.
    lv_int = lv_x5.
    WRITE / lv_int.
    lv_xs = '0102'.
    lv_int = lv_xs.
    WRITE / lv_int.
    lv_xs = 'FFFFFFFF'.
    lv_int = lv_xs.
    WRITE / lv_int.
    lv_xs = '80000000'.
    lv_int = lv_xs.
    WRITE / lv_int.
    lv_xs = 'FF'.
    lv_int = lv_xs.
    WRITE / lv_int.
    lv_x1 = 'FF'.
    lv_int = lv_x1.
    WRITE / lv_int.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`0\n2\n2\n258\n-1\n-2147483648\n255\n255`);
  });

  it("Hex, to integer, two complement, negative value, 1", async () => {
    const code = `
  DATA hex TYPE x LENGTH 4.
  hex = -1.
  WRITE hex.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`FFFFFFFF`);
  });

  it("Hex, to integer, two complement, negative value, 2", async () => {
    const code = `
  DATA hex TYPE x LENGTH 4.
  hex = -2.
  WRITE hex.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`FFFFFFFE`);
  });

  it("Hex, DIV1", async () => {
    const code = `
    DATA crc TYPE x LENGTH 4.
    crc = 'FFFFFFFF'.
    crc = crc DIV 256.
    ASSERT crc = 'FFFFFFFF'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it.skip("Hex, DIV2, length = 8 should operate on length 4", async () => {
    const code = `
    DATA crc TYPE x LENGTH 8.
    crc = 'FFFFFFFFFFFFFFFA'.
    crc = crc DIV 256.
    ASSERT crc = '00000000FFFFFFFF'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Hex, DIV3", async () => {
    const code = `
    DATA crc TYPE x LENGTH 4.
    crc = 'EFFFFFFF'.
    crc = crc DIV 256.
    ASSERT crc = 'FFEFFFFF'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Hex, DIV4", async () => {
    const code = `
    DATA crc TYPE x LENGTH 4.
    crc = 'FF001100'.
    crc = crc DIV 256.
    ASSERT crc = 'FFFF0011'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Hex, DIV5", async () => {
    const code = `
    DATA crc TYPE x LENGTH 4.
    crc = '8F001100'.
    crc = crc DIV 256.
    WRITE crc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`FF8F0011`);
  });

  it("Hex, DIV6", async () => {
    const code = `
    DATA crc TYPE x LENGTH 4.
    crc = '7F001100'.
    crc = crc DIV 256.
    ASSERT crc = '007F0011'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Hex, minus one, length 1", async () => {
    const code = `
    DATA crc TYPE x LENGTH 1.
    crc = -1.
    WRITE crc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`FF`);
  });

  it("Hex, compare with empty char", async () => {
    const code = `
    DATA hex TYPE x LENGTH 1.
    DATA char TYPE c LENGTH 1.
    ASSERT hex > char.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Hex, move overflow", async () => {
    const code = `
    DATA val1 TYPE x LENGTH 1.
    val1 = 257.
    WRITE val1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`01`);
  });

  it("Hex, overflow, add", async () => {
    const code = `
    DATA val1 TYPE x LENGTH 1.
    DATA val2 TYPE x LENGTH 1.
    DATA val3 TYPE x LENGTH 1.

    val1 = 'FF'.
    val2 = '01'.
    val3 = val1 + val2.
    WRITE val3.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`00`);
  });

  it("Hex, offset get with field symbol", async () => {
    const code = `
DATA val1 TYPE x LENGTH 16.
DATA int TYPE i.
DATA val2 TYPE xstring.
FIELD-SYMBOLS <fs> TYPE any.
val1 = '6BC10000000000000000000000000000'.
int = 2.
ASSIGN val1 TO <fs>.
val2 = <fs>+0(int).
WRITE val2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`6BC1`);
  });

  it("Hex, conversion", async () => {
    const code = `
    DATA lv_hex TYPE x LENGTH 2.
    lv_hex = 65535.
    ASSERT lv_hex = 'FFFF'.
    CONCATENATE lv_hex+1(1) lv_hex(1) INTO lv_hex IN BYTE MODE.
    ASSERT lv_hex = 'FFFF'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Hex, offset, ok1", async () => {
    const code = `
DATA lv_hex TYPE x LENGTH 10.
DATA len TYPE i.
len = 5.
WRITE lv_hex+5(len).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Hex, offset, ok2", async () => {
    const code = `
DATA lv_hex TYPE x LENGTH 10.
DATA len TYPE i.
len = 10.
WRITE lv_hex(len).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("set hex from hex", async () => {
    const code = `
DATA hex1 TYPE x LENGTH 10.
DATA hex2 TYPE x LENGTH 10.
hex1 = hex2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("throw CX_SY_RANGE_OUT_OF_BOUNDS", async () => {
    const code = `
DATA lv_hex TYPE x LENGTH 10.
DATA len TYPE i.
len = 10.
WRITE lv_hex+5(len).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch (e) {
      expect(e.toString()).to.contain("CX_SY_RANGE_OUT_OF_BOUNDS");
    }
  });

  it("throw CX_SY_RANGE_OUT_OF_BOUNDS, len 4", async () => {
    const code = `
DATA xstr TYPE x LENGTH 4.
DATA len TYPE i.
len = 3.
xstr = '00001111'.
WRITE xstr+2(len).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch (e) {
      expect(e.toString()).to.contain("CX_SY_RANGE_OUT_OF_BOUNDS");
    }
  });

  it("fs to method", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES hex10 TYPE x LENGTH 10.
    CLASS-METHODS foo IMPORTING bar TYPE hex10.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    WRITE bar.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  FIELD-SYMBOLS <fs> TYPE lcl=>hex10.
  DATA foo TYPE lcl=>hex10.
  ASSIGN foo TO <fs>.
  lcl=>foo( <fs> ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`00000000000000000000`);
  });

  it("offset write with fs", async () => {
    const code = `
DATA hex TYPE x LENGTH 10.
FIELD-SYMBOLS <foo> TYPE x.
ASSIGN hex TO <foo>.
<foo>+2(1) = 'AA'.
WRITE / <foo>.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`0000AA00000000000000`);
  });

  it("test, lower case input", async () => {
    const code = `
DATA hex TYPE x LENGTH 2.
hex = 'aAAA'.
write / hex.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`0000`);
  });

  it("test, long hex", async () => {
    const code = `
DATA hex TYPE x LENGTH 1000.
DATA str TYPE string.
str = hex.
WRITE / strlen( str ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`2000`);
  });

  it("comparing, different lengths, initial", async () => {
    const code = `
DATA hex1 TYPE x LENGTH 1.
DATA hex2 TYPE x LENGTH 2.
IF hex1 = hex2.
  WRITE 'yes'.
ELSE.
  WRITE 'no'.
ENDIF.

IF hex2 = hex1.
  WRITE 'yes'.
ELSE.
  WRITE 'no'.
ENDIF.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`yesyes`);
  });

  it("comparing, different lengths, no", async () => {
    const code = `
DATA hex1 TYPE x LENGTH 1.
DATA hex2 TYPE x LENGTH 2.
hex1 = '11'.
hex2 = '1111'.
IF hex1 = hex2.
  WRITE 'yes'.
ELSE.
  WRITE 'no'.
ENDIF.

IF hex2 = hex1.
  WRITE 'yes'.
ELSE.
  WRITE 'no'.
ENDIF.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`nono`);
  });

  it("comparing, different lengths, the shorter is padded with 00", async () => {
    const code = `
DATA lv_x1 TYPE x LENGTH 1.
DATA lv_x2 TYPE x LENGTH 2.
DATA lv_xs TYPE xstring.
lv_x1 = 'AB'.
lv_x2 = 'AB00'.
WRITE / boolc( lv_x1 = lv_x2 ).
WRITE / boolc( lv_x2 = lv_x1 ).
WRITE / boolc( lv_x1 < lv_x2 ).
WRITE / boolc( lv_x2 > lv_x1 ).
lv_x2 = 'ABCD'.
WRITE / boolc( lv_x1 < lv_x2 ).
lv_x1 = 'AC'.
WRITE / boolc( lv_x1 > lv_x2 ).
lv_x2 = 'AB00'.
lv_xs = 'AB'.
WRITE / boolc( lv_x2 = lv_xs ).
WRITE / boolc( lv_xs < lv_x2 ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`X\nX\n \n \nX\nX\n \nX`);
  });

  it("test, loop", async () => {
    const code = `
TYPES:
  BEGIN OF ty_global,
    type TYPE x LENGTH 1,
    mut  TYPE x LENGTH 1,
  END OF ty_global.
TYPES: ty_globals TYPE STANDARD TABLE OF ty_global WITH DEFAULT KEY.
DATA mt_globals TYPE ty_globals.
DATA ls_global LIKE LINE OF mt_globals.

ls_global-type = 'AB'.
INSERT ls_global INTO TABLE mt_globals.

CLEAR ls_global.
LOOP AT mt_globals INTO ls_global.
  WRITE ls_global-type.
ENDLOOP.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`AB`);
  });

  it("test, copy internal table with hex", async () => {
    const code = `
TYPES:
  BEGIN OF ty_global,
    type TYPE x LENGTH 1,
    mut  TYPE x LENGTH 1,
  END OF ty_global.
TYPES: ty_globals TYPE STANDARD TABLE OF ty_global WITH DEFAULT KEY.
DATA mt_globals TYPE ty_globals.
DATA bar TYPE ty_globals.
DATA ls_global LIKE LINE OF mt_globals.

ls_global-type = 'AB'.
INSERT ls_global INTO TABLE mt_globals.

bar = mt_globals.

CLEAR ls_global.
LOOP AT bar INTO ls_global.
  WRITE ls_global-type.
ENDLOOP.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(`AB`);
  });

  // todo,
  it.skip("hex offset write from int", async () => {
    const code = `
DATA hex TYPE x LENGTH 8.
hex+4 = 10.
WRITE / hex.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("000000000000000A");
  });

  // todo
  it.skip("hex offset write from int, shorter", async () => {
    const code = `
DATA hex TYPE x LENGTH 6.
hex+4 = 10.
WRITE / hex.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("00000000000A");
  });
});