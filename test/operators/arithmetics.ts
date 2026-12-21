import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Running operators - Arithmetics", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("integers DIV 1", async () => {
    const code = `
      DATA lv_int TYPE i.
      lv_int = 5 / 2.
      ASSERT lv_int = 3.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("integers DIV 2", async () => {
    const code = `
      DATA lv_int TYPE i.
      lv_int = 100 / 99.
      ASSERT lv_int = 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("integers DIV 3", async () => {
    const code = `
      DATA lv_int TYPE i.
      lv_int = 5 / 3.
      ASSERT lv_int = 2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("integers DIV 4", async () => {
    const code = `
      DATA lv_int TYPE i.
      lv_int = 5 / 4.
      ASSERT lv_int = 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("integer DIV", async () => {
    const code = `
      DATA foo TYPE i.
      foo = 5 DIV 2.
      WRITE foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("power", async () => {
    const code = `
      DATA foo TYPE i.
      foo = 5 ** 2.
      WRITE foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("25");
  });

  it("rationals", async () => {
    const code = `ASSERT 1 / 5 = + '0.2'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("rationals 2", async () => {
    const code = `
  DATA f TYPE f.
  f = 1 / 5.
  ASSERT f = + '0.2'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("rationals 3", async () => {
    const code = `
  DATA f TYPE f.
  f = 1 / 5.
  f = f * 5.
  ASSERT f = 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("power, fractions", async () => {
    const code = `
  DATA f TYPE f.
  f = 1 / 5.
  f = f ** 2.
  WRITE f.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4,0000000000000008E-02");
  });

  it("degrees to radians", async () => {
    const code = `
  CONSTANTS pi TYPE f VALUE '3.14159265359'.
  DATA degrees TYPE f.
  DATA radians TYPE f.
  degrees = 90.
  radians = ( degrees * pi ) / 180.
  WRITE radians.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1,5707963267950003E+00");
  });

  it("more cos, 1", async () => {
    const code = `
  CONSTANTS pi TYPE f VALUE '3.14159265359'.
  DATA new_x TYPE f.
  new_x = cos( pi ).
  WRITE new_x.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("-1,0000000000000000E+00");
  });

  it("more cos, 2", async () => {
    const code = `
  CONSTANTS pi TYPE f VALUE '3.14159265'.
  DATA new_x TYPE f.
  new_x = cos( pi ).
  WRITE new_x.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("-1,0000000000000000E+00");
  });

  it("strlen plussed in string template", async () => {
    const code = `
  DATA result TYPE string.
DATA duplicates TYPE string.
duplicates = |sdf|.
result = |bar{ strlen( duplicates ) + 1 }foo|.
WRITE result.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("bar4foo");
  });

  it("string plus integer into string", async () => {
    const code = `
    DATA lv_trow1 TYPE string.
    DATA lv_trow2 TYPE string.
    DATA iv_shift_rows TYPE i.
    lv_trow1 = '1'.
    iv_shift_rows = 2.
    lv_trow2 = lv_trow1 + iv_shift_rows.
    WRITE lv_trow2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3 ");
  });

  it("char plus integer into char", async () => {
    const code = `
    DATA lv_trow1 TYPE string.
    DATA lv_trow2 TYPE string.
    DATA iv_shift_rows TYPE i.
    lv_trow1 = '1'.
    iv_shift_rows = 2.
    lv_trow2 = lv_trow1 + iv_shift_rows.
    WRITE lv_trow2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3 ");
  });

  it("DIV, negative value", async () => {
    const code = `
    DATA int TYPE i.
    int = -1.
    int = int DIV 256.
    WRITE int.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("-1");
  });

  it("DIV and MOD, negative divisor", async () => {
    // the remainder is never negative and below |divisor|, so with a negative
    // divisor DIV rounds up; values measured on a 7.58 system
    const code = `
    DATA d TYPE i.
    DATA m TYPE i.
    d = 7 DIV 2.
    m = 7 MOD 2.
    ASSERT d = 3.
    ASSERT m = 1.
    d = -7 DIV 2.
    m = -7 MOD 2.
    ASSERT d = -4.
    ASSERT m = 1.
    d = 7 DIV -2.
    m = 7 MOD -2.
    ASSERT d = -3.
    ASSERT m = 1.
    d = -7 DIV -2.
    m = -7 MOD -2.
    ASSERT d = 4.
    ASSERT m = 1.
    d = 6 DIV -2.
    m = 6 MOD -2.
    ASSERT d = -3.
    ASSERT m = 0.
    d = 7 DIV 3.
    m = 7 MOD 3.
    ASSERT d = 2.
    ASSERT m = 1.
    d = 7 DIV -3.
    m = 7 MOD -3.
    ASSERT d = -2.
    ASSERT m = 1.
    d = -7 DIV 3.
    m = -7 MOD 3.
    ASSERT d = -3.
    ASSERT m = 2.
    d = -7 DIV -3.
    m = -7 MOD -3.
    ASSERT d = 3.
    ASSERT m = 2.
    d = 11 DIV -4.
    m = 11 MOD -4.
    ASSERT d = -2.
    ASSERT m = 3.
    d = -11 DIV -4.
    m = -11 MOD -4.
    ASSERT d = 3.
    ASSERT m = 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DIV and MOD, negative divisor, float", async () => {
    // fractional operands of both signs; 0.5 MOD 0.1 is 0 on a system, as
    // a - b * ( a DIV b ) in double precision; values measured on a 7.58 system
    const code = `
    DATA a TYPE f.
    DATA b TYPE f.
    DATA d TYPE f.
    DATA m TYPE f.
    a = '7.5'.
    b = '2'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = '3'.
    ASSERT m = '1.5'.
    a = '7.5'.
    b = '-2'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = '-3'.
    ASSERT m = '1.5'.
    a = '-7.5'.
    b = '2'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = '-4'.
    ASSERT m = '0.5'.
    a = '-7.5'.
    b = '-2'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = '4'.
    ASSERT m = '0.5'.
    a = '7'.
    b = '2.5'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = '2'.
    ASSERT m = '2'.
    a = '7'.
    b = '-2.5'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = '-2'.
    ASSERT m = '2'.
    a = '-7'.
    b = '2.5'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = '-3'.
    ASSERT m = '0.5'.
    a = '-7'.
    b = '-2.5'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = '3'.
    ASSERT m = '0.5'.
    a = '-7.5'.
    b = '2.5'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = '-3'.
    ASSERT m = '0'.
    a = '7.5'.
    b = '-2.5'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = '-3'.
    ASSERT m = '0'.
    a = '0.5'.
    b = '0.1'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = 5.
    ASSERT m = 0.
    b = '-0.1'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = -5.
    ASSERT m = 0.
    a = '-0.5'.
    b = '0.1'.
    d = a DIV b.
    m = a MOD b.
    ASSERT d = -5.
    ASSERT m = 0.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DIV, short hex, 1", async () => {
    const code = `
    DATA hex TYPE x LENGTH 1.
    DATA integer TYPE i.
    hex = 'FF'.
    integer = hex DIV 10.
    WRITE integer.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("25");
  });

  it("DIV, short hex, 2", async () => {
    const code = `
    DATA hex TYPE x LENGTH 2.
    DATA integer TYPE i.
    hex = 'FFFF'.
    integer = hex DIV 10.
    WRITE integer.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("6553");
  });

  it("DIV, short hex, length 1", async () => {
    const code = `
    DATA crc TYPE x LENGTH 1.
    DATA minus_one TYPE i VALUE -1.
    crc = minus_one.
    crc = crc DIV 2.
    WRITE crc.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("7F");
  });

  it("character field plus 1", async () => {
    const code = `
    DATA foo TYPE c LENGTH 10.
    foo = '1000'.
    foo = foo + 1.
    WRITE / foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("     1001");
  });

  it("character field minus 1", async () => {
    const code = `
    DATA foo TYPE c LENGTH 10.
    foo = '1000'.
    foo = foo - 1.
    WRITE / foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("      999");
  });

  it("integers, int8 div", async () => {
    const code = `
    DATA val TYPE int8.
    val = 198620152477517.
    val = val DIV 8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("integers, int8 add", async () => {
    const code = `
    DATA val TYPE int8.
    val = 198620152477517.
    val = val + val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("integers, power", async () => {
    const code = `
    DATA lv_maxint TYPE i.
    lv_maxint = 2 ** 31 - 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("integers, max", async () => {
    const code = `
    DATA lv_maxint TYPE i.
    DATA lv_f      TYPE f.
    DATA lv_a      TYPE f.
    lv_f = 1000.
    lv_maxint = 2 ** 31 - 1.
    lv_a = lv_f + lv_maxint + 1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it.skip("integers, max", async () => {
    const code = `
    DATA lv_maxint TYPE i.
    DATA lv_b      TYPE f.
    DATA lv_a      TYPE f.

    lv_maxint = 2 ** 31 - 1.
    lv_b = 2 * ( lv_maxint + 1 ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("zero DIV zero", async () => {
    const code = `
    DATA lv_length     TYPE i.
    DATA lv_iterations TYPE i.
    DATA ev_size       TYPE i.
    lv_iterations = ev_size DIV lv_length.
    ASSERT lv_iterations = 0.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("zero / zero", async () => {
    const code = `
    DATA lv_length     TYPE i.
    DATA lv_iterations TYPE i.
    DATA ev_size       TYPE i.
    lv_iterations = ev_size / lv_length.
    ASSERT lv_iterations = 0.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it.skip("hitting int max value", async () => {
    const code = `
    DATA lv_int1 TYPE i.
    DATA lv_int2 TYPE i.
    lv_int1 = 2000000.
    lv_int2 = 2000000.
    lv_int1 = lv_int1 * lv_int2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch(e) {
      expect(e.toString()).to.contain("COMPUTE_INT_TIMES_OVERFLOW");
    }
  });

  it.skip("hitting int MIN value", async () => {
    const code = `
    DATA lv_int1 TYPE i.
    DATA lv_int2 TYPE i.
    lv_int1 = -2000000.
    lv_int2 = -2000000.
    lv_int1 = lv_int1 * lv_int2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch(e) {
      expect(e.toString()).to.contain("COMPUTE_INT_TIMES_OVERFLOW");
    }
  });

  it("ok, not int max value, its a float field", async () => {
    const code = `
    DATA lv_f TYPE f.
    DATA lv_int1 TYPE i.
    DATA lv_int2 TYPE i.
    lv_int1 = 2000000.
    lv_int2 = 2000000.
    lv_f = lv_int1 * lv_int2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("multiply two short hex values", async () => {
    const code = `
    DATA byte_a TYPE x LENGTH 1 VALUE '02'.
    DATA byte_b TYPE x LENGTH 1 VALUE '03'.
    DATA lt_acc TYPE STANDARD TABLE OF i WITH EMPTY KEY.
    APPEND 0 TO lt_acc.
    lt_acc[ 1 ] = lt_acc[ 1 ] + byte_a * byte_b.
    ASSERT lt_acc[ 1 ] = 6.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

});
