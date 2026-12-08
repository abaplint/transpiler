import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src/";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Running Examples - Integer8 type", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("int8", async () => {
    const code = `
  DATA val TYPE int8.
  val = 2.
  WRITE val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("int8 from large constant", async () => {
    const code = `
  DATA val TYPE int8.
  val = 198620152477517.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("int8 from large constant, to string", async () => {
    const code = `
    DATA lv_int TYPE int8.
    DATA lv_str TYPE string.
    lv_int = 9219994337134247936.
    lv_str = lv_int.
    WRITE lv_str.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("9219994337134247936 ");
  });

  it("int8 to string and c, sign last as for i", async () => {
    const code = `
DATA i8 TYPE int8.
DATA s TYPE string.
DATA c10 TYPE c LENGTH 10.
DATA c20 TYPE c LENGTH 20.

i8 = -3.
s = i8.
WRITE / |[{ s }]|.
c10 = i8.
WRITE / |[{ c10 }]|.
i8 = 3.
s = i8.
WRITE / |[{ s }]|.
c10 = i8.
WRITE / |[{ c10 }]|.
WRITE / |[{ strlen( c10 ) }]|.
i8 = 0.
s = i8.
WRITE / |[{ s }]|.
i8 = '-9223372036854775808'.
s = i8.
WRITE / |[{ s }]|.
c20 = i8.
WRITE / |[{ c20 }]|.
i8 = '9223372036854775807'.
s = i8.
WRITE / |[{ s }]|.
c20 = i8.
WRITE / |[{ c20 }]|.
i8 = -3.
WRITE / |[{ i8 }]|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal(`[3-]
[        3-]
[3 ]
[        3]
[9]
[0 ]
[9223372036854775808-]
[9223372036854775808-]
[9223372036854775807 ]
[9223372036854775807]
[-3]`);
  });

  it("int8 from float", async () => {
    const code = `
    DATA float TYPE f.
    DATA int8 TYPE int8.
    float = 1.
    int8 = float.
    WRITE / int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("int8 from int", async () => {
    const code = `
    DATA int TYPE i.
    DATA int8 TYPE int8.
    int = 1.
    int8 = int.
    WRITE / int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("int8 from int, plus", async () => {
    const code = `
    DATA int TYPE i.
    DATA int8 TYPE int8.
    int = 1.
    int8 = int8 + int.
    WRITE / int8.
    int8 = int + int8.
    WRITE / int8.
    int8 = int8 + int8.
    WRITE / int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2\n4");
  });

  it("int8 from int, minus", async () => {
    const code = `
    DATA int TYPE i.
    DATA int8 TYPE int8.
    int8 = 2.
    int = 1.
    int8 = int8 - int.
    WRITE / int8.
    int8 = int - int8.
    WRITE / int8.
    int8 = int8 - int8.
    WRITE / int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n0\n0");
  });

  it("int8 from int, MOD", async () => {
    const code = `
    DATA int TYPE i.
    DATA int8 TYPE int8.
    int8 = 2.
    int = 2.
    int8 = int8 MOD int.
    WRITE / int8.
    int8 = 2.
    int8 = int MOD int8.
    WRITE / int8.
    int8 = 2.
    int8 = int8 MOD int8.
    WRITE / int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0\n0\n0");
  });

  it("int8 from int, mul", async () => {
    const code = `
    DATA int TYPE i.
    DATA int8 TYPE int8.
    int8 = 2.
    int = 2.
    int8 = int8 * int.
    WRITE / int8.
    int8 = 2.
    int8 = int * int8.
    WRITE / int8.
    int8 = 2.
    int8 = int8 * int8.
    WRITE / int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4\n4\n4");
  });

  it("int8 from int, divide", async () => {
    const code = `
    DATA int TYPE i.
    DATA int8 TYPE int8.
    int8 = 2.
    int = 2.
    int8 = int8 / int.
    WRITE / int8.
    int8 = 2.
    int8 = int / int8.
    WRITE / int8.
    int8 = 2.
    int8 = int8 / int8.
    WRITE / int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n1\n1");
  });

  it("compare, eq ints", async () => {
    const code = `
    DATA int TYPE i.
    DATA int8 TYPE int8.

    IF int = int8.
      WRITE / 'yes1'.
    ENDIF.

    IF int8 = int.
      WRITE / 'yes2'.
    ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("yes1\nyes2");
  });

  it("compare, eq floats", async () => {
    const code = `
    DATA int TYPE f.
    DATA int8 TYPE int8.

    IF int = int8.
      WRITE / 'yes1'.
    ENDIF.

    IF int8 = int.
      WRITE / 'yes2'.
    ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("yes1\nyes2");
  });

  it("compare, lt floats", async () => {
    const code = `
    DATA int TYPE i.
    DATA int8 TYPE int8.

    IF int < int8.
      WRITE / 'yes1'.
    ENDIF.

    IF int8 < int.
      WRITE / 'yes2'.
    ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("");
  });

  it("compare, le floats", async () => {
    const code = `
    DATA int TYPE i.
    DATA int8 TYPE int8.

    IF int <= int8.
      WRITE / 'yes1'.
    ENDIF.

    IF int8 <= int.
      WRITE / 'yes2'.
    ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("yes1\nyes2");
  });

  it("into int from int8", async () => {
    const code = `
    DATA int TYPE i.
    DATA int8 TYPE int8.
    int8 = 2.
    int = int8.
    WRITE int.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("into float from int8", async () => {
    const code = `
    DATA float TYPE f.
    DATA int8 TYPE int8.
    int8 = 2.
    float = int8.
    WRITE float.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2,0000000000000000E+00");
  });

  it("initial", async () => {
    const code = `
    DATA int8 TYPE int8.
    ASSERT int8 IS INITIAL.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("int8 into hex", async () => {
    const code = `
    DATA lv_tmp TYPE int8.
    DATA lv_hex TYPE x LENGTH 1.
    lv_tmp = 45645.
    lv_hex = lv_tmp MOD 256.
    WRITE / lv_hex.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4D");
  });

  it("xstr offsets", async () => {
    const code = `
    DATA lv_tmp TYPE int8.
    DATA lv_hex TYPE xstring.
    lv_tmp = 1.
    lv_hex = '00112233445566778899'.
    WRITE / lv_hex(lv_tmp).
    WRITE / lv_hex+lv_tmp(1).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("00\n11");
  });

  it("int8 to hex", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_hex8 TYPE x LENGTH 8.
    lv_int8 = 4179443068345003452.
    lv_hex8 = lv_int8.
    WRITE / lv_hex8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3A005D53B7AC2DBC");
  });

  it("int8 to hex, minus one", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_hex8 TYPE x LENGTH 8.
    lv_int8 = -1.
    lv_hex8 = lv_int8.
    WRITE / lv_hex8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("FFFFFFFFFFFFFFFF");
  });

  it("int8 to hex, minus two", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_hex8 TYPE x LENGTH 8.
    lv_int8 = -2.
    lv_hex8 = lv_int8.
    WRITE / lv_hex8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("FFFFFFFFFFFFFFFE");
  });

  it("int8 to hex, one", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_hex8 TYPE x LENGTH 8.
    lv_int8 = 1.
    lv_hex8 = lv_int8.
    WRITE / lv_hex8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0000000000000001");
  });

  it("int8 to hex, zero", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_hex8 TYPE x LENGTH 8.
    lv_int8 = 0.
    lv_hex8 = lv_int8.
    WRITE / lv_hex8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0000000000000000");
  });

  it("int8 to hex, short", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_hex8 TYPE x LENGTH 3.
    lv_int8 = 1.
    lv_hex8 = lv_int8.
    WRITE / lv_hex8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("000001");
  });

  it("int8 to hex, short, negative", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_hex8 TYPE x LENGTH 3.
    lv_int8 = -1.
    lv_hex8 = lv_int8.
    WRITE / lv_hex8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("FFFFFF");
  });

  it("int8 to hex, short, negative, two", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_hex8 TYPE x LENGTH 3.
    lv_int8 = -2.
    lv_hex8 = lv_int8.
    WRITE / lv_hex8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("FFFFFE");
  });

  it("hex to int, negative 128", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_hex  TYPE x LENGTH 8.
    lv_hex = 'FFFFFFFFFFFFFF80'.
    lv_int8 = lv_hex.
    ASSERT lv_int8 = -128.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("hex to int, another negative", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_hex  TYPE x LENGTH 8.
    lv_hex = 'FFFFFFF00FFFFF80'.
    lv_int8 = lv_hex.
    ASSERT lv_int8 = -68451041408.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("hex to int, positive 128", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_hex  TYPE x LENGTH 8.
    lv_hex = '0000000000000080'.
    lv_int8 = lv_hex.
    ASSERT lv_int8 = 128.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("hex to int, short 255", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_hex  TYPE x LENGTH 1.
    lv_hex = 'FF'.
    lv_int8 = lv_hex.
    ASSERT lv_int8 = 255.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("MOD, negative", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    lv_int8 = -1.
    lv_int8 = lv_int8 MOD 64.
    WRITE / lv_int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("63");
  });

  it("abs", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    lv_int8 = -1.
    lv_int8 = abs( lv_int8 ) + lv_int8.
    WRITE / lv_int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0");
  });

  it("abs, large", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    lv_int8 = -68451041408.
    lv_int8 = abs( lv_int8 ).
    WRITE / lv_int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("68451041408");
  });

  it("abs, larger than max safe", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    lv_int8 = -9007199254740992.
    lv_int8 = abs( lv_int8 ).
    WRITE / lv_int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("9007199254740992");
  });

  it("abs, larger than max safe, positive", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    lv_int8 = 9007199254740992.
    lv_int8 = abs( lv_int8 ).
    WRITE / lv_int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("9007199254740992");
  });

  it("from packed", async () => {
    const code = `
    TYPES ty_uint64 TYPE p LENGTH 11 DECIMALS 0.
    DATA foo TYPE ty_uint64.
    DATA int TYPE int8.
    foo = 1000.
    int = foo.
    WRITE / foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1000");
  });

// todo
  it.skip("min and max int4", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_max TYPE i.
    DATA lv_min TYPE i.
    lv_max = 2147483647.
    lv_min = -2147483648.
    lv_int8 = lv_max * lv_max.
    WRITE / lv_int8.
    lv_int8 = lv_min * lv_min.
    WRITE / lv_int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4611686014132420609\n4611686018427387904");
  });

  it("min and max int4, as int8", async () => {
    const code = `
    DATA lv_int8 TYPE int8.
    DATA lv_max TYPE int8.
    DATA lv_min TYPE int8.
    lv_max = 2147483647.
    lv_min = -2147483648.
    lv_int8 = lv_max * lv_max.
    WRITE / lv_int8.
    lv_int8 = lv_min * lv_min.
    WRITE / lv_int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4611686014132420609\n4611686018427387904");
  });

  it("DIV rounding1", async () => {
    const code = `
    DATA int1 TYPE int8.
    int1 = -1.
    int1 = int1 DIV 2.
    WRITE int1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("-1");
  });

  it("DIV rounding2", async () => {
    const code = `
    DATA int1 TYPE int8.
    int1 = -2.
    int1 = int1 DIV 2.
    WRITE int1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("-1");
  });

  it("DIV rounding3", async () => {
    const code = `
    DATA int1 TYPE int8.
    int1 = -3.
    int1 = int1 DIV 2.
    WRITE int1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("-2");
  });

  it("DIV and MOD, negative divisor", async () => {
    // values measured on a 7.58 system
    const code = `
    DATA d TYPE int8.
    DATA m TYPE int8.
    DATA a TYPE int8.
    a = 7.
    d = a DIV -2.
    m = a MOD -2.
    ASSERT d = -3.
    ASSERT m = 1.
    a = -7.
    d = a DIV -2.
    m = a MOD -2.
    ASSERT d = 4.
    ASSERT m = 1.
    a = -7.
    d = a DIV 2.
    m = a MOD 2.
    ASSERT d = -4.
    ASSERT m = 1.
    a = 7.
    d = a DIV -3.
    m = a MOD -3.
    ASSERT d = -2.
    ASSERT m = 1.
    a = -7.
    d = a DIV -3.
    m = a MOD -3.
    ASSERT d = 3.
    ASSERT m = 2.
    a = 11.
    d = a DIV -4.
    m = a MOD -4.
    ASSERT d = -2.
    ASSERT m = 3.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("DIV rounding1 plus", async () => {
    const code = `
    DATA int1 TYPE int8.
    int1 = 1.
    int1 = int1 DIV 2.
    WRITE int1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0");
  });

  it("DIV rounding2 plus", async () => {
    const code = `
    DATA int1 TYPE int8.
    int1 = 2.
    int1 = int1 DIV 2.
    WRITE int1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("DIV rounding3 plus", async () => {
    const code = `
    DATA int1 TYPE int8.
    int1 = 3.
    int1 = int1 DIV 2.
    WRITE int1.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("large DIV from hex", async () => {
    const code = `
    DATA int TYPE int8.
    DATA hex8 TYPE x LENGTH 8.
    hex8 = '8000000000000001'.
    int = hex8.
    int = int DIV 1000.
    ASSERT int = -9223372036854776.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("write value", async () => {
    const code = `
    DATA lv_exp TYPE int8.
    lv_exp = 430656791676715017.
    WRITE / lv_exp.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("430656791676715017");
  });

  it("int8 from packed with decimals, rounded half away from zero", async () => {
    const code = `
    DATA p TYPE p LENGTH 10 DECIMALS 2.
    DATA int8 TYPE int8.
    p = '2.5'.
    int8 = p.
    WRITE / int8.
    p = '-2.5'.
    int8 = p.
    WRITE / int8.
    p = '2.49'.
    int8 = p.
    WRITE / int8.
    p = '3.5'.
    int8 = p.
    WRITE / int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3\n-3\n2\n4");
  });

  it("int8 from packed, exact beyond the precision of a double", async () => {
    const code = `
    DATA p TYPE p LENGTH 16 DECIMALS 1.
    DATA int8 TYPE int8.
    p = '1234567890123456789.5'.
    int8 = p.
    WRITE / int8.
    p = '-1234567890123456789.4'.
    int8 = p.
    WRITE / int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1234567890123456790\n-1234567890123456789");
  });

  it("int8 from float with decimals, rounded half away from zero", async () => {
    const code = `
    DATA float TYPE f.
    DATA int8 TYPE int8.
    float = '2.5'.
    int8 = float.
    WRITE / int8.
    float = '-2.5'.
    int8 = float.
    WRITE / int8.
    float = '0.5'.
    int8 = float.
    WRITE / int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3\n-3\n1");
  });

  it("int8 from decfloat34 with decimals, rounded half away from zero", async () => {
    const code = `
    DATA dec TYPE decfloat34.
    DATA int8 TYPE int8.
    dec = '2.5'.
    int8 = dec.
    WRITE / int8.
    dec = '-2.5'.
    int8 = dec.
    WRITE / int8.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3\n-3");
  });

  it("int8 to xstring", async () => {
    const code = `
DATA lv_value TYPE int8.
DATA lv_data TYPE xstring.
lv_value = 255.
lv_data = lv_value.
WRITE / lv_data.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("FF");
  });

  it("int8 compared with x: the x field is converted to int8", async () => {
    const code = `
  DATA i8 TYPE int8.
  DATA x8 TYPE x LENGTH 8 VALUE 'FFFFFFFFFFFFFFFE'.
  DATA x2 TYPE x LENGTH 2 VALUE 'FFFE'.
  i8 = 0.
  IF i8 > x8. WRITE / 'gt'. ELSE. WRITE / 'not gt'. ENDIF.
  IF i8 = x8. WRITE / 'eq'. ELSE. WRITE / 'not eq'. ENDIF.
  IF i8 < x8. WRITE / 'lt'. ELSE. WRITE / 'not lt'. ENDIF.
  IF x8 < i8. WRITE / 'x lt'. ELSE. WRITE / 'x not lt'. ENDIF.
  i8 = -2.
  IF i8 = x8. WRITE / 'eq -2'. ELSE. WRITE / 'not eq -2'. ENDIF.
  i8 = 65534.
  IF i8 = x2. WRITE / 'eq x2'. ELSE. WRITE / 'not eq x2'. ENDIF.
  i8 = 1000000000000.
  x8 = '00000000000000FF'.
  IF i8 > x8. WRITE / 'gt ff'. ELSE. WRITE / 'not gt ff'. ENDIF.
  x8 = '7FFFFFFFFFFFFFFF'.
  i8 = 9223372036854775807.
  IF i8 = x8. WRITE / 'eq max'. ELSE. WRITE / 'not eq max'. ENDIF.
  i8 = 9223372036854775806.
  IF x8 > i8. WRITE / 'x gt'. ELSE. WRITE / 'x not gt'. ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("gt\nnot eq\nnot lt\nx lt\neq -2\neq x2\ngt ff\neq max\nx gt");
  });

  it("text to n to int8, exact above 2^53", async () => {
    const code = `
  DATA i8 TYPE int8.
  DATA n10 TYPE n LENGTH 10.
  DATA n20 TYPE n LENGTH 20.
  DATA c20 TYPE c LENGTH 20 VALUE '12345678901234567891'.
  n20 = '09223372036854775807'.
  WRITE / n20.
  i8 = n20.
  WRITE / |{ i8 }|.
  n20 = '00009007199254740993'.
  i8 = n20.
  WRITE / |{ i8 }|.
  n10 = '0000000042'.
  i8 = n10.
  WRITE / |{ i8 }|.
  n20 = c20.
  WRITE / n20.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("09223372036854775807\n9223372036854775807\n9007199254740993\n42\n12345678901234567891");
  });

  it("int8 to numc, the absolute value, exact", async () => {
    const code = `
  DATA i8 TYPE int8.
  DATA n10 TYPE n LENGTH 10.
  DATA n20 TYPE n LENGTH 20.
  i8 = -3.
  n10 = i8.
  WRITE / n10.
  i8 = 9223372036854775807.
  n20 = i8.
  WRITE / n20.
  i8 = 9007199254740993.
  n20 = i8.
  WRITE / n20.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0000000003\n09223372036854775807\n00009007199254740993");
  });

  it("int8 to a short numc keeps the rightmost digits", async () => {
    const code = `
  DATA i8 TYPE int8.
  DATA n3 TYPE n LENGTH 3.
  i8 = 12345.
  n3 = i8.
  WRITE / n3.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("345");
  });

  it("hex to int8, the last eight bytes, two's complement", async () => {
    const code = `
  DATA lv_xstr TYPE xstring.
  DATA lv_x2 TYPE x LENGTH 2 VALUE 'FFFE'.
  DATA lv_x9 TYPE x LENGTH 9 VALUE '0AAAAAAAAAAAAAAAAA'.
  DATA lv_x10 TYPE x LENGTH 10 VALUE 'FFFF7FFFFFFFFFFFFFFF'.
  DATA lv_int8 TYPE int8.

  lv_xstr = '0AAAAAAAAAAAAAAAAA'.
  lv_int8 = lv_xstr.
  ASSERT lv_int8 = -6148914691236517206.
  lv_xstr = 'FF0000000000000001'.
  lv_int8 = lv_xstr.
  ASSERT lv_int8 = 1.
  lv_xstr = '0102030405060708090A'.
  lv_int8 = lv_xstr.
  ASSERT lv_int8 = 217304205466536202.
  lv_xstr = 'FFFFFFFF'.
  lv_int8 = lv_xstr.
  ASSERT lv_int8 = 4294967295.
  CLEAR lv_xstr.
  lv_int8 = 5.
  lv_int8 = lv_xstr.
  ASSERT lv_int8 = 0.
  lv_int8 = lv_x2.
  ASSERT lv_int8 = 65534.
  lv_int8 = lv_x9.
  ASSERT lv_int8 = -6148914691236517206.
  lv_int8 = lv_x10.
  ASSERT lv_int8 = 9223372036854775807.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("VALUE literals above 2^53, exact", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CONSTANTS c_max TYPE int8 VALUE 9223372036854775807.
    CLASS-DATA s_neg TYPE int8 VALUE -9007199254740993.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.

FORM value_literal.
  DATA lv_neg TYPE int8 VALUE -9223372036854775807.
  CONSTANTS lc TYPE int8 VALUE 9007199254740993.
  DATA lv_p TYPE p LENGTH 16 VALUE 12345678901234567891.
  WRITE / |{ lcl=>c_max }|.
  WRITE / |{ lcl=>s_neg }|.
  WRITE / |{ lv_neg }|.
  WRITE / |{ lc }|.
  WRITE / |{ lv_p }|.
ENDFORM.

START-OF-SELECTION.
  PERFORM value_literal.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal(
      "9223372036854775807\n-9007199254740993\n-9223372036854775807\n9007199254740993\n12345678901234567891");
  });

  it("int8 to x, right aligned: a short target keeps the last bytes, a long one is zero padded on the left", async () => {
    const code = `
  DATA lv_int8 TYPE int8.
  DATA lv_x2 TYPE x LENGTH 2.
  DATA lv_x4 TYPE x LENGTH 4.
  DATA lv_x8 TYPE x LENGTH 8.
  DATA lv_x16 TYPE x LENGTH 16.

  lv_int8 = 72623859790382856.
  lv_x2 = lv_int8.
  lv_x4 = lv_int8.
  lv_x8 = lv_int8.
  lv_x16 = lv_int8.
  ASSERT lv_x2 = '0708'.
  ASSERT lv_x4 = '05060708'.
  ASSERT lv_x8 = '0102030405060708'.
  ASSERT lv_x16 = '00000000000000000102030405060708'.

  lv_int8 = 9223372036854775807.
  lv_x2 = lv_int8.
  lv_x4 = lv_int8.
  lv_x16 = lv_int8.
  ASSERT lv_x2 = 'FFFF'.
  ASSERT lv_x4 = 'FFFFFFFF'.
  ASSERT lv_x16 = '00000000000000007FFFFFFFFFFFFFFF'.

  lv_int8 = -2.
  lv_x2 = lv_int8.
  lv_x4 = lv_int8.
  lv_x8 = lv_int8.
  lv_x16 = lv_int8.
  ASSERT lv_x2 = 'FFFE'.
  ASSERT lv_x4 = 'FFFFFFFE'.
  ASSERT lv_x8 = 'FFFFFFFFFFFFFFFE'.
  ASSERT lv_x16 = '0000000000000000FFFFFFFFFFFFFFFE'.

  lv_int8 = -9223372036854775808.
  lv_x2 = lv_int8.
  lv_x16 = lv_int8.
  ASSERT lv_x2 = '0000'.
  ASSERT lv_x16 = '00000000000000008000000000000000'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("to c too short, the right end is kept with *", async () => {
    const code = `
    DATA lv_a TYPE int8.
    DATA lv_c TYPE c LENGTH 4.
    lv_a = -9007199254740993.
    lv_c = lv_a.
    WRITE / |[{ lv_c }]|.
    lv_a = 123456.
    lv_c = lv_a.
    WRITE / |[{ lv_c }]|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("[*93-]\n[*456]");
  });

  it("int8 compared with f and p with decimals: the fraction counts", async () => {
    const code = `
    DATA i8 TYPE int8 VALUE 1.
    DATA f TYPE f VALUE '1.5'.
    DATA p TYPE p LENGTH 8 DECIMALS 2 VALUE '1.5'.
    DATA whole TYPE p LENGTH 8 DECIMALS 2 VALUE '1.00'.
    IF i8 = f. WRITE / 'eq f'. ENDIF.
    IF i8 < f. WRITE / 'lt f'. ENDIF.
    IF f > i8. WRITE / 'f gt'. ENDIF.
    IF i8 >= f. WRITE / 'ge f'. ENDIF.
    IF i8 = p. WRITE / 'eq p'. ENDIF.
    IF i8 < p. WRITE / 'lt p'. ENDIF.
    IF p > i8. WRITE / 'p gt'. ENDIF.
    IF i8 = whole. WRITE / 'eq whole'. ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("lt f\nf gt\nlt p\np gt\neq whole");
  });

  it("int8 compared with c with decimals: the c is rounded to int8", async () => {
    const code = `
    DATA i8 TYPE int8 VALUE 1.
    DATA i8two TYPE int8 VALUE 2.
    DATA c15 TYPE c LENGTH 4 VALUE '1.5'.
    DATA c14 TYPE c LENGTH 4 VALUE '1.4'.
    IF i8two = c15. WRITE / 'eq 1.5'. ENDIF.
    IF i8two > c15. WRITE / 'gt 1.5'. ENDIF.
    IF i8 = c14. WRITE / 'eq 1.4'. ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("eq 1.5\neq 1.4");
  });
  it("int8 compared with a field symbol on a p with decimals: exact, in calculation type p", async () => {
    const code = `
    DATA i8 TYPE int8 VALUE 1.
    DATA p TYPE p LENGTH 10 DECIMALS 2 VALUE '1.40'.
    FIELD-SYMBOLS <fs> TYPE any.
    ASSIGN p TO <fs>.
    IF <fs> > i8. WRITE / 'fs gt'. ENDIF.
    IF i8 < <fs>. WRITE / 'lt fs'. ENDIF.
    IF <fs> = i8. WRITE / 'eq'. ENDIF.
    IF <fs> < i8. WRITE / 'fs lt'. ENDIF.
    IF i8 > <fs>. WRITE / 'gt fs'. ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("fs gt\nlt fs");
  });
});