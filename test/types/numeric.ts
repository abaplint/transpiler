import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src/";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfloat.prog.abap", contents}]);
}

describe("Running Examples - Numeric type", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("Numeric, initial", async () => {
    const code = `
DATA num TYPE n LENGTH 3.
ASSERT num IS INITIAL.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Numeric, not initial", async () => {
    const code = `
DATA num TYPE n LENGTH 3.
num = 1.
ASSERT num IS NOT INITIAL.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("converts to the length of a numeric section before writing it", async () => {
    const code = `
DATA num TYPE n LENGTH 5.
num = '00123'.
num(2) = 7.
ASSERT num = '07123'.
num = '00123'.
num+1(2) = '9'.
ASSERT num = '00923'.
num = '00123'.
num+1(3) = '9'.
ASSERT num = '00093'.
num = '12345'.
num+2(2) = '678'.
ASSERT num = '12785'.
num+3 = '9'.
ASSERT num = '12709'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("preserves blanks outside a numeric section", async () => {
    const code = `
DATA num TYPE n LENGTH 5 VALUE '00123'.
DATA text TYPE string.
SHIFT num BY 2 PLACES.
num+1(2) = '9'.
CONCATENATE num '|' INTO text RESPECTING BLANKS.
ASSERT text = '109  |'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("numeric, offset", async () => {
    const code = `
DATA: lv_str TYPE string,
      lv_tmp TYPE n LENGTH 10.
lv_tmp = '0123456789'.
CONCATENATE lv_tmp+1 lv_str INTO lv_str.
WRITE lv_str.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("123456789");
  });

  it("numeric, offset and length", async () => {
    const code = `
DATA: lv_str TYPE string,
      lv_tmp TYPE n LENGTH 10.
lv_tmp = '0123456789'.
CONCATENATE lv_tmp+1(2) lv_str INTO lv_str.
WRITE lv_str.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("12");
  });

  it("numeric, from float", async () => {
    const code = `
DATA lv_offset TYPE n LENGTH 5.
DATA lv_float TYPE f.
lv_float = 100.
lv_offset = lv_float.
WRITE lv_offset.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("00100");
  });

  it("numeric, set from method", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES ty TYPE n LENGTH 3.
    CLASS-METHODS foo IMPORTING bar TYPE ty.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    WRITE bar.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>foo( '111' ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("111");
  });

  it("numeric, set from empty string", async () => {
    const code = `
DATA foo TYPE string.
DATA numc TYPE n LENGTH 10.
numc = foo.
ASSERT numc = '0000000000'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("numeric, set from N", async () => {
    const code = `
DATA foo TYPE n LENGTH 1.
foo = 'N'.
ASSERT foo = '0'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("numeric, set from N1", async () => {
    const code = `
DATA foo TYPE n LENGTH 2.
foo = 'N1'.
ASSERT foo = '01'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

});
