import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

async function expectValue(code: string, expected: string) {
  const js = await run(code);
  const f = new AsyncFunction("abap", js);
  await f(abap);
  expect(abap.console.get()).to.equal(expected);
}

async function expectThrows(code: string, exception: string) {
  const js = await run(code);
  const f = new AsyncFunction("abap", js);
  try {
    await f(abap);
    expect.fail("expected " + exception);
  } catch (e) {
    expect(e.toString()).to.contain(exception);
  }
}

describe("Builtin functions - contains, find and shift_right options", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("contains, case = abap_false", async () => {
    await expectValue(`
DATA lv TYPE string.
lv = boolc( contains( val = \`ABAP\` sub = \`ap\` case = abap_false ) ).
WRITE / lv.
lv = boolc( contains( val = \`ABAP\` sub = \`ap\` ) ).
WRITE / lv.
lv = boolc( contains( val = \`Hello\` start = \`he\` case = abap_false ) ).
WRITE / lv.
lv = boolc( contains( val = \`Hello\` end = \`LO\` case = abap_false ) ).
WRITE / lv.
lv = boolc( contains( val = \`ABC\` regex = \`b\` case = abap_false ) ).
WRITE / lv.`, "X\n \nX\nX\nX");
  });

  it("contains, off and len", async () => {
    await expectValue(`
DATA lv TYPE string.
lv = boolc( contains( val = \`abcdef\` sub = \`ab\` off = 1 ) ).
WRITE / lv.
lv = boolc( contains( val = \`abcdef\` sub = \`cd\` off = 1 len = 3 ) ).
WRITE / lv.
lv = boolc( contains( val = \`abcdef\` sub = \`cd\` off = 1 len = 2 ) ).
WRITE / lv.`, " \nX\n ");
  });

  it("contains, occ", async () => {
    await expectValue(`
DATA lv TYPE string.
lv = boolc( contains( val = \`a-b-c\` sub = \`-\` occ = 2 ) ).
WRITE / lv.
lv = boolc( contains( val = \`a-b-c\` sub = \`-\` occ = 3 ) ).
WRITE / lv.
lv = boolc( contains( val = \`xxy\` start = \`x\` occ = 2 ) ).
WRITE / lv.
lv = boolc( contains( val = \`xxy\` start = \`x\` occ = 3 ) ).
WRITE / lv.`, "X\n \nX\n ");
  });

  it("contains, off out of bounds", async () => {
    await expectThrows(`
DATA lv TYPE string.
lv = boolc( contains( val = \`abc\` sub = \`a\` off = 10 ) ).`, "CX_SY_RANGE_OUT_OF_BOUNDS");
  });

  it("find, len", async () => {
    await expectValue(`
DATA lv TYPE i.
lv = find( val = \`abcabc\` sub = \`c\` len = 2 ).
WRITE / lv.
lv = find( val = \`abcabc\` sub = \`c\` len = 3 ).
WRITE / lv.
lv = find( val = \`abcabc\` sub = \`a\` off = 1 len = 4 ).
WRITE / lv.`, "-1\n2\n3");
  });

  it("find, regex with off and len", async () => {
    await expectValue(`
DATA lv TYPE i.
lv = find( val = \`abcabc\` regex = \`b\` off = 2 ).
WRITE / lv.
lv = find( val = \`abcabc\` regex = \`c\` off = 3 len = 1 ).
WRITE / lv.`, "4\n-1");
  });

  it("find, len out of bounds", async () => {
    await expectThrows(`
DATA lv TYPE i.
lv = find( val = \`abc\` sub = \`a\` off = 1 len = 5 ).`, "CX_SY_RANGE_OUT_OF_BOUNDS");
  });

  it("shift_right, places and circular", async () => {
    await expectValue(`
DATA lv TYPE string.
lv = shift_right( val = \`abcdef\` places = 2 ).
WRITE / lv.
lv = shift_right( val = \`abcdef\` circular = 2 ).
WRITE / lv.`, "abcd\nefabcd");
  });

  it("shift_right, places out of bounds", async () => {
    await expectThrows(`
DATA lv TYPE string.
lv = shift_right( val = \`abc\` places = 5 ).`, "CX_SY_RANGE_OUT_OF_BOUNDS");
  });

});
