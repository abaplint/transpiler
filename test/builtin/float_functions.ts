import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Builtin functions - floating point functions with a decfloat argument", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  const functions = ["exp", "log", "log10", "sqrt", "sign"];
  for (const name of functions) {
    for (const type of ["decfloat16", "decfloat34"]) {
      it(`${name}( ) of a ${type} gives the same as of a float`, async () => {
        const code = `
DATA dec TYPE ${type}.
DATA float TYPE f.
DATA expected TYPE f.
DATA result TYPE f.
FIELD-SYMBOLS <dec> TYPE ${type}.
dec = '0.5'.
float = '0.5'.
expected = ${name}( float ).
result = ${name}( dec ).
ASSERT result = expected.
ASSIGN dec TO <dec>.
result = ${name}( <dec> ).
ASSERT result = expected.`;
        const js = await run(code);
        const f = new AsyncFunction("abap", js);
        await f(abap);
      });
    }
  }

  it("sqrt( ) and exp( ) of a decfloat34, known values", async () => {
    const code = `
DATA dec TYPE decfloat34.
DATA result TYPE p LENGTH 10 DECIMALS 4.
dec = '6.25'.
result = sqrt( dec ).
WRITE / |{ result }|.
dec = '0.5'.
result = exp( dec ).
WRITE / |{ result }|.
dec = '-0.5'.
result = exp( dec ).
WRITE / |{ result }|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2.5000\n1.6487\n0.6065");
  });

});
