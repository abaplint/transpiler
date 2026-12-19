import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "ipow.prog.abap", contents}]);
}

describe("Builtin functions - ipow", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("basic", async () => {
    const code = `DATA val TYPE i.
val = ipow( base = 4 exp = 3 ).
WRITE val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("64");
  });

  it("larger", async () => {
    const code = `DATA val TYPE i.
val = ipow( base = 4 exp = 10 ).
WRITE val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1048576");
  });

  it("keeps int8 powers exact", async () => {
    const code = `DATA base TYPE int8 VALUE 3.
DATA result TYPE int8.
FIELD-SYMBOLS <base> TYPE int8.
ASSIGN base TO <base>.
result = ipow( base = <base> exp = 39 ).
ASSERT |{ result }| = '4052555153018976267'.
base = 7.
result = ipow( base = base exp = 20 ).
ASSERT |{ result }| = '79792266297612001'.
base = -2.
result = ipow( base = base exp = 63 ).
ASSERT |{ result }| = '-9223372036854775808'.
base = 0.
result = ipow( base = base exp = 0 ).
ASSERT result = 1.
base = -1.
result = ipow( base = base exp = 2147483647 ).
ASSERT result = -1.`;
    const js = await run(code);
    await new AsyncFunction("abap", js)(abap);
  });

  it("raises arithmetic overflow for an out-of-range int8 power", async () => {
    const js = await run(`DATA base TYPE int8 VALUE 2.
DATA result TYPE int8.
result = ipow( base = base exp = 2147483647 ).`);
    class ArithmeticOverflow extends Error {}
    abap.Classes["CX_SY_ARITHMETIC_OVERFLOW"] = ArithmeticOverflow;
    try {
      await new AsyncFunction("abap", js)(abap);
      expect.fail("expected arithmetic overflow");
    } catch (error) {
      expect(error).to.be.instanceOf(ArithmeticOverflow);
    }
  });

});
