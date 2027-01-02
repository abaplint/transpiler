import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Arithmetic with a text operand", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  const tests: {name: string, code: string, expected: string}[] = [
    {name: "string / integer", code: `s = '750'.
s = s / 1000.`, expected: "0.75 "},
    {name: "string * integer", code: `s = '4.2'.
s = s * 1.`, expected: "4.2 "},
    {name: "string + integer", code: `s = '4.2'.
s = s + 1.`, expected: "5.2 "},
    {name: "string - integer", code: `s = '4.2'.
s = s - 1.`, expected: "3.2 "},
    {name: "string * string", code: `s = '1.5'.
s = s * s.`, expected: "2.25 "},
    {name: "negative sign", code: `s = '4.2'.
s = - s.`, expected: "4.2-"},
    {name: "MOD keeps the decimals exact", code: `s = '4.2'.
s = s MOD 1.`, expected: "0.2 "},
    {name: "DIV is exact", code: `s = '4.2'.
s = s DIV '0.1'.`, expected: "42 "},
    {name: "c / integer", code: `c = '10'.
s = c / 4.`, expected: "2.5 "},
    {name: "n + integer", code: `n = '0004'.
s = n + 1.`, expected: "5 "},
    {name: "n / integer", code: `n = '0004'.
s = n / 8.`, expected: "0.5 "},
    {name: "n with more digits than a double holds", code: `long = '99999999999999999998'.
long = long + 1.
s = long.`, expected: "99999999999999999999"},
    {name: "blank string + integer", code: `s = \`\`.
s = s + 1.`, expected: "1 "},
    {name: "field symbol / integer", code: `ASSIGN s TO <s>.
s = '1'.
s = <s> / 8.`, expected: "0.125 "},
    {name: "the result can be compared with an integer", code: `s = '750'.
s = s / 1000.
IF s < 1.
  s = 'less'.
ENDIF.`, expected: "less"},
    {name: "a float operand still gives a float", code: `s = '4.5'.
f = 1.
s = s + f.`, expected: "5.5000000000000000E+00"},
    {name: "a float target gets the value", code: `s = '1'.
f = s / 4.
s = f.`, expected: "2.5000000000000000E-01"},
    {name: "rounded to an integer target", code: `s = '4.6'.
i = s * 2.
s = i.`, expected: "9 "},
  ];

  for (const test of tests) {
    it(test.name, async () => {
      const code = `
DATA s TYPE string.
DATA c TYPE c LENGTH 10.
DATA n TYPE n LENGTH 4.
DATA long TYPE n LENGTH 20.
DATA f TYPE f.
DATA i TYPE i.
FIELD-SYMBOLS <s> TYPE string.
${test.code}
WRITE / |[{ s }]|.`;
      const js = await run(code);
      const f = new AsyncFunction("abap", js);
      await f(abap);
      expect(abap.console.get()).to.equal("[" + test.expected + "]");
    });
  }

  it("a comma is not a decimal separator", async () => {
    const code = `
DATA s TYPE string.
s = '1,5'.
s = s / 2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    let failed = false;
    try {
      await f(abap);
    } catch {
      failed = true;
    }
    expect(failed).to.equal(true);
  });

});
