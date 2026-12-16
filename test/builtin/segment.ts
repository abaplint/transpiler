import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Builtin functions - segment", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("segment 1", async () => {
    const code = `
DATA val TYPE string.
val = segment( val = 'hello world' index = 1 sep = | | ).
WRITE val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("segment 2", async () => {
    const code = `
DATA val TYPE string.
val = segment( val = 'hello world' index = 2 sep = | | ).
WRITE val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("world");
  });

  it("segment, negative index", async () => {
    const code = `
DATA val TYPE string.
val = segment( val = 'hello world' index = -1 sep = | | ).
WRITE val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("world");
  });

  it("segment, index from nmin, two digits", async () => {
    const code = `
DATA val TYPE string.
val = segment( val = 'a,b,c,d,e,f,g,h,i,j,k,l' index = nmin( val1 = 12 val2 = 30 ) sep = ',' ).
WRITE val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("l");
  });

  it("segment, empty value raises", async () => {
    const code = `
DATA val TYPE string.
val = segment( val = \`\` index = 1 sep = \`,\` ).
WRITE val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    let raised = "";
    try {
      await f(abap);
    } catch (e) {
      raised = e.toString();
    }
    expect(raised).to.contain("CX_SY_STRG_PAR_VAL");
    expect(abap.console.get()).to.equal("");
  });

  it("segment, empty value, negative index raises", async () => {
    const code = `
DATA val TYPE string.
val = segment( val = \`\` index = -1 sep = \`,\` ).
WRITE val.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    let raised = "";
    try {
      await f(abap);
    } catch (e) {
      raised = e.toString();
    }
    expect(raised).to.contain("CX_SY_STRG_PAR_VAL");
    expect(abap.console.get()).to.equal("");
  });

  it("segment, an empty segment of a value that is not empty", async () => {
    const code = `
DATA val TYPE string.
val = segment( val = \`,b\` index = 1 sep = \`,\` ).
WRITE |[{ val }]|.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("[]");
  });

});
