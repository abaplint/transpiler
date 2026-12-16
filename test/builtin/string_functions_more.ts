import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

async function output(code: string) {
  const js = await run(code);
  const f = new AsyncFunction("abap", js);
  await f(abap);
  return abap.console.get();
}

describe("Builtin functions - substring_from, substring_to, find_end, count_any_not_of, cmax, cmin", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("substring_from", async () => {
    expect(await output(`
WRITE / substring_from( val = 'abcdef' sub = 'cd' ).
WRITE / substring_from( val = 'abcdef' sub = 'cd' len = 3 ).
WRITE / substring_from( val = 'abcdef' regex = 'c.' ).
WRITE / |{ substring_from( val = 'abcdef' sub = 'x' ) }-|.`)).to.equal("cdef\ncde\ncdef\n-");
  });

  it("substring_to", async () => {
    expect(await output(`
WRITE / substring_to( val = 'abcdef' sub = 'cd' ).
WRITE / substring_to( val = 'abcdef' sub = 'cd' len = 2 ).
WRITE / substring_to( val = 'abcabc' sub = 'b' occ = -1 ).
WRITE / |{ substring_to( val = 'abcdef' sub = 'x' ) }-|.`)).to.equal("abcd\ncd\nabcab\n-");
  });

  it("find_end", async () => {
    expect(await output(`
DATA i TYPE i.
i = find_end( val = 'abcdef' sub = 'cd' ).
WRITE / i.
i = find_end( val = 'abcdef' regex = 'b.' ).
WRITE / i.
i = find_end( val = 'abab' sub = 'ab' occ = -1 ).
WRITE / i.
i = find_end( val = 'abab' regex = 'a' off = 1 ).
WRITE / i.
i = find_end( val = 'abcdef' sub = 'x' ).
WRITE / i.`)).to.equal("4\n3\n4\n3\n-1");
  });

  it("count_any_not_of", async () => {
    expect(await output(`
DATA i TYPE i.
i = count_any_not_of( val = 'abcabc' sub = 'a' ).
WRITE / i.
i = count_any_not_of( val = 'abcabc' sub = 'ab' off = 1 len = 3 ).
WRITE / i.`)).to.equal("4\n1");
  });

  it("count_any_of, a character of sub is no pattern and counts once", async () => {
    expect(await output(`
DATA i TYPE i.
i = count_any_of( val = 'a.b.c' sub = '.' ).
WRITE / i.
i = count_any_of( val = 'aab' sub = 'aa' ).
WRITE / i.
i = count_any_of( val = 'abcabc' sub = 'a' off = 1 len = 3 ).
WRITE / i.`)).to.equal("2\n2\n1");
  });

  it("cmax and cmin", async () => {
    expect(await output(`
WRITE / cmax( val1 = 'a' val2 = 'b' ).
WRITE / cmin( val1 = 'a' val2 = 'b' val3 = '0' ).
WRITE / cmax( val1 = 'ab' val2 = 'abc' val3 = 'aa' ).`)).to.equal("b\n0\nabc");
  });

});
