import {expect} from "chai";
import {runSingle} from "./_utils";

describe("Transpile SET DATASET", () => {
  const tests = [
    {abap: "SET DATASET 'f' POSITION 2.",
      js: "position: "},
    {abap: "SET DATASET 'f' POSITION END OF FILE.",
      js: "{endOfFile: true}"},
    {abap: "SET DATASET 'f' ATTRIBUTES attr.",
      js: `throw new Error("SetDataset ATTRIBUTES, not supported, transpiler");`},
  ];

  for (const test of tests) {
    it(test.abap, async () => {
      expect(await runSingle(test.abap, {ignoreSyntaxCheck: true})).to.include(test.js);
    });
  }
});
