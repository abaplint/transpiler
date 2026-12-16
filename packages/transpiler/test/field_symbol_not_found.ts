import {expect} from "chai";
import * as abaplint from "@abaplint/core";
import {Transpiler} from "../src";

async function transpileIgnoringSyntax(filename: string, contents: string) {
  const reg = new abaplint.Registry().addFile(new abaplint.MemoryFile(filename, contents));
  return new Transpiler({ignoreSyntaxCheck: true}).run(reg);
}

describe("Field symbol that is not defined", () => {

  // the syntax check refuses the generic REF TO any, so no field symbol is defined: the error
  // names the file and line, a library such as open-abap-core is not covered by the syntax check
  it("the error names the file and the line", async () => {
    const abap = `FORM foo.
  DATA lv TYPE i.
  FIELD-SYMBOLS <any> TYPE REF TO any.
ENDFORM.`;
    let message = "";
    try {
      await transpileIgnoringSyntax("zfoobar.prog.abap", abap);
    } catch (e) {
      message = (e as Error).message;
    }
    expect(message).to.equal("FieldSymbolTranspiler, var not found, \"<any>\", zfoobar.prog.abap, line: 3");
  });

});
