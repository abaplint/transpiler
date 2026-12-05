import {expect} from "chai";
import {ABAP, MemoryConsole} from "../packages/runtime/src/";
import {AsyncFunction, runFiles} from "./_utils";

let abap: ABAP;

// SPRX, a proxy object generating the structure ZPRX_MESSAGE with one CHAR 10 field
const sprx = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_SPRX" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <PROXY_HEADER>
    <item>
     <OBJECT>TABL</OBJECT>
     <OBJ_NAME>ZPRX_MESSAGE</OBJ_NAME>
    </item>
   </PROXY_HEADER>
   <PROXY_DATA>
    <item>
     <OBJECT>TABL</OBJECT>
     <OBJ_NAME>ZPRX_MESSAGE</OBJ_NAME>
     <R3_TYPE>TABL</R3_TYPE>
     <R3_NAME>ZPRX_MESSAGE</R3_NAME>
     <R3_TEXT>Message</R3_TEXT>
    </item>
    <item>
     <OBJECT>TABL</OBJECT>
     <OBJ_NAME>ZPRX_MESSAGE</OBJ_NAME>
     <R3_TYPE>FIEL</R3_TYPE>
     <R3_NAME>TEXT</R3_NAME>
     <R3_SEQNUM>1</R3_SEQNUM>
     <R3_DATATYP>CHAR</R3_DATATYP>
     <R3_LENGTH>10</R3_LENGTH>
    </item>
   </PROXY_DATA>
  </asx:values>
 </asx:abap>
</abapGit>`;

describe("Running Examples - proxy objects, SPRX", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("uses a structure generated from a proxy object", async () => {
    const code = `
DATA message TYPE zprx_message.
message-text = 'hello world, too long'.
WRITE message-text.`;
    const js = await runFiles(abap, [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zprx_message.sprx.xml", contents: sprx}]);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello worl");
  });

});
