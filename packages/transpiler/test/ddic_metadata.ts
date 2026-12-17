import {expect} from "chai";
import {Transpiler} from "../src";
import * as abaplint from "@abaplint/core";
import {IFile} from "../src/types";

async function runFiles(files: IFile[]) {
  const memory = files.map(f => new abaplint.MemoryFile(f.filename, f.contents));
  const reg: abaplint.IRegistry = new abaplint.Registry().addFiles(memory);
  const res = await new Transpiler().run(reg);
  return res.objects;
}

const carridDoma = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_DOMA" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD01V>
    <DOMNAME>ZCARRID</DOMNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <DATATYPE>CHAR</DATATYPE>
    <LENG>000003</LENG>
    <OUTPUTLEN>000003</OUTPUTLEN>
    <CONVEXIT>ALPHA</CONVEXIT>
    <DDTEXT>Airline carrier key</DDTEXT>
   </DD01V>
  </asx:values>
 </asx:abap>
</abapGit>`;

// the data element has the name of its domain
const carridDtel = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_DTEL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD04V>
    <ROLLNAME>ZCARRID</ROLLNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <DOMNAME>ZCARRID</DOMNAME>
    <HEADLEN>05</HEADLEN>
    <SCRLEN1>10</SCRLEN1>
    <SCRLEN2>15</SCRLEN2>
    <SCRLEN3>20</SCRLEN3>
    <DDTEXT>Airline carrier ID</DDTEXT>
    <REPTEXT>Carr.</REPTEXT>
    <SCRTEXT_S>Carrier</SCRTEXT_S>
    <SCRTEXT_M>Airline</SCRTEXT_M>
    <SCRTEXT_L>Airline carrier</SCRTEXT_L>
    <DTELMASTER>E</DTELMASTER>
    <REFKIND>D</REFKIND>
   </DD04V>
  </asx:values>
 </asx:abap>
</abapGit>`;

function flightTabl(tabclass: string, dd09l = "") {
  return `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>ZFLIGHT</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>${tabclass}</TABCLASS>
    <DDTEXT>Flights</DDTEXT>
    <CONTFLAG>A</CONTFLAG>
    <EXCLASS>1</EXCLASS>
   </DD02V>
   ${dd09l}
   <DD03P_TABLE>
    <DD03P>
     <FIELDNAME>CARRID</FIELDNAME>
     <KEYFLAG>X</KEYFLAG>
     <ROLLNAME>ZCARRID</ROLLNAME>
     <ADMINFIELD>0</ADMINFIELD>
     <NOTNULL>X</NOTNULL>
     <COMPTYPE>E</COMPTYPE>
    </DD03P>
    <DD03P>
     <FIELDNAME>CONNID</FIELDNAME>
     <KEYFLAG>X</KEYFLAG>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>N</INTTYPE>
     <INTLEN>000008</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>NUMC</DATATYPE>
     <LENG>000004</LENG>
     <MASK>  NUMC</MASK>
     <DDTEXT>Flight connection</DDTEXT>
    </DD03P>
    <DD03P>
     <FIELDNAME>PRICE</FIELDNAME>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>P</INTTYPE>
     <INTLEN>000008</INTLEN>
     <DATATYPE>DEC</DATATYPE>
     <LENG>000015</LENG>
     <DECIMALS>000002</DECIMALS>
     <MASK>  DEC</MASK>
     <DDTEXT>Airfare</DDTEXT>
    </DD03P>
    <DD03P>
     <FIELDNAME>PLANETYPE</FIELDNAME>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000020</INTLEN>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000010</LENG>
     <MASK>  CHAR</MASK>
     <DDTEXT>Plane type</DDTEXT>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;
}

describe("DDIC metadata for RTTI", () => {

  it("DTEL, field labels and their maximum lengths", async () => {
    const output = await runFiles([
      {filename: "zcarrid.doma.xml", contents: carridDoma},
      {filename: "zcarrid.dtel.xml", contents: carridDtel},
    ]);
    const code = output.find(file => file.filename === "zcarrid.dtel.mjs")!.chunk.getCode();

    expect(code).to.include(`"texts": {"short":"Carrier","medium":"Airline","long":"Airline carrier","heading":"Carr."},`);
    expect(code).to.include(`"textLengths": {"short":10,"medium":15,"long":20,"heading":5},`);
  });

  it("DTEL, domain description and conversion exit are kept with the data element", async () => {
    const output = await runFiles([
      {filename: "zcarrid.doma.xml", contents: carridDoma},
      {filename: "zcarrid.dtel.xml", contents: carridDtel},
    ]);
    const code = output.find(file => file.filename === "zcarrid.dtel.mjs")!.chunk.getCode();

    expect(code).to.include(`"domainDescription": "Airline carrier key",`);
    expect(code).to.include(`"conversionExit": "ALPHA",`);
  });

  it("DOMA, no abap.DDIC entry of its own, it would replace the data element of the same name", async () => {
    const output = await runFiles([
      {filename: "zcarrid.doma.xml", contents: carridDoma},
      {filename: "zcarrid.dtel.xml", contents: carridDtel},
    ]);

    expect(output.map(file => file.filename)).to.not.include("zcarrid.doma.mjs");
    expect(output.filter(file => file.chunk.getCode().includes(`abap.DDIC["ZCARRID"]`)).length).to.equal(1);
    expect(output.some(file => file.chunk.getCode().includes(`"objectType": "DOMA"`))).to.equal(false);
  });

  it("DTEL without domain or labels", async () => {
    const dtel = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_DTEL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD04V>
    <ROLLNAME>ZPLAIN</ROLLNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <DDTEXT>plain</DDTEXT>
    <DTELMASTER>E</DTELMASTER>
    <DATATYPE>CHAR</DATATYPE>
    <LENG>000005</LENG>
   </DD04V>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const output = await runFiles([{filename: "zplain.dtel.xml", contents: dtel}]);
    const code = output[0].chunk.getCode();

    expect(code).to.include(`"textLengths": {},`);
    expect(code).to.include(`"domainDescription": undefined,\n  "conversionExit": undefined,`);
  });

  it("TABL, table category, delivery class and description", async () => {
    const output = await runFiles([
      {filename: "zcarrid.doma.xml", contents: carridDoma},
      {filename: "zcarrid.dtel.xml", contents: carridDtel},
      {filename: "zflight.tabl.xml", contents: flightTabl("TRANSP")},
    ]);
    const code = output.find(file => file.filename === "zflight.tabl.mjs")!.chunk.getCode();

    expect(code).to.include(`"description": "Flights",\n  "tableCategory": "TRANSP",\n  "deliveryClass": "A",`);
    expect(code).to.include(`"changeLogging": false,`);
  });

  it("TABL, log data changes, DD09L-PROTOKOLL", async () => {
    const dd09l = `<DD09L>
    <TABNAME>ZFLIGHT</TABNAME>
    <AS4LOCAL>A</AS4LOCAL>
    <TABKAT>0</TABKAT>
    <TABART>APPL0</TABART>
    <PROTOKOLL>X</PROTOKOLL>
    <BUFALLOW>N</BUFALLOW>
   </DD09L>`;
    const output = await runFiles([
      {filename: "zcarrid.doma.xml", contents: carridDoma},
      {filename: "zcarrid.dtel.xml", contents: carridDtel},
      {filename: "zflight.tabl.xml", contents: flightTabl("TRANSP", dd09l)},
    ]);
    const code = output.find(file => file.filename === "zflight.tabl.mjs")!.chunk.getCode();

    expect(code).to.include(`"deliveryClass": "A",\n  "changeLogging": true,`);
  });

  it("TABL, structure category", async () => {
    const output = await runFiles([
      {filename: "zcarrid.doma.xml", contents: carridDoma},
      {filename: "zcarrid.dtel.xml", contents: carridDtel},
      {filename: "zflight.tabl.xml", contents: flightTabl("INTTAB")},
    ]);
    const code = output.find(file => file.filename === "zflight.tabl.mjs")!.chunk.getCode();

    expect(code).to.include(`"tableCategory": "INTTAB",`);
  });

  it("TABL, built-in typed fields carry their DD03P short text, for any runtime type", async () => {
    const output = await runFiles([
      {filename: "zcarrid.doma.xml", contents: carridDoma},
      {filename: "zcarrid.dtel.xml", contents: carridDtel},
      {filename: "zflight.tabl.xml", contents: flightTabl("TRANSP")},
    ]);
    const code = output.find(file => file.filename === "zflight.tabl.mjs")!.chunk.getCode();

    expect(code).to.include(`new abap.types.Numc({length: 4, description: "Flight connection"})`);
    expect(code).to.include(`new abap.types.Packed({length: 8, decimals: 2, description: "Airfare"})`);
    expect(code).to.include(`new abap.types.Character(10, {"description":"Plane type"})`);
  });

  it("a named type does not take the description of the field it refers to", async () => {
    const output = await runFiles([
      {filename: "zcarrid.doma.xml", contents: carridDoma},
      {filename: "zcarrid.dtel.xml", contents: carridDtel},
      {filename: "zflight.tabl.xml", contents: flightTabl("TRANSP")},
      {filename: "zprice.prog.abap", contents: `TYPES ty_price TYPE zflight-price.
DATA price TYPE ty_price.`},
    ]);
    const code = output.find(file => file.filename === "zprice.prog.mjs")!.chunk.getCode();

    expect(code).to.include("new abap.types.Packed(");
    expect(code).to.not.include("Airfare");
  });

});
