import {expect} from "chai";
import {Transpiler} from "../src";
import * as abaplint from "@abaplint/core";
import {IFile, ITranspilerOptions} from "../src/types";

const AsyncFunction = Object.getPrototypeOf(async () => undefined).constructor as
  new (...args: string[]) => (abap: unknown) => Promise<void>;

async function runFiles(files: IFile[]) {
  const memory = files.map(f => new abaplint.MemoryFile(f.filename, f.contents));
  const reg: abaplint.IRegistry = new abaplint.Registry().addFiles(memory);
  const res = await new Transpiler().run(reg);
  return res.objects;
}

async function runResult(files: IFile[], options?: ITranspilerOptions) {
  const memory = files.map(f => new abaplint.MemoryFile(f.filename, f.contents));
  const reg: abaplint.IRegistry = new abaplint.Registry().addFiles(memory);
  return new Transpiler(options).run(reg);
}

const w3miXML = (name: string, params = "") => `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_W3MI" serializer_version="v2.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <NAME>${name}</NAME>
   <TEXT>test</TEXT>
   <PARAMS>${params}
   </PARAMS>
  </asx:values>
 </asx:abap>
</abapGit>`;

const t000 = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>T000</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
    <DDTEXT>T000</DDTEXT>
    <CONTFLAG>A</CONTFLAG>
    <EXCLASS>1</EXCLASS>
   </DD02V>
   <DD09L>
    <TABNAME>T000</TABNAME>
    <AS4LOCAL>A</AS4LOCAL>
    <TABKAT>0</TABKAT>
    <TABART>APPL0</TABART>
    <BUFALLOW>N</BUFALLOW>
   </DD09L>
   <DD03P_TABLE>
    <DD03P>
     <TABNAME>T000</TABNAME>
     <FIELDNAME>MANDT</FIELDNAME>
     <DDLANGUAGE>E</DDLANGUAGE>
     <POSITION>0001</POSITION>
     <KEYFLAG>X</KEYFLAG>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000006</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000003</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
    <DD03P>
     <TABNAME>T000</TABNAME>
     <FIELDNAME>CCCATEGORY</FIELDNAME>
     <DDLANGUAGE>E</DDLANGUAGE>
     <POSITION>0002</POSITION>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000002</INTLEN>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000001</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
    <DD03P>
     <TABNAME>T000</TABNAME>
     <FIELDNAME>CCNOCLIIND</FIELDNAME>
     <DDLANGUAGE>E</DDLANGUAGE>
     <POSITION>0003</POSITION>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000002</INTLEN>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000001</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;

const sicfXML = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_SICF" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <URL>/zfoo/</URL>
   <ICFSERVICE>
    <ICF_NAME>ZFOO</ICF_NAME>
   </ICFSERVICE>
  </asx:values>
 </asx:abap>
</abapGit>`;

// WWWPARAMS, built from its field list rather than pasted, because only the
// four key and data fields matter here
const wwwparams = (() => {
  const fields = [
    {name: "RELID", key: "X", len: 2},
    {name: "OBJID", key: "X", len: 32},
    {name: "NAME", key: "X", len: 32},
    {name: "VALUE", key: " ", len: 255},
  ];
  const rows = fields.map((f, index) => `    <DD03P>
     <TABNAME>WWWPARAMS</TABNAME>
     <FIELDNAME>${f.name}</FIELDNAME>
     <DDLANGUAGE>E</DDLANGUAGE>
     <POSITION>000${index + 1}</POSITION>
     <KEYFLAG>${f.key}</KEYFLAG>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>${String(f.len * 2).padStart(6, "0")}</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>${String(f.len).padStart(6, "0")}</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>`).join("\n");
  return `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>WWWPARAMS</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
    <DDTEXT>WWWPARAMS</DDTEXT>
    <CONTFLAG>A</CONTFLAG>
    <EXCLASS>1</EXCLASS>
   </DD02V>
   <DD09L>
    <TABNAME>WWWPARAMS</TABNAME>
    <AS4LOCAL>A</AS4LOCAL>
    <TABKAT>0</TABKAT>
    <TABART>APPL0</TABART>
    <BUFALLOW>N</BUFALLOW>
   </DD09L>
   <DD03P_TABLE>
${rows}
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;
})();

const tadir = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>TADIR</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
    <DDTEXT>TADIR</DDTEXT>
    <CONTFLAG>A</CONTFLAG>
    <EXCLASS>1</EXCLASS>
   </DD02V>
   <DD09L>
    <TABNAME>TADIR</TABNAME>
    <AS4LOCAL>A</AS4LOCAL>
    <TABKAT>0</TABKAT>
    <TABART>APPL0</TABART>
    <BUFALLOW>N</BUFALLOW>
   </DD09L>
   <DD03P_TABLE>
    <DD03P>
     <TABNAME>TADIR</TABNAME>
     <FIELDNAME>PGMID</FIELDNAME>
     <DDLANGUAGE>E</DDLANGUAGE>
     <POSITION>0001</POSITION>
     <KEYFLAG>X</KEYFLAG>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000008</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000004</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
    <DD03P>
     <TABNAME>TADIR</TABNAME>
     <FIELDNAME>OBJECT</FIELDNAME>
     <DDLANGUAGE>E</DDLANGUAGE>
     <POSITION>0002</POSITION>
     <KEYFLAG>X</KEYFLAG>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000008</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000004</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
    <DD03P>
     <TABNAME>TADIR</TABNAME>
     <FIELDNAME>OBJ_NAME</FIELDNAME>
     <DDLANGUAGE>E</DDLANGUAGE>
     <POSITION>0003</POSITION>
     <KEYFLAG>X</KEYFLAG>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000080</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000040</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
    <DD03P>
     <TABNAME>TADIR</TABNAME>
     <FIELDNAME>DEVCLASS</FIELDNAME>
     <DDLANGUAGE>E</DDLANGUAGE>
     <POSITION>0004</POSITION>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000060</INTLEN>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000030</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;

const reposrc = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>REPOSRC</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
    <DDTEXT>REPOSRC</DDTEXT>
    <CONTFLAG>A</CONTFLAG>
    <EXCLASS>1</EXCLASS>
   </DD02V>
   <DD09L>
    <TABNAME>REPOSRC</TABNAME>
    <AS4LOCAL>A</AS4LOCAL>
    <TABKAT>0</TABKAT>
    <TABART>APPL0</TABART>
    <BUFALLOW>N</BUFALLOW>
   </DD09L>
   <DD03P_TABLE>
    <DD03P>
     <TABNAME>REPOSRC</TABNAME>
     <FIELDNAME>PROGNAME</FIELDNAME>
     <DDLANGUAGE>E</DDLANGUAGE>
     <POSITION>0001</POSITION>
     <KEYFLAG>X</KEYFLAG>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000080</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000040</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
    <DD03P>
     <TABNAME>REPOSRC</TABNAME>
     <FIELDNAME>DATA</FIELDNAME>
     <DDLANGUAGE>E</DDLANGUAGE>
     <POSITION>0002</POSITION>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>g</INTTYPE>
     <INTLEN>000000</INTLEN>
     <DATATYPE>STRG</DATATYPE>
     <LENG>000000</LENG>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;

describe("Files", () => {

  it("Two reports", async () => {
    const file1 = {filename: "zfoo1.prog.abap", contents: "WRITE '1'."};
    const file2 = {filename: "zfoo2.prog.abap", contents: "WRITE '2'."};

    const output = await runFiles([file1, file2]);

    expect(output.length).to.equal(2);
    expect(output[0].filename).to.equal("zfoo1.prog.mjs");
    expect(output[1].filename).to.equal("zfoo2.prog.mjs");
  });

  it("Full path file name", async () => {
    const filename = "C:\\Users\\foobar\\git\\transpiler\\packages\\abap-loader\\build\\test\\zprogram.prog.abap";
    const file1 = {filename, contents: "WRITE '1'."};

    const output = await runFiles([file1]);

    expect(output.length).to.equal(1);
    expect(output[0].filename).to.contain("zprogram.prog.mjs");
  });

  it("Global Class", async () => {
    const filename = "zcl_index.clas.abap";
    const contents = `
CLASS zcl_index DEFINITION PUBLIC.
ENDCLASS.
CLASS zcl_index IMPLEMENTATION.
ENDCLASS.
`;
    const file1 = {filename, contents};

    const output = await runFiles([file1]);

    expect(output.length).to.equal(1);
    expect(output[0].chunk.getCode()).to.include("zcl_index");
    expect(output[0].exports.length).to.equal(1);
    expect(output[0].exports[0]).to.equal("zcl_index");
  });

  it("Global Class and testclasses", async () => {
    const filename1 = "zcl_index.clas.abap";
    const contents1 = `
CLASS zcl_index DEFINITION PUBLIC.
ENDCLASS.
CLASS zcl_index IMPLEMENTATION.
ENDCLASS.
`;
    const file1 = {filename: filename1, contents: contents1};

    const filename2 = "zcl_index.clas.testclasses.abap";
    const contents2 = `
    CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS FINAL.
    PRIVATE SECTION.
      METHODS test FOR TESTING.
  ENDCLASS.

  CLASS ltcl_test IMPLEMENTATION.
    METHOD test.
      DATA foo TYPE REF TO zcl_index.
      CREATE OBJECT foo.
    ENDMETHOD.
  ENDCLASS.
`;
    const file2 = {filename: filename2, contents: contents2};

    const output = await runFiles([file1, file2]);

    expect(output.length).to.equal(2);
    expect(output[0].chunk.getCode()).to.include("zcl_index");
    expect(output[0].exports.length).to.equal(1, "one export expected, global class");
    expect(output[0].requires.length).to.equal(0, "no requires from global class");

    expect(output[1].chunk.getCode()).to.include("ltcl_test");
    expect(output[1].exports.length).to.equal(1, "one export expected, testclass");
    expect(output[1].requires.length).to.equal(1); // the global class
  });

  it("Global Class implementing global intf", async () => {
    const filename1 = "zcl_index.clas.abap";
    const contents1 = `
CLASS zcl_index DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES zif_index.
ENDCLASS.
CLASS zcl_index IMPLEMENTATION.
  METHOD zif_index~bar.
  ENDMETHOD.
ENDCLASS.`;

    const filename2 = "zif_index.intf.abap";
    const contents2 = `
INTERFACE zif_index PUBLIC.
  METHODS bar IMPORTING foo TYPE i DEFAULT 25.
ENDINTERFACE.`;

    const file1 = {filename: filename1, contents: contents1};
    const file2 = {filename: filename2, contents: contents2};

    const output = await runFiles([file1, file2]);

    expect(output.length).to.equal(2);
    expect(output[0].chunk.getCode()).to.include("zcl_index");
  });

  it("Global Class implementing global intf, whitespace lookup default parameter value", async () => {
    const filename1 = "zcl_index.clas.abap";
    const contents1 = `
CLASS zcl_index DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES zif_index.
ENDCLASS.



CLASS zcl_index IMPLEMENTATION.
  METHOD zif_index~bar.
  ENDMETHOD.
ENDCLASS.`;

    const filename2 = "zif_index.intf.abap";
// note how the method is defined at the postion between ENDCLASS and CLASS IMPLEMENTAION above,
    const contents2 = `
INTERFACE zif_index PUBLIC.



  METHODS bar IMPORTING foo TYPE abap_bool DEFAULT abap_true.
ENDINTERFACE.`;

    const file1 = {filename: filename1, contents: contents1};
    const file2 = {filename: filename2, contents: contents2};

    const output = await runFiles([file1, file2]);

    expect(output.length).to.equal(2);
  });

  it("Global TABL", async () => {
    const file1 = {filename: "t000.tabl.xml", contents: t000};
    const output = await runFiles([file1]);
    expect(output.length).to.equal(1);
    expect(output[0].chunk.getCode()).to.include("T000");
  });

  it("keeps shared DDIC type construction lazy and memoized", async () => {
    const result = await runResult([{filename: "t000.tabl.xml", contents: t000}]);
    const code = result.objects[0].chunk.getCode();
    const calls: string[] = [];
    const types = new Proxy({}, {
      get: (_target, name: string | symbol) => class {
        public constructor(..._args: unknown[]) {
          calls.push(String(name));
        }
      },
    });
    const abap = {DDIC: {} as Record<string, {type: () => object}>, types};
    const run = new AsyncFunction("abap", code);
    await run(abap);
    expect(calls).to.deep.equal([]);

    const typeFactory = abap.DDIC.T000.type;
    const first = typeFactory();
    expect(calls.length).to.be.greaterThan(0);
    const callCount = calls.length;
    const second = typeFactory();
    expect(second).to.equal(first);
    expect(calls.length).to.equal(callCount);
  });

  it("Global PINF is skipped", async () => {
    const file1 = {
      filename: "zif_package.pinf.xml",
      contents: `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_PINF" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
  </asx:values>
 </asx:abap>
</abapGit>`,
    };

    const output = await runFiles([file1]);

    expect(output.length).to.equal(0);
  });

  it("Global CHKO, CHKC and CHKV are skipped", async () => {
    const output = await runFiles([
      {filename: "zchko.chko.json", contents: `{"formatVersion": "1", "header": {"description": "test", "originalLanguage": "en"}}`},
      {filename: "zchkc.chkc.json", contents: `{"formatVersion": "1", "header": {"description": "test", "originalLanguage": "en"}}`},
      {filename: "zchkv.chkv.json", contents: `{"formatVersion": "1", "header": {"description": "test", "originalLanguage": "en"}}`},
    ]);

    expect(output.length).to.equal(0);
  });

  it("populate TADIR", async () => {
    const result = await runResult([
      {filename: "tadir.tabl.xml", contents: tadir},
      {filename: "zfoo.prog.abap", contents: "WRITE '1'."},
    ]);

    expect(result.databaseSetup.insert).to.include(
      `INSERT INTO "tadir" ("pgmid", "object", "obj_name", "devclass", "korrnum", ` +
      `"srcsystem", "delflag", "genflag", "edtflag", "masterlang")
      VALUES ('R3TR', 'PROG', 'ZFOO', '$TMP', '', 'ABC', '', '', '', 'E');`);
  });

  it("skip populate TADIR", async () => {
    const result = await runResult([
      {filename: "tadir.tabl.xml", contents: tadir},
      {filename: "zfoo.prog.abap", contents: "WRITE '1'."},
    ], {populateTables: {tadir: false}});

    expect(result.databaseSetup.insert.some(i => i.includes(`INSERT INTO "tadir"`))).to.equal(false);
  });

  it("SICF, no rows without the ICF tables", async () => {
    const result = await runResult([
      {filename: "zfoo.sicf.xml", contents: sicfXML},
      {filename: "zfoo.prog.abap", contents: "WRITE '1'."},
    ]);

    expect(result.databaseSetup.insert.some(i => i.includes(`"icf`))).to.equal(false);
  });

  it("SICF, skip populate", async () => {
    const result = await runResult([
      {filename: "icfservice.tabl.xml", contents: t000},
      {filename: "zfoo.sicf.xml", contents: sicfXML},
      {filename: "zfoo.prog.abap", contents: "WRITE '1'."},
    ], {populateTables: {sicf: false}});

    expect(result.databaseSetup.insert.some(i => i.includes(`"icfservice"`))).to.equal(false);
  });

  it("SICF, populated when ICFSERVICE exists", async () => {
    const result = await runResult([
      {filename: "icfservice.tabl.xml", contents: t000},
      {filename: "zfoo.sicf.xml", contents: sicfXML},
      {filename: "zfoo.prog.abap", contents: "WRITE '1'."},
    ]);

    expect(result.databaseSetup.insert).to.include(
      `INSERT INTO "icfservice" ("icf_name", "icfparguid", "icfnodguid", "orig_name", "icfaltnme") VALUES (` +
      `'ZFOO', '0000000000000000000000001', '0000000000000000000000002', 'zfoo', '');`);
  });

  it("does not retain empty database population statements", async () => {
    const result = await runResult([
      {filename: "zfoo.prog.abap", contents: "WRITE '1'."},
    ]);

    expect(result.databaseSetup.insert.length).to.equal(0);
    expect(result.initializationScript).to.not.include("insert.push(``)");
  });

  it("populate REPOSRC for PROG", async () => {
    const result = await runResult([
      {filename: "reposrc.tabl.xml", contents: reposrc},
      {filename: "zfoo.prog.abap", contents: "WRITE '1'."},
    ]);

    expect(result.databaseSetup.insert).to.include(
      `INSERT INTO reposrc (progname, data) VALUES ('ZFOO                                    ', 'WRITE ''1''.');`);
  });

  it("Global INTF + CLAS, static method from interface", async () => {
    const filename1 = "if_system_uuid_rfc4122_static.intf.abap";
    const contents1 = `INTERFACE if_system_uuid_rfc4122_static PUBLIC.
  CLASS-METHODS create_uuid_c36_by_version
    IMPORTING
      version TYPE i
    RETURNING
      VALUE(uuid) TYPE string.
ENDINTERFACE.`;
    const file1 = {filename: filename1, contents: contents1};

    const filename2 = "cl_system_uuid.clas.abap";
    const contents2 = `CLASS cl_system_uuid DEFINITION PUBLIC.
    PUBLIC SECTION.
      INTERFACES if_system_uuid_rfc4122_static.
  ENDCLASS.
  CLASS cl_system_uuid IMPLEMENTATION.
    METHOD if_system_uuid_rfc4122_static~create_uuid_c36_by_version.
      WRITE 'hello'.
    ENDMETHOD.
  ENDCLASS.`;
    const file2 = {filename: filename2, contents: contents2};

    const output = await runFiles([file1, file2]);

    expect(output.length).to.equal(2);
    const code = output[1].chunk.getCode();
    expect(code).to.include("static async");
  });

  it("DTEL + DOMA", async () => {
    const filename1 = "zfixedval.doma.xml";
    const contents1 = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_DOMA" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD01V>
    <DOMNAME>ZFIXEDVAL</DOMNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <DATATYPE>CHAR</DATATYPE>
    <LENG>000001</LENG>
    <OUTPUTLEN>000001</OUTPUTLEN>
    <VALEXI>X</VALEXI>
    <DDTEXT>test</DDTEXT>
   </DD01V>
   <DD07V_TAB>
    <DD07V>
     <VALPOS>0001</VALPOS>
     <DDLANGUAGE>E</DDLANGUAGE>
     <DOMVALUE_L>F</DOMVALUE_L>
     <DDTEXT>fixed</DDTEXT>
    </DD07V>
    <DD07V>
     <VALPOS>0002</VALPOS>
     <DDLANGUAGE>E</DDLANGUAGE>
     <DOMVALUE_L>1</DOMVALUE_L>
     <DOMVALUE_H>9</DOMVALUE_H>
     <DDTEXT>numbers</DDTEXT>
    </DD07V>
   </DD07V_TAB>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const file1 = {filename: filename1, contents: contents1};

    const filename2 = "zdtel.dtel.xml";
    const contents2 = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_DTEL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD04V>
    <ROLLNAME>ZDTEL</ROLLNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <DOMNAME>ZFIXEDVAL</DOMNAME>
    <HEADLEN>55</HEADLEN>
    <SCRLEN1>10</SCRLEN1>
    <SCRLEN2>20</SCRLEN2>
    <SCRLEN3>40</SCRLEN3>
    <DDTEXT>sdfsd</DDTEXT>
    <REPTEXT>sdfsd</REPTEXT>
    <SCRTEXT_S>sdfsd</SCRTEXT_S>
    <SCRTEXT_M>sdfsd</SCRTEXT_M>
    <SCRTEXT_L>sdfsd</SCRTEXT_L>
    <DTELMASTER>E</DTELMASTER>
    <REFKIND>D</REFKIND>
   </DD04V>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const file2 = {filename: filename2, contents: contents2};

    const output = await runFiles([file1, file2]);

    const dtelType = `(() => { let _t; return () => ` +
      `(_t ??= new abap.types.Character(1, {"qualifiedName":"ZDTEL","ddicName":"ZDTEL","description":"sdfsd"})); })()`;
    const expected = `abap.DDIC["ZDTEL"] = {
  "objectType": "DTEL",
  "type": ${dtelType},
  "domain": "ZFIXEDVAL",
  "datatype": "CHAR",
  "length": 1,
  "decimals": undefined,
  "fixedValues": [{"description":"fixed","low":"F","language":"E"},{"description":"numbers","low":"1","high":"9","language":"E"}],
  "description": "sdfsd",
  "texts": {"short":"sdfsd","medium":"sdfsd","long":"sdfsd","heading":"sdfsd"},
  "textLengths": {"short":10,"medium":20,"long":40,"heading":55},
  "domainDescription": "test",
  "conversionExit": undefined,
};`;

    expect(output.length).to.equal(1);
    const code = output[0].chunk.getCode();
    expect(code).to.equal(expected);
  });

  it("qualified names", async () => {
    const filename1 = "zif_aff_intf_v1.intf.abap";
    const contents1 = `INTERFACE zif_aff_intf_v1 PUBLIC.
    TYPES: BEGIN OF ty_main,
             header TYPE zif_aff_types_v1=>ty_header_60_src,
           END OF ty_main.
  ENDINTERFACE.`;
    const file1 = {filename: filename1, contents: contents1};

    const filename2 = "zif_aff_types_v1.intf.abap";
    const contents2 = `INTERFACE zif_aff_types_v1 PUBLIC.
  TYPES ty_description_60 TYPE c LENGTH 60.
  TYPES: BEGIN OF ty_header_60_src,
           description TYPE ty_description_60,
         END OF ty_header_60_src.
ENDINTERFACE.`;
    const file2 = {filename: filename2, contents: contents2};

    const filename3 = "zif_aff_oo_types_v1.intf.abap";
    const contents3 = `INTERFACE zif_aff_oo_types_v1 PUBLIC.
  TYPES: BEGIN OF ty_event,
           description TYPE zif_aff_types_v1=>ty_description_60,
         END OF ty_event.
ENDINTERFACE.`;
    const file3 = {filename: filename3, contents: contents3};

    const output = await runFiles([file1, file2, file3]);

    const code = output[0].chunk.getCode();
    expect(code).to.include("class zif_aff_intf_v1");
    expect(code).to.not.include("zif_aff_oo_types");
  });

  it("W3MI, the registry is keyed on the object name, not the file name", async () => {
    // abapGit percent-escapes what a file name cannot hold, so
    // ZTEST.PNG is stored as ztest%2epng and abaplint derives the object's
    // name from the file. A system knows it as wwwdata-objid, which abapGit
    // writes into <NAME>, and ABAP that asks for it by that name has to find
    // it. Keying on the file name turns a storage detail into an API.
    const res = await runResult([
      {filename: "ztest%2epng.w3mi.xml", contents: w3miXML("ZTEST.PNG")},
      {filename: "ztest%2epng.w3mi.data.png", contents: "AAAA"},
      {filename: "zfoo.prog.abap", contents: "WRITE '1'."},
    ]);
    const registry = res.objects.find(o => o.filename.endsWith(".w3mi.mjs"));
    expect(registry?.chunk.getCode()).to.contain(`abap.W3MI["ZTEST.PNG"]`);
    expect(registry?.chunk.getCode()).to.not.contain("ZTEST%2EPNG");
  });

  it("W3MI, wwwparams and tadir are keyed on the object name too", async () => {
    const params = `
    <WWWPARAMS>
     <NAME>mimetype</NAME>
     <VALUE>image/png</VALUE>
    </WWWPARAMS>`;
    const res = await runResult([
      {filename: "wwwparams.tabl.xml", contents: wwwparams},
      {filename: "tadir.tabl.xml", contents: tadir},
      {filename: "ztest%2epng.w3mi.xml", contents: w3miXML("ZTEST.PNG", params)},
      {filename: "ztest%2epng.w3mi.data.png", contents: "AAAA"},
      {filename: "zfoo.prog.abap", contents: "WRITE '1'."},
    ]);
    const insert = res.databaseSetup.insert.join("\n");
    expect(insert).to.contain(`'MI', 'ZTEST.PNG', 'mimetype'`);
    expect(insert).to.contain(`'W3MI', 'ZTEST.PNG'`);
    expect(insert).to.not.contain("ZTEST%2EPNG");
  });

  it("W3MI, a <NAME> in the parameters is not the object's name", async () => {
    // every WWWPARAMS entry carries a <NAME> of its own; picking the wrong
    // one would key the whole object on "mimetype"
    const params = `
    <WWWPARAMS>
     <NAME>mimetype</NAME>
     <VALUE>image/png</VALUE>
    </WWWPARAMS>`;
    const res = await runResult([
      {filename: "ztest%2epng.w3mi.xml", contents: w3miXML("ZTEST.PNG", params)},
      {filename: "ztest%2epng.w3mi.data.png", contents: "AAAA"},
      {filename: "zfoo.prog.abap", contents: "WRITE '1'."},
    ]);
    const registry = res.objects.find(o => o.filename.endsWith(".w3mi.mjs"));
    expect(registry?.chunk.getCode()).to.contain(`abap.W3MI["ZTEST.PNG"]`);
  });

  it("W3MI, no name in the XML falls back to the file name", async () => {
    const empty = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_W3MI" serializer_version="v2.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <TEXT>test</TEXT>
   </asx:values>
  </asx:abap>
</abapGit>`;
    const res = await runResult([
      {filename: "ztest.w3mi.xml", contents: empty},
      {filename: "ztest.w3mi.data.png", contents: "AAAA"},
      {filename: "zfoo.prog.abap", contents: "WRITE '1'."},
    ]);
    const registry = res.objects.find(o => o.filename.endsWith(".w3mi.mjs"));
    expect(registry?.chunk.getCode()).to.contain(`abap.W3MI["ZTEST"]`);
  });

  it("a percent in a filename survives the import specifier", async () => {
    // abapGit encodes the dot of a Web Repository object's name, so
    // ZO4D_06_PLASMA.PNG is stored as zo4d_06_plasma%2epng. A specifier is
    // percent-decoded before it resolves, so the percent has to be escaped
    // or the import looks for zo4d_06_plasma.png and the whole init script
    // throws before anything is served
    const w3mi = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_W3MI" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <WWWDATA>
    <RELID>MI</RELID>
    <OBJID>ZTEST%2EPNG</OBJID>
    <TEXT>test</TEXT>
   </WWWDATA>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const res = await runResult([
      {filename: "ztest%2epng.w3mi.xml", contents: w3mi},
      {filename: "ztest%2epng.w3mi.data", contents: "AAAA"},
    ]);
    const init = res.initializationScript + res.initializationScript2;
    expect(init).to.contain("ztest%252epng.w3mi.mjs");
    expect(init).to.not.contain('"./ztest%2epng.w3mi.mjs"');
  });

});
