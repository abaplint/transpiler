import * as path from "path";
import * as fs from "fs";
import * as childProcess from "child_process";
import {expect} from "chai";
import {Transpiler} from "../packages/transpiler/src/";
import {IFile, ITranspilerOptions} from "../packages/transpiler/src/types";
import * as abaplint from "@abaplint/core";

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

const zopentest = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>ZOPENTEST</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
    <DDTEXT>ZOPENTEST</DDTEXT>
    <MAINFLAG>X</MAINFLAG>
    <CONTFLAG>A</CONTFLAG>
    <EXCLASS>1</EXCLASS>
   </DD02V>
   <DD09L>
    <TABNAME>ZOPENTEST</TABNAME>
    <AS4LOCAL>A</AS4LOCAL>
    <TABKAT>0</TABKAT>
    <TABART>APPL1</TABART>
    <BUFALLOW>N</BUFALLOW>
   </DD09L>
   <DD03P_TABLE>
    <DD03P>
     <FIELDNAME>KEYFIELD</FIELDNAME>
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
     <FIELDNAME>VALUEFIELD</FIELDNAME>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000020</INTLEN>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000010</LENG>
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

const cxroot = `
CLASS cx_root DEFINITION PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.`;

const cxcreate = `
CLASS cx_sy_range_out_of_bounds DEFINITION PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_sy_range_out_of_bounds IMPLEMENTATION.
ENDCLASS.`;

const cxmovecast = `
CLASS cx_sy_move_cast_error DEFINITION PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_sy_move_cast_error IMPLEMENTATION.
ENDCLASS.`;

const ezlock = `
<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_ENQU" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD25V>
    <VIEWNAME>EZLOCK</VIEWNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <AGGTYPE>E</AGGTYPE>
    <ROOTTAB>ZLOCK</ROOTTAB>
    <DDTEXT>Lock</DDTEXT>
   </DD25V>
   <DD26E_TABLE>
    <DD26E>
     <VIEWNAME>EZLOCK</VIEWNAME>
     <TABNAME>ZLOCK</TABNAME>
     <TABPOS>0001</TABPOS>
     <FORTABNAME>ZLOCK</FORTABNAME>
     <ENQMODE>E</ENQMODE>
    </DD26E>
   </DD26E_TABLE>
   <DD27P_TABLE>
    <DD27P>
     <VIEWNAME>EZLOCK</VIEWNAME>
     <OBJPOS>0001</OBJPOS>
     <VIEWFIELD>FIELD</VIEWFIELD>
     <TABNAME>ZLOCK</TABNAME>
     <FIELDNAME>FIELD</FIELDNAME>
     <KEYFLAG>X</KEYFLAG>
     <ENQMODE>E</ENQMODE>
    </DD27P>
   </DD27P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;

const zlock = `
<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>ZLOCK</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>INTTAB</TABCLASS>
    <DDTEXT>Lock</DDTEXT>
    <EXCLASS>1</EXCLASS>
   </DD02V>
   <DD03P_TABLE>
    <DD03P>
     <FIELDNAME>FIELD</FIELDNAME>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000008</INTLEN>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000004</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;

describe("Testing Unit Testing", () => {
  const base: string = path.join(__dirname, "..", "..", "unit-test/");
  let outputFolder: string = "";

  beforeEach(function() {
    if (fs.existsSync(base) === false) {
      fs.mkdirSync(base);
    }
    outputFolder = base + this.currentTest?.title;
    if (fs.existsSync(outputFolder) === false) {
      fs.mkdirSync(outputFolder);
    }

    for (const file of fs.readdirSync(outputFolder)) {
      fs.unlinkSync(outputFolder + path.sep + file);
    }
  });

  async function dumpNrun(files: IFile[], database = true, importProg = false, args?: string[]): Promise<string> {
    const SETUP_NAME = "mysetup.mjs";
    const config: ITranspilerOptions = {
      addCommonJS: true,
      importProg,
      setup: {
        filename: "./" + SETUP_NAME,
        preFunction: "setup",
      },
    };

    for (const f of files) {
      fs.writeFileSync(outputFolder + path.sep + f.filename, f.contents);
    }

    let setupLogic = `import {SQLiteDatabaseClient} from "../../packages/database-sqlite/build/index.js";

export async function setup(abap, schemas, insert) {
  abap.context.databaseConnections["DEFAULT"] = new SQLiteDatabaseClient();
  await abap.context.databaseConnections["DEFAULT"].connect();
  await abap.context.databaseConnections["DEFAULT"].execute(schemas.sqlite);
  await abap.context.databaseConnections["DEFAULT"].execute(insert);
}`;
    if (database === false) {
      setupLogic = `export async function setup(abap, schemas, insert) {
  return;
}`;
    }
    fs.writeFileSync(outputFolder + path.sep + SETUP_NAME, setupLogic);

    const memory = files.map(f => new abaplint.MemoryFile(f.filename, f.contents));
    const reg: abaplint.IRegistry = new abaplint.Registry().addFiles(memory);
    const output = await new Transpiler(config).run(reg);

    for (const o of output.objects) {
      let contents = o.chunk.getCode();
      if (o.object.type.toUpperCase() !== "TABL"
          && o.object.type.toUpperCase() !== "DTEL"
          && o.object.type.toUpperCase() !== "ENQU"
          && o.object.type.toUpperCase() !== "MSAG"
          && o.object.type.toUpperCase() !== "TTYP") {
        const name = o.filename + ".map";
        contents = contents + `\n//# sourceMappingURL=` + name;
        fs.writeFileSync(outputFolder + path.sep + name, o.chunk.getMap(o.filename));
      }
      fs.writeFileSync(outputFolder + path.sep + o.filename, contents);
    }

    // hacks
    output.unitTestScript = output.unitTestScript.replace(
      `import runtime from "@abaplint/runtime";`,
      `import runtime from "../../packages/runtime/build/src/index.js";`);
    fs.writeFileSync(outputFolder + path.sep + "index.mjs", output.unitTestScript);
    output.unitTestScriptOpen = output.unitTestScriptOpen.replace(
      `import runtime from "@abaplint/runtime";`,
      `import runtime from "../../packages/runtime/build/src/index.js";`);
    fs.writeFileSync(outputFolder + path.sep + "index_open.mjs", output.unitTestScriptOpen);
    output.initializationScript = output.initializationScript.replace(
      `import runtime from "@abaplint/runtime";`,
      `import runtime from "../../packages/runtime/build/src/index.js";`);
    fs.writeFileSync(outputFolder + path.sep + "init.mjs", output.initializationScript);

    // execFileSync blocks the event loop so the mocha timeout cannot fire, a hanging child must be killed here
    if (args !== undefined) {
      // runner arguments, a failing run is part of what is tested: its exit code is the first line
      const res = childProcess.spawnSync(process.execPath, [path.join(outputFolder, "index.mjs"), ...args], {timeout: 30000, killSignal: "SIGKILL"});
      return "exit " + res.status + "\n" + res.stdout.toString();
    }

    const buf = childProcess.execFileSync(process.execPath, [path.join(outputFolder, "index.mjs")], {timeout: 30000, killSignal: "SIGKILL"});
    return buf.toString();
  }

  it("test-1", async () => {
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE 'hello world'.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("hello world");
  });

  it("test-2", async () => {
// instantiating class + using abap.types.Integer
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
      PUBLIC SECTION.
        METHODS method.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
      METHOD method.
        DATA int TYPE i.
        int = 2.
        WRITE: / 'hello from method', int.
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA ref TYPE REF TO zcl_client.
        CREATE OBJECT ref.
        ref->method( ).
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("hello from method2");
  });

  it("test-3", async () => {
// class constructor
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
      PUBLIC SECTION.
        CLASS-DATA gv_int TYPE i.
        CLASS-METHODS class_constructor.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
      METHOD class_constructor.
        gv_int = 42.
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE / zcl_client=>gv_int.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("42");
  });

  it("test-4", async () => {
// create object, reference to itself
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
      PUBLIC SECTION.
        METHODS method.
        METHODS write.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
      METHOD write.
        WRITE / 'moo'.
      ENDMETHOD.
      METHOD method.
        DATA ref TYPE REF TO zcl_client.
        CREATE OBJECT ref.
        ref->write( ).
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA ref TYPE REF TO zcl_client.
        CREATE OBJECT ref.
        ref->method( ).
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("moo");
  });

  it("test-5", async () => {
// cycles, typedescr instantiates structdescr, structdescr implements typedescr
    const clas = `
    CLASS cl_abap_typedescr DEFINITION PUBLIC.
      PUBLIC SECTION.
        METHODS method.
    ENDCLASS.
    CLASS cl_abap_typedescr IMPLEMENTATION.
      METHOD method.
        DATA ref TYPE REF TO cl_abap_structdescr.
        CREATE OBJECT ref.
        ref->moo( ).
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA ref TYPE REF TO cl_abap_typedescr.
        CREATE OBJECT ref.
        ref->method( ).
      ENDMETHOD.
    ENDCLASS.`;
    const stru = `
    CLASS cl_abap_structdescr DEFINITION PUBLIC INHERITING FROM cl_abap_typedescr.
      PUBLIC SECTION.
        METHODS moo.
    ENDCLASS.
    CLASS cl_abap_structdescr IMPLEMENTATION.
      METHOD moo.
        WRITE / 'done'.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "cl_abap_typedescr.clas.abap", contents: clas},
      {filename: "cl_abap_typedescr.clas.testclasses.abap", contents: tests},
      {filename: "cl_abap_structdescr.clas.abap", contents: stru},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("done");
  });

  it("test-6", async () => {
// static method call
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
      PUBLIC SECTION.
        CLASS-METHODS method.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
      METHOD method.
        WRITE / 'moo'.
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        zcl_client=>method( ).
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("moo");
  });

  it("test-7", async () => {
// write constant from interface
    const intf = `
    INTERFACE if_bar PUBLIC.
      CONSTANTS value TYPE i VALUE 2.
    ENDINTERFACE.`;
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE if_bar=>value.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "if_bar.intf.abap", contents: intf},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("2");
  });

  it("test-8", async () => {
// CLAS locals includes
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        lcl_mapping_camel=>run( ).
      ENDMETHOD.
    ENDCLASS.`;
    const def = `
    CLASS lcl_mapping_camel DEFINITION.
      PUBLIC SECTION.
        CLASS-METHODS run.
    ENDCLASS.`;
    const imp = `
    CLASS lcl_mapping_camel IMPLEMENTATION.
      METHOD run.
        WRITE 'from impl'.
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.locals_def.abap", contents: def},
      {filename: "zcl_client.clas.locals_imp.abap", contents: imp},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("from impl");
  });

  it("test-9", async () => {
// newline constant referenced
    const charutils = `CLASS cl_abap_char_utilities DEFINITION PUBLIC.
  PUBLIC SECTION.
    CONSTANTS:
      newline TYPE c LENGTH 1 VALUE '_'.
    CLASS-METHODS:
      class_constructor.
ENDCLASS.
CLASS cl_abap_char_utilities IMPLEMENTATION.
  METHOD class_constructor.
    WRITE '@KERNEL cl_abap_char_utilities.newline.set("\\n");'.
  ENDMETHOD.
ENDCLASS.`;
    const intf = `
    INTERFACE zif_abapgit_definitions PUBLIC.
      CONSTANTS c_newline TYPE c LENGTH 1 VALUE cl_abap_char_utilities=>newline ##NO_TEXT.
    ENDINTERFACE.`;
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE zif_abapgit_definitions=>c_newline.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "cl_abap_char_utilities.clas.abap", contents: charutils},
      {filename: "zif_abapgit_definitions.intf.abap", contents: intf},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n").length).to.equal(3);
  });

  it("test-10", async () => {
// CLAS locals includes, testclass class inheriting from locals class
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS lcl_buffer DEFINITION INHERITING FROM lcl_mapping_camel.
    ENDCLASS.
    CLASS lcl_buffer IMPLEMENTATION.
    ENDCLASS.

    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        lcl_mapping_camel=>run( ).
      ENDMETHOD.
    ENDCLASS.`;
    const def = `
    CLASS lcl_mapping_camel DEFINITION.
      PUBLIC SECTION.
        CLASS-METHODS run.
    ENDCLASS.`;
    const imp = `
    CLASS lcl_mapping_camel IMPLEMENTATION.
      METHOD run.
        WRITE 'from impl'.
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.locals_def.abap", contents: def},
      {filename: "zcl_client.clas.locals_imp.abap", contents: imp},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("from impl");
  });

  it("test-11", async () => {
// TYPE GROUP
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA e TYPE abap_encoding.
        e = 'UTF'.
        WRITE e.
      ENDMETHOD.
    ENDCLASS.`;
    const type = `TYPE-POOL abap.

TYPES abap_encoding TYPE c LENGTH 20.`;
    const files = [
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "abap.type.abap", contents: type},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1].trimEnd()).to.equal("UTF");
  });

  it("test-12", async () => {
// local testclass inheriting from global class
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
CLASS ltcl_xml_concrete DEFINITION FOR TESTING
    FINAL
    INHERITING FROM zcl_client.
ENDCLASS.

CLASS ltcl_xml_concrete IMPLEMENTATION.
ENDCLASS.`;
    const files = [
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    await dumpNrun(files);
  });

  it("test-13", async () => {
// Catch
    const clas = `
    CLASS zcx_error DEFINITION PUBLIC INHERITING FROM cx_root.
    ENDCLASS.
    CLASS zcx_error IMPLEMENTATION.
    ENDCLASS.`;
    const clas2 = `
    CLASS zcx_something DEFINITION PUBLIC INHERITING FROM cx_root.
    ENDCLASS.
    CLASS zcx_something IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
        METHODS test02 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.

      METHOD test01.
        TRY.
          RAISE EXCEPTION TYPE zcx_error.
        CATCH zcx_something.
          WRITE 'blah1'.
        CATCH zcx_error.
          WRITE 'hello'.
        ENDTRY.
      ENDMETHOD.

      METHOD test02.
        DATA temp2 TYPE REF TO zcx_error.
        TRY.
          CREATE OBJECT temp2.
          RAISE EXCEPTION temp2.
        CATCH zcx_something.
          WRITE 'blah2'.
        CATCH zcx_error.
          WRITE 'world'.
        ENDTRY.
      ENDMETHOD.

    ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "zcx_something.clas.abap", contents: clas2},
      {filename: "zcx_error.clas.abap", contents: clas},
      {filename: "zcx_error.clas.testclasses.abap", contents: tests},
    ];
    const console = await dumpNrun(files);
    expect(console).to.include("hello");
    expect(console).to.include("world");
  });

  it("test-14", async () => {
// global test class without test methods
    const clas = `CLASS zcl_abapgit_persist_injector DEFINITION PUBLIC CREATE PRIVATE FOR TESTING.
  PUBLIC SECTION.
    CLASS-METHODS set_repo.
ENDCLASS.
CLASS ZCL_ABAPGIT_PERSIST_INJECTOR IMPLEMENTATION.
  METHOD set_repo.
    WRITE 'hello'.
  ENDMETHOD.
ENDCLASS.`;
    const files = [
      {filename: "zcl_abapgit_persist_injector.clas.abap", contents: clas},
    ];
    await dumpNrun(files);
  });

  it("test-15", async () => {
// dyanmic instantiation of class by name
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA li_bar TYPE REF TO object.
        TRY.
            CREATE OBJECT li_bar TYPE ('ZCL_SDFSD').
          CATCH cx_sy_create_object_error.
            WRITE 'not found'.
        ENDTRY.
      ENDMETHOD.
    ENDCLASS.`;

    const cxcreate = `
    CLASS cx_sy_create_object_error DEFINITION PUBLIC INHERITING FROM cx_root.
    ENDCLASS.
    CLASS cx_sy_create_object_error IMPLEMENTATION.
    ENDCLASS.`;
    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_create_object_error.clas.abap", contents: cxcreate},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("not found");
  });

  it("test-15b, CX_SY_CREATE_OBJECT_ERROR carries the class name", async () => {
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA li_bar TYPE REF TO object.
        DATA lo_client TYPE REF TO ltcl_test.
        DATA lv_name TYPE string.
        DATA lx_error TYPE REF TO cx_sy_create_object_error.
        lv_name = 'ZCL_SDFSD'.
        TRY.
            CREATE OBJECT li_bar TYPE (lv_name).
          CATCH cx_sy_create_object_error INTO lx_error.
            WRITE / lx_error->classname.
        ENDTRY.
        TRY.
            CREATE OBJECT lo_client TYPE ('ZCL_CLIENT').
          CATCH cx_sy_create_object_error INTO lx_error.
            WRITE / lx_error->classname.
        ENDTRY.
      ENDMETHOD.
    ENDCLASS.`;

    const cxcreate = `
    CLASS cx_sy_create_object_error DEFINITION PUBLIC INHERITING FROM cx_root.
      PUBLIC SECTION.
        METHODS constructor IMPORTING classname TYPE string OPTIONAL.
        DATA classname TYPE string READ-ONLY.
    ENDCLASS.
    CLASS cx_sy_create_object_error IMPLEMENTATION.
      METHOD constructor.
        super->constructor( ).
        me->classname = classname.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_create_object_error.clas.abap", contents: cxcreate},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n").slice(1, 3)).to.deep.equal(["ZCL_SDFSD", "ZCL_CLIENT"]);
  });

  it("test-16", async () => {
// used for manual testing of source maps
    const clas = `CLASS zcl_sourcemaptest DEFINITION PUBLIC CREATE PRIVATE FOR TESTING.
  PUBLIC SECTION.
    CLASS-METHODS set_repo.
ENDCLASS.
CLASS zcl_sourcemaptest IMPLEMENTATION.
  METHOD set_repo.
    DATA foo TYPE i.
    DATA bar TYPE i.
    DATA list TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
    APPEND foo TO list.
    WRITE 'hello'.
    IF foo = bar.
      WRITE 'moo'.
    ENDIF.
  ENDMETHOD.
ENDCLASS.`;
    const files = [
      {filename: "zcl_sourcemaptest.clas.abap", contents: clas},
    ];
    await dumpNrun(files);
  });

  it("test-17", async () => {
// CALL TRANSFORMATION, check dummy implementation runs
    const clas = `CLASS kernel_call_transformation DEFINITION PUBLIC.
* handling of ABAP statement CALL TRANSFORMATION
  PUBLIC SECTION.
    CLASS-METHODS call IMPORTING input TYPE any.
ENDCLASS.

CLASS kernel_call_transformation IMPLEMENTATION.
  METHOD call.
    WRITE / 'itWorks'.
  ENDMETHOD.
ENDCLASS.`;

    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA lv_xml TYPE string.
        DATA: BEGIN OF ls_structure,
                field TYPE i,
              END OF ls_structure.
        CALL TRANSFORMATION id
          SOURCE XML lv_xml
          RESULT data = ls_structure.
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "kernel_call_transformation.clas.abap", contents: clas},
      {filename: "kernel_call_transformation.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("itWorks");
  });

  it("test-18", async () => {
// check private SETUP method in test superclass is called
    const clas = `CLASS zcl_test DEFINITION PUBLIC FINAL CREATE PUBLIC.
ENDCLASS.
CLASS ZCL_TEST IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_base DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT ABSTRACT.
  PROTECTED SECTION.
    DATA val TYPE i.
  PRIVATE SECTION.
    METHODS setup.
ENDCLASS.

CLASS ltcl_base IMPLEMENTATION.
  METHOD setup.
    val = 2.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS INHERITING FROM ltcl_base.
  PRIVATE SECTION.
    METHODS sdfsd FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD sdfsd.
    ASSERT val = 2.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_test.clas.abap", contents: clas},
      {filename: "zcl_test.clas.testclasses.abap", contents: tests},
    ];
    await dumpNrun(files);
  });

  it("test-19", async () => {
// structured default method importing constant from interface
    const intf = `INTERFACE zif_client PUBLIC.
  TYPES ty_visit_type TYPE i.

  CONSTANTS:
    BEGIN OF visit_type,
      value TYPE ty_visit_type VALUE 0,
      open  TYPE ty_visit_type VALUE 123,
    END OF visit_type.

  METHODS keep_node
    IMPORTING
      iv_visit TYPE ty_visit_type DEFAULT visit_type-open.
ENDINTERFACE.`;

    const clas = `CLASS zcl_client DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES zif_client.
ENDCLASS.
CLASS zcl_client IMPLEMENTATION.
  METHOD zif_client~keep_node.
    WRITE iv_visit.
  ENDMETHOD.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS sdfsd FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD sdfsd.
    DATA foo TYPE REF TO zcl_client.
    CREATE OBJECT foo.
    foo->zif_client~keep_node( ).
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zif_client.intf.abap", contents: intf},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("123");
  });

  it("test-20", async () => {
// data from interface
    const intf = `INTERFACE zif_client PUBLIC.
  DATA foo TYPE i.
ENDINTERFACE.`;

    const clas = `CLASS zcl_client DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES zif_client.
    METHODS constructor.
ENDCLASS.

CLASS ZCL_CLIENT IMPLEMENTATION.
  METHOD constructor.
    zif_client~foo = 2221.
  ENDMETHOD.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS sdfsd FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD sdfsd.
    DATA foo TYPE REF TO zcl_client.
    CREATE OBJECT foo.
    WRITE foo->zif_client~foo.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zif_client.intf.abap", contents: intf},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("2221");
  });

  it("test-21", async () => {
// select from non-existing database table, should throw exception

    const cxroot = `
CLASS cx_root DEFINITION PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.`;

// "FROM cx_root" is not correct, but ok for the testcase
    const cx = `CLASS cx_sy_dynamic_osql_semantics DEFINITION PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_sy_dynamic_osql_semantics IMPLEMENTATION.
ENDCLASS.`;

    const clas = `CLASS zcl_select_nono DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_select_nono IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS select FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD select.
    FIELD-SYMBOLS <fs> TYPE STANDARD TABLE.
    TRY.
      SELECT * FROM ('NONO') INTO TABLE <fs>.
      WRITE / 'fail'.
    CATCH cx_sy_dynamic_osql_semantics.
      WRITE / 'ok'.
    ENDTRY.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "t000.tabl.xml", contents: t000}, // one database table is required or database does not startup
      {filename: "cx_sy_dynamic_osql_semantics.clas.abap", contents: cx},
      {filename: "zcl_select_nono.clas.abap", contents: clas},
      {filename: "zcl_select_nono.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("ok");
  });

  it("test-22", async () => {
// dynamic select from existing table

    const clas = `CLASS zcl_select_t000 DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_select_t000 IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS select FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD select.
    DATA mv_table TYPE string VALUE 'T000'.
    DATA lt_tab TYPE STANDARD TABLE OF t000 WITH DEFAULT KEY.
    DATA ls_row LIKE LINE OF lt_tab.
    SELECT * FROM (mv_table) INTO TABLE lt_tab.
    ASSERT sy-subrc = 0.
    ASSERT lines( lt_tab ) = 1.
    READ TABLE lt_tab INDEX 1 INTO ls_row.
    ASSERT ls_row-mandt = sy-mandt.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "t000.tabl.xml", contents: t000}, // one database table is required or database does not startup
      {filename: "zcl_select_t000.clas.abap", contents: clas},
      {filename: "zcl_select_t000.clas.testclasses.abap", contents: tests},
    ];
    await dumpNrun(files);
  });

  it("test-23", async () => {
// static select into field symbol

    const clas = `CLASS zcl_select_t000 DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_select_t000 IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS select FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD select.
    DATA tab TYPE STANDARD TABLE OF t000 WITH DEFAULT KEY.
    FIELD-SYMBOLS <fs> TYPE ANY TABLE.
    ASSIGN tab TO <fs>.
    SELECT * FROM t000 INTO TABLE <fs>.
    ASSERT lines( <fs> ) = 1.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "t000.tabl.xml", contents: t000}, // one database table is required or database does not startup
      {filename: "zcl_select_t000.clas.abap", contents: clas},
      {filename: "zcl_select_t000.clas.testclasses.abap", contents: tests},
    ];
    await dumpNrun(files);
  });

  it("test-24", async () => {
// dynamic CREATE DATA

    const clas = `CLASS zcl_select_t000 DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_select_t000 IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS select FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD select.
    DATA dref TYPE REF TO data.
    FIELD-SYMBOLS <fs> TYPE STANDARD TABLE.
    CREATE DATA dref TYPE STANDARD TABLE OF ('T000') WITH DEFAULT KEY.
    ASSIGN dref->* TO <fs>.
    APPEND INITIAL LINE TO <fs>.
    WRITE lines( <fs> ).
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "t000.tabl.xml", contents: t000}, // one database table is required or database does not startup
      {filename: "zcl_select_t000.clas.abap", contents: clas},
      {filename: "zcl_select_t000.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("1");
  });

  it("test-25", async () => {
// INSERT into database

    const clas = `CLASS zcl_insertdb DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_insertdb IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS insert FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD insert.

    DATA ls_row TYPE zopentest.
    SELECT SINGLE * FROM zopentest INTO ls_row.
    ASSERT sy-subrc <> 0.

    ls_row-keyfield = 'hihi'.
    ls_row-valuefield = 'world'.
    INSERT INTO zopentest VALUES ls_row.
    ASSERT sy-subrc = 0.

    INSERT INTO zopentest VALUES ls_row.
    ASSERT sy-subrc <> 0.

    SELECT SINGLE * FROM zopentest INTO ls_row.
    ASSERT sy-subrc = 0.

  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zopentest.tabl.xml", contents: zopentest},
      {filename: "zcl_insertdb.clas.abap", contents: clas},
      {filename: "zcl_insertdb.clas.testclasses.abap", contents: tests},
    ];
    await dumpNrun(files);
  });

  it("test-26", async () => {
// should raise cx_sy_conversion_no_number

    const clas = `CLASS zcl_conv DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_conv IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS test FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD test.
    DATA int TYPE i.
    DATA str TYPE string.
    str = 'abc'.
    TRY.
        int = str.
      CATCH cx_sy_conversion_no_number.
        WRITE 'expected'.
    ENDTRY.
  ENDMETHOD.
ENDCLASS.`;

    const cxconv = `
    CLASS cx_sy_conversion_no_number DEFINITION PUBLIC INHERITING FROM cx_root.
    ENDCLASS.
    CLASS cx_sy_conversion_no_number IMPLEMENTATION.
    ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_conversion_no_number.clas.abap", contents: cxconv},
      {filename: "zcl_conv.clas.abap", contents: clas},
      {filename: "zcl_conv.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-27", async () => {
// should raise cx_sy_dyn_call_illegal_method

    const clas = `CLASS zcl_call DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_call IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS test FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD test.
    TRY.
        CALL METHOD zcl_call=>('NOT_FOUND').
        ASSERT 1 = 2.
      CATCH cx_sy_dyn_call_illegal_method.
        WRITE 'expected'.
    ENDTRY.
  ENDMETHOD.
ENDCLASS.`;



    const cxconv = `
    CLASS cx_sy_dyn_call_illegal_method DEFINITION PUBLIC INHERITING FROM cx_root.
    ENDCLASS.
    CLASS cx_sy_dyn_call_illegal_method IMPLEMENTATION.
    ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_dyn_call_illegal_method.clas.abap", contents: cxconv},
      {filename: "zcl_call.clas.abap", contents: clas},
      {filename: "zcl_call.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-28", async () => {
// test value from exception

    const clas = `CLASS zcx_parameter_test DEFINITION PUBLIC INHERITING FROM cx_root CREATE PUBLIC.
  PUBLIC SECTION.
    DATA hello TYPE i .
    METHODS constructor
      IMPORTING
        hello    TYPE i OPTIONAL .
ENDCLASS.

CLASS zcx_parameter_test IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    me->hello = hello.
  ENDMETHOD.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS FINAL.
  PRIVATE SECTION.
    METHODS sdfsd FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD sdfsd.
    DATA lcx TYPE REF TO zcx_parameter_test.
    TRY.
        RAISE EXCEPTION TYPE zcx_parameter_test
          EXPORTING
            hello = 2.
      CATCH zcx_parameter_test INTO lcx.
        WRITE lcx->hello.
    ENDTRY.
  ENDMETHOD.
ENDCLASS.`;

    const cxroot = `
CLASS cx_root DEFINITION PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "zcx_parameter_test.clas.abap", contents: clas},
      {filename: "zcx_parameter_test.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("2");
  });

  it("test-29", async () => {
// throw cx_sy_range_out_of_bounds, character field
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA input TYPE c LENGTH 2.
        DATA letter TYPE c LENGTH 1.
        DATA offset TYPE i.
        offset = 3.
        TRY.
            letter = input+offset(1).
            WRITE 'bad bot'.
          CATCH cx_sy_range_out_of_bounds.
            WRITE 'expected'.
        ENDTRY.
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_range_out_of_bounds.clas.abap", contents: cxcreate},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-30", async () => {
// throw cx_sy_range_out_of_bounds, string
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA input TYPE string.
        DATA letter TYPE c LENGTH 1.
        TRY.
            letter = input+10(1).
            WRITE 'bad bot'.
          CATCH cx_sy_range_out_of_bounds.
            WRITE 'expected'.
        ENDTRY.
      ENDMETHOD.
    ENDCLASS.`;


    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_range_out_of_bounds.clas.abap", contents: cxcreate},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-31", async () => {
// substring() should throw cx_sy_range_out_of_bounds
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA str TYPE string.
        TRY.
            WRITE substring( val = str off = 5 ).
          CATCH cx_sy_range_out_of_bounds.
            WRITE 'expected'.
        ENDTRY.
      ENDMETHOD.
    ENDCLASS.`;


    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_range_out_of_bounds.clas.abap", contents: cxcreate},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-32", async () => {
// replace() should throw cx_sy_range_out_of_bounds
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA str TYPE string.
        TRY.
            WRITE replace( val = str off = 5 with = 'sdf' len = 2 ).
          CATCH cx_sy_range_out_of_bounds.
            WRITE 'expected'.
        ENDTRY.
      ENDMETHOD.
    ENDCLASS.`;


    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_range_out_of_bounds.clas.abap", contents: cxcreate},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-33", async () => {
// insert() should throw cx_sy_range_out_of_bounds
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA str TYPE string.
        TRY.
            WRITE insert( val = str off = 5 sub = 'sdf' ).
          CATCH cx_sy_range_out_of_bounds.
            WRITE 'expected'.
        ENDTRY.
      ENDMETHOD.
    ENDCLASS.`;


    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_range_out_of_bounds.clas.abap", contents: cxcreate},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-34", async () => {
// substring() negative offset should throw cx_sy_range_out_of_bounds
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA str TYPE string.
        TRY.
            WRITE substring( val = |dsfs| off = -1 len = 1 ).
          CATCH cx_sy_range_out_of_bounds.
            WRITE 'expected'.
        ENDTRY.
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_range_out_of_bounds.clas.abap", contents: cxcreate},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-35", async () => {
// cast should throw cx_sy_move_cast_error
    const bar = `
    CLASS zcl_bar DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_bar IMPLEMENTATION.
    ENDCLASS.`;

    const clas = `
    CLASS zcl_foo DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_foo IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA foo TYPE REF TO object.
        DATA bar TYPE REF TO zcl_bar.
        CREATE OBJECT foo TYPE zcl_foo.
        TRY.
            bar ?= foo.
          CATCH cx_sy_move_cast_error.
            WRITE 'expected'.
        ENDTRY.
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_move_cast_error.clas.abap", contents: cxmovecast},
      {filename: "zcl_bar.clas.abap", contents: bar},
      {filename: "zcl_foo.clas.abap", contents: clas},
      {filename: "zcl_foo.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-36", async () => {
// check namespaces work
    const clas = `
    CLASS /foo/cl_client DEFINITION PUBLIC.
      PUBLIC SECTION.
        CLASS-METHODS foo.
        CLASS-DATA bar TYPE i.
    ENDCLASS.
    CLASS /foo/cl_client IMPLEMENTATION.
      METHOD foo.
        CLEAR bar.
        bar = 2.
        WRITE 'expected'.
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        /foo/cl_client=>foo( ).
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "#foo#cl_client.clas.abap", contents: clas},
      {filename: "#foo#cl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-38", async () => {
// local class inheriting from global
    const sup = `
    CLASS cl_sup DEFINITION PUBLIC.
      PUBLIC SECTION.
        METHODS sup.
    ENDCLASS.
    CLASS cl_sup IMPLEMENTATION.
      METHOD sup.
        WRITE 'expected'.
      ENDMETHOD.
    ENDCLASS.`;

    const clas = `
    CLASS cl_client DEFINITION PUBLIC.
      PUBLIC SECTION.
    ENDCLASS.
    CLASS cl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS lcl DEFINITION INHERITING FROM cl_sup.
    ENDCLASS.
    CLASS lcl IMPLEMENTATION.
    ENDCLASS.

    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA ref TYPE REF TO lcl.
        CREATE OBJECT ref.
        ref->sup( ).
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "cl_client.clas.abap", contents: clas},
      {filename: "cl_sup.clas.abap", contents: sup},
      {filename: "cl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-39", async () => {
// should raise cx_sy_conversion_no_number

    const clas = `CLASS zcl_conv DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_conv IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS test FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD test.
    DATA int TYPE i.
    TRY.
        int = '123-456'.
      CATCH cx_sy_conversion_no_number.
        WRITE 'expected'.
    ENDTRY.
  ENDMETHOD.
ENDCLASS.`;

    const cxconv = `
    CLASS cx_sy_conversion_no_number DEFINITION PUBLIC INHERITING FROM cx_root.
    ENDCLASS.
    CLASS cx_sy_conversion_no_number IMPLEMENTATION.
    ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_conversion_no_number.clas.abap", contents: cxconv},
      {filename: "zcl_conv.clas.abap", contents: clas},
      {filename: "zcl_conv.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-40", async () => {
// assign constant from global interface

    const clas = `CLASS zcl_conv DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_conv IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS test FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD test.
    DATA first TYPE string VALUE 'IF_INTF'.
    DATA second TYPE string VALUE 'foo'.
    FIELD-SYMBOLS <fs> TYPE any.
    ASSIGN (first)=>(second) TO <fs>.
    WRITE sy-subrc.
  ENDMETHOD.
ENDCLASS.`;

    const intf = `
INTERFACE if_intf PUBLIC.
  CONSTANTS foo TYPE i VALUE 2.
ENDINTERFACE.`;

    const files = [
      {filename: "if_intf.intf.abap", contents: intf},
      {filename: "zcl_assign.clas.abap", contents: clas},
      {filename: "zcl_assign.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("0");
  });

  it("test-41", async () => {
// class_constructor using constant value from interface, it runs at the first use of the class

    const clas = `CLASS zcl_cc DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-METHODS class_constructor.
    CLASS-METHODS run.
ENDCLASS.

CLASS zcl_cc IMPLEMENTATION.
  METHOD class_constructor.
    WRITE zif_intf=>foo.
  ENDMETHOD.
  METHOD run.
  ENDMETHOD.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS test01 FOR TESTING.
ENDCLASS.
CLASS ltcl_test IMPLEMENTATION.
  METHOD test01.
    zcl_cc=>run( ).
  ENDMETHOD.
ENDCLASS.`;

    const intf = `
INTERFACE zif_intf PUBLIC.
  CONSTANTS foo TYPE i VALUE 123.
ENDINTERFACE.`;

    const files = [
      {filename: "zcl_cc.clas.abap", contents: clas},
      {filename: "zcl_cc.clas.testclasses.abap", contents: tests},
      {filename: "zif_intf.intf.abap", contents: intf},
    ];
    const cons = await dumpNrun(files);
    // the first line is the test runner's
    expect(cons.split("\n")[1]).to.equal("123");
  });

  it("test-42", async () => {
// escaping, namespaced class inheriting from namespaced class

    const clas1 = `CLASS /foo/cl_nn1 DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.
CLASS /foo/cl_nn1 IMPLEMENTATION.
ENDCLASS.`;

    const clas2 = `CLASS /foo/cl_nn2 DEFINITION PUBLIC INHERITING FROM /foo/cl_nn1.
  PUBLIC SECTION.
ENDCLASS.
CLASS /foo/cl_nn2 IMPLEMENTATION.
ENDCLASS.`;

    const files = [
      {filename: "#foo#cl_nn1.clas.abap", contents: clas1},
      {filename: "#foo#cl_nn2.clas.abap", contents: clas2},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[0]).to.equal("");
  });

  it("test-43", async () => {
// casting with interfaces, should throw cx_sy_move_cast_error
    const bar = `
    INTERFACE zif_bar PUBLIC.
    ENDINTERFACE.`;

    const clas = `
    CLASS zcl_foo DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_foo IMPLEMENTATION.
    ENDCLASS.`;

    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA foo TYPE REF TO object.
        DATA bar TYPE REF TO zif_bar.
        CREATE OBJECT foo TYPE zcl_foo.
        TRY.
            bar ?= foo.
          CATCH cx_sy_move_cast_error.
            WRITE 'expected'.
        ENDTRY.
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_move_cast_error.clas.abap", contents: cxmovecast},
      {filename: "zif_bar.intf.abap", contents: bar},
      {filename: "zcl_foo.clas.abap", contents: clas},
      {filename: "zcl_foo.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-44", async () => {
// casting with interfaces, ok
    const bar = `
    INTERFACE zif_bar PUBLIC.
    ENDINTERFACE.`;

    const clas = `
    CLASS zcl_foo DEFINITION PUBLIC.
      PUBLIC SECTION.
        INTERFACES zif_bar.
    ENDCLASS.
    CLASS zcl_foo IMPLEMENTATION.
    ENDCLASS.`;

    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA foo TYPE REF TO object.
        DATA bar TYPE REF TO zif_bar.
        CREATE OBJECT foo TYPE zcl_foo.
        bar ?= foo.
        WRITE 'ok'.
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "zif_bar.intf.abap", contents: bar},
      {filename: "zcl_foo.clas.abap", contents: clas},
      {filename: "zcl_foo.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("ok");
  });

  it("test-45", async () => {
// handling of JS keywords

    const clas = `
    CLASS zcl_keywords DEFINITION PUBLIC.
      PUBLIC SECTION.
        METHODS foo
          RETURNING VALUE(return) TYPE i.
        METHODS bar
          EXPORTING return TYPE i.
    ENDCLASS.
    CLASS zcl_keywords IMPLEMENTATION.
      METHOD foo.
        return = 2.
      ENDMETHOD.

      METHOD bar.
        return = 1.
      ENDMETHOD.
    ENDCLASS.`;

    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA obj TYPE REF TO zcl_keywords.
        DATA lv type i.
        CREATE OBJECT obj TYPE zcl_keywords.
        obj->foo( ).
        obj->bar( IMPORTING return = lv ).
        WRITE / 'ok'.
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "zcl_keywords.clas.abap", contents: clas},
      {filename: "zcl_keywords.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("ok");
  });

  it("test-46", async () => {
// CLAS locals includes and macros
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        lcl_mapping_camel=>run( ).
      ENDMETHOD.
    ENDCLASS.`;
    const def = `
    CLASS lcl_mapping_camel DEFINITION.
      PUBLIC SECTION.
        CLASS-METHODS run.
    ENDCLASS.`;
    const imp = `
    CLASS lcl_mapping_camel IMPLEMENTATION.
      METHOD run.
        WRITE 'from impl'.
        moo.
      ENDMETHOD.
    ENDCLASS.`;
    const macros = `
    DEFINE moo.
      WRITE 'moo'.
    END-OF-DEFINITION.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.macros.abap", contents: macros},
      {filename: "zcl_client.clas.locals_def.abap", contents: def},
      {filename: "zcl_client.clas.locals_imp.abap", contents: imp},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("from implmoo");
  });

  it("test-47", async () => {
// basic ENQU

    const files = [
      {filename: "ezlock.enqu.xml", contents: ezlock},
      {filename: "zlock.tabl.xml", contents: zlock},
    ];
    await dumpNrun(files);
  });

  it("test-48", async () => {
// namespaced function group with function module

    const fmname = `FUNCTION /foo/fmname.
  WRITE 'hello'.
ENDFUNCTION.`;
    const bartopabap = `FUNCTION-POOL /foo/bar.`;
    const bartopxml = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <PROGDIR>
    <NAME>/FOO/LBARTOP</NAME>
    <DBAPL>S</DBAPL>
    <DBNA>D$</DBNA>
    <SUBC>I</SUBC>
    <APPL>S</APPL>
    <FIXPT>X</FIXPT>
    <LDBNAME>D$S</LDBNAME>
    <UCCHECK>X</UCCHECK>
   </PROGDIR>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const saplbarabap = `INCLUDE /foo/lbartop.
INCLUDE /foo/lbaruxx.`;
    const saplbarxml = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <PROGDIR>
    <NAME>/FOO/SAPLBAR</NAME>
    <DBAPL>S</DBAPL>
    <DBNA>D$</DBNA>
    <SUBC>F</SUBC>
    <APPL>S</APPL>
    <RLOAD>E</RLOAD>
    <FIXPT>X</FIXPT>
    <LDBNAME>D$S</LDBNAME>
    <UCCHECK>X</UCCHECK>
   </PROGDIR>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const xml = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_FUGR" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <AREAT>fugr</AREAT>
   <INCLUDES>
    <SOBJ_NAME>/FOO/LBARTOP</SOBJ_NAME>
    <SOBJ_NAME>/FOO/SAPLBAR</SOBJ_NAME>
   </INCLUDES>
   <FUNCTIONS>
    <item>
     <FUNCNAME>/FOO/FMNAME</FUNCNAME>
     <SHORT_TEXT>hello</SHORT_TEXT>
    </item>
   </FUNCTIONS>
  </asx:values>
 </asx:abap>
</abapGit>`;

    const files = [
      {filename: "#foo#bar.fugr.#foo#fmname.abap", contents: fmname},
      {filename: "#foo#bar.fugr.#foo#lbartop.abap", contents: bartopabap},
      {filename: "#foo#bar.fugr.#foo#lbartop.xml", contents: bartopxml},
      {filename: "#foo#bar.fugr.#foo#saplbar.abap", contents: saplbarabap},
      {filename: "#foo#bar.fugr.#foo#saplbar.xml", contents: saplbarxml},
      {filename: "#foo#bar.fugr.xml", contents: xml},
    ];
    await dumpNrun(files);
  });

  it("test-49", async () => {
// CREATE data, global class type

    const clas = `
    CLASS zcl_create DEFINITION PUBLIC.
      PUBLIC SECTION.
        TYPES ty_foo TYPE i.
    ENDCLASS.
    CLASS zcl_create IMPLEMENTATION.

    ENDCLASS.`;

    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA ref1 TYPE REF TO data.
        CREATE DATA ref1 TYPE zcl_create=>ty_foo.

        DATA ref2 TYPE REF TO data.
        CREATE DATA ref2 TYPE ('zcl_create=>ty_foo').
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "zcl_create.clas.abap", contents: clas},
      {filename: "zcl_create.clas.testclasses.abap", contents: tests},
    ];
    await dumpNrun(files);
  });

  it("test-50", async () => {
// TYPE GROUP used in where
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        TYPES: BEGIN OF ty,
                 cmptype TYPE c LENGTH 1,
               END OF ty.
        DATA table TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
        DATA row LIKE LINE OF table.
        LOOP AT table INTO row WHERE cmptype = seoo_cmptype_attribute.
        ENDLOOP.
      ENDMETHOD.
    ENDCLASS.`;
    const type = `TYPE-POOL seoo.
CONSTANTS seoo_cmptype_attribute TYPE n LENGTH 1 VALUE 'A'.`;
    const files = [
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "seoo.type.abap", contents: type},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    await dumpNrun(files);
  });

  it("test-51", async () => {
// INTF default parameter from constant
    const intf = `
INTERFACE zif_html PUBLIC.
  CONSTANTS:
    BEGIN OF c_action_type,
      sapevent TYPE c VALUE 'E',
    END OF c_action_type.

  METHODS a
    IMPORTING
      iv_typ TYPE c DEFAULT zif_html=>c_action_type-sapevent.
ENDINTERFACE.`;
    const clas = `
    CLASS zcl_html DEFINITION PUBLIC.
      PUBLIC SECTION.
        INTERFACES zif_html.
    ENDCLASS.
    CLASS zcl_html IMPLEMENTATION.
      METHOD zif_html~a.
        RETURN.
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
        METHODS foo
          IMPORTING
            iv_type TYPE c DEFAULT zif_html=>c_action_type-sapevent.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA ref TYPE REF TO zif_html.
        CREATE OBJECT ref TYPE zcl_html.
        ref->a( ).
        foo( ).
      ENDMETHOD.

      METHOD foo.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_html.clas.abap", contents: clas},
      {filename: "zif_html.intf.abap", contents: intf},
      {filename: "zcl_html.clas.testclasses.abap", contents: tests},
    ];
    await dumpNrun(files);
  });

  it("test-52", async () => {
// constant from interface accessed in implementing class
    const intf = `
INTERFACE zif_html PUBLIC.
  CONSTANTS:
    BEGIN OF c_action_type,
      sapevent TYPE c VALUE 'E',
    END OF c_action_type.
ENDINTERFACE.`;
    const clas = `
    CLASS zcl_html DEFINITION PUBLIC.
      PUBLIC SECTION.
        INTERFACES zif_html.
        METHODS run.
    ENDCLASS.
    CLASS zcl_html IMPLEMENTATION.
      METHOD run.
        WRITE / zif_html~c_action_type-sapevent.
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.

    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA ref TYPE REF TO zcl_html.
        CREATE OBJECT ref TYPE zcl_html.
        ref->run( ).
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_html.clas.abap", contents: clas},
      {filename: "zif_html.intf.abap", contents: intf},
      {filename: "zcl_html.clas.testclasses.abap", contents: tests},
    ];
    await dumpNrun(files);
  });

  it("test-53", async () => {
// class constructor in locals using global

    const clas = `
CLASS zcl_html DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.
CLASS zcl_html IMPLEMENTATION.
ENDCLASS.`;

    const locals = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS class_constructor.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD class_constructor.
    DATA ref TYPE REF TO zcl_html.
    CREATE OBJECT ref.
    WRITE 'hello hello'.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_html.clas.locals.abap", contents: locals},
      {filename: "zcl_html.clas.abap", contents: clas},
    ];
    await dumpNrun(files);
  });

  it("test-54", async () => {
// MESSAGE without database connection

    const msag_zag_unit_test = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_MSAG" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <T100A>
    <ARBGB>ZAG_UNIT_TEST</ARBGB>
    <MASTERLANG>E</MASTERLANG>
    <STEXT>test</STEXT>
   </T100A>
   <T100>
    <T100>
     <SPRSL>E</SPRSL>
     <ARBGB>ZAG_UNIT_TEST</ARBGB>
     <MSGNR>000</MSGNR>
     <TEXT>hello world</TEXT>
    </T100>
   </T100>
  </asx:values>
 </asx:abap>
</abapGit>`;

    const clas = `
CLASS zcl_html DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.
CLASS zcl_html IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS test01 FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD test01.
    DATA lv_str TYPE string.
    MESSAGE e000(zag_unit_test) INTO lv_str.
    ASSERT lv_str = 'hello world'.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
      {filename: "zcl_html.clas.testclasses.abap", contents: tests},
      {filename: "zcl_html.clas.abap", contents: clas},
    ];
    await dumpNrun(files, false);
  });

  it("test-55", async () => {
    // CREATE DATA dynamic global interface

    const intf = `
    INTERFACE if_bar PUBLIC.
      CONSTANTS value TYPE i VALUE 2.
    ENDINTERFACE.`;

    const clas = `
    CLASS zcl_html DEFINITION PUBLIC.
      PUBLIC SECTION.
    ENDCLASS.
    CLASS zcl_html IMPLEMENTATION.
    ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS test01 FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD test01.
    DATA lr_data TYPE REF TO data.
    CREATE DATA lr_data TYPE REF TO ('IF_BAR').
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_html.clas.testclasses.abap", contents: tests},
      {filename: "if_bar.intf.abap", contents: intf},
      {filename: "zcl_html.clas.abap", contents: clas},
    ];
    await dumpNrun(files, false);
  });

  it("test-56", async () => {
    // State via top variable in function group

    const file1 = `class ZCL_FUGR_TEST definition public final create public .
  public section.
  protected section.
  private section.
ENDCLASS.

CLASS ZCL_FUGR_TEST IMPLEMENTATION.
ENDCLASS.`;

    const file2 = `CLASS ltcl_Test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS FINAL.
  PRIVATE SECTION.
    METHODS test FOR TESTING.
ENDCLASS.


CLASS ltcl_Test IMPLEMENTATION.

  METHOD test.

    DATA lc_value TYPE i VALUE 34.
    DATA lv_value TYPE i.

    CALL FUNCTION 'ZFUGR_SET'
      EXPORTING
        value = lc_value.

    CALL FUNCTION 'ZFUGR_GET'
      IMPORTING
        value = lv_value.

    ASSERT lv_value = lc_value.

  ENDMETHOD.

ENDCLASS.`;

    const file3 = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_CLAS" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <VSEOCLASS>
    <CLSNAME>ZCL_FUGR_TEST</CLSNAME>
    <LANGU>E</LANGU>
    <DESCRIPT>test</DESCRIPT>
    <STATE>1</STATE>
    <CLSCCINCL>X</CLSCCINCL>
    <FIXPT>X</FIXPT>
    <UNICODE>X</UNICODE>
    <WITH_UNIT_TESTS>X</WITH_UNIT_TESTS>
   </VSEOCLASS>
  </asx:values>
 </asx:abap>
</abapGit>`;

    const file4 = `FUNCTION-POOL zfugr.                        "MESSAGE-ID ..

* INCLUDE LZFUGRD...                         " Local class definition

DATA int TYPE i.

CONSTANTS moo TYPE i VALUE 3.
`;

    const file5 = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <PROGDIR>
    <NAME>LZFUGRTOP</NAME>
    <DBAPL>S</DBAPL>
    <DBNA>D$</DBNA>
    <SUBC>I</SUBC>
    <APPL>S</APPL>
    <FIXPT>X</FIXPT>
    <LDBNAME>D$S</LDBNAME>
    <UCCHECK>X</UCCHECK>
   </PROGDIR>
  </asx:values>
 </asx:abap>
</abapGit>`;

    const file6 = `
  INCLUDE LZFUGRTOP.                         " Global Declarations
  INCLUDE LZFUGRUXX.                         " Function Modules`;

    const file7 = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <PROGDIR>
    <NAME>SAPLZFUGR</NAME>
    <DBAPL>S</DBAPL>
    <DBNA>D$</DBNA>
    <SUBC>F</SUBC>
    <APPL>S</APPL>
    <RLOAD>E</RLOAD>
    <FIXPT>X</FIXPT>
    <LDBNAME>D$S</LDBNAME>
    <UCCHECK>X</UCCHECK>
   </PROGDIR>
  </asx:values>
 </asx:abap>
</abapGit>`;

    const file8 = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_FUGR" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <AREAT>test</AREAT>
   <INCLUDES>
    <SOBJ_NAME>LZFUGRTOP</SOBJ_NAME>
    <SOBJ_NAME>SAPLZFUGR</SOBJ_NAME>
   </INCLUDES>
   <FUNCTIONS>
    <item>
     <FUNCNAME>ZFUGR_GET</FUNCNAME>
     <SHORT_TEXT>get</SHORT_TEXT>
     <EXPORT>
      <RSEXP>
       <PARAMETER>VALUE</PARAMETER>
       <TYP>I</TYP>
      </RSEXP>
     </EXPORT>
     <DOCUMENTATION>
      <RSFDO>
       <PARAMETER>VALUE</PARAMETER>
       <KIND>P</KIND>
      </RSFDO>
     </DOCUMENTATION>
    </item>
    <item>
     <FUNCNAME>ZFUGR_SET</FUNCNAME>
     <SHORT_TEXT>set</SHORT_TEXT>
     <IMPORT>
      <RSIMP>
       <PARAMETER>VALUE</PARAMETER>
       <REFERENCE>X</REFERENCE>
       <TYP>I</TYP>
      </RSIMP>
     </IMPORT>
     <DOCUMENTATION>
      <RSFDO>
       <PARAMETER>VALUE</PARAMETER>
       <KIND>P</KIND>
      </RSFDO>
     </DOCUMENTATION>
    </item>
   </FUNCTIONS>
  </asx:values>
 </asx:abap>
</abapGit>`;

    const file9 = `FUNCTION zfugr_get.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  EXPORTING
*"     VALUE(VALUE) TYPE  I
*"----------------------------------------------------------------------

  value = int.

ENDFUNCTION.`;

    const file10 = `FUNCTION zfugr_set.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  IMPORTING
*"     REFERENCE(VALUE) TYPE  I
*"----------------------------------------------------------------------

  int = value.

ENDFUNCTION.`;

    const files = [
      {filename: "zcl_fugr_test.clas.abap", contents: file1},
      {filename: "zcl_fugr_test.clas.testclasses.abap", contents: file2},
      {filename: "zcl_fugr_test.clas.xml", contents: file3},
      {filename: "zfugr.fugr.lzfugrtop.abap", contents: file4},
      {filename: "zfugr.fugr.lzfugrtop.xml", contents: file5},
      {filename: "zfugr.fugr.saplzfugr.abap", contents: file6},
      {filename: "zfugr.fugr.saplzfugr.xml", contents: file7},
      {filename: "zfugr.fugr.xml", contents: file8},
      {filename: "zfugr.fugr.zfugr_get.abap", contents: file9},
      {filename: "zfugr.fugr.zfugr_set.abap", contents: file10},
    ];
    await dumpNrun(files, false);
  });

  it("test-56-keyword-parameters", async () => {
    // function module parameters named like JavaScript keywords, RETURN on every BAPI

    const clas = `CLASS zcl_fugr_kw DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_fugr_kw IMPLEMENTATION.
ENDCLASS.`;

    const tests = `CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS FINAL.
  PRIVATE SECTION.
    METHODS test FOR TESTING.
    METHODS optional_default FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.

  METHOD test.
    DATA lv_result TYPE i.

    CALL FUNCTION 'ZFUGRKW_CALC'
      EXPORTING
        delete = 41
      IMPORTING
        return = lv_result.

    ASSERT lv_result = 42.
  ENDMETHOD.

  METHOD optional_default.
    DATA lv_result TYPE i.

    CALL FUNCTION 'ZFUGRKW_CALC'
      IMPORTING
        return = lv_result.

    ASSERT lv_result = 1.
  ENDMETHOD.

ENDCLASS.`;

    const top = `FUNCTION-POOL zfugrkw.`;

    const topxml = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <PROGDIR>
    <NAME>LZFUGRKWTOP</NAME>
    <SUBC>I</SUBC>
    <UCCHECK>X</UCCHECK>
   </PROGDIR>
  </asx:values>
 </asx:abap>
</abapGit>`;

    const sapl = `
  INCLUDE LZFUGRKWTOP.
  INCLUDE LZFUGRKWUXX.`;

    const saplxml = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <PROGDIR>
    <NAME>SAPLZFUGRKW</NAME>
    <SUBC>F</SUBC>
    <UCCHECK>X</UCCHECK>
   </PROGDIR>
  </asx:values>
 </asx:abap>
</abapGit>`;

    const fugrxml = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_FUGR" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <AREAT>test</AREAT>
   <INCLUDES>
    <SOBJ_NAME>LZFUGRKWTOP</SOBJ_NAME>
    <SOBJ_NAME>SAPLZFUGRKW</SOBJ_NAME>
   </INCLUDES>
   <FUNCTIONS>
    <item>
     <FUNCNAME>ZFUGRKW_CALC</FUNCNAME>
     <SHORT_TEXT>keyword parameters</SHORT_TEXT>
     <IMPORT>
      <RSIMP>
       <PARAMETER>DELETE</PARAMETER>
       <OPTIONAL>X</OPTIONAL>
       <TYP>I</TYP>
      </RSIMP>
     </IMPORT>
     <EXPORT>
      <RSEXP>
       <PARAMETER>RETURN</PARAMETER>
       <TYP>I</TYP>
      </RSEXP>
     </EXPORT>
    </item>
   </FUNCTIONS>
  </asx:values>
 </asx:abap>
</abapGit>`;

    const calc = `FUNCTION zfugrkw_calc.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  IMPORTING
*"     REFERENCE(DELETE) TYPE  I OPTIONAL
*"  EXPORTING
*"     VALUE(RETURN) TYPE  I
*"----------------------------------------------------------------------

  return = delete + 1.

ENDFUNCTION.`;

    const files = [
      {filename: "zcl_fugr_kw.clas.abap", contents: clas},
      {filename: "zcl_fugr_kw.clas.testclasses.abap", contents: tests},
      {filename: "zfugrkw.fugr.lzfugrkwtop.abap", contents: top},
      {filename: "zfugrkw.fugr.lzfugrkwtop.xml", contents: topxml},
      {filename: "zfugrkw.fugr.saplzfugrkw.abap", contents: sapl},
      {filename: "zfugrkw.fugr.saplzfugrkw.xml", contents: saplxml},
      {filename: "zfugrkw.fugr.xml", contents: fugrxml},
      {filename: "zfugrkw.fugr.zfugrkw_calc.abap", contents: calc},
    ];
    await dumpNrun(files, false);
  });

  it("test-57", async () => {
    // check private SETUP method is called

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    DATA val TYPE i.
    METHODS setup.
    METHODS sdfsd FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD setup.
    val = 2.
  ENDMETHOD.

  METHOD sdfsd.
    ASSERT val = 2.
  ENDMETHOD.
ENDCLASS.`;

const clas = `
CLASS zcl_html DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.
CLASS zcl_html IMPLEMENTATION.
ENDCLASS.`;

    const files = [
      {filename: "zcl_html.clas.testclasses.abap", contents: tests},
      {filename: "zcl_html.clas.abap", contents: clas},
    ];
    await dumpNrun(files, false);
  });

  it("test-58", async () => {
    // call private method instance

    const tests = `
CLASS ltcl_test DEFINITION DEFERRED.
CLASS zcl_friends_test DEFINITION LOCAL FRIENDS ltcl_test.

CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS priv FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.

  METHOD priv.
    DATA lo TYPE REF TO zcl_friends_test.
    CREATE OBJECT lo.
    lo->priv( ).
  ENDMETHOD.

ENDCLASS.`;

const clas = `
CLASS zcl_friends_test DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PRIVATE SECTION.
    METHODS priv.
ENDCLASS.

CLASS ZCL_FRIENDS_TEST IMPLEMENTATION.
  METHOD priv.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_friends_test.clas.testclasses.abap", contents: tests},
      {filename: "zcl_friends_test.clas.abap", contents: clas},
    ];
    await dumpNrun(files, false);
  });

  it("test-59", async () => {
    // call private method static

    const tests = `
CLASS ltcl_test DEFINITION DEFERRED.
CLASS zcl_friends_test DEFINITION LOCAL FRIENDS ltcl_test.

CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS priv FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.

  METHOD priv.
    DATA lo TYPE REF TO zcl_friends_test.
    CREATE OBJECT lo.
    lo->priv( ).
  ENDMETHOD.

ENDCLASS.`;

const clas = `
CLASS zcl_friends_test DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PRIVATE SECTION.
    CLASS-METHODS priv.
ENDCLASS.

CLASS ZCL_FRIENDS_TEST IMPLEMENTATION.
  METHOD priv.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_friends_test.clas.testclasses.abap", contents: tests},
      {filename: "zcl_friends_test.clas.abap", contents: clas},
    ];
    await dumpNrun(files, false);
  });

  it("test-60", async () => {
    // INSTANCEOF with global classes

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS test FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.

  METHOD test.
    DATA ref TYPE REF TO object.
    IF ref IS INSTANCE OF zcl_global.
    ENDIF.
  ENDMETHOD.

ENDCLASS.`;

const clas = `
CLASS zcl_placeholder DEFINITION PUBLIC FINAL CREATE PUBLIC.
ENDCLASS.

CLASS zcl_placeholder IMPLEMENTATION.
ENDCLASS.`;

const zcl_global = `
CLASS zcl_global DEFINITION PUBLIC FINAL CREATE PUBLIC.
ENDCLASS.
CLASS zcl_global IMPLEMENTATION.
ENDCLASS.`;

    const files = [
      {filename: "zcl_global.clas.abap", contents: zcl_global},
      {filename: "zcl_placeholder.clas.testclasses.abap", contents: tests},
      {filename: "zcl_placeholder.clas.abap", contents: clas},
    ];
    await dumpNrun(files, false);
  });

  it("test-61", async () => {
// update non existing table, should throw cx_sy_dynamic_osql_semantics

    const cxroot = `
CLASS cx_root DEFINITION PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.`;

// "FROM cx_root" is not correct, but ok for the testcase
    const cx = `CLASS cx_sy_dynamic_osql_semantics DEFINITION PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_sy_dynamic_osql_semantics IMPLEMENTATION.
ENDCLASS.`;

    const clas = `CLASS zcl_select_nono DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_select_nono IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS select FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD select.

      TRY.
          UPDATE ('ASDSDF') SET abap_language_version = 1 WHERE domname = 2.
        CATCH cx_sy_dynamic_osql_semantics ##NO_HANDLER.
          WRITE 'ok'.
      ENDTRY.

  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "t000.tabl.xml", contents: t000}, // one database table is required or database does not startup
      {filename: "cx_sy_dynamic_osql_semantics.clas.abap", contents: cx},
      {filename: "zcl_select_nono.clas.abap", contents: clas},
      {filename: "zcl_select_nono.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("ok");
  });

  it("test-62", async () => {
// READ REPORT from REPOSRC

    const prog = `WRITE 'read report target'.
WRITE 'second line'.`;

    const clas = `CLASS zcl_read_report DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.
CLASS zcl_read_report IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS read_report FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD read_report.
    DATA lt_source TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
    DATA lv_line TYPE string.

    READ REPORT 'ZREAD_REPORT_TARGET' INTO lt_source.

    ASSERT sy-subrc = 0.
    ASSERT lines( lt_source ) = 2.
    READ TABLE lt_source INDEX 1 INTO lv_line.
    ASSERT lv_line = |WRITE 'read report target'.|.
    READ TABLE lt_source INDEX 2 INTO lv_line.
    ASSERT lv_line = |WRITE 'second line'.|.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "reposrc.tabl.xml", contents: reposrc},
      {filename: "zread_report_target.prog.abap", contents: prog},
      {filename: "zcl_read_report.clas.abap", contents: clas},
      {filename: "zcl_read_report.clas.testclasses.abap", contents: tests},
    ];
    await dumpNrun(files);
  });

  it("test-63", async () => {
// resolve text symbols from class XML

    const clas = `CLASS zcl_text_symbol_repro DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    CLASS-METHODS run RETURNING VALUE(result) TYPE string.
ENDCLASS.

CLASS zcl_text_symbol_repro IMPLEMENTATION.
  METHOD run.
    result = TEXT-001.
  ENDMETHOD.
ENDCLASS.`;

    const xml = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_CLAS" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <VSEOCLASS>
    <CLSNAME>ZCL_TEXT_SYMBOL_REPRO</CLSNAME>
    <LANGU>E</LANGU>
    <DESCRIPT>Text symbol transpiler reproducer</DESCRIPT>
    <STATE>1</STATE>
    <UNICODE>5</UNICODE>
   </VSEOCLASS>
   <TPOOL>
    <item>
     <ID>I</ID>
     <KEY>001</KEY>
     <ENTRY>Resolved text symbol</ENTRY>
     <LENGTH>20</LENGTH>
    </item>
   </TPOOL>
  </asx:values>
 </asx:abap>
</abapGit>`;

    const tests = `CLASS ltcl_text_symbol_repro DEFINITION
  FOR TESTING
  RISK LEVEL HARMLESS
  DURATION SHORT
  FINAL.
  PRIVATE SECTION.
    METHODS resolves_text_symbol FOR TESTING.
ENDCLASS.

CLASS ltcl_text_symbol_repro IMPLEMENTATION.
  METHOD resolves_text_symbol.
    ASSERT zcl_text_symbol_repro=>run( ) = 'Resolved text symbol'.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_text_symbol_repro.clas.abap", contents: clas},
      {filename: "zcl_text_symbol_repro.clas.xml", contents: xml},
      {filename: "zcl_text_symbol_repro.clas.testclasses.abap", contents: tests},
    ];
    await dumpNrun(files, false);
  });

  it("test-64", async () => {
    // access private static variable via LOCAL FRIENDS

    const tests = `
CLASS ltcl_test DEFINITION DEFERRED.
CLASS zcl_friends_test DEFINITION LOCAL FRIENDS ltcl_test.

CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS access_private_static_variable FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD access_private_static_variable.
    ASSERT zcl_friends_test=>priv = 42.

    DATA cut TYPE REF TO zcl_friends_test.
    CREATE OBJECT cut.
    ASSERT cut->priv = 42.
  ENDMETHOD.
ENDCLASS.`;

    const clas = `
CLASS zcl_friends_test DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PRIVATE SECTION.
    CLASS-DATA priv TYPE i VALUE 42.
ENDCLASS.

CLASS zcl_friends_test IMPLEMENTATION.
ENDCLASS.`;

    const files = [
      {filename: "zcl_friends_test.clas.testclasses.abap", contents: tests},
      {filename: "zcl_friends_test.clas.abap", contents: clas},
    ];
    await dumpNrun(files, false);
  });

  it("test-65", async () => {
    // global class with a constant in the local definitions include

    const localsDef = `
CLASS lcl_constants DEFINITION.
  PUBLIC SECTION.
    CONSTANTS gc_value TYPE i VALUE 42.
ENDCLASS.`;

    const localsImp = `
CLASS lcl_constants IMPLEMENTATION.
ENDCLASS.`;

    const clas = `
CLASS zcl_locals_def_constant DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    CLASS-METHODS get_value RETURNING VALUE(result) TYPE i.
ENDCLASS.

CLASS zcl_locals_def_constant IMPLEMENTATION.
  METHOD get_value.
    result = lcl_constants=>gc_value.
  ENDMETHOD.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS constant_from_locals_def FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD constant_from_locals_def.
    ASSERT zcl_locals_def_constant=>get_value( ) = 42.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_locals_def_constant.clas.locals_def.abap", contents: localsDef},
      {filename: "zcl_locals_def_constant.clas.locals_imp.abap", contents: localsImp},
      {filename: "zcl_locals_def_constant.clas.abap", contents: clas},
      {filename: "zcl_locals_def_constant.clas.testclasses.abap", contents: tests},
    ];
    await dumpNrun(files, false);
  });

  it("test-66", async () => {
// INSERT dbtab FROM TABLE with a duplicate key raises CX_SY_OPEN_SQL_DB,
// leaves sy-subrc and sy-dbcnt alone and writes the other rows

    const cxroot = `
CLASS cx_root DEFINITION PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.`;

// "FROM cx_root" is not correct, but ok for the testcase
    const cx = `CLASS cx_sy_open_sql_db DEFINITION PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_sy_open_sql_db IMPLEMENTATION.
ENDCLASS.`;

    const zdbw = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>ZDBW</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
    <CLIDEP>X</CLIDEP>
    <CONTFLAG>A</CONTFLAG>
   </DD02V>
   <DD03P_TABLE>
    <DD03P>
     <FIELDNAME>MANDT</FIELDNAME>
     <KEYFLAG>X</KEYFLAG>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000006</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000003</LENG>
    </DD03P>
    <DD03P>
     <FIELDNAME>ID</FIELDNAME>
     <KEYFLAG>X</KEYFLAG>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000020</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000010</LENG>
    </DD03P>
    <DD03P>
     <FIELDNAME>VAL</FIELDNAME>
     <INTTYPE>X</INTTYPE>
     <INTLEN>000004</INTLEN>
     <DATATYPE>INT4</DATATYPE>
     <LENG>000010</LENG>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;

    const clas = `CLASS zcl_insert_dup DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_insert_dup IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS insert FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD insert.
    DATA ls TYPE zdbw.
    DATA lt TYPE STANDARD TABLE OF zdbw WITH DEFAULT KEY.
    DATA lv_n TYPE i.
    DATA lv_out TYPE string.
    ls-id = 'A'.
    INSERT zdbw FROM ls.
    ls-id = 'B'.
    APPEND ls TO lt.
    ls-id = 'A'.
    APPEND ls TO lt.
    ls-id = 'C'.
    APPEND ls TO lt.
    sy-subrc = 7.
    sy-dbcnt = 7.
    TRY.
        INSERT zdbw FROM TABLE lt.
        lv_out = |no exception { sy-subrc }/{ sy-dbcnt }|.
      CATCH cx_sy_open_sql_db.
        lv_out = |caught { sy-subrc }/{ sy-dbcnt }|.
    ENDTRY.
    SELECT COUNT(*) FROM zdbw INTO lv_n.
    lv_out = |{ lv_out } { lv_n }|.
    WRITE / lv_out.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_open_sql_db.clas.abap", contents: cx},
      {filename: "zdbw.tabl.xml", contents: zdbw},
      {filename: "zcl_insert_dup.clas.abap", contents: clas},
      {filename: "zcl_insert_dup.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("caught 7/7 3");
  });

  it("test-67", async () => {
// PERFORM IN PROGRAM: a registered form runs, a missing form of a loaded program raises
// CX_SY_DYN_CALL_ILLEGAL_FORM, a program with no registered form CX_SY_PROGRAM_NOT_FOUND

    const prog = `FORM hello.
  WRITE 'hello'.
ENDFORM.`;

    const clas = `CLASS zcl_perform DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.
CLASS zcl_perform IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS test FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD test.
    DATA lv_prog TYPE c LENGTH 40.
    DATA lv_result TYPE string.
    lv_prog = 'ZPERFORM_TARGET'.
    PERFORM hello IN PROGRAM (lv_prog).
    TRY.
        PERFORM missing IN PROGRAM (lv_prog).
        lv_result = 'none'.
      CATCH cx_sy_dyn_call_illegal_form.
        lv_result = 'form'.
      CATCH cx_sy_program_not_found.
        lv_result = 'program'.
    ENDTRY.
    CLEAR lv_prog.
    TRY.
        PERFORM hello IN PROGRAM (lv_prog).
        lv_result = lv_result && ' none'.
      CATCH cx_sy_dyn_call_illegal_form.
        lv_result = lv_result && ' form'.
      CATCH cx_sy_program_not_found.
        lv_result = lv_result && ' program'.
    ENDTRY.
    WRITE / lv_result.
  ENDMETHOD.
ENDCLASS.`;

    const cxform = `
CLASS cx_sy_dyn_call_illegal_form DEFINITION PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_sy_dyn_call_illegal_form IMPLEMENTATION.
ENDCLASS.`;

    const cxprog = `
CLASS cx_sy_program_not_found DEFINITION PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_sy_program_not_found IMPLEMENTATION.
ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_dyn_call_illegal_form.clas.abap", contents: cxform},
      {filename: "cx_sy_program_not_found.clas.abap", contents: cxprog},
      {filename: "zperform_target.prog.abap", contents: prog},
      {filename: "zcl_perform.clas.abap", contents: clas},
      {filename: "zcl_perform.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false, true);
    expect(cons).to.include("hello");
    expect(cons).to.include("form program");
  });

  it("test-68", async () => {
// cast to a local class of a class pool should throw cx_sy_move_cast_error
    const clas = `
    CLASS zcl_foo DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_foo IMPLEMENTATION.
    ENDCLASS.`;
    const imp = `
    CLASS lcl_bar DEFINITION.
    ENDCLASS.
    CLASS lcl_bar IMPLEMENTATION.
    ENDCLASS.
    CLASS lcl_baz DEFINITION.
    ENDCLASS.
    CLASS lcl_baz IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA foo TYPE REF TO object.
        DATA bar TYPE REF TO lcl_bar.
        CREATE OBJECT foo TYPE lcl_baz.
        TRY.
            bar ?= foo.
            WRITE 'not expected'.
          CATCH cx_sy_move_cast_error.
            WRITE 'expected'.
        ENDTRY.
      ENDMETHOD.
    ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_move_cast_error.clas.abap", contents: cxmovecast},
      {filename: "zcl_foo.clas.abap", contents: clas},
      {filename: "zcl_foo.clas.locals_imp.abap", contents: imp},
      {filename: "zcl_foo.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files);
    expect(cons.split("\n")[1]).to.equal("expected");
  });

  it("test-69", async () => {
// FOR TESTING helper classes without test methods are not run, also when they live in locals_imp
    const clas = `
    CLASS zcl_helped DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_helped IMPLEMENTATION.
    ENDCLASS.`;
    const imp = `
    CLASS lth_in_locals DEFINITION FINAL FOR TESTING.
      PUBLIC SECTION.
        CLASS-METHODS text RETURNING VALUE(result) TYPE string.
    ENDCLASS.
    CLASS lth_in_locals IMPLEMENTATION.
      METHOD text.
        result = 'from locals'.
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS lth_in_testclasses DEFINITION FINAL FOR TESTING.
      PUBLIC SECTION.
        CLASS-METHODS text RETURNING VALUE(result) TYPE string.
    ENDCLASS.
    CLASS lth_in_testclasses IMPLEMENTATION.
      METHOD text.
        result = 'from testclasses'.
      ENDMETHOD.
    ENDCLASS.
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE lth_in_locals=>text( ).
        WRITE / lth_in_testclasses=>text( ).
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_helped.clas.abap", contents: clas},
      {filename: "zcl_helped.clas.locals_imp.abap", contents: imp},
      {filename: "zcl_helped.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons).to.include("from locals");
    expect(cons).to.include("from testclasses");
    expect(cons).to.not.include("lth_");
  });

  it("test-70", async () => {
// a constant of a local interface in locals_def, used from the class, locals_imp and the test classes
    const clas = `
    CLASS zcl_texts DEFINITION PUBLIC.
      PUBLIC SECTION.
        CLASS-METHODS from_main RETURNING VALUE(result) TYPE string.
    ENDCLASS.
    CLASS zcl_texts IMPLEMENTATION.
      METHOD from_main.
        result = lif_texts=>main.
      ENDMETHOD.
    ENDCLASS.`;
    const def = `
    INTERFACE lif_texts.
      CONSTANTS main TYPE string VALUE \`from locals_def\`.
    ENDINTERFACE.`;
    const imp = `
    CLASS lcl_reader DEFINITION.
      PUBLIC SECTION.
        CLASS-METHODS read RETURNING VALUE(result) TYPE string.
    ENDCLASS.
    CLASS lcl_reader IMPLEMENTATION.
      METHOD read.
        result = lif_texts=>main.
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE / zcl_texts=>from_main( ).
        WRITE / lcl_reader=>read( ).
        WRITE / lif_texts=>main.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_texts.clas.abap", contents: clas},
      {filename: "zcl_texts.clas.locals_def.abap", contents: def},
      {filename: "zcl_texts.clas.locals_imp.abap", contents: imp},
      {filename: "zcl_texts.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n").slice(1, 4)).to.deep.equal(["from locals_def", "from locals_def", "from locals_def"]);
  });

  // FOR TESTING methods inherited from a local ABSTRACT base: the runner listed the
  // methods of each concrete class from its own definition, so a subclass with no
  // methods of its own never ran
  it("inherited test methods, abstract base with two concrete subclasses", async () => {
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltc_base DEFINITION ABSTRACT FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
      PROTECTED SECTION.
        METHODS create ABSTRACT RETURNING VALUE(r) TYPE string.
      PRIVATE SECTION.
        METHODS it_works FOR TESTING.
    ENDCLASS.
    CLASS ltc_base IMPLEMENTATION.
      METHOD it_works.
        WRITE create( ).
      ENDMETHOD.
    ENDCLASS.

    CLASS ltc_impl_a DEFINITION INHERITING FROM ltc_base FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
      PROTECTED SECTION.
        METHODS create REDEFINITION.
    ENDCLASS.
    CLASS ltc_impl_a IMPLEMENTATION.
      METHOD create.
        r = 'from a'.
      ENDMETHOD.
    ENDCLASS.

    CLASS ltc_impl_b DEFINITION INHERITING FROM ltc_base FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
      PROTECTED SECTION.
        METHODS create REDEFINITION.
      PRIVATE SECTION.
        METHODS own FOR TESTING.
    ENDCLASS.
    CLASS ltc_impl_b IMPLEMENTATION.
      METHOD create.
        r = 'from b'.
      ENDMETHOD.
      METHOD own.
        WRITE 'own'.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    // WRITE output has no trailing newline, so check the order of occurrence
    let pos = -1;
    for (const expected of [
      "ZCL_CLIENT: running ltc_impl_a->it_works",
      "from a",
      "ZCL_CLIENT: running ltc_impl_b->it_works",
      "from b",
      "ZCL_CLIENT: running ltc_impl_b->own",
      "own",
    ]) {
      const next = cons.indexOf(expected, pos + 1);
      expect(next, expected).to.be.greaterThan(pos);
      pos = next;
    }
    expect(cons).to.not.include("ltc_base");
  });

  it("inherited test methods, listed in the open runner script, the abstract base is not", async () => {
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltc_base DEFINITION ABSTRACT FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
      PRIVATE SECTION.
        METHODS it_works FOR TESTING.
    ENDCLASS.
    CLASS ltc_base IMPLEMENTATION.
      METHOD it_works.
      ENDMETHOD.
    ENDCLASS.

    CLASS ltc_impl DEFINITION INHERITING FROM ltc_base FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
    ENDCLASS.
    CLASS ltc_impl IMPLEMENTATION.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const memory = files.map(f => new abaplint.MemoryFile(f.filename, f.contents));
    const reg: abaplint.IRegistry = new abaplint.Registry().addFiles(memory);
    const output = await new Transpiler({addCommonJS: true}).run(reg);
    expect(output.unitTestScriptOpen).to.include(`testclass_name.set("LTC_IMPL");`);
    expect(output.unitTestScriptOpen).to.include(`method_name.set("IT_WORKS");`);
    expect(output.unitTestScriptOpen).to.not.include(`testclass_name.set("LTC_BASE");`);
    expect(output.unitTestScript).to.include(`localClass: "ltc_impl"`);
    expect(output.unitTestScript).to.not.include(`localClass: "ltc_base"`);
  });

  function progXml(name: string, subc: "1" | "I") {
    return `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_PROG" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <PROGDIR>
    <NAME>${name.toUpperCase()}</NAME>
    <SUBC>${subc}</SUBC>
   </PROGDIR>
  </asx:values>
 </asx:abap>
</abapGit>`;
  }

  it("test-71", async () => {
// local test class in an include of a program, using global data from the TOP include
    const prog = `REPORT zrepro.

INCLUDE zrepro_top.

START-OF-SELECTION.
  PERFORM run.

FORM run.
  gv_value = gv_value + 1.
ENDFORM.

INCLUDE zrepro_t01.`;
    const top = `DATA gv_value TYPE i.`;
    const t01 = `CLASS ltcl_test DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS test_run FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD test_run.
    CLEAR gv_value.
    PERFORM run.
    ASSERT gv_value = 1.
    WRITE / |value { gv_value }|.
  ENDMETHOD.
ENDCLASS.`;
    const files = [
      {filename: "zrepro.prog.abap", contents: prog},
      {filename: "zrepro.prog.xml", contents: progXml("zrepro", "1")},
      {filename: "zrepro_top.prog.abap", contents: top},
      {filename: "zrepro_top.prog.xml", contents: progXml("zrepro_top", "I")},
      {filename: "zrepro_t01.prog.abap", contents: t01},
      {filename: "zrepro_t01.prog.xml", contents: progXml("zrepro_t01", "I")},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons).to.include("ZREPRO: running ltcl_test->test_run");
    expect(cons).to.include("value 1");

    // KERNEL_UNIT_RUNNER finds the class as "PROG-ZREPRO-LTCL_TEST" after the program module is imported
    const open = fs.readFileSync(path.join(outputFolder, "index_open.mjs"), "utf8");
    expect(open).to.include(`await import("./zrepro.prog.mjs");`);
    expect(open).to.include(`class_name.set("ZREPRO");`);
    expect(open).to.include(`testclass_name.set("LTCL_TEST");`);
    expect(open).to.include(`method_name.set("TEST_RUN");`);
  });

  it("test-72", async () => {
// local test class directly in the main program
    const prog = `REPORT zdirect.

CLASS lcl_calc DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS double IMPORTING iv TYPE i RETURNING VALUE(rv) TYPE i.
ENDCLASS.

CLASS lcl_calc IMPLEMENTATION.
  METHOD double.
    rv = iv * 2.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_test DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS test_double FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD test_double.
    ASSERT lcl_calc=>double( 21 ) = 42.
    WRITE / 'doubled'.
  ENDMETHOD.
ENDCLASS.`;
    const files = [
      {filename: "zdirect.prog.abap", contents: prog},
      {filename: "zdirect.prog.xml", contents: progXml("zdirect", "1")},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons).to.include("ZDIRECT: running ltcl_test->test_double");
    expect(cons).to.include("doubled");
  });

  it("test-73", async () => {
// importing the program for unit testing must not run its event blocks, test class in a nested include
    const prog = `REPORT zevents.

DATA gv_state TYPE string.

INITIALIZATION.
  gv_state = 'initialization'.

START-OF-SELECTION.
  gv_state = 'start'.
  WRITE / 'report ran'.

END-OF-SELECTION.
  gv_state = 'end'.

INCLUDE zevents_a.`;
    const includeA = `INCLUDE zevents_b.`;
    const includeB = `CLASS ltcl_test DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS not_run FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD not_run.
    ASSERT gv_state IS INITIAL.
    WRITE / 'state initial'.
  ENDMETHOD.
ENDCLASS.`;
    const files = [
      {filename: "zevents.prog.abap", contents: prog},
      {filename: "zevents.prog.xml", contents: progXml("zevents", "1")},
      {filename: "zevents_a.prog.abap", contents: includeA},
      {filename: "zevents_a.prog.xml", contents: progXml("zevents_a", "I")},
      {filename: "zevents_b.prog.abap", contents: includeB},
      {filename: "zevents_b.prog.xml", contents: progXml("zevents_b", "I")},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons).to.include("ZEVENTS: running ltcl_test->not_run");
    expect(cons).to.include("state initial");
    expect(cons).to.not.include("report ran");
  });

  it("test-74", async () => {
// program with a selection screen, a FORM name with dashes and a local exception class without IMPLEMENTATION
    const prog = `REPORT zscreen.

SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME TITLE TEXT-001.
SELECTION-SCREEN COMMENT /1(20) t_info.
PARAMETERS p_max TYPE i DEFAULT 3.
SELECTION-SCREEN END OF BLOCK b1.

CLASS lcx_test_stop DEFINITION INHERITING FROM cx_no_check FINAL.
ENDCLASS.

INITIALIZATION.
  t_info = 'Info'.

START-OF-SELECTION.
  PERFORM top-of-page.

FORM top-of-page.
  WRITE / |max { p_max }|.
ENDFORM.

FORM stop.
  RAISE EXCEPTION TYPE lcx_test_stop.
ENDFORM.

CLASS ltcl_test DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS run FOR TESTING.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD run.
    PERFORM top-of-page.
    TRY.
        PERFORM stop.
      CATCH lcx_test_stop.
        WRITE / 'stopped'.
    ENDTRY.
    t_info = 'Set'.
    WRITE / t_info.
  ENDMETHOD.
ENDCLASS.`;
    const cxnocheck = `CLASS cx_no_check DEFINITION PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_no_check IMPLEMENTATION.
ENDCLASS.`;
    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_no_check.clas.abap", contents: cxnocheck},
      {filename: "zscreen.prog.abap", contents: prog},
      {filename: "zscreen.prog.xml", contents: progXml("zscreen", "1")},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons).to.include("ZSCREEN: running ltcl_test->run");
    expect(cons).to.include("max 3");
    expect(cons).to.include("stopped");
    expect(cons).to.include("Set");
  });

  it("test-75", async () => {
// a local class inheriting from its own global class: the class pool's modules must load
    const clas = `
    CLASS zcl_owner DEFINITION PUBLIC.
      PUBLIC SECTION.
        CLASS-DATA gv_count TYPE i.
        CLASS-METHODS class_constructor.
        CLASS-METHODS make RETURNING VALUE(result) TYPE REF TO zcl_owner.
        METHODS name RETURNING VALUE(result) TYPE string.
    ENDCLASS.
    CLASS zcl_owner IMPLEMENTATION.
      METHOD class_constructor.
        gv_count = 10.
      ENDMETHOD.
      METHOD make.
        CREATE OBJECT result TYPE lcl_sub.
      ENDMETHOD.
      METHOD name.
        result = 'owner'.
      ENDMETHOD.
    ENDCLASS.`;
    const imp = `
    CLASS lcl_sub DEFINITION INHERITING FROM zcl_owner.
      PUBLIC SECTION.
        METHODS name REDEFINITION.
    ENDCLASS.
    CLASS lcl_sub IMPLEMENTATION.
      METHOD name.
        DATA lv_count TYPE i.
        gv_count = gv_count + 1.
        lv_count = zcl_owner=>gv_count.
        result = |sub { super->name( ) } { lv_count }|.
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA lo_sub TYPE REF TO lcl_sub.
        WRITE / zcl_owner=>make( )->name( ).
        CREATE OBJECT lo_sub.
        WRITE / lo_sub->name( ).
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_owner.clas.abap", contents: clas},
      {filename: "zcl_owner.clas.locals_imp.abap", contents: imp},
      {filename: "zcl_owner.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n").slice(1, 3)).to.deep.equal(["sub owner 11", "sub owner 12"]);
  });

  it("test-76", async () => {
// a local exception class inheriting from its own global exception class
    const cx = `
    CLASS zcx_owner DEFINITION PUBLIC INHERITING FROM cx_root.
      PUBLIC SECTION.
        CLASS-METHODS raise_local RAISING zcx_owner.
        METHODS text RETURNING VALUE(result) TYPE string.
    ENDCLASS.
    CLASS zcx_owner IMPLEMENTATION.
      METHOD raise_local.
        RAISE EXCEPTION TYPE lcx_local.
      ENDMETHOD.
      METHOD text.
        result = 'global'.
      ENDMETHOD.
    ENDCLASS.`;
    const def = `
    CLASS lcx_local DEFINITION INHERITING FROM zcx_owner.
      PUBLIC SECTION.
        METHODS text REDEFINITION.
    ENDCLASS.`;
    const imp = `
    CLASS lcx_local IMPLEMENTATION.
      METHOD text.
        result = 'local'.
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        DATA lx_owner TYPE REF TO zcx_owner.
        TRY.
            zcx_owner=>raise_local( ).
          CATCH zcx_owner INTO lx_owner.
            WRITE / lx_owner->text( ).
        ENDTRY.
        TRY.
            RAISE EXCEPTION TYPE lcx_local.
          CATCH cx_root.
            WRITE / 'caught'.
        ENDTRY.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "zcx_owner.clas.abap", contents: cx},
      {filename: "zcx_owner.clas.locals_def.abap", contents: def},
      {filename: "zcx_owner.clas.locals_imp.abap", contents: imp},
      {filename: "zcx_owner.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n").slice(1, 3)).to.deep.equal(["local", "caught"]);
  });

  it("test-77", async () => {
// a local class inheriting from another global class, which uses the first class: still loads
    const base = `
    CLASS zcl_base DEFINITION PUBLIC.
      PUBLIC SECTION.
        METHODS name RETURNING VALUE(result) TYPE string.
        CLASS-METHODS other RETURNING VALUE(result) TYPE string.
    ENDCLASS.
    CLASS zcl_base IMPLEMENTATION.
      METHOD name.
        result = 'base'.
      ENDMETHOD.
      METHOD other.
        result = zcl_user=>run( ).
      ENDMETHOD.
    ENDCLASS.`;
    const user = `
    CLASS zcl_user DEFINITION PUBLIC.
      PUBLIC SECTION.
        CLASS-METHODS run RETURNING VALUE(result) TYPE string.
    ENDCLASS.
    CLASS zcl_user IMPLEMENTATION.
      METHOD run.
        DATA lo_helper TYPE REF TO lcl_helper.
        CREATE OBJECT lo_helper.
        result = lo_helper->name( ).
      ENDMETHOD.
    ENDCLASS.`;
    const imp = `
    CLASS lcl_helper DEFINITION INHERITING FROM zcl_base.
      PUBLIC SECTION.
        METHODS name REDEFINITION.
    ENDCLASS.
    CLASS lcl_helper IMPLEMENTATION.
      METHOD name.
        result = |helper of { super->name( ) }|.
      ENDMETHOD.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE / zcl_base=>other( ).
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_base.clas.abap", contents: base},
      {filename: "zcl_user.clas.abap", contents: user},
      {filename: "zcl_user.clas.locals_imp.abap", contents: imp},
      {filename: "zcl_user.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n")[1]).to.equal("helper of base");
  });


  it("test-78", async () => {
// an interface constant whose VALUE is another interface's constant; the referencing interface is loaded first
    const zifb = `
    INTERFACE zif_b PUBLIC.
      CONSTANTS y TYPE string VALUE zif_c=>x.
    ENDINTERFACE.`;
    const zifc = `
    INTERFACE zif_c PUBLIC.
      CONSTANTS x TYPE string VALUE 'c'.
    ENDINTERFACE.`;
    const clas = `
    CLASS zcl_consts DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_consts IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE / zif_b=>y.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zif_b.intf.abap", contents: zifb},
      {filename: "zif_c.intf.abap", contents: zifc},
      {filename: "zcl_consts.clas.abap", contents: clas},
      {filename: "zcl_consts.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n").slice(1, 2)).to.deep.equal(["c"]);
  });

  it("test-79", async () => {
// a chain of three interface constants
    const zifa = `
    INTERFACE zif_a PUBLIC.
      CONSTANTS z TYPE i VALUE zif_b=>y.
    ENDINTERFACE.`;
    const zifb = `
    INTERFACE zif_b PUBLIC.
      CONSTANTS y TYPE i VALUE zif_c=>x.
    ENDINTERFACE.`;
    const zifc = `
    INTERFACE zif_c PUBLIC.
      CONSTANTS x TYPE i VALUE 42.
    ENDINTERFACE.`;
    const clas = `
    CLASS zcl_consts DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_consts IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE / zif_a=>z.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zif_a.intf.abap", contents: zifa},
      {filename: "zif_b.intf.abap", contents: zifb},
      {filename: "zif_c.intf.abap", contents: zifc},
      {filename: "zcl_consts.clas.abap", contents: clas},
      {filename: "zcl_consts.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n").slice(1, 2)).to.deep.equal(["42"]);
  });

  it("test-80", async () => {
// an interface constant from another interface's constant whose value is the %_newline builtin
    const zifn = `
    INTERFACE zif_n PUBLIC.
      CONSTANTS nl TYPE c LENGTH 1 VALUE zif_p=>nl.
    ENDINTERFACE.`;
    const zifp = `
    INTERFACE zif_p PUBLIC.
      CONSTANTS nl TYPE c LENGTH 1 VALUE %_newline.
    ENDINTERFACE.`;
    const clas = `
    CLASS zcl_consts DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_consts IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        IF zif_n=>nl = zif_p=>nl AND zif_p=>nl IS NOT INITIAL.
          WRITE / 'same'.
        ENDIF.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zif_n.intf.abap", contents: zifn},
      {filename: "zif_p.intf.abap", contents: zifp},
      {filename: "zcl_consts.clas.abap", contents: clas},
      {filename: "zcl_consts.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n").slice(1, 2)).to.deep.equal(["same"]);
  });

  it("test-81", async () => {
// each interface has a constant whose chain runs through the other one and back into itself: no load-time cycle
    const zifm1 = `
    INTERFACE zif_m1 PUBLIC.
      INTERFACES zif_m2.
      CONSTANTS c1 TYPE string VALUE 'one'.
      CONSTANTS c3 TYPE string VALUE zif_m2=>c2.
      CONSTANTS c7 TYPE string VALUE zif_m2=>c5.
    ENDINTERFACE.`;
    const zifm2 = `
    INTERFACE zif_m2 PUBLIC.
      CONSTANTS c2 TYPE string VALUE zif_m1=>c1.
      CONSTANTS c5 TYPE string VALUE 'five'.
      CONSTANTS c6 TYPE string VALUE zif_m1=>c7.
    ENDINTERFACE.`;
    const clas = `
    CLASS zcl_consts DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_consts IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE / zif_m1=>c3.
        WRITE / zif_m2=>c6.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zif_m1.intf.abap", contents: zifm1},
      {filename: "zif_m2.intf.abap", contents: zifm2},
      {filename: "zcl_consts.clas.abap", contents: clas},
      {filename: "zcl_consts.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n").slice(1, 3)).to.deep.equal(["one", "five"]);
  });


  it("test-82", async () => {
// an interface constant from a class constant the class sets in its class constructor, directly
// and through another interface; the interfaces are loaded before the class
    const zifa = `
    INTERFACE zif_a PUBLIC.
      CONSTANTS direct TYPE c LENGTH 1 VALUE zcl_z=>nl.
      CONSTANTS chained TYPE c LENGTH 1 VALUE zif_b=>nl.
    ENDINTERFACE.`;
    const zifb = `
    INTERFACE zif_b PUBLIC.
      CONSTANTS nl TYPE c LENGTH 1 VALUE zcl_z=>nl.
    ENDINTERFACE.`;
    const zclz = `
    CLASS zcl_z DEFINITION PUBLIC.
      PUBLIC SECTION.
        CONSTANTS nl TYPE c LENGTH 1 VALUE '_'.
        CLASS-METHODS class_constructor.
    ENDCLASS.
    CLASS zcl_z IMPLEMENTATION.
      METHOD class_constructor.
        WRITE '@KERNEL zcl_z.nl.set("N");'.
      ENDMETHOD.
    ENDCLASS.`;
    const clas = `
    CLASS zcl_consts DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_consts IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE / zif_a=>direct.
        WRITE / zif_a=>chained.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zif_a.intf.abap", contents: zifa},
      {filename: "zif_b.intf.abap", contents: zifb},
      {filename: "zcl_z.clas.abap", contents: zclz},
      {filename: "zcl_consts.clas.abap", contents: clas},
      {filename: "zcl_consts.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n").slice(1, 3)).to.deep.equal(["N", "N"]);
  });

  it("test-83", async () => {
// an interface constant from a component of a structured constant, of an interface and of a class;
// the nested component is declared in upper case and named in lower case
    const zifu = `
    INTERFACE zif_u PUBLIC.
      CONSTANTS c TYPE string VALUE zif_a=>gs-comp.
      CONSTANTS d TYPE string VALUE zif_a=>gs-sub-deep.
      CONSTANTS k TYPE string VALUE zcl_s=>gs-comp.
    ENDINTERFACE.`;
    const zifa = `
    INTERFACE zif_a PUBLIC.
      CONSTANTS: BEGIN OF gs,
                   comp  TYPE string VALUE 'v',
                   other TYPE string VALUE 'w',
                   BEGIN OF SUB,
                     DEEP TYPE string VALUE 'd',
                   END OF SUB,
                 END OF gs.
    ENDINTERFACE.`;
    const zcls = `
    CLASS zcl_s DEFINITION PUBLIC.
      PUBLIC SECTION.
        CONSTANTS: BEGIN OF gs,
                     comp  TYPE string VALUE 'k',
                     other TYPE string VALUE 'x',
                   END OF gs.
    ENDCLASS.
    CLASS zcl_s IMPLEMENTATION.
    ENDCLASS.`;
    const clas = `
    CLASS zcl_consts DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_consts IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE / zif_u=>c.
        WRITE / zif_u=>d.
        WRITE / zif_u=>k.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zif_u.intf.abap", contents: zifu},
      {filename: "zif_a.intf.abap", contents: zifa},
      {filename: "zcl_s.clas.abap", contents: zcls},
      {filename: "zcl_consts.clas.abap", contents: clas},
      {filename: "zcl_consts.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n").slice(1, 4)).to.deep.equal(["v", "d", "k"]);
  });

  it("test-84", async () => {
// two interfaces naming each other's constants, the chains end in VALUE IS INITIAL: the initial
// value is written, the modules do not import each other
    const zifm1 = `
    INTERFACE zif_m1 PUBLIC.
      CONSTANTS c7 TYPE i VALUE IS INITIAL.
      CONSTANTS c3 TYPE string VALUE zif_m2=>c2.
    ENDINTERFACE.`;
    const zifm2 = `
    INTERFACE zif_m2 PUBLIC.
      CONSTANTS c2 TYPE i VALUE IS INITIAL.
      CONSTANTS c6 TYPE i VALUE zif_m1=>c7.
    ENDINTERFACE.`;
    const clas = `
    CLASS zcl_consts DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_consts IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS test01 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD test01.
        WRITE / |{ zif_m1=>c3 }{ zif_m2=>c6 }|.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zif_m1.intf.abap", contents: zifm1},
      {filename: "zif_m2.intf.abap", contents: zifm2},
      {filename: "zcl_consts.clas.abap", contents: clas},
      {filename: "zcl_consts.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n")[1]).to.equal("0 0");
  });

  describe("runner arguments", () => {
    const clas = `
    CLASS zcl_client DEFINITION PUBLIC.
    ENDCLASS.
    CLASS zcl_client IMPLEMENTATION.
    ENDCLASS.`;
    const tests = `
    CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
      PRIVATE SECTION.
        METHODS teardown.
        METHODS test01 FOR TESTING.
        METHODS test02 FOR TESTING.
        METHODS test03 FOR TESTING.
    ENDCLASS.
    CLASS ltcl_test IMPLEMENTATION.
      METHOD teardown.
        WRITE / 'teardown'.
      ENDMETHOD.
      METHOD test01.
        WRITE / 'one'.
      ENDMETHOD.
      METHOD test02.
        ASSERT 1 = 2.
      ENDMETHOD.
      METHOD test03.
        WRITE / 'three'.
      ENDMETHOD.
    ENDCLASS.`;
    const files = [
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];

    it("runner-args-1, no arguments, the first failing test ends the run", async () => {
      const cons = await dumpNrun(files, false, false, []);
      expect(cons).to.include("exit 1");
      expect(cons).to.include("running ltcl_test->test02");
      expect(cons).to.not.include("running ltcl_test->test03");
      expect(cons).to.not.include(", FAILED");
    });

    it("runner-args-2, keep-going runs the tests after a failing one", async () => {
      const cons = await dumpNrun(files, false, false, ["--keep-going"]);
      expect(cons.split("\n")[0]).to.equal("exit 1");
      expect(cons).to.include("ZCL_CLIENT: running ltcl_test->test02, FAILED");
      expect(cons).to.include("running ltcl_test->test03");
      expect(cons).to.include("three");
      expect(cons).to.include("1 failed, 3 run");
      // the fixture of the failing test is torn down as well
      expect(cons.split("teardown").length - 1).to.equal(3);
    });

    it("runner-args-3, keep-going with nothing failing exits zero", async () => {
      const cons = await dumpNrun(files, false, false, ["--keep-going", "--filter", "test01"]);
      expect(cons.split("\n")[0]).to.equal("exit 0");
      expect(cons).to.not.include("failed");
    });

    it("runner-args-4, filter runs only the matching test methods", async () => {
      const cons = await dumpNrun(files, false, false, ["--filter", "ltcl_test->test03"]);
      expect(cons.split("\n")[0]).to.equal("exit 0");
      expect(cons).to.include("running ltcl_test->test03");
      expect(cons).to.not.include("test01");
      expect(cons).to.not.include("test02");
    });

    it("runner-args-5, filter matches the object name, case insensitive", async () => {
      const cons = await dumpNrun(files, false, false, ["--keep-going", "--filter", "zcl_client: LTCL_TEST"]);
      expect(cons).to.include("1 failed, 3 run");
    });

    it("runner-args-6, filter matching nothing is an error", async () => {
      const cons = await dumpNrun(files, false, false, ["--filter", "nothing_like_this"]);
      expect(cons.split("\n")[0]).to.equal("exit 1");
      expect(cons).to.include("no test method matches --filter");
    });
  });

  it("test-85", async () => {
// redefinition of a namespaced interface method that the superclass implements under its alias,
// called from the superclass constructor: the superclass implementation runs
    const intf = `INTERFACE /foo/if_hook PUBLIC.
  METHODS hook.
ENDINTERFACE.`;

    const clas = `CLASS zcl_ns_hook DEFINITION PUBLIC.
ENDCLASS.
CLASS zcl_ns_hook IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS lcl_a DEFINITION.
  PUBLIC SECTION.
    INTERFACES /foo/if_hook.
    ALIASES hook FOR /foo/if_hook~hook.
    DATA mv_log TYPE string.
    METHODS constructor.
    METHODS log_hook.
ENDCLASS.

CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
  PUBLIC SECTION.
    METHODS /foo/if_hook~hook REDEFINITION.
ENDCLASS.

CLASS lcl_a IMPLEMENTATION.
  METHOD constructor.
    log_hook( ).
  ENDMETHOD.
  METHOD log_hook.
    hook( ).
  ENDMETHOD.
  METHOD hook.
    mv_log = mv_log && 'A'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_b IMPLEMENTATION.
  METHOD /foo/if_hook~hook.
    mv_log = mv_log && 'B'.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS test01 FOR TESTING.
ENDCLASS.
CLASS ltcl_test IMPLEMENTATION.
  METHOD test01.
    DATA instance TYPE REF TO lcl_b.
    CREATE OBJECT instance.
    instance->log_hook( ).
    WRITE / instance->mv_log.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "#foo#if_hook.intf.abap", contents: intf},
      {filename: "zcl_ns_hook.clas.abap", contents: clas},
      {filename: "zcl_ns_hook.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons).to.include("AB");
    expect(cons).to.not.include("CX_SY_DYN_CALL_ILLEGAL_METHOD");
  });

  it("test-86", async () => {
// a class constructor calling a static method of and reading a static attribute of another global class
// with a class constructor, the other module loads later

    const clas1 = `CLASS zcl_cc_a DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-DATA v TYPE string.
    CLASS-METHODS class_constructor.
    CLASS-METHODS get RETURNING VALUE(r) TYPE string.
ENDCLASS.
CLASS zcl_cc_a IMPLEMENTATION.
  METHOD class_constructor.
    v = zcl_cc_b=>w && zcl_cc_b=>get( ).
  ENDMETHOD.
  METHOD get.
    r = v.
  ENDMETHOD.
ENDCLASS.`;

    const clas2 = `CLASS zcl_cc_b DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-DATA w TYPE string.
    CLASS-METHODS class_constructor.
    CLASS-METHODS get RETURNING VALUE(r) TYPE string.
ENDCLASS.
CLASS zcl_cc_b IMPLEMENTATION.
  METHOD class_constructor.
    w = w && 'b'.
  ENDMETHOD.
  METHOD get.
    r = w.
  ENDMETHOD.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS test01 FOR TESTING.
ENDCLASS.
CLASS ltcl_test IMPLEMENTATION.
  METHOD test01.
    WRITE / zcl_cc_a=>get( ).
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_cc_a.clas.abap", contents: clas1},
      {filename: "zcl_cc_a.clas.testclasses.abap", contents: tests},
      {filename: "zcl_cc_b.clas.abap", contents: clas2},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n")[1]).to.equal("bb");
  });

  it("test-87", async () => {
// an interface constant defined from a constant of a global class with a class constructor,
// which reads the interface constant

    const clas = `CLASS zcl_cc_k DEFINITION PUBLIC.
  PUBLIC SECTION.
    CONSTANTS c TYPE string VALUE 'k'.
    CLASS-DATA log TYPE string.
    CLASS-METHODS class_constructor.
    CLASS-METHODS get RETURNING VALUE(r) TYPE string.
ENDCLASS.
CLASS zcl_cc_k IMPLEMENTATION.
  METHOD class_constructor.
    log = |{ log }ctor { zif_cc_k=>k }|.
  ENDMETHOD.
  METHOD get.
    r = log.
  ENDMETHOD.
ENDCLASS.`;

    const intf = `INTERFACE zif_cc_k PUBLIC.
  CONSTANTS k TYPE string VALUE zcl_cc_k=>c.
ENDINTERFACE.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS test01 FOR TESTING.
ENDCLASS.
CLASS ltcl_test IMPLEMENTATION.
  METHOD test01.
    WRITE / |{ zif_cc_k=>k } { zcl_cc_k=>c } { zcl_cc_k=>get( ) }|.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_cc_k.clas.abap", contents: clas},
      {filename: "zcl_cc_k.clas.testclasses.abap", contents: tests},
      {filename: "zif_cc_k.intf.abap", contents: intf},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n")[1]).to.equal("k k ctor k");
  });

  it("test-88", async () => {
// two global classes whose class constructors read each other: each runs once, the one used second
// sees the attribute of the first before its class constructor has set it

    const clas1 = `CLASS zcl_cc_p DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-DATA v TYPE string.
    CLASS-METHODS class_constructor.
    CLASS-METHODS get RETURNING VALUE(r) TYPE string.
ENDCLASS.
CLASS zcl_cc_p IMPLEMENTATION.
  METHOD class_constructor.
    v = zcl_cc_q=>v && 'P'.
  ENDMETHOD.
  METHOD get.
    r = v.
  ENDMETHOD.
ENDCLASS.`;

    const clas2 = `CLASS zcl_cc_q DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-DATA v TYPE string.
    CLASS-METHODS class_constructor.
    CLASS-METHODS get RETURNING VALUE(r) TYPE string.
ENDCLASS.
CLASS zcl_cc_q IMPLEMENTATION.
  METHOD class_constructor.
    v = zcl_cc_p=>v && 'Q'.
  ENDMETHOD.
  METHOD get.
    r = v.
  ENDMETHOD.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS test01 FOR TESTING.
ENDCLASS.
CLASS ltcl_test IMPLEMENTATION.
  METHOD test01.
    DATA p TYPE string.
    p = zcl_cc_p=>get( ).
    WRITE / |{ p } { zcl_cc_q=>get( ) }|.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_cc_p.clas.abap", contents: clas1},
      {filename: "zcl_cc_p.clas.testclasses.abap", contents: tests},
      {filename: "zcl_cc_q.clas.abap", contents: clas2},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n")[1]).to.equal("QP Q");
  });

  it("test-89", async () => {
// CREATE OBJECT of global sub classes: the super class constructor first, each class constructor once,
// also through a sub class without one, created dynamically

    const log = `CLASS zcl_cc_log DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-DATA log TYPE string.
ENDCLASS.
CLASS zcl_cc_log IMPLEMENTATION.
ENDCLASS.`;

    const clas1 = `CLASS zcl_cc_super DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-METHODS class_constructor.
ENDCLASS.
CLASS zcl_cc_super IMPLEMENTATION.
  METHOD class_constructor.
    zcl_cc_log=>log = zcl_cc_log=>log && 'S'.
  ENDMETHOD.
ENDCLASS.`;

    const clas2 = `CLASS zcl_cc_sub DEFINITION PUBLIC INHERITING FROM zcl_cc_super.
  PUBLIC SECTION.
    CLASS-METHODS class_constructor.
ENDCLASS.
CLASS zcl_cc_sub IMPLEMENTATION.
  METHOD class_constructor.
    zcl_cc_log=>log = zcl_cc_log=>log && 'B'.
  ENDMETHOD.
ENDCLASS.`;

    const clas3 = `CLASS zcl_cc_sub_plain DEFINITION PUBLIC INHERITING FROM zcl_cc_super.
ENDCLASS.
CLASS zcl_cc_sub_plain IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS test01 FOR TESTING.
ENDCLASS.
CLASS ltcl_test IMPLEMENTATION.
  METHOD test01.
    DATA o TYPE REF TO zcl_cc_super.
    DATA name TYPE string VALUE 'ZCL_CC_SUB_PLAIN'.
    zcl_cc_log=>log = zcl_cc_log=>log && '<'.
    CREATE OBJECT o TYPE (name).
    CREATE OBJECT o TYPE zcl_cc_sub.
    CREATE OBJECT o TYPE zcl_cc_sub.
    CREATE OBJECT o.
    zcl_cc_log=>log = zcl_cc_log=>log && '>'.
    WRITE / zcl_cc_log=>log.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_cc_log.clas.abap", contents: log},
      {filename: "zcl_cc_sub.clas.abap", contents: clas2},
      {filename: "zcl_cc_sub.clas.testclasses.abap", contents: tests},
      {filename: "zcl_cc_sub_plain.clas.abap", contents: clas3},
      {filename: "zcl_cc_super.clas.abap", contents: clas1},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n")[1]).to.equal("<SB>");
  });

  it("test-90", async () => {
// dynamic ASSIGN of a static attribute runs the class constructor of the class declaring it,
// not the one of the sub class named, and none for a constant

    const log = `CLASS zcl_cc_log DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-DATA log TYPE string.
ENDCLASS.
CLASS zcl_cc_log IMPLEMENTATION.
ENDCLASS.`;

    const dyn = `CLASS zcl_cc_dyn DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-DATA gv TYPE i.
    CLASS-METHODS class_constructor.
ENDCLASS.
CLASS zcl_cc_dyn IMPLEMENTATION.
  METHOD class_constructor.
    zcl_cc_log=>log = zcl_cc_log=>log && 'D'.
  ENDMETHOD.
ENDCLASS.`;

    const sub = `CLASS zcl_cc_dyn_sub DEFINITION PUBLIC INHERITING FROM zcl_cc_dyn.
  PUBLIC SECTION.
    CLASS-METHODS class_constructor.
ENDCLASS.
CLASS zcl_cc_dyn_sub IMPLEMENTATION.
  METHOD class_constructor.
    zcl_cc_log=>log = zcl_cc_log=>log && 'U'.
  ENDMETHOD.
ENDCLASS.`;

    const dyn2 = `CLASS zcl_cc_dyn2 DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-DATA gv TYPE i.
    CONSTANTS c_one TYPE i VALUE 1.
    CLASS-METHODS class_constructor.
ENDCLASS.
CLASS zcl_cc_dyn2 IMPLEMENTATION.
  METHOD class_constructor.
    zcl_cc_log=>log = zcl_cc_log=>log && 'E'.
  ENDMETHOD.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS test01 FOR TESTING.
ENDCLASS.
CLASS ltcl_test IMPLEMENTATION.
  METHOD test01.
    FIELD-SYMBOLS <fs> TYPE any.
    DATA lv_name TYPE string VALUE 'ZCL_CC_DYN_SUB=>GV'.
    zcl_cc_log=>log = zcl_cc_log=>log && '<'.
    ASSIGN ('ZCL_CC_DYN2=>C_ONE') TO <fs>.
    zcl_cc_log=>log = zcl_cc_log=>log && '1'.
    ASSIGN (lv_name) TO <fs>.
    zcl_cc_log=>log = zcl_cc_log=>log && '>'.
    WRITE / zcl_cc_log=>log.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_cc_dyn.clas.abap", contents: dyn},
      {filename: "zcl_cc_dyn2.clas.abap", contents: dyn2},
      {filename: "zcl_cc_dyn_sub.clas.abap", contents: sub},
      {filename: "zcl_cc_log.clas.abap", contents: log},
      {filename: "zcl_cc_log.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n")[1]).to.equal("<1D>");
  });

  it("test-91", async () => {
// a test class inheriting from a class with a class constructor, the test class has none and no class_setup:
// creating the test object runs the class constructor of the super class

    const base = `CLASS zcl_cc_base DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-METHODS class_constructor.
  PROTECTED SECTION.
    CLASS-DATA gv TYPE i.
ENDCLASS.
CLASS zcl_cc_base IMPLEMENTATION.
  METHOD class_constructor.
    gv = 5.
  ENDMETHOD.
ENDCLASS.`;

    const client = `CLASS zcl_cc_client DEFINITION PUBLIC.
ENDCLASS.
CLASS zcl_cc_client IMPLEMENTATION.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL INHERITING FROM zcl_cc_base.
  PRIVATE SECTION.
    METHODS test01 FOR TESTING.
ENDCLASS.
CLASS ltcl_test IMPLEMENTATION.
  METHOD test01.
    WRITE / gv.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "zcl_cc_base.clas.abap", contents: base},
      {filename: "zcl_cc_client.clas.abap", contents: client},
      {filename: "zcl_cc_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n")[1]).to.equal("5");
  });

  const raisesWithParameters = [
    {title: "dynamic CREATE OBJECT, the class does not exist", cx: "cx_sy_create_object_error", parameter: "classname",
      data: "DATA li_bar TYPE REF TO object.", statement: "CREATE OBJECT li_bar TYPE ('ZCL_SDFSD')."},
    {title: "dynamic CREATE OBJECT, the class does not fit the target", cx: "cx_sy_create_object_error", parameter: "classname",
      data: "DATA lo_client TYPE REF TO zcl_client.", statement: "CREATE OBJECT lo_client TYPE ('ZCL_OTHER')."},
    {title: "dynamic CALL FUNCTION, the function module does not exist", cx: "cx_sy_dyn_call_illegal_func", parameter: "function",
      data: "DATA lv_name TYPE string VALUE 'Z_MISSING'.", statement: "CALL FUNCTION lv_name."},
  ];
  for (const raise of raisesWithParameters) {
    it("test-92, " + raise.title, async () => {
// an exception raised with parameters: the class constructor of the exception class runs before its instance constructor

      const cx = `CLASS ${raise.cx} DEFINITION PUBLIC INHERITING FROM cx_root.
  PUBLIC SECTION.
    CLASS-METHODS class_constructor.
    METHODS constructor IMPORTING ${raise.parameter} TYPE string OPTIONAL.
ENDCLASS.
CLASS ${raise.cx} IMPLEMENTATION.
  METHOD class_constructor.
    WRITE / 'cx ctor'.
  ENDMETHOD.
  METHOD constructor.
    super->constructor( ).
    WRITE / 'cx instance'.
  ENDMETHOD.
ENDCLASS.`;

      const clas = `CLASS zcl_client DEFINITION PUBLIC.
ENDCLASS.
CLASS zcl_client IMPLEMENTATION.
ENDCLASS.`;

      const other = `CLASS zcl_other DEFINITION PUBLIC.
ENDCLASS.
CLASS zcl_other IMPLEMENTATION.
ENDCLASS.`;

      const tests = `
CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS test01 FOR TESTING.
ENDCLASS.
CLASS ltcl_test IMPLEMENTATION.
  METHOD test01.
    ${raise.data}
    WRITE / 'before'.
    TRY.
        ${raise.statement}
      CATCH ${raise.cx}.
        WRITE / 'caught'.
    ENDTRY.
  ENDMETHOD.
ENDCLASS.`;

      const files = [
        {filename: "cx_root.clas.abap", contents: cxroot},
        {filename: raise.cx + ".clas.abap", contents: cx},
        {filename: "zcl_client.clas.abap", contents: clas},
        {filename: "zcl_other.clas.abap", contents: other},
        {filename: "zcl_client.clas.testclasses.abap", contents: tests},
      ];
      const cons = await dumpNrun(files, false);
      expect(cons.split("\n").slice(1, 5)).to.deep.equal(["before", "cx ctor", "cx instance", "caught"]);
    });
  }

  it("test-93", async () => {
// the runtime raises an exception without parameters, substring with a negative offset:
// the class constructor of the exception class runs before the first CLEANUP or CATCH block

    const cx = `CLASS cx_sy_range_out_of_bounds DEFINITION PUBLIC INHERITING FROM cx_root.
  PUBLIC SECTION.
    CLASS-METHODS class_constructor.
ENDCLASS.
CLASS cx_sy_range_out_of_bounds IMPLEMENTATION.
  METHOD class_constructor.
    WRITE / 'cx ctor'.
  ENDMETHOD.
ENDCLASS.`;

    const clas = `CLASS zcl_client DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-METHODS cut RAISING cx_sy_range_out_of_bounds.
ENDCLASS.
CLASS zcl_client IMPLEMENTATION.
  METHOD cut.
    DATA lv TYPE string.
    TRY.
        lv = substring( val = 'abc' off = -1 ).
      CLEANUP.
        WRITE / 'cleanup'.
    ENDTRY.
  ENDMETHOD.
ENDCLASS.`;

    const tests = `
CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS test01 FOR TESTING.
ENDCLASS.
CLASS ltcl_test IMPLEMENTATION.
  METHOD test01.
    WRITE / 'before'.
    TRY.
        zcl_client=>cut( ).
      CATCH cx_sy_range_out_of_bounds.
        WRITE / 'caught'.
    ENDTRY.
  ENDMETHOD.
ENDCLASS.`;

    const files = [
      {filename: "cx_root.clas.abap", contents: cxroot},
      {filename: "cx_sy_range_out_of_bounds.clas.abap", contents: cx},
      {filename: "zcl_client.clas.abap", contents: clas},
      {filename: "zcl_client.clas.testclasses.abap", contents: tests},
    ];
    const cons = await dumpNrun(files, false);
    expect(cons.split("\n").slice(1, 5)).to.deep.equal(["before", "cx ctor", "cleanup", "caught"]);
  });

});
