import {expect} from "chai";
import {ABAP, MemoryConsole} from "../packages/runtime/src/";
import {AsyncFunction, runFiles} from "./_utils";
import {IFile} from "../packages/transpiler/src/types";

// the ICF tables of express-icf-shim, with built-in types in place of its data elements
const icfTable = (name: string, fields: {name: string, len: number, key?: boolean}[]) => `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>${name}</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
    <DDTEXT>${name}</DDTEXT>
    <CONTFLAG>S</CONTFLAG>
   </DD02V>
   <DD03P_TABLE>
${fields.map((f, index) => `    <DD03P>
     <TABNAME>${name}</TABNAME>
     <FIELDNAME>${f.name}</FIELDNAME>
     <POSITION>${String(index + 1).padStart(4, "0")}</POSITION>
     <KEYFLAG>${f.key === true ? "X" : ""}</KEYFLAG>
     <INTTYPE>C</INTTYPE>
     <INTLEN>${String(f.len * 2).padStart(6, "0")}</INTLEN>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>${String(f.len).padStart(6, "0")}</LENG>
    </DD03P>`).join("\n")}
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;

const nameKey = {name: "ICF_NAME", len: 15, key: true};
const parguidKey = {name: "ICFPARGUID", len: 25, key: true};

const icfTables: IFile[] = [
  {filename: "icfservice.tabl.xml", contents: icfTable("ICFSERVICE", [nameKey, parguidKey,
    {name: "ICFNODGUID", len: 25}, {name: "ORIG_NAME", len: 15}, {name: "ICFALTNME", len: 15}])},
  {filename: "icfservloc.tabl.xml", contents: icfTable("ICFSERVLOC", [nameKey, parguidKey,
    {name: "ICFACTIVE", len: 1}])},
  {filename: "icfhandler.tabl.xml", contents: icfTable("ICFHANDLER", [nameKey, parguidKey,
    {name: "ICFORDER", len: 2, key: true}, {name: "ICFTYP", len: 1}, {name: "ICFHANDLER", len: 60}])},
  {filename: "icfdocu.tabl.xml", contents: icfTable("ICFDOCU", [nameKey, parguidKey,
    {name: "ICF_LANGU", len: 1, key: true}, {name: "ICF_DOCU", len: 74}])},
];

const sicf = (url: string, inner: string) => `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_SICF" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <URL>${url}</URL>
${inner}
  </asx:values>
 </asx:abap>
</abapGit>`;

// writes every node as its URL, built by walking up to DEFAULT_HOST, then the
// rows of the other tables, keyed by the URL of their node
const dump = `
TYPES: BEGIN OF ty_node,
         guid TYPE c LENGTH 25,
         url  TYPE string,
       END OF ty_node.
DATA lt_service TYPE STANDARD TABLE OF icfservice WITH DEFAULT KEY.
DATA ls_service LIKE LINE OF lt_service.
DATA ls_parent  LIKE LINE OF lt_service.
DATA lt_node    TYPE STANDARD TABLE OF ty_node WITH DEFAULT KEY.
DATA ls_node    LIKE LINE OF lt_node.
DATA lt_loc     TYPE STANDARD TABLE OF icfservloc WITH DEFAULT KEY.
DATA ls_loc     LIKE LINE OF lt_loc.
DATA lt_handler TYPE STANDARD TABLE OF icfhandler WITH DEFAULT KEY.
DATA ls_handler LIKE LINE OF lt_handler.
DATA lt_docu    TYPE STANDARD TABLE OF icfdocu WITH DEFAULT KEY.
DATA ls_docu    LIKE LINE OF lt_docu.
DATA lv_url     TYPE string.

SELECT * FROM icfservice INTO TABLE lt_service ORDER BY PRIMARY KEY.
LOOP AT lt_service INTO ls_service.
  CLEAR lv_url.
  ls_parent = ls_service.
  WHILE ls_parent-icfparguid <> '0000000000000000000000000'.
    lv_url = |/{ ls_parent-icf_name }{ lv_url }|.
    READ TABLE lt_service INTO ls_parent WITH KEY icfnodguid = ls_parent-icfparguid.
    ASSERT sy-subrc = 0.
  ENDWHILE.
  IF lv_url IS INITIAL.
    lv_url = ls_service-icf_name.
  ENDIF.
  ls_node-guid = ls_service-icfnodguid.
  ls_node-url = lv_url.
  APPEND ls_node TO lt_node.
ENDLOOP.
SORT lt_node BY url.
LOOP AT lt_node INTO ls_node.
  READ TABLE lt_service INTO ls_service WITH KEY icfnodguid = ls_node-guid.
  WRITE / |node { ls_node-url } orig={ ls_service-orig_name } alt={ ls_service-icfaltnme }|.
ENDLOOP.

SELECT * FROM icfservloc INTO TABLE lt_loc ORDER BY PRIMARY KEY.
WRITE / |servloc { lines( lt_loc ) }|.
LOOP AT lt_loc INTO ls_loc WHERE icfactive <> 'X'.
  WRITE / |inactive { ls_loc-icf_name }|.
ENDLOOP.

SELECT * FROM icfhandler INTO TABLE lt_handler ORDER BY PRIMARY KEY.
LOOP AT lt_handler INTO ls_handler.
  READ TABLE lt_service INTO ls_service WITH KEY icf_name = ls_handler-icf_name icfparguid = ls_handler-icfparguid.
  READ TABLE lt_node INTO ls_node WITH KEY guid = ls_service-icfnodguid.
  WRITE / |handler { ls_node-url } { ls_handler-icforder } { ls_handler-icftyp } { ls_handler-icfhandler }|.
ENDLOOP.

SELECT * FROM icfdocu INTO TABLE lt_docu ORDER BY PRIMARY KEY.
LOOP AT lt_docu INTO ls_docu.
  READ TABLE lt_service INTO ls_service WITH KEY icf_name = ls_docu-icf_name icfparguid = ls_docu-icfparguid.
  READ TABLE lt_node INTO ls_node WITH KEY guid = ls_service-icfnodguid.
  WRITE / |docu { ls_node-url } { ls_docu-icf_langu } { ls_docu-icf_docu }|.
ENDLOOP.`;

async function run(abap: ABAP, services: IFile[]): Promise<string> {
  const files = [{filename: "zdump.prog.abap", contents: dump}, ...icfTables, ...services];
  const js = await runFiles(abap, files);
  await new AsyncFunction("abap", js)(abap);
  await abap.context.databaseConnections["DEFAULT"].disconnect();
  return abap.console.get().trim();
}

describe("Top level tests, SICF populates the ICF tables", () => {
  let abap: ABAP;

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("one service, with its parent nodes, handlers and description", async () => {
    const output = await run(abap, [
      {filename: "ws_fragment_srv03da5ac4f3aaf3f688178bb1e.sicf.xml", contents: sicf("/sap/opu/odata/obzervr/ws_fragment_srv/", `
   <ICFSERVICE>
    <ICF_NAME>WS_FRAGMENT_SRV</ICF_NAME>
    <ORIG_NAME>ws_fragment_srv</ORIG_NAME>
    <ICFALTNME>WS_FRAGMENT_SRV</ICFALTNME>
   </ICFSERVICE>
   <ICFDOCU>
    <ICF_NAME>WS_FRAGMENT_SRV</ICF_NAME>
    <ICF_LANGU>E</ICF_LANGU>
    <ICF_DOCU>it's a fragment</ICF_DOCU>
   </ICFDOCU>
   <ICFHANDLER_TABLE>
    <ICFHANDLER>
     <ICF_NAME>WS_FRAGMENT_SRV</ICF_NAME>
     <ICFORDER>01</ICFORDER>
     <ICFTYP>A</ICFTYP>
     <ICFHANDLER>/IWFND/CL_SODATA_HTTP_HANDLER</ICFHANDLER>
    </ICFHANDLER>
   </ICFHANDLER_TABLE>`)},
    ]);

    expect(output).to.equal([
      "node /SAP orig=sap alt=",
      "node /SAP/OPU orig=opu alt=",
      "node /SAP/OPU/ODATA orig=odata alt=",
      "node /SAP/OPU/ODATA/OBZERVR orig=obzervr alt=",
      "node /SAP/OPU/ODATA/OBZERVR/WS_FRAGMENT_SRV orig=ws_fragment_srv alt=WS_FRAGMENT_SRV",
      "node DEFAULT_HOST orig= alt=",
      "servloc 6",
      "handler /SAP/OPU/ODATA/OBZERVR/WS_FRAGMENT_SRV 01 A /IWFND/CL_SODATA_HTTP_HANDLER",
      "docu /SAP/OPU/ODATA/OBZERVR/WS_FRAGMENT_SRV E it's a fragment",
    ].join("\n"));
  });

  it("services share their parent nodes, a service can be the parent of another", async () => {
    // the child is first in the registry, its parent node gets the data of the parent service
    const output = await run(abap, [
      {filename: "zchild.sicf.xml", contents: sicf("/sap/bc/zparent/zchild/", `
   <ICFSERVICE>
    <ICF_NAME>ZCHILD</ICF_NAME>
   </ICFSERVICE>
   <ICFHANDLER_TABLE>
    <ICFHANDLER>
     <ICF_NAME>ZCHILD</ICF_NAME>
     <ICFORDER>01</ICFORDER>
     <ICFHANDLER>ZCL_CHILD</ICFHANDLER>
    </ICFHANDLER>
   </ICFHANDLER_TABLE>`)},
      {filename: "zparent.sicf.xml", contents: sicf("/sap/bc/zparent/", `
   <ICFSERVICE>
    <ICF_NAME>ZPARENT</ICF_NAME>
    <ORIG_NAME>zParent</ORIG_NAME>
   </ICFSERVICE>
   <ICFHANDLER_TABLE>
    <ICFHANDLER>
     <ICF_NAME>ZPARENT</ICF_NAME>
     <ICFORDER>01</ICFORDER>
     <ICFHANDLER>ZCL_FIRST</ICFHANDLER>
    </ICFHANDLER>
    <ICFHANDLER>
     <ICF_NAME>ZPARENT</ICF_NAME>
     <ICFORDER>02</ICFORDER>
     <ICFHANDLER>zcl_second</ICFHANDLER>
    </ICFHANDLER>
   </ICFHANDLER_TABLE>`)},
      {filename: "zother.sicf.xml", contents: sicf("/sap/bc/zother/", `
   <ICFSERVICE>
    <ICF_NAME>ZOTHER</ICF_NAME>
   </ICFSERVICE>`)},
    ]);

    expect(output).to.equal([
      "node /SAP orig=sap alt=",
      "node /SAP/BC orig=bc alt=",
      "node /SAP/BC/ZOTHER orig=zother alt=",
      "node /SAP/BC/ZPARENT orig=zParent alt=",
      "node /SAP/BC/ZPARENT/ZCHILD orig=zchild alt=",
      "node DEFAULT_HOST orig= alt=",
      "servloc 6",
      "handler /SAP/BC/ZPARENT/ZCHILD 01  ZCL_CHILD",
      "handler /SAP/BC/ZPARENT 01  ZCL_FIRST",
      "handler /SAP/BC/ZPARENT 02  ZCL_SECOND",
    ].join("\n"));
  });

  it("a second service with the same URL is skipped", async () => {
    const service = (handler: string) => sicf("/zsame/", `
   <ICFSERVICE>
    <ICF_NAME>ZSAME</ICF_NAME>
   </ICFSERVICE>
   <ICFHANDLER_TABLE>
    <ICFHANDLER>
     <ICF_NAME>ZSAME</ICF_NAME>
     <ICFORDER>01</ICFORDER>
     <ICFHANDLER>${handler}</ICFHANDLER>
    </ICFHANDLER>
   </ICFHANDLER_TABLE>`);
    const output = await run(abap, [
      {filename: "zsame           aaaaaaaaaaaaaaaaaaaaaaaaa.sicf.xml", contents: service("ZCL_ONE")},
      {filename: "zsame           bbbbbbbbbbbbbbbbbbbbbbbbb.sicf.xml", contents: service("ZCL_TWO")},
    ]);

    expect(output).to.equal([
      "node /ZSAME orig=zsame alt=",
      "node DEFAULT_HOST orig= alt=",
      "servloc 2",
      "handler /ZSAME 01  ZCL_ONE",
    ].join("\n"));
  });

});
