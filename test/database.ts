import {expect} from "chai";
import {AsyncFunction, dropPostgresDatabases, runFiles as runRilesSqlite, runFilesHana, runFilesPostgres, runFilesSnowflake} from "./_utils";
import {ABAP, MemoryConsole} from "../packages/runtime/src/";
import {msag_escape, msag_zag_unit_test, tabl_t100xml, tabl_zrng, zquan, zt111, zt222} from "./_data";
import {IFile} from "../packages/transpiler/src/types";
import {zhead, zinfo, ztext, zvExtPrio, zvHeadText} from "../packages/transpiler/test/_view";

try {
  process.loadEnvFile();
} catch {
  // ignore
}

const tabl_t001wxml = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>T001W</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
   </DD02V>
   <DD03P_TABLE>
    <DD03P>
     <TABNAME>T001W</TABNAME>
     <FIELDNAME>MANDT</FIELDNAME>
     <POSITION>0001</POSITION>
     <KEYFLAG>X</KEYFLAG>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000006</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000003</LENG>
    </DD03P>
    <DD03P>
     <TABNAME>T001W</TABNAME>
     <FIELDNAME>KUNNR</FIELDNAME>
     <POSITION>0002</POSITION>
     <KEYFLAG>X</KEYFLAG>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000020</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000010</LENG>
    </DD03P>
    <DD03P>
     <TABNAME>T001W</TABNAME>
     <FIELDNAME>WERKS</FIELDNAME>
     <POSITION>0003</POSITION>
     <KEYFLAG>X</KEYFLAG>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000008</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000004</LENG>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;

const tabl_zdbw = `<?xml version="1.0" encoding="utf-8"?>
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

function tablXml(name: string, fields: {name: string, key?: boolean, type: "CHAR" | "DATS" | "NUMC" | "DEC", leng: number,
                                          decimals?: number}[],
                 options?: {changeLogging?: boolean}) {
  const dd09l = options?.changeLogging === true ? `
   <DD09L>
    <TABNAME>${name}</TABNAME>
    <AS4LOCAL>A</AS4LOCAL>
    <TABKAT>0</TABKAT>
    <TABART>APPL0</TABART>
    <PROTOKOLL>X</PROTOKOLL>
    <BUFALLOW>N</BUFALLOW>
   </DD09L>` : "";
  const inttype = {CHAR: "C", DATS: "D", NUMC: "N", DEC: "P"};
  const dd03p = fields.map(f => `
    <DD03P>
     <FIELDNAME>${f.name}</FIELDNAME>${f.key === true ? "\n     <KEYFLAG>X</KEYFLAG>" : ""}
     <INTTYPE>${inttype[f.type]}</INTTYPE>
     <INTLEN>${String(f.leng * 2).padStart(6, "0")}</INTLEN>${f.key === true ? "\n     <NOTNULL>X</NOTNULL>" : ""}
     <DATATYPE>${f.type}</DATATYPE>
     <LENG>${String(f.leng).padStart(6, "0")}</LENG>${f.decimals ? `
     <DECIMALS>${String(f.decimals).padStart(6, "0")}</DECIMALS>` : ""}
    </DD03P>`).join("");
  return `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>${name}</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
    <CLIDEP>X</CLIDEP>
    <CONTFLAG>A</CONTFLAG>
   </DD02V>${dd09l}
   <DD03P_TABLE>${dd03p}
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;
}

const tabl_zsel_main = tablXml("ZSEL_MAIN", [
  {name: "MANDT", key: true, type: "CHAR", leng: 3},
  {name: "LOC", key: true, type: "CHAR", leng: 10},
  {name: "ITEM", key: true, type: "CHAR", leng: 18},
  {name: "VALID_FROM", key: true, type: "DATS", leng: 8},
  {name: "SEQ", key: true, type: "NUMC", leng: 2},
  {name: "VALID_TO", type: "DATS", leng: 8},
  {name: "BRANCH", type: "CHAR", leng: 4},
  {name: "UNIT", type: "CHAR", leng: 3},
  {name: "CHANGED_ON", type: "DATS", leng: 8},
]);

const tabl_zsel_excl = tablXml("ZSEL_EXCL", [
  {name: "MANDT", key: true, type: "CHAR", leng: 3},
  {name: "OBJCLASS", key: true, type: "CHAR", leng: 10},
  {name: "CUST", key: true, type: "CHAR", leng: 10},
  {name: "ITEM", key: true, type: "CHAR", leng: 18},
]);

const tabl_zsel_cond = tablXml("ZSEL_COND", [
  {name: "MANDT", key: true, type: "CHAR", leng: 3},
  {name: "COUNTER", key: true, type: "NUMC", leng: 4},
  {name: "DOCTYPE", type: "CHAR", leng: 2},
  {name: "KEYVAL", type: "CHAR", leng: 30},
  {name: "STATUS", type: "CHAR", leng: 1},
  {name: "CREATED", type: "NUMC", leng: 14},
  {name: "CONDTYPE", type: "CHAR", leng: 4},
  {name: "TABNO", type: "CHAR", leng: 3},
]);

const tabl_zpacked = tablXml("ZPACKED", [
  {name: "ID", key: true, type: "DEC", leng: 21, decimals: 7},
  {name: "AMOUNT", type: "DEC", leng: 31, decimals: 2},
  {name: "WHOLE", type: "DEC", leng: 21},
]);

// two transparent tables for the SELECT loops over a join: a head with an
// address number, and the address it points at
const tabl_zjhead = tablXml("ZJHEAD", [
  {name: "ID", key: true, type: "CHAR", leng: 4},
  {name: "NAME", type: "CHAR", leng: 10},
  {name: "ADRNR", type: "CHAR", leng: 4},
]);
const tabl_zjadr = tablXml("ZJADR", [
  {name: "ADRNR", key: true, type: "CHAR", leng: 4},
  {name: "CITY", type: "CHAR", leng: 10},
]);

// four heads, three with an address; head 0004 points at no address and
// is not in the inner join
const joinSeed = `
DATA ls_seed_h TYPE zjhead.
DATA ls_seed_a TYPE zjadr.
ls_seed_h-id = '0001'. ls_seed_h-name = 'ALPHA'. ls_seed_h-adrnr = 'A1'. INSERT zjhead FROM ls_seed_h.
ls_seed_h-id = '0002'. ls_seed_h-name = 'BETA'.  ls_seed_h-adrnr = 'A2'. INSERT zjhead FROM ls_seed_h.
ls_seed_h-id = '0003'. ls_seed_h-name = 'GAMMA'. ls_seed_h-adrnr = 'A3'. INSERT zjhead FROM ls_seed_h.
ls_seed_h-id = '0004'. ls_seed_h-name = 'DELTA'. ls_seed_h-adrnr = 'A9'. INSERT zjhead FROM ls_seed_h.
ls_seed_a-adrnr = 'A1'. ls_seed_a-city = 'OSLO'.   INSERT zjadr FROM ls_seed_a.
ls_seed_a-adrnr = 'A2'. ls_seed_a-city = 'BERGEN'. INSERT zjadr FROM ls_seed_a.
ls_seed_a-adrnr = 'A3'. ls_seed_a-city = 'ROME'.   INSERT zjadr FROM ls_seed_a.
DATA lv_id TYPE zjhead-id.
DATA lv_name TYPE zjhead-name.
DATA lv_city TYPE zjadr-city.
`;

const joinFiles = (code: string) => [
  {filename: "zfoobar.prog.abap", contents: joinSeed + code},
  {filename: "zjhead.tabl.xml", contents: tabl_zjhead},
  {filename: "zjadr.tabl.xml", contents: tabl_zjadr}];

async function runAllDatabases(abap: ABAP,
                               files: IFile[],
                               check: () => any,
                               settings?: {sqlite?: boolean, postgres?: boolean, snowflake?: boolean,
                                 hana?: boolean, skipVersionCheck?: boolean, strict?: boolean}) {

  // @ts-ignore
  global.abap = abap;

  // the transpiled output is loaded as ES modules, which are always strict mode code
  const prologue = settings?.strict === true ? "\"use strict\";\n" : "";

  // disconnect also when the program throws: a postgres client checked out for an open
  // transaction keeps its socket, and with it the mocha process, alive forever
  const run = async (js: string) => {
    const f = new AsyncFunction("abap", prologue + js);
    try {
      await f(abap);
    } catch (error) {
      await abap.context.databaseConnections["DEFAULT"]?.disconnect().catch(() => undefined);
      throw error;
    }
    await abap.context.databaseConnections["DEFAULT"].disconnect();
  };

  if (settings === undefined || settings.sqlite === undefined || settings.sqlite === true) {
    await run(await runRilesSqlite(abap, files, {skipVersionCheck: settings?.skipVersionCheck}));
    check();
  }

  if (settings?.skipVersionCheck === true) {
    return;
  }

  if (settings === undefined || settings.postgres === undefined || settings.postgres === true) {
    try {
      await run(await runFilesPostgres(abap, files));
    } finally {
      await dropPostgresDatabases();
    }
    check();
  }

  // HANA, when there is one to talk to. It cannot join test/stack.yml the way
  // postgres does -- the HANA Express image is 4.5 GB, wants a licence flag
  // and some minutes to come up -- so this follows the snowflake shape: the
  // cases run when the connection is in the environment and are skipped
  // otherwise.
  if ((settings === undefined || settings.hana === undefined || settings.hana === true)
      && process.env.HANA_HOST) {
    await run(await runFilesHana(abap, files));
    check();
  }

  if ((settings === undefined || settings.snowflake === undefined || settings.snowflake === true)
      && process.env.SNOWFLAKE_ACCOUNT) {
    await run(await runFilesSnowflake(abap, files));
    check();
  }

}

/////////////////////////////////////////////////////

describe("Top level tests, Database", () => {
  let abap: ABAP;

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("SELECT", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result.
    WRITE ls_result-text.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("hello world");
    });
  });

  it("SELECT from a CDS view with an association, and its metadata", async () => {
    const ddls = `@EndUserText.label: 'Messages'
define view entity ZI_MSG as select from t100
  association [0..*] to t100 as _Same on $projection.MessageClass = _Same.arbgb
{
  key sprsl as Language,
  key arbgb as MessageClass,
  key msgnr as MessageNumber,
  @EndUserText.label: 'Text'
  text as MessageText,
  _Same
}`;
    const code = `
    DATA lv_meta TYPE string.
    SELECT * FROM zi_msg INTO TABLE @DATA(lt_rows) WHERE messagenumber = '000'.
    LOOP AT lt_rows INTO DATA(ls_row).
      WRITE / ls_row-messagetext.
    ENDLOOP.
    WRITE '@KERNEL const ddic = abap.DDIC["ZI_MSG"];'.
    WRITE '@KERNEL const meta = [ddic.keyFields.join(","), ddic.cds.associations[0].name];'.
    WRITE '@KERNEL lv_meta.set(meta.join(" ") + " " + ddic.cds.fields[3].annotations[0].value);'.
    WRITE / lv_meta.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zi_msg.ddls.asddls", contents: ddls},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().split("\n").map(l => l.trimEnd()).join("\n").trimEnd())
        .to.equal("hello world\nLANGUAGE,MESSAGECLASS,MESSAGENUMBER _Same Text");
    }, {sqlite: true, postgres: false, snowflake: false, hana: false});
  });

  it("SQL scalar subselect in a condition", async () => {
    const code = `
    DATA lw_keys TYPE t001w.
    DATA ls_result TYPE t001w.

    lw_keys-mandt = sy-mandt.
    lw_keys-kunnr = '0000000001'.
    lw_keys-werks = '1000'.
    INSERT t001w FROM lw_keys.

    SELECT SINGLE * FROM t001w INTO ls_result
      WHERE kunnr EQ ( SELECT kunnr FROM t001w CLIENT SPECIFIED
        WHERE mandt EQ sy-mandt AND werks EQ lw_keys-werks ).
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t001w.tabl.xml", contents: tabl_t001wxml}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("SELECT, no result", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("4");
    });
  });

  it("INSERT timestamp data element value from GET TIME STAMP", async () => {
    const timestampDtel = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_DTEL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD04V>
    <ROLLNAME>TIMESTAMP</ROLLNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <HEADLEN>19</HEADLEN>
    <SCRLEN1>10</SCRLEN1>
    <SCRLEN2>20</SCRLEN2>
    <SCRLEN3>40</SCRLEN3>
    <DDTEXT>TIMESTAMP</DDTEXT>
    <REPTEXT>TIMESTAMP</REPTEXT>
    <SCRTEXT_S>TIMESTAMP</SCRTEXT_S>
    <SCRTEXT_M>TIMESTAMP</SCRTEXT_M>
    <SCRTEXT_L>TIMESTAMP</SCRTEXT_L>
    <DTELMASTER>E</DTELMASTER>
    <DATATYPE>DEC</DATATYPE>
    <LENG>000015</LENG>
    <OUTPUTLEN>000019</OUTPUTLEN>
   </DD04V>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const timestampTable = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>ZTIMESTAMP_TEST</TABNAME>
    <TABCLASS>TRANSP</TABCLASS>
   </DD02V>
   <DD03P_TABLE>
    <DD03P>
     <FIELDNAME>ID</FIELDNAME>
     <KEYFLAG>X</KEYFLAG>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000002</INTLEN>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000001</LENG>
    </DD03P>
    <DD03P>
     <FIELDNAME>CREATED_AT</FIELDNAME>
     <ROLLNAME>TIMESTAMP</ROLLNAME>
     <COMPTYPE>E</COMPTYPE>
     <DATATYPE></DATATYPE>
     <LENG></LENG>
     <DECIMALS></DECIMALS>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const code = `
    DATA row TYPE ztimestamp_test.
    DATA expected TYPE timestamp.
    row-id = '1'.
    GET TIME STAMP FIELD row-created_at.
    expected = row-created_at.
    INSERT ztimestamp_test FROM row.
    CLEAR row.
    SELECT SINGLE * FROM ztimestamp_test INTO @row WHERE id = '1'.
    IF sy-subrc = 0 AND row-created_at = expected.
      WRITE 'okay'.
    ENDIF.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "timestamp.dtel.xml", contents: timestampDtel},
      {filename: "ztimestamp_test.tabl.xml", contents: timestampTable},
    ];

    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("okay");
    });
  });

  it("MODIFY FROM, inserts row", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA row LIKE LINE OF tab.
    row-arbgb = 'HELLO'.
    APPEND row TO tab.
    MODIFY t100 FROM TABLE tab.
    SELECT SINGLE * FROM t100 INTO row.
    WRITE / sy-subrc.
    WRITE / row-arbgb.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("0\nHELLO");
    });
  });

  it("MODIFY FROM TABLE sets sy-dbcnt for all rows", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA row LIKE LINE OF tab.

    row-arbgb = 'HELLO'.
    row-msgnr = '001'.
    APPEND row TO tab.

    row-msgnr = '002'.
    APPEND row TO tab.

    MODIFY t100 FROM TABLE tab.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    }, {postgres: false, snowflake: false});
  });

  it("MODIFY FROM, inserts and update", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA row LIKE LINE OF tab.

    row-arbgb = 'HELLO'.
    APPEND row TO tab.
    MODIFY t100 FROM TABLE tab.

    CLEAR tab.

    row-arbgb = 'HELLO'.
    row-text = 'WORLD'.
    APPEND row TO tab.
    MODIFY t100 FROM TABLE tab.

    SELECT SINGLE * FROM t100 INTO row.
    WRITE / row-text.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
// note: snowflake does not enforce PRIMARY KEY
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("WORLD");
    }, {snowflake: false});
  });

  it("test, DELETE", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA row LIKE LINE OF tab.

    row-arbgb = 'HELLO'.
    APPEND row TO tab.
    MODIFY t100 FROM TABLE tab.

    DELETE t100 FROM TABLE tab.

    SELECT SINGLE * FROM t100 INTO row.
    WRITE / sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      const cons = abap.console.get();
      expect(cons).to.equal("4");
    });
  });

  it.skip("test, DELETE no conditions", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA row LIKE LINE OF tab.

    row-arbgb = 'SDFDEL'.
    APPEND row TO tab.
    MODIFY t100 FROM TABLE tab.

    DELETE FROM t100.

    SELECT SINGLE * FROM t100 INTO row.
    WRITE / sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      const cons = abap.console.get();
      expect(cons).to.equal("4");
    });
  });

  const forUpdate = `
    DATA ls_result TYPE t100.
    SELECT SINGLE FOR UPDATE * FROM t100 INTO ls_result
      WHERE sprsl = 'E' AND arbgb = 'ZAG_UNIT_TEST' AND msgnr = '000'.
    WRITE / sy-subrc.
    WRITE / ls_result-text.
    SELECT SINGLE FOR UPDATE * FROM t100 INTO ls_result
      WHERE sprsl = 'E' AND arbgb = 'ZAG_UNIT_TEST' AND msgnr = '999'.
    WRITE / sy-subrc.`;
  const forUpdateFiles = [
    {filename: "zfoobar.prog.abap", contents: forUpdate},
    {filename: "t100.tabl.xml", contents: tabl_t100xml},
    {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];

  it("SELECT SINGLE FOR UPDATE, reads the row", async () => {
    await runAllDatabases(abap, forUpdateFiles, () => {
      expect(abap.console.get().split("\n").map(l => l.trim())).to.deep.equal(["0", "hello world", "4"]);
    }, {sqlite: false, hana: false, snowflake: false}); // only postgres locks the row, the others refuse
  });

  it("SELECT SINGLE FOR UPDATE, sqlite has no row locks and refuses", async () => {
    let message = "";
    try {
      await runAllDatabases(abap, forUpdateFiles, () => undefined,
                            {sqlite: true, postgres: false, hana: false, snowflake: false});
    } catch (error) {
      message = (error as Error).message;
    }
    expect(message).to.equal("SELECT SINGLE FOR UPDATE, not supported by sqlite, there are no row locks");
    // nothing was read without the lock
    expect(abap.console.get()).to.equal("");
  });

  it("SELECT SINGLE FOR UPDATE, postgres holds the row lock until the end of the LUW", async () => {
    // @ts-ignore
    global.abap = abap;
    const js = await runFilesPostgres(abap, forUpdateFiles);
    await new AsyncFunction("abap", js)(abap);
    const db = abap.context.databaseConnections["DEFAULT"];
    // the pool hands out another connection than the one the LUW runs on, so this is a second session
    const other = (msgnr: string) => (db as any).pool.query(
      `SELECT text FROM t100 WHERE sprsl = 'E' AND arbgb = 'ZAG_UNIT_TEST' AND msgnr = '${msgnr}' FOR UPDATE NOWAIT`);
    try {
      let message = "";
      try {
        await other("000");
      } catch (error) {
        message = (error as Error).message;
      }
      expect(message).to.include("could not obtain lock");
      // a row lock, the other row of the table is free
      expect((await other("123")).rows.length).to.equal(1);

      await db.commit();
      expect((await other("000")).rows.length).to.equal(1);
    } finally {
      await db.disconnect();
      await dropPostgresDatabases();
    }
  });

  it("SELECT SINGLE, WHERE char constant", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb = 'ZAG_UNIT_TEST'.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("SELECT SINGLE, WHERE AND", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb = 'ZAG_UNIT_TEST' AND msgnr = 123.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("SELECT SINGLE, WHERE integer constant", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE msgnr = 123.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("SELECT SINGLE, WHERE constant, not found", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb = 'dsffdsfds'.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("4");
    });
  });

  it("SELECT SINGLE, WHERE char variable", async () => {
    const code = `
    DATA ls_result TYPE t100.
    DATA lv_arbgb TYPE t100-arbgb.
    lv_arbgb = 'ZAG_UNIT_TEST'.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb = lv_arbgb.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("SELECT SINGLE, WHERE host expression", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100
      WHERE arbgb = @( CONV t100-arbgb( 'ZAG_UNIT_TEST' ) )
      INTO @ls_result.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    }, {postgres: false, snowflake: false});
  });

  it("SELECT INTO TABLE, empty result clears the target", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    SELECT * FROM t100 INTO TABLE tab.
    ASSERT lines( tab ) = 2.
    SELECT * FROM t100 INTO TABLE tab WHERE arbgb = 'NOT_THERE'.
    WRITE lines( tab ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("SELECT SINGLE, no hit leaves the work area untouched", async () => {
    const code = `
    DATA row TYPE t100.
    SELECT SINGLE * FROM t100 INTO row.
    ASSERT row-arbgb IS NOT INITIAL.
    SELECT SINGLE * FROM t100 INTO row WHERE arbgb = 'NOT_THERE'.
    IF row-arbgb = 'ZAG_UNIT_TEST'.
      WRITE 'kept'.
    ELSE.
      WRITE 'cleared'.
    ENDIF.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("kept");
    });
  });

  it("SELECT INTO TABLE, ORDER BY PRIMARY KEY", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    SELECT * FROM t100 INTO TABLE tab ORDER BY PRIMARY KEY.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("SELECT INTO TABLE, ORDER BY two fields", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    SELECT * FROM t100 INTO TABLE tab ORDER BY ARBGB MSGNR.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("SELECT INTO TABLE, ORDER BY PRIMARY KEY, dynamic", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    SELECT * FROM ('T100') INTO TABLE tab ORDER BY PRIMARY KEY.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("basic SELECT loop", async () => {
    const code = `
    DATA bar TYPE t100.
    SELECT * FROM t100 INTO bar.
      WRITE / bar-text.
    ENDSELECT.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.getTrimmed()).to.equal("hello world\nblah");
    });
  });

  it("SELECT loop, field list", async () => {
    const code = `
    DATA lv_msgnr TYPE t100-msgnr.
    DATA lv_text TYPE t100-text.
    SELECT msgnr text FROM t100 INTO (lv_msgnr, lv_text).
      WRITE / lv_text.
    ENDSELECT.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.getTrimmed()).to.equal("hello world\nblah");
    });
  });

  it("SELECT loop, field list", async () => {
    const code = `
DATA: BEGIN OF stru,
        msgnr TYPE t100-msgnr,
        text  TYPE t100-text,
      END OF stru.
SELECT msgnr text FROM t100 INTO (stru-msgnr, stru-text).
  WRITE / stru-text.
ENDSELECT.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.getTrimmed()).to.equal("hello world\nblah");
    });
  });

  it("SELECT loop, sy-dbcnt and sy-subrc per row and after ENDSELECT", async () => {
    const code = `
    DATA bar TYPE t100.
    SELECT * FROM t100 INTO bar ORDER BY PRIMARY KEY.
      WRITE / |{ sy-dbcnt } { sy-subrc } { bar-msgnr }|.
      sy-subrc = 8.
      sy-dbcnt = 77.
    ENDSELECT.
    WRITE / |{ sy-dbcnt } { sy-subrc }|.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.getTrimmed()).to.equal("1 0 000\n2 0 123\n2 0");
    });
  });

  it("SELECT loop, no row: body skipped, sy-subrc 4, sy-dbcnt 0", async () => {
    const code = `
    DATA bar TYPE t100.
    sy-dbcnt = 7.
    SELECT * FROM t100 INTO bar WHERE msgnr = '999'.
      WRITE / 'row'.
    ENDSELECT.
    WRITE / |{ sy-dbcnt } { sy-subrc }|.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.getTrimmed()).to.equal("0 4");
    });
  });

  it("SELECT loop, SELECT SINGLE in the body, ENDSELECT sets the loop's own values", async () => {
    const code = `
    DATA: bar TYPE t100, foo TYPE t100.
    SELECT * FROM t100 INTO bar ORDER BY PRIMARY KEY.
      SELECT SINGLE * FROM t100 INTO foo WHERE msgnr = '000' AND msgnr = bar-msgnr.
      WRITE / |{ sy-dbcnt } { sy-subrc }|.
    ENDSELECT.
    WRITE / |{ sy-dbcnt } { sy-subrc }|.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.getTrimmed()).to.equal("1 0\n0 4\n2 0");
    });
  });

  it("SELECT loop, CONTINUE in the last pass", async () => {
    const code = `
    DATA bar TYPE t100.
    SELECT * FROM t100 INTO bar ORDER BY PRIMARY KEY.
      IF bar-msgnr = '123'.
        sy-subrc = 8.
        CONTINUE.
      ENDIF.
      WRITE / |{ sy-dbcnt } { sy-subrc } { bar-msgnr }|.
    ENDSELECT.
    WRITE / |{ sy-dbcnt } { sy-subrc }|.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.getTrimmed()).to.equal("1 0 000\n2 0");
    });
  });

  it("SELECT loop, EXIT keeps the count of rows read", async () => {
    const code = `
    DATA bar TYPE t100.
    SELECT * FROM t100 INTO bar ORDER BY PRIMARY KEY.
      EXIT.
    ENDSELECT.
    WRITE / |{ sy-dbcnt } { sy-subrc } { bar-msgnr }|.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.getTrimmed()).to.equal("1 0 000");
    });
  });

  it("SELECT loop, EXIT: nothing is set after the loop, as before", async () => {
    const code = `
    DATA: bar TYPE t100, foo TYPE t100.
    SELECT * FROM t100 INTO bar ORDER BY PRIMARY KEY.
      SELECT SINGLE * FROM t100 INTO foo WHERE msgnr = '999'.
      IF sy-subrc <> 0.
        EXIT.
      ENDIF.
    ENDSELECT.
    WRITE / |{ sy-dbcnt } { sy-subrc } { bar-msgnr }|.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.getTrimmed()).to.equal("0 4 000");
    });
  });

  it("SELECT loop, join with aliases, INTO list", async () => {
    const code = `
SELECT h~id h~name a~city INTO (lv_id, lv_name, lv_city)
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  ORDER BY h~id.
  WRITE / |{ lv_id } { lv_name } { lv_city }|.
ENDSELECT.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("0001 ALPHA OSLO\n0002 BETA BERGEN\n0003 GAMMA ROME");
    }, {snowflake: false});
  });

  it("SELECT loop, join with aliases, INTO a work area behind a field symbol, left to right", async () => {
    const code = `
DATA: BEGIN OF ls_row,
        key  TYPE zjhead-id,
        town TYPE zjadr-city,
      END OF ls_row.
FIELD-SYMBOLS <ls_row> LIKE ls_row.
ASSIGN ls_row TO <ls_row>.
SELECT h~id a~city INTO <ls_row>
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  ORDER BY h~id.
  WRITE / |{ ls_row-key } { ls_row-town }|.
ENDSELECT.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("0001 OSLO\n0002 BERGEN\n0003 ROME");
    }, {snowflake: false});
  });

  it("SELECT loop, join with aliases, INTO CORRESPONDING FIELDS OF", async () => {
    const code = `
DATA: BEGIN OF ls_row,
        city TYPE zjadr-city,
        id   TYPE zjhead-id,
      END OF ls_row.
SELECT h~id a~city INTO CORRESPONDING FIELDS OF ls_row
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  ORDER BY h~id.
  WRITE / |{ ls_row-id } { ls_row-city }|.
ENDSELECT.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("0001 OSLO\n0002 BERGEN\n0003 ROME");
    }, {snowflake: false});
  });

  it("SELECT loop, left outer join, INTO list: a null column clears its target", async () => {
    const code = `
lv_city = 'BEFORE'.
SELECT h~id a~city INTO (lv_id, lv_city)
  FROM ( zjhead AS h LEFT OUTER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  WHERE h~id = '0004'.
  WRITE / |{ lv_id }:{ lv_city }:|.
ENDSELECT.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("0004::");
    }, {snowflake: false});
  });

  it("SELECT loop, INTO list, two columns of one name", async () => {
    const code = `
DATA lv_adrnr1 TYPE zjhead-adrnr.
DATA lv_adrnr2 TYPE zjadr-adrnr.
SELECT h~adrnr a~adrnr a~city INTO (lv_adrnr1, lv_adrnr2, lv_city)
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  ORDER BY h~id.
  WRITE / |{ lv_adrnr1 } { lv_adrnr2 } { lv_city }|.
ENDSELECT.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("A1 A1 OSLO\nA2 A2 BERGEN\nA3 A3 ROME");
    }, {snowflake: false});
  });

  it("SELECT loop, INTO list, dynamic list with two columns of one name: refused, not shifted", async () => {
    const code = `
DATA lv_adrnr1 TYPE zjhead-adrnr.
DATA lv_adrnr2 TYPE zjadr-adrnr.
DATA lv_list TYPE string.
lv_list = 'h~adrnr, a~adrnr, a~city'.
SELECT (lv_list) INTO (lv_adrnr1, lv_adrnr2, lv_city)
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr ).
ENDSELECT.`;
    // on sqlite and on postgres
    const messages: string[] = [];
    for (const database of [{postgres: false}, {sqlite: false}]) {
      try {
        await runAllDatabases(abap, joinFiles(code), () => { return; }, {...database, snowflake: false, hana: false});
        messages.push("no error");
      } catch (error) {
        // runAllDatabases has disconnected
        messages.push((error as Error).message);
      }
    }
    const expected = "SELECT INTO, by position: 2 columns for 3 components";
    expect(messages).to.deep.equal([expected, expected]);
  });

  // ran before two columns of one name got an alias and must keep its result

  it("SELECT loop, INTO list without two columns of one name: the select list is sent as written", async () => {
    const code = `
DATA lv_adrnr TYPE zjhead-adrnr.
SELECT h~adrnr a~city INTO (lv_adrnr, lv_city)
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  ORDER BY h~adrnr DESCENDING.
  WRITE / |{ lv_adrnr } { lv_city }|.
ENDSELECT.`;
    const js = await runRilesSqlite(abap, joinFiles(code));
    await abap.context.databaseConnections["DEFAULT"].disconnect();
    expect(js).to.include(`SELECT \\"h\\".\\"adrnr\\", \\"a\\".\\"city\\" FROM`);
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("A3 ROME\nA2 BERGEN\nA1 OSLO");
    }, {snowflake: false});
  });

  // the next three ran before the alias handling and must keep their result

  it("SELECT loop, join without aliases, INTO a work area with other component names", async () => {
    const code = `
DATA: BEGIN OF ls_o,
        key  TYPE zjhead-id,
        text TYPE zjhead-name,
      END OF ls_o.
SELECT zjhead~id zjhead~name INTO ls_o
  FROM zjhead INNER JOIN zjadr ON zjhead~adrnr = zjadr~adrnr
  ORDER BY zjhead~id.
  WRITE / |{ ls_o-key } { ls_o-text }|.
ENDSELECT.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("0001 ALPHA\n0002 BETA\n0003 GAMMA");
    }, {snowflake: false});
  });

  for (const {name, code, expected} of [
    {name: "work area with other component names",
      code: `
DATA: BEGIN OF ls,
        nr TYPE t100-msgnr,
        tx TYPE t100-text,
      END OF ls.
SELECT msgnr text FROM t100 INTO ls ORDER BY msgnr.
  WRITE / |{ ls-nr } { ls-tx }|.
ENDSELECT.`,
      expected: "000 hello world\n123 blah"},
    {name: "elementary target",
      code: `
DATA lv_nr TYPE t100-msgnr.
SELECT msgnr FROM t100 INTO lv_nr ORDER BY msgnr.
  WRITE / lv_nr.
ENDSELECT.`,
      expected: "000\n123"},
    {name: "elementary target behind a field symbol",
      code: `
DATA lv_nr TYPE t100-msgnr.
FIELD-SYMBOLS <lv_nr> TYPE t100-msgnr.
ASSIGN lv_nr TO <lv_nr>.
SELECT msgnr FROM t100 INTO <lv_nr> ORDER BY msgnr.
  WRITE / lv_nr.
ENDSELECT.`,
      expected: "000\n123"},
    {name: "inline declaration",
      code: `
SELECT msgnr, text FROM t100 ORDER BY msgnr INTO @DATA(ls).
  WRITE / |{ ls-msgnr } { ls-text }|.
ENDSELECT.`,
      expected: "000 hello world\n123 blah"},
    {name: "components without a column keep their value",
      code: `
DATA: BEGIN OF ls,
        nr   TYPE t100-msgnr,
        tx   TYPE t100-text,
        rest TYPE c LENGTH 4,
      END OF ls.
ls-rest = 'kept'.
SELECT msgnr text FROM t100 INTO ls ORDER BY msgnr.
  WRITE / |{ ls-nr } { ls-tx } { ls-rest }|.
ENDSELECT.`,
      expected: "000 hello world kept\n123 blah kept"},
    {name: "CORRESPONDING FIELDS OF, an alias and a component without a column",
      code: `
DATA: BEGIN OF ls,
        rest  TYPE c LENGTH 4,
        tx    TYPE t100-text,
        msgnr TYPE t100-msgnr,
      END OF ls.
ls-rest = 'kept'.
SELECT msgnr, text AS tx FROM t100 ORDER BY msgnr INTO CORRESPONDING FIELDS OF @ls.
  WRITE / |{ ls-msgnr } { ls-tx } { ls-rest }|.
ENDSELECT.`,
      expected: "000 hello world kept\n123 blah kept"},
    {name: "aggregate and GROUP BY",
      code: `
DATA: BEGIN OF ls,
        class TYPE t100-arbgb,
        count TYPE i,
      END OF ls.
SELECT arbgb COUNT( * ) FROM t100 INTO ls GROUP BY arbgb.
  WRITE / |{ ls-class } { ls-count }|.
ENDSELECT.`,
      expected: "ZAG_UNIT_TEST 2"},
    {name: "PACKAGE SIZE INTO TABLE",
      code: `
DATA: BEGIN OF ls,
        nr TYPE t100-msgnr,
        tx TYPE t100-text,
      END OF ls.
DATA lt LIKE STANDARD TABLE OF ls WITH DEFAULT KEY.
SELECT msgnr text FROM t100 INTO TABLE lt PACKAGE SIZE 10 ORDER BY msgnr.
  LOOP AT lt INTO ls.
    WRITE / |{ ls-nr } { ls-tx }|.
  ENDLOOP.
ENDSELECT.`,
      expected: "000 hello world\n123 blah"},
  ]) {
    it("SELECT loop, list of columns: " + name, async () => {
      const files = [
        {filename: "zfoobar.prog.abap", contents: code},
        {filename: "t100.tabl.xml", contents: tabl_t100xml},
        {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
      await runAllDatabases(abap, files, () => {
        expect(abap.console.get()).to.equal(expected);
      });
    });
  }

  it("SELECT loop, one table, subquery in WHERE", async () => {
    const code = `
DATA: BEGIN OF ls_o,
        key  TYPE zjhead-id,
        text TYPE zjhead-name,
      END OF ls_o.
SELECT id name FROM zjhead INTO ls_o
  WHERE adrnr IN ( SELECT adrnr FROM zjadr )
  ORDER BY PRIMARY KEY.
  WRITE / |{ ls_o-key } { ls_o-text }|.
ENDSELECT.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("0001 ALPHA\n0002 BETA\n0003 GAMMA");
    }, {snowflake: false});
  });

  it("SELECT loop, join without aliases, FOR ALL ENTRIES", async () => {
    const code = `
DATA ls_head TYPE zjhead.
DATA lt_keys TYPE STANDARD TABLE OF zjhead-id WITH DEFAULT KEY.
APPEND '0002' TO lt_keys.
SELECT zjhead~id zjhead~name INTO CORRESPONDING FIELDS OF ls_head
  FROM zjhead INNER JOIN zjadr ON zjhead~adrnr = zjadr~adrnr
  FOR ALL ENTRIES IN lt_keys WHERE id = lt_keys-table_line.
  WRITE / |{ ls_head-id } { ls_head-name }|.
ENDSELECT.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("0002 BETA");
    }, {snowflake: false});
  });

  it("SELECT loop, single table with alias, INTO work area", async () => {
    const code = `
DATA ls_head TYPE zjhead.
SELECT * FROM zjhead AS h INTO ls_head WHERE h~adrnr <> 'A9' ORDER BY PRIMARY KEY.
  WRITE / |{ ls_head-id } { ls_head-name }|.
ENDSELECT.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("0001 ALPHA\n0002 BETA\n0003 GAMMA");
    }, {snowflake: false});
  });

  it("SELECT loop, INTO list, FOR ALL ENTRIES with rows and with an empty driving table", async () => {
    const code = `
DATA lt_keys TYPE STANDARD TABLE OF zjhead-id WITH DEFAULT KEY.
DATA lt_out TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
DATA lv_out TYPE string.
APPEND '0003' TO lt_keys.
APPEND '0001' TO lt_keys.
SELECT id name INTO (lv_id, lv_name) FROM zjhead
    FOR ALL ENTRIES IN lt_keys WHERE id = lt_keys-table_line.
  APPEND |{ lv_id } { lv_name }| TO lt_out.
ENDSELECT.
SORT lt_out.
LOOP AT lt_out INTO lv_out.
  WRITE / lv_out.
ENDLOOP.
WRITE / sy-dbcnt.
CLEAR lt_keys.
SELECT id name INTO (lv_id, lv_name) FROM zjhead
    FOR ALL ENTRIES IN lt_keys WHERE id = lt_keys-table_line.
ENDSELECT.
WRITE / sy-dbcnt.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("0001 ALPHA\n0003 GAMMA\n2\n4");
    }, {snowflake: false});
  });

  it("SELECT INTO TABLE, join with aliases, WHERE alias~field = structure-component", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         id   TYPE zjhead-id,
         city TYPE zjadr-city,
       END OF ty_row.
DATA lt_rows TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.
DATA ls_row TYPE ty_row.
DATA: BEGIN OF ls_key,
        id TYPE zjhead-id,
      END OF ls_key.
ls_key-id = '0002'.
SELECT h~id a~city INTO TABLE lt_rows
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  WHERE h~id = ls_key-id.
WRITE / sy-dbcnt.
LOOP AT lt_rows INTO ls_row.
  WRITE / |{ ls_row-id } { ls_row-city }|.
ENDLOOP.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("1\n0002 BERGEN");
    }, {snowflake: false});
  });

  it("FOR ALL ENTRIES over a join with aliases, alias~field = itab-table_line and = itab-component", async () => {
    const code = `
DATA: BEGIN OF ls_key,
        id   TYPE zjhead-id,
        name TYPE zjhead-name,
      END OF ls_key.
DATA lt_keys LIKE STANDARD TABLE OF ls_key WITH DEFAULT KEY.
DATA lt_ids TYPE STANDARD TABLE OF zjhead-id WITH DEFAULT KEY.
DATA lt_cities TYPE STANDARD TABLE OF zjadr-city WITH DEFAULT KEY.
DATA lt_out TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
DATA lv_out TYPE string.
APPEND '0003' TO lt_ids.
APPEND '0004' TO lt_ids.
SELECT a~city INTO TABLE lt_cities
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  FOR ALL ENTRIES IN lt_ids WHERE h~id = lt_ids-table_line.
LOOP AT lt_cities INTO lv_city.
  WRITE / |{ sy-dbcnt } { lv_city }|.
ENDLOOP.
ls_key-id = '0003'. ls_key-name = 'GAMMA'. APPEND ls_key TO lt_keys.
ls_key-id = '0001'. ls_key-name = 'ALPHA'. APPEND ls_key TO lt_keys.
ls_key-id = '0002'. ls_key-name = 'OTHER'. APPEND ls_key TO lt_keys.
SELECT h~id a~city INTO (lv_id, lv_city)
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  FOR ALL ENTRIES IN lt_keys WHERE h~id = lt_keys-id AND h~name = lt_keys-name.
  APPEND |{ lv_id } { lv_city }| TO lt_out.
ENDSELECT.
SORT lt_out.
LOOP AT lt_out INTO lv_out.
  WRITE / lv_out.
ENDLOOP.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("1 ROME\n0001 OSLO\n0003 ROME");
    }, {snowflake: false});
  });

  // ran before alias~field = structure-component became a host variable and must keep its result

  it("SELECT INTO TABLE, join: column = column in ON and WHERE, field without alias = structure-component", async () => {
    const code = `
DATA lt_ids TYPE STANDARD TABLE OF zjhead-id WITH DEFAULT KEY.
DATA: BEGIN OF ls_key,
        id TYPE zjhead-id,
      END OF ls_key.
ls_key-id = '0002'.
SELECT h~id INTO TABLE lt_ids
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  WHERE a~adrnr = h~adrnr AND h~id <> '0001'.
WRITE / lines( lt_ids ).
SELECT zjhead~id INTO TABLE lt_ids
  FROM zjhead INNER JOIN zjadr ON zjhead~adrnr = zjadr~adrnr
  WHERE id = ls_key-id.
LOOP AT lt_ids INTO lv_id.
  WRITE / lv_id.
ENDLOOP.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("2\n0002");
    }, {snowflake: false});
  });

  it("SELECT, WHERE alias~column = @variable - column: the minus sign is arithmetic", async () => {
    const code = `
DATA ls_seed TYPE zdbw.
DATA lv_num TYPE i VALUE 4.
ls_seed-id = 'A'. ls_seed-val = 1. INSERT zdbw FROM ls_seed.
ls_seed-id = 'B'. ls_seed-val = 2. INSERT zdbw FROM ls_seed.
ls_seed-id = 'C'. ls_seed-val = 3. INSERT zdbw FROM ls_seed.
SELECT id FROM zdbw AS h WHERE h~val = @lv_num - val INTO TABLE @DATA(lt_alias).
WRITE / lines( lt_alias ).
SELECT h~id, a~id AS other FROM zdbw AS h INNER JOIN zdbw AS a ON h~mandt = a~mandt
  WHERE h~val = @lv_num - a~val ORDER BY h~id INTO TABLE @DATA(lt_join).
LOOP AT lt_join INTO DATA(ls_join).
  WRITE / |{ ls_join-id }{ ls_join-other }|.
ENDLOOP.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.getTrimmed()).to.equal("1\nAC\nBB\nCA");
    }, {snowflake: false});
  });

  it("SELECT, WHERE column = @variable - column, without alias", async () => {
    const code = `
DATA ls_seed TYPE zdbw.
DATA lv_num TYPE i VALUE 4.
ls_seed-id = 'A'. ls_seed-val = 1. INSERT zdbw FROM ls_seed.
ls_seed-id = 'B'. ls_seed-val = 2. INSERT zdbw FROM ls_seed.
ls_seed-id = 'C'. ls_seed-val = 3. INSERT zdbw FROM ls_seed.
SELECT id FROM zdbw WHERE val = @lv_num - val INTO TABLE @DATA(lt_plain).
LOOP AT lt_plain INTO DATA(ls_plain).
  WRITE / ls_plain-id.
ENDLOOP.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.getTrimmed()).to.equal("B");
    }, {snowflake: false});
  });

  it("SELECT COUNT(*)", async () => {
    const code = `
    SELECT COUNT(*) FROM t100.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("SELECT APPENDING TABLE", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    SELECT * FROM t100 APPENDING TABLE tab ORDER BY PRIMARY KEY.
    SELECT * FROM t100 APPENDING TABLE tab ORDER BY PRIMARY KEY.
    WRITE lines( tab ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("4");
    });
  });

  it("FOR ALL ENTRIES, basic, single row", async () => {
    const code = `
    DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA lt_fae TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA ls_fae LIKE LINE OF lt_fae.

    ls_fae-msgnr = '123'.
    INSERT ls_fae INTO TABLE lt_fae.

    SELECT * FROM t100 INTO TABLE lt_t100
      FOR ALL ENTRIES IN lt_fae
      WHERE msgnr = lt_fae-msgnr.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    });
  });

  it("FOR ALL ENTRIES, empty driving table selects all rows", async () => {
    const code = `
DATA lt_all TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA lt_fae TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.

SELECT * FROM t100 INTO TABLE lt_all.
ASSERT lines( lt_all ) > 0.

SELECT * FROM t100 INTO TABLE lt_t100
  FOR ALL ENTRIES IN lt_fae
  WHERE msgnr = lt_fae-msgnr
  AND arbgb = 'DOESNOTEXIST'.
IF lines( lt_t100 ) = lines( lt_all ) AND sy-dbcnt = lines( lt_all ).
  WRITE 'all'.
ELSE.
  WRITE 'nope'.
ENDIF.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("all");
    });
  });

  it("FOR ALL ENTRIES, condition not true", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA lt_fae TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA ls_fae LIKE LINE OF lt_fae.

ls_fae-msgnr = '123'.
ls_fae-arbgb = '123'.
INSERT ls_fae INTO TABLE lt_fae.

SELECT * FROM t100 INTO TABLE lt_t100
  FOR ALL ENTRIES IN lt_fae
  WHERE msgnr = lt_fae-msgnr
  AND arbgb = lt_fae-arbgb.
WRITE sy-dbcnt.
WRITE lines( lt_t100 ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("00");
    });
  });

  it("FOR ALL ENTRIES, table line", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA lt_msgnr TYPE STANDARD TABLE OF t100-msgnr WITH DEFAULT KEY.
INSERT '123' INTO TABLE lt_msgnr.
SELECT * FROM t100 INTO TABLE lt_t100
  FOR ALL ENTRIES IN lt_msgnr
  WHERE msgnr = lt_msgnr-table_line.
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    });
  });

  it("FOR ALL ENTRIES, table line, hmm", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA lt_msgnr TYPE STANDARD TABLE OF t100-msgnr WITH DEFAULT KEY.
INSERT '123' INTO TABLE lt_msgnr.
select * from t100
         into table lt_t100
         for all entries in lt_msgnr
         where msgnr = lt_msgnr-table_line.
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    });
  });

  it("Test escaping single ping", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result.
    WRITE ls_result-text.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zescape.msag.xml", contents: msag_escape}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("FOO 'HELLO' bar");
    });
  });

  it("SELECT list of columns", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE arbgb msgnr text FROM t100 INTO CORRESPONDING FIELDS OF ls_result.
    WRITE ls_result-arbgb.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("ZAG_UNIT_TEST");
    });
  });

  it("SELECT WHERE value from structure", async () => {
    const code = `
DATA: BEGIN OF foo,
        arbgb TYPE t100-arbgb,
      END OF foo.
foo-arbgb = 'ZAG_UNIT_TEST'.
DATA ls_result TYPE t100.
SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb = foo-arbgb.
ASSERT sy-subrc = 0.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      // just check its valid js
    });
  });

  it("INTO TABLE UP TO ORDER BY", async () => {
    const code = `
    DATA lt_t100 TYPE STANDARD TABLE OF t100.
    SELECT * FROM t100 INTO TABLE lt_t100 UP TO 5 ROWS ORDER BY PRIMARY KEY.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("INTO TABLE UP TO ORDER BY, var", async () => {
    const code = `
    DATA lt_t100 TYPE STANDARD TABLE OF t100.
    DATA lv_count TYPE i.
    lv_count = 5.
    SELECT * FROM t100 INTO TABLE lt_t100 UP TO lv_count ROWS ORDER BY PRIMARY KEY.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("INSERT FROM", async () => {
    const code = `
    DATA ls_t100 TYPE t100.

    SELECT SINGLE * FROM t100 INTO ls_t100.
    ASSERT sy-subrc = 4.

    ls_t100-arbgb = 'HELLO'.
    INSERT t100 FROM ls_t100.
    ASSERT sy-subrc = 0.

    SELECT SINGLE * FROM t100 INTO ls_t100 WHERE arbgb = 'HELLO'.
    ASSERT sy-subrc = 0.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      // just check valid js
    });
  });

  it("INSERT with VALUE # inline", async () => {
    const code = `
      INSERT t100 FROM @( VALUE #( sprsl = 'E'
                                  arbgb = 'INSERT_TEST'
                                  msgnr = '999'
                                  text = 'inserted inline' ) ).
      WRITE sy-subrc.

      " Read it back to verify
      DATA ls_check TYPE t100.
      SELECT SINGLE * FROM t100 INTO @ls_check WHERE arbgb = 'INSERT_TEST'.
      WRITE ls_check-text.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trim()).to.equal("0inserted inline");
    }, {snowflake: false});
  });

  it("INSERT FROM, escape ampersand", async () => {
    const code = `
    DATA ls_t100 TYPE t100.
    ls_t100-arbgb = '"'.
    INSERT t100 FROM ls_t100.
    ASSERT sy-subrc = 0.

    CLEAR ls_t100.
    SELECT SINGLE * FROM t100 INTO ls_t100.
    ASSERT sy-subrc = 0.
    ASSERT ls_t100-arbgb = '"'.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      // just check valid js
    });
  });

  it("ROLLBACK WORK, discards the uncommitted insert", async () => {
    const code = `
    DATA ls_t100 TYPE t100.
    ls_t100-sprsl = 'E'.
    ls_t100-arbgb = 'HELLO'.
    INSERT t100 FROM ls_t100.
    ASSERT sy-subrc = 0.

    ROLLBACK WORK.

    SELECT SINGLE * FROM t100 INTO ls_t100 WHERE arbgb = 'HELLO'.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("4");
    });
  });

  it("COMMIT WORK, ROLLBACK WORK does not discard committed data", async () => {
    const code = `
    DATA ls_t100 TYPE t100.
    ls_t100-sprsl = 'E'.
    ls_t100-arbgb = 'HELLO'.
    INSERT t100 FROM ls_t100.
    ASSERT sy-subrc = 0.

    COMMIT WORK.

    ls_t100-arbgb = 'WORLD'.
    INSERT t100 FROM ls_t100.
    ASSERT sy-subrc = 0.

    ROLLBACK WORK.

    SELECT SINGLE * FROM t100 INTO ls_t100 WHERE arbgb = 'HELLO'.
    WRITE sy-subrc.
    SELECT SINGLE * FROM t100 INTO ls_t100 WHERE arbgb = 'WORLD'.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("04");
    });
  });

  it("ROLLBACK WORK, discards uncommitted update and delete", async () => {
    const code = `
    DATA ls_t100 TYPE t100.
    ls_t100-sprsl = 'E'.
    ls_t100-arbgb = 'HELLO'.
    ls_t100-msgnr = '001'.
    ls_t100-text = 'initial'.
    INSERT t100 FROM ls_t100.
    ASSERT sy-subrc = 0.
    COMMIT WORK.

    UPDATE t100 SET text = 'updated' WHERE arbgb = 'HELLO'.
    ASSERT sy-subrc = 0.
    DELETE FROM t100 WHERE arbgb = 'HELLO' AND msgnr = '002'.
    ROLLBACK WORK.

    CLEAR ls_t100.
    SELECT SINGLE * FROM t100 INTO ls_t100 WHERE arbgb = 'HELLO'.
    WRITE ls_t100-text.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("initial");
    }, {snowflake: false});
  });

  it("SELECT, IN", async () => {
    const code = `
    TYPES ty_range TYPE RANGE OF t100-arbgb.
    DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA lt_range TYPE ty_range.
    DATA ls_range LIKE LINE OF lt_range.

    SELECT * FROM t100 INTO TABLE lt_t100 WHERE arbgb IN lt_range.
    WRITE / sy-dbcnt.

    ls_range-low = 'ZAG_UNIT_TEST'.
    ls_range-sign = 'I'.
    ls_range-option = 'EQ'.
    APPEND ls_range TO lt_range.

    SELECT * FROM t100 INTO TABLE lt_t100 WHERE arbgb IN lt_range.
    WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2\n2");
    });
  });

  it("SELECT, IN CP", async () => {
    const code = `
    TYPES ty_range TYPE RANGE OF t100-arbgb.
    DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA lt_range TYPE ty_range.
    DATA ls_range LIKE LINE OF lt_range.

    ls_range-low = 'ZAG_UNIT*'.
    ls_range-sign = 'I'.
    ls_range-option = 'CP'.
    APPEND ls_range TO lt_range.

    SELECT * FROM t100 INTO TABLE lt_t100 WHERE arbgb IN lt_range.
    WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("SELECT, IN GE", async () => {
    const code = `
    TYPES ty_range TYPE RANGE OF t100-arbgb.
    DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA lt_range TYPE ty_range.
    DATA ls_range LIKE LINE OF lt_range.

    ls_range-low = ''.
    ls_range-sign = 'I'.
    ls_range-option = 'GE'.
    APPEND ls_range TO lt_range.

    SELECT * FROM t100 INTO TABLE lt_t100 WHERE arbgb IN lt_range.
    WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("SELECT, IN LE", async () => {
    const code = `
    TYPES ty_range TYPE RANGE OF t100-arbgb.
    DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA lt_range TYPE ty_range.
    DATA ls_range LIKE LINE OF lt_range.

    ls_range-low = ''.
    ls_range-sign = 'I'.
    ls_range-option = 'LE'.
    APPEND ls_range TO lt_range.

    SELECT * FROM t100 INTO TABLE lt_t100 WHERE arbgb IN lt_range.
    WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("SELECT, dynamic WHERE condition, constants", async () => {
    const code = `
    DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA lv_where TYPE string.
    lv_where = |ARBGB = 'ZAG_UNIT_TEST'|.
    SELECT * FROM t100
      INTO TABLE lt_t100
      WHERE (lv_where)
      ORDER BY PRIMARY KEY.
    WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    }, {snowflake: false});
  });

  it("DELETE FROM TABLE, rows found by key", async () => {
    const code = `
DATA ls TYPE zdbw.
DATA lt TYPE STANDARD TABLE OF zdbw WITH DEFAULT KEY.
DATA lv_n TYPE i.
ls-id = 'D'.
ls-val = 11.
INSERT zdbw FROM ls.
ls-id = 'E'.
ls-val = 12.
INSERT zdbw FROM ls.
ls-id = 'D'.
ls-val = 18.
APPEND ls TO lt.
ls-id = 'Q'.
APPEND ls TO lt.
DELETE zdbw FROM TABLE lt.
WRITE / sy-subrc.
WRITE / sy-dbcnt.
SELECT COUNT(*) FROM zdbw INTO lv_n WHERE id = 'D'.
WRITE / lv_n.
SELECT COUNT(*) FROM zdbw INTO lv_n.
WRITE / lv_n.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("4\n1\n0\n1");
    });
  });

  // SQLite stores a DECIMAL as a binary float, it cannot hold these
  it("packed numbers beyond the digits of a float are written, compared and read exactly", async () => {
    const code = `
DATA ls TYPE zpacked.
DATA ls_read TYPE zpacked.
DATA lt TYPE STANDARD TABLE OF zpacked WITH DEFAULT KEY.
DATA lv_n TYPE i.
FIELD-SYMBOLS <amount> TYPE zpacked-amount.
ls-id = '20261227154223.1234567'.
ls-amount = '12345678901234567890.12'.
ls-whole = '-123456789012345678901'.
INSERT zpacked FROM ls.
SELECT SINGLE * FROM zpacked INTO ls_read WHERE id = ls-id.
WRITE / |{ ls_read-id } { ls_read-amount } { ls_read-whole }|.

ls-amount = '22345678901234567890.13'.
UPDATE zpacked FROM ls.
WRITE / sy-dbcnt.
SELECT SINGLE * FROM zpacked INTO ls_read WHERE amount = ls-amount.
WRITE / |{ ls_read-amount }|.

ls-amount = '32345678901234567890.14'.
MODIFY zpacked FROM ls.
WRITE / sy-dbcnt.
SELECT SINGLE * FROM zpacked WHERE amount = @ls-amount INTO @ls_read.
WRITE / |{ ls_read-amount }|.

ls-amount = '-42345678901234567890.15'.
UPDATE zpacked SET amount = ls-amount WHERE id = ls-id.
WRITE / sy-dbcnt.
ASSIGN ls-amount TO <amount>.
SELECT SINGLE * FROM zpacked INTO ls_read WHERE amount = <amount>.
WRITE / |{ ls_read-amount }|.

APPEND ls TO lt.
CLEAR ls_read.
SELECT * FROM zpacked INTO TABLE lt FOR ALL ENTRIES IN lt WHERE amount = lt-amount.
WRITE / lines( lt ).

DELETE zpacked FROM TABLE lt.
WRITE / sy-dbcnt.
SELECT COUNT(*) FROM zpacked INTO lv_n.
WRITE / lv_n.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zpacked.tabl.xml", contents: tabl_zpacked}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal([
        "20261227154223.1234567 12345678901234567890.12 -123456789012345678901",
        "1", "22345678901234567890.13",
        "1", "32345678901234567890.14",
        "1", "-42345678901234567890.15",
        "1", "1", "0"].join("\n"));
    }, {sqlite: false});
  });

  it("packed numbers with few digits, FOR ALL ENTRIES over an elementary table and a ranges table", async () => {
    const code = `
DATA ls TYPE zpacked.
DATA lt TYPE STANDARD TABLE OF zpacked WITH DEFAULT KEY.
DATA ids TYPE STANDARD TABLE OF zpacked-id WITH DEFAULT KEY.
DATA range TYPE RANGE OF zpacked-amount.
DATA range_row LIKE LINE OF range.
ls-id = '1.5'.
ls-amount = '100.50'.
INSERT zpacked FROM ls.
ls-id = '2'.
ls-amount = '-0.25'.
INSERT zpacked FROM ls.
APPEND ls-id TO ids.
SELECT * FROM zpacked INTO TABLE lt FOR ALL ENTRIES IN ids WHERE id = ids-table_line.
LOOP AT lt INTO ls.
  WRITE / |{ ls-id } { ls-amount }|.
ENDLOOP.
range_row-sign = 'I'.
range_row-option = 'BT'.
range_row-low = '100'.
range_row-high = '100.5'.
APPEND range_row TO range.
SELECT * FROM zpacked INTO TABLE lt WHERE amount IN range.
LOOP AT lt INTO ls.
  WRITE / |{ ls-id } { ls-amount }|.
ENDLOOP.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zpacked.tabl.xml", contents: tabl_zpacked}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2.0000000 -0.25\n1.5000000 100.50");
    });
  });

  it("DELETE FROM @wa, only the row with the key of the work area", async () => {
    const code = `
DATA ls TYPE zdbw.
DATA lv_n TYPE i.
ls-id = 'D'.
ls-val = 11.
INSERT zdbw FROM @ls.
ls-id = 'E'.
ls-val = 12.
INSERT zdbw FROM @ls.
ls-id = 'D'.
ls-val = 18.
DELETE zdbw FROM @ls.
WRITE: / sy-subrc, sy-dbcnt.
SELECT COUNT(*) FROM zdbw INTO @lv_n.
WRITE / lv_n.
DELETE zdbw FROM @ls.
WRITE: / sy-subrc, sy-dbcnt.
DELETE zdbw FROM @( VALUE #( id = 'E' ) ).
WRITE: / sy-subrc, sy-dbcnt.
SELECT COUNT(*) FROM zdbw INTO @lv_n.
WRITE / lv_n.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("01\n1\n40\n01\n0");
    });
  });

  it("DELETE FROM @wa, a work area without a key field of the table deletes nothing", async () => {
    const code = `
DATA ls TYPE zdbw.
DATA: BEGIN OF ls_other,
        foo TYPE c LENGTH 1,
      END OF ls_other.
DATA lv_n TYPE i.
ls-id = 'D'.
INSERT zdbw FROM @ls.
DELETE zdbw FROM @ls_other.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    const js = await runRilesSqlite(abap, files);
    let error = "";
    try {
      await new AsyncFunction("abap", js)(abap);
    } catch (e) {
      error = (e as Error).message;
    }
    expect(error).to.equal("deleteDatabase, no key field in the work area");
    const {rows} = await abap.context.databaseConnections["DEFAULT"].select({select: "SELECT * FROM zdbw"});
    expect(rows.length).to.equal(1);
  });

  it("DELETE WHERE", async () => {
    const code = `
    DATA ls_t100 TYPE t100.

    SELECT SINGLE * FROM t100 INTO ls_t100.
    ASSERT sy-subrc = 4.

    ls_t100-sprsl = 'E'.
    ls_t100-arbgb = 'HELLO'.
    INSERT t100 FROM ls_t100.
    ASSERT sy-subrc = 0.

    ls_t100-sprsl = 'K'.
    ls_t100-arbgb = 'HELLO'.
    INSERT t100 FROM ls_t100.
    ASSERT sy-subrc = 0.

    DELETE FROM t100 WHERE arbgb = 'HELLO'.
    ASSERT sy-subrc = 0.
    ASSERT sy-dbcnt = 2.

    DELETE FROM t100 WHERE arbgb = 'HELLO'.
    ASSERT sy-subrc = 4.
    ASSERT sy-dbcnt = 0.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      // just check its valid js
    });
  });

  it("LIKE ESCAPE", async () => {
    const code = `
    DATA ls_t100 TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_t100 WHERE arbgb LIKE 'Z%' ESCAPE '#'.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    }, {snowflake: false});
  });

  it("INTO simple", async () => {
    const code = `
    DATA lv_count TYPE i.
    SELECT COUNT(*) FROM t100 INTO lv_count.
    WRITE lv_count.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("SELECT WHERE compares two host boolean values", async () => {
    const code = `
DATA shortage_only TYPE abap_bool VALUE abap_true.
DATA lt_t100 TYPE STANDARD TABLE OF t100.
SELECT * FROM t100
  WHERE @shortage_only = @abap_false OR msgnr = '999'
  INTO TABLE @lt_t100.
WRITE lines( lt_t100 ).
shortage_only = abap_false.
SELECT * FROM t100
  WHERE @shortage_only = @abap_false OR msgnr = '999'
  INTO TABLE @lt_t100.
WRITE lines( lt_t100 ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("02");
    }, {postgres: false, snowflake: false});
  });

  it("SELECT aggregate over empty result into packed", async () => {
    const code = `
    DATA lv_sum TYPE p LENGTH 7 DECIMALS 3.
    SELECT SUM( valuefield ) FROM zquan INTO @lv_sum.
    IF lv_sum = 0 AND sy-subrc = 0.
      WRITE 'okay'.
    ENDIF.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zquan.tabl.xml", contents: zquan}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("okay");
    }, {postgres: false, snowflake: false});
  });

  it("MODIFY simple", async () => {
    const code = `
    DATA ls_t100 TYPE t100.
    ls_t100-text = 'foo'.
    MODIFY t100 FROM ls_t100.
    WRITE sy-subrc.
    ls_t100-text = '"'.
    MODIFY t100 FROM ls_t100.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("00");
    }, {snowflake: false});
  });

  it("MODIFY with VALUE # inline", async () => {
  const code = `
    MODIFY t100 FROM @( VALUE #( sprsl = 'E'
                                 arbgb = 'TEST'
                                 msgnr = '001'
                                 text = 'inline value' ) ).
    WRITE sy-subrc.

    " Now read it back to verify it worked
    DATA ls_check TYPE t100.
    SELECT SINGLE * FROM t100 INTO @ls_check WHERE arbgb = 'TEST'.
    WRITE ls_check-text.`;
  const files = [
    {filename: "zfoobar.prog.abap", contents: code},
    {filename: "t100.tabl.xml", contents: tabl_t100xml},
    {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
  await runAllDatabases(abap, files, () => {
    expect(abap.console.get().trim()).to.equal("0inline value");
  }, {snowflake: false});
});

  it("INSERT FROM TABLE", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA lv_count TYPE i.

    APPEND INITIAL LINE TO tab.
    INSERT t100 FROM TABLE tab.

    SELECT COUNT(*) FROM t100 INTO lv_count.
    WRITE lv_count.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("3");
    });
  });

  it("UPDATE FROM TABLE, one row found and one not", async () => {
    const code = `
DATA ls TYPE zdbw.
DATA lt TYPE STANDARD TABLE OF zdbw WITH DEFAULT KEY.
ls-id = 'A'.
ls-val = 1.
INSERT zdbw FROM ls.
ls-val = 2.
APPEND ls TO lt.
ls-id = 'Y'.
APPEND ls TO lt.
UPDATE zdbw FROM TABLE lt.
WRITE / sy-subrc.
WRITE / sy-dbcnt.
SELECT SINGLE * FROM zdbw INTO ls WHERE id = 'A'.
WRITE / ls-val.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("4\n1\n2");
    });
  });

  it("INSERT FROM TABLE ACCEPTING DUPLICATE KEYS", async () => {
    const code = `
DATA ls TYPE zdbw.
DATA lt TYPE STANDARD TABLE OF zdbw WITH DEFAULT KEY.
DATA lv_n TYPE i.
ls-id = 'A'.
INSERT zdbw FROM ls.
ls-id = 'D'.
APPEND ls TO lt.
ls-id = 'A'.
APPEND ls TO lt.
ls-id = 'E'.
APPEND ls TO lt.
INSERT zdbw FROM TABLE lt ACCEPTING DUPLICATE KEYS.
WRITE / sy-subrc.
WRITE / sy-dbcnt.
SELECT COUNT(*) FROM zdbw INTO lv_n.
WRITE / lv_n.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("4\n2\n3");
    });
  });

  it("tilde", async () => {
    const code = `
    DATA lv_msgnr TYPE t100-msgnr.
    SELECT SINGLE t100~msgnr FROM t100 INTO lv_msgnr.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    });
  });

  it("inner join", async () => {
    const code = `
    DATA lv_msgnr TYPE t100-msgnr.
    SELECT SINGLE t100~msgnr FROM t100
      INNER JOIN t100 AS foo
      ON t100~msgnr = foo~msgnr
      INTO lv_msgnr.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    }, {snowflake: false});
  });

  it("inner join with variable", async () => {
    const code = `
    DATA lv_msgnr TYPE t100-msgnr.
    SELECT SINGLE t100~msgnr INTO lv_msgnr FROM t100
      INNER JOIN t100 AS foo
      ON t100~msgnr = foo~msgnr
      AND t100~msgnr = lv_msgnr.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      // just check it compiles and runs
    }, {snowflake: false});
  });

  it(".INCLUDE with GROUPNAME", async () => {
    const code = `
    DATA foo TYPE zt111.
    SELECT SINGLE * FROM zt111 INTO foo.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zt111.tabl.xml", contents: zt111},
      {filename: "zt222.tabl.xml", contents: zt222}];
    await runAllDatabases(abap, files, () => {
      // just check it compiles and runs
    });
  });

  it("SELECT LIKE", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE text LIKE 'h%'.
    WRITE ls_result-text.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("hello world");
    }, {snowflake: false});
  });

  it("FAE with field symbol", async () => {
    const code = `
TYPES: BEGIN OF ty,
         msgnr TYPE t100-msgnr,
       END OF ty.

DATA tab TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA result TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
FIELD-SYMBOLS <foo> LIKE tab.
ASSIGN tab TO <foo>.
APPEND INITIAL LINE TO tab.

SELECT * FROM t100 INTO TABLE result
  FOR ALL ENTRIES IN <foo>
  WHERE msgnr = <foo>-msgnr.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      // just check it compiles and runs
    });
  });

  it("dynamic INTO CORRESPONDING FIELDS OF field symbol", async () => {
    const code = `
DATA row TYPE t100.
FIELD-SYMBOLS <fs> TYPE t100.
ASSIGN row TO <fs>.
SELECT * INTO CORRESPONDING FIELDS OF <fs> FROM t100.
ENDSELECT.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      // just check it compiles and runs
    });
  });

  it("basic TABLES", async () => {
    const code = `
TABLES t100.
CLEAR t100.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      // just check it compiles and runs
    });
  });

  it("basic TABLES with SELECT loop", async () => {
    const code = `
TABLES t100.
SELECT * FROM t100.
ENDSELECT.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      // just check it compiles and runs
    });
  });

  it("DESCENDING", async () => {
    const code = `
DATA ls_t100 TYPE t100.
SELECT * FROM t100 INTO ls_t100 UP TO 1 ROWS ORDER BY msgnr DESCENDING.
ENDSELECT.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      // just check it compiles and runs
    });
  });

  it("ASCENDING", async () => {
    const code = `
DATA ls_t100 TYPE t100.
SELECT * FROM t100 INTO ls_t100 UP TO 1 ROWS ORDER BY msgnr ASCENDING.
ENDSELECT.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      // just check it compiles and runs
    });
  });

  it("UPDATE, success", async () => {
    const code = `
UPDATE t100 SET text = 'sdf' WHERE msgnr = '123'.
WRITE / sy-dbcnt.
WRITE / sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1\n0");
    });
  });

  it("WHERE, dynamic table condition", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA lt_where TYPE STANDARD TABLE OF string WITH DEFAULT KEY.

SELECT *
  FROM t100
  INTO CORRESPONDING FIELDS OF TABLE lt_t100
  UP TO 100 ROWS
  WHERE (lt_where).
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    }, {snowflake: false});
  });

  it("group by dynamic tab", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA lt_group TYPE STANDARD TABLE OF string WITH DEFAULT KEY.

SELECT arbgb, msgnr
  FROM t100
  INTO CORRESPONDING FIELDS OF TABLE @lt_t100
  UP TO 100 ROWS
  GROUP BY (lt_group).
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    }, {snowflake: false});
  });

  it("SELECT with empty dynamic WHERE, GROUP BY and HAVING tables", async () => {
    const code = `
DATA lt_tadir TYPE STANDARD TABLE OF tadir WITH EMPTY KEY.
DATA lt_where TYPE STANDARD TABLE OF string WITH EMPTY KEY.
DATA lt_group_by TYPE STANDARD TABLE OF string WITH EMPTY KEY.
DATA lt_having TYPE STANDARD TABLE OF string WITH EMPTY KEY.
SELECT obj_name
  INTO CORRESPONDING FIELDS OF TABLE @lt_tadir
  FROM tadir
  UP TO 1 ROWS
  WHERE (lt_where)
  GROUP BY (lt_group_by)
  HAVING (lt_having).
WRITE / sy-dbcnt.`;
    const tabl_tadir = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>TADIR</TABNAME>
    <TABCLASS>TRANSP</TABCLASS>
   </DD02V>
   <DD03P_TABLE>
    <DD03P><FIELDNAME>PGMID</FIELDNAME><KEYFLAG>X</KEYFLAG><DATATYPE>CHAR</DATATYPE><LENG>000004</LENG></DD03P>
    <DD03P><FIELDNAME>OBJECT</FIELDNAME><KEYFLAG>X</KEYFLAG><DATATYPE>CHAR</DATATYPE><LENG>000004</LENG></DD03P>
    <DD03P>
     <FIELDNAME>OBJ_NAME</FIELDNAME>
     <KEYFLAG>X</KEYFLAG>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000040</LENG>
    </DD03P>
    <DD03P><FIELDNAME>DEVCLASS</FIELDNAME><DATATYPE>CHAR</DATATYPE><LENG>000030</LENG></DD03P>
    <DD03P><FIELDNAME>KORRNUM</FIELDNAME><DATATYPE>CHAR</DATATYPE><LENG>000020</LENG></DD03P>
    <DD03P><FIELDNAME>SRCSYSTEM</FIELDNAME><DATATYPE>CHAR</DATATYPE><LENG>000003</LENG></DD03P>
    <DD03P><FIELDNAME>DELFLAG</FIELDNAME><DATATYPE>CHAR</DATATYPE><LENG>000001</LENG></DD03P>
    <DD03P><FIELDNAME>GENFLAG</FIELDNAME><DATATYPE>CHAR</DATATYPE><LENG>000001</LENG></DD03P>
    <DD03P><FIELDNAME>EDTFLAG</FIELDNAME><DATATYPE>CHAR</DATATYPE><LENG>000001</LENG></DD03P>
    <DD03P><FIELDNAME>MASTERLANG</FIELDNAME><DATATYPE>CHAR</DATATYPE><LENG>000001</LENG></DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "tadir.tabl.xml", contents: tabl_tadir},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    });
  });

  it("SELECT with blank dynamic HAVING conditions", async () => {
    const code = `
DATA lt_result TYPE STANDARD TABLE OF t100 WITH EMPTY KEY.
DATA lv_having TYPE string.
DATA lv_having_char TYPE c LENGTH 40.
DATA lt_having TYPE STANDARD TABLE OF string WITH EMPTY KEY.
SELECT * FROM t100 INTO TABLE @lt_result HAVING (lv_having).
WRITE / sy-dbcnt.
SELECT * FROM t100 INTO TABLE @lt_result HAVING (lv_having_char).
WRITE / sy-dbcnt.
APPEND '   ' TO lt_having.
SELECT * FROM t100 INTO TABLE @lt_result HAVING (lt_having).
WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2\n2\n2");
    });
  });

  it("GROUP BY with dynamic HAVING conditions", async () => {
    const code = `
DATA lt_result TYPE STANDARD TABLE OF t100-arbgb WITH EMPTY KEY.
DATA lt_having TYPE STANDARD TABLE OF string WITH EMPTY KEY.
DATA lv_having TYPE string.
DATA lv_group TYPE t100-arbgb VALUE 'ZAG_UNIT_TEST'.
FIELD-SYMBOLS <group> TYPE t100-arbgb.
ASSIGN lv_group TO <group>.
APPEND 'COUNT( * ) > 1' TO lt_having.
APPEND 'AND ARBGB EQ @<group>' TO lt_having.
SELECT arbgb FROM t100 GROUP BY arbgb HAVING (lt_having) INTO TABLE @lt_result.
WRITE / sy-dbcnt.
lv_having = 'COUNT( * ) > 2'.
SELECT arbgb FROM t100 GROUP BY arbgb HAVING (lv_having) INTO TABLE @lt_result.
WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1\n0");
    });
  });

  it("order by dynamic tab, empty", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA lt_order TYPE STANDARD TABLE OF string WITH DEFAULT KEY.

SELECT arbgb, msgnr
  FROM t100
  INTO CORRESPONDING FIELDS OF TABLE @lt_t100
  UP TO 100 ROWS
  ORDER BY (lt_order).
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    }, {snowflake: false});
  });

  it("order by dynamic tab, two entries", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA lt_order TYPE STANDARD TABLE OF string WITH DEFAULT KEY.

APPEND 'ARBGB' TO lt_order.
APPEND 'MSGNR' TO lt_order.

SELECT arbgb, msgnr
  FROM t100
  INTO CORRESPONDING FIELDS OF TABLE @lt_t100
  UP TO 100 ROWS
  ORDER BY (lt_order).
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    }, {snowflake: false});
  });

  it("order by dynamic, columns separated by blanks", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA ls_t100 LIKE LINE OF lt_t100.
DATA lv_order TYPE string.

lv_order = 'arbgb msgnr DESCENDING'.
SELECT * FROM t100 INTO TABLE lt_t100 ORDER BY (lv_order).
LOOP AT lt_t100 INTO ls_t100.
  WRITE / ls_t100-msgnr.
ENDLOOP.

lv_order = 'arbgb, msgnr'.
SELECT * FROM t100 INTO TABLE lt_t100 ORDER BY (lv_order).
LOOP AT lt_t100 INTO ls_t100.
  WRITE / ls_t100-msgnr.
ENDLOOP.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("123\n000\n000\n123");
    }, {snowflake: false});
  });

  it("order by dynamic tab, one row with two columns separated by blanks", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA ls_t100 LIKE LINE OF lt_t100.
DATA lt_order TYPE STANDARD TABLE OF string WITH DEFAULT KEY.

APPEND 'arbgb msgnr DESCENDING' TO lt_order.
SELECT * FROM t100 INTO TABLE lt_t100 ORDER BY (lt_order).
LOOP AT lt_t100 INTO ls_t100.
  WRITE / ls_t100-msgnr.
ENDLOOP.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("123\n000");
    }, {snowflake: false});
  });

  it("order by dynamic, PRIMARY KEY", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA ls_t100 LIKE LINE OF lt_t100.
DATA lv_order TYPE string.

lv_order = 'PRIMARY KEY'.
SELECT * FROM t100 INTO TABLE lt_t100 ORDER BY (lv_order).
LOOP AT lt_t100 INTO ls_t100.
  WRITE / ls_t100-msgnr.
ENDLOOP.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("000\n123");
    }, {snowflake: false});
  });

  it("WHERE, empty dynamic condition", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA lv TYPE string.
SELECT * FROM t100 INTO TABLE tab WHERE (lv).
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    }, {snowflake: false});
  });

  it("SELECT SINGLE, WHERE eq", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb eq 'ZAG_UNIT_TEST'.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("SELECT SINGLE, WHERE EQ", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb EQ 'ZAG_UNIT_TEST'.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("SELECT SINGLE, constant from interface", async () => {
    const code = `
INTERFACE /foo/bar.
  CONSTANTS foo TYPE t100-arbgb VALUE 'ZAG_UNIT_TEST'.
ENDINTERFACE.

CLASS foo DEFINITION.
  PUBLIC SECTION.
    INTERFACES /foo/bar.
    CLASS-METHODS run.
ENDCLASS.

CLASS foo IMPLEMENTATION.
  METHOD run.
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb EQ /foo/bar~foo.
    WRITE sy-subrc.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  foo=>run( ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("SELECT into non structured table", async () => {
    const code = `
DATA lt_data TYPE STANDARD TABLE OF t100-arbgb WITH NON-UNIQUE KEY table_line.
DATA lv_data LIKE LINE OF lt_data.

SELECT arbgb
  FROM t100
  INTO TABLE lt_data
  WHERE arbgb = 'ZAG_UNIT_TEST'.

LOOP AT lt_data INTO lv_data.
  WRITE / lv_data.
ENDLOOP.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("ZAG_UNIT_TEST       \nZAG_UNIT_TEST       ");
    });
  });

  it("SELECT dynamic field symbol", async () => {
    const code = `
DATA val TYPE t100-arbgb.
DATA ls_t100 TYPE t100.
FIELD-SYMBOLS <fs> TYPE t100-arbgb.
DATA lv_bar TYPE string.
val = 'ZAG_UNIT_TEST'.
ASSIGN val TO <fs>.
lv_bar = 'arbgb = <fs>'.
SELECT SINGLE * FROM t100 INTO ls_t100 WHERE (lv_bar).
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    }, {snowflake: false});
  });

  it("FOR ALL ENTRIES, two level", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA: BEGIN OF data_work,
        it_content TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY,
      END OF data_work.
DATA row TYPE t100.
row-arbgb = 'ZAG_UNIT_TEST'.
APPEND row TO data_work-it_content.
SELECT *
  FROM t100
  INTO TABLE lt_t100
  FOR ALL ENTRIES IN data_work-it_content
  WHERE arbgb EQ data_work-it_content-arbgb.
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("FOR ALL ENTRIES, duplicate results", async () => {
    const code = `
DATA input TYPE STANDARD TABLE OF t100-arbgb WITH DEFAULT KEY.
DATA result TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
APPEND 'ZAG_UNIT_TEST' TO input.
APPEND 'ZAG_UNIT_TEST' TO input.
APPEND 'ZAG_UNIT_TEST' TO input.
APPEND 'ZAG_UNIT_TEST' TO input.
SELECT * FROM t100
  INTO TABLE result
  FOR ALL ENTRIES IN input
  WHERE sprsl = 'E'
  AND arbgb = input-table_line.
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("FOR ALL ENTRIES, projection without the key fields", async () => {
    const code = `
DATA: BEGIN OF ls_res,
        arbgb TYPE t100-arbgb,
        text  TYPE t100-text,
      END OF ls_res.
DATA lt_res LIKE STANDARD TABLE OF ls_res WITH DEFAULT KEY.
DATA input TYPE STANDARD TABLE OF t100-arbgb WITH DEFAULT KEY.
APPEND 'ZAG_UNIT_TEST' TO input.
APPEND 'ZAG_UNIT_TEST' TO input.
SELECT arbgb text FROM t100
  INTO CORRESPONDING FIELDS OF TABLE lt_res
  FOR ALL ENTRIES IN input
  WHERE sprsl = 'E'
  AND arbgb = input-table_line.
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("FOR ALL ENTRIES, duplicates removed comparing all fields, not the key", async () => {
    const code = `
TYPES: BEGIN OF ty_res,
         flag       TYPE c LENGTH 1,
         valuefield TYPE zquan-valuefield,
       END OF ty_res.
DATA result TYPE STANDARD TABLE OF ty_res WITH DEFAULT KEY.
DATA input TYPE STANDARD TABLE OF zquan-keyfield WITH DEFAULT KEY.
DATA row TYPE zquan.
row-keyfield = 'A'.
row-valuefield = 1.
INSERT zquan FROM row.
row-keyfield = 'B'.
row-valuefield = 2.
INSERT zquan FROM row.
APPEND 'A' TO input.
APPEND 'B' TO input.
SELECT valuefield FROM zquan
  INTO CORRESPONDING FIELDS OF TABLE result
  FOR ALL ENTRIES IN input
  WHERE keyfield = input-table_line.
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zquan.tabl.xml", contents: zquan}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("SELECT LOOP CORRESPONDING", async () => {
    const code = `
DATA: BEGIN OF res,
        arbgb TYPE t100-arbgb,
        something TYPE i,
      END OF RES.
SELECT arbgb
  INTO CORRESPONDING FIELDS OF res
  FROM t100
  UP TO 1 ROWS.
ENDSELECT.
WRITE res-arbgb.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("ZAG_UNIT_TEST");
    });
  });

  it("SINGLE ``", async () => {
    const code = `
DATA: BEGIN OF res,
        arbgb TYPE t100-arbgb,
        something TYPE i,
      END OF RES.
SELECT SINGLE arbgb
  INTO CORRESPONDING FIELDS OF res
  FROM t100
  WHERE arbgb = \`ZAG_UNIT_TEST\`.
WRITE res-arbgb.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("ZAG_UNIT_TEST");
    });
  });

  it("SELECT into hashed", async () => {
    const code = `
DATA hashed TYPE HASHED TABLE OF t100 WITH UNIQUE KEY sprsl arbgb msgnr.
SELECT * FROM t100 INTO TABLE hashed.
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("FOR ALL ENTRIES, UP TO counts the whole result, not each driving row", async () => {
    // measured on a 7.5x system: two driving rows, four matches each, UP TO 3 ROWS gives 3
    const code = `
DATA ls TYPE zdbw.
DATA lt TYPE STANDARD TABLE OF zdbw WITH DEFAULT KEY.
DATA lt_keys TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DO 8 TIMES.
  ls-id = sy-index.
  ls-val = sy-index MOD 2.
  INSERT zdbw FROM ls.
ENDDO.
APPEND 0 TO lt_keys.
APPEND 1 TO lt_keys.
SELECT * FROM zdbw INTO TABLE lt UP TO 3 ROWS
  FOR ALL ENTRIES IN lt_keys WHERE val = lt_keys-table_line.
WRITE / lines( lt ).
WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("3\n3");
    });
  });

  it("FOR ALL ENTRIES, UP TO over blocks into a non-unique SORTED table", async () => {
    // this runtime does not de-duplicate a sorted target, so equal rows from
    // two blocks stay; UP TO still keeps exactly its number of rows
    const code = `
DATA ls TYPE zdbw.
DATA lt TYPE SORTED TABLE OF zdbw WITH NON-UNIQUE KEY val.
DATA lt_keys TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DO 8 TIMES.
  ls-id = sy-index.
  ls-val = 0.
  INSERT zdbw FROM ls.
ENDDO.
DO 60 TIMES.
  APPEND 0 TO lt_keys.
ENDDO.
SELECT * FROM zdbw INTO TABLE lt UP TO 5 ROWS
  FOR ALL ENTRIES IN lt_keys WHERE val = lt_keys-table_line.
WRITE / lines( lt ).
WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("5\n5");
    });
  });

  it("FOR ALL ENTRIES, UP TO with ORDER BY PRIMARY KEY keeps the first rows of that order", async () => {
    // ids 2, 4, 6, 8 match; ORDER BY PRIMARY KEY UP TO 2 is 2 and 4. FOR ALL
    // ENTRIES only allows ORDER BY PRIMARY KEY, abaplint reports other orders
    const code = `
DATA ls TYPE zdbw.
DATA lt TYPE STANDARD TABLE OF zdbw WITH DEFAULT KEY.
DATA lt_keys TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DATA lv TYPE string.
DO 8 TIMES.
  ls-id = |{ sy-index }|.
  ls-val = sy-index MOD 2.
  INSERT zdbw FROM ls.
ENDDO.
APPEND 0 TO lt_keys.
SELECT * FROM zdbw INTO TABLE lt UP TO 2 ROWS
  FOR ALL ENTRIES IN lt_keys WHERE val = lt_keys-table_line ORDER BY PRIMARY KEY.
LOOP AT lt INTO ls.
  lv = ls-id.
  CONDENSE lv.
  WRITE / lv.
ENDLOOP.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("2\n4");
    });
  });

  it("FOR ALL ENTRIES, an OR outside the driving condition over two blocks", async () => {
    // each driving row's whole condition goes in its own parentheses, so the
    // OR stays inside it; 60 equal driving rows make two blocks
    const code = `
DATA ls TYPE zdbw.
DATA lt TYPE STANDARD TABLE OF zdbw WITH DEFAULT KEY.
DATA lt_keys TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
DO 8 TIMES.
  ls-id = |{ sy-index }|.
  ls-val = sy-index MOD 2.
  INSERT zdbw FROM ls.
ENDDO.
DO 60 TIMES.
  APPEND 1 TO lt_keys.
ENDDO.
SELECT * FROM zdbw INTO TABLE lt
  FOR ALL ENTRIES IN lt_keys WHERE id = '2' OR val = lt_keys-table_line.
WRITE / lines( lt ).`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("5");
    });
  });

  it("FOR ALL ENTRIES, more driving rows than one block", async () => {
    const code = `
DATA ls TYPE zdbw.
DATA lt TYPE STANDARD TABLE OF zdbw WITH DEFAULT KEY.
DATA lt_keys TYPE STANDARD TABLE OF zdbw WITH DEFAULT KEY.
DO 130 TIMES.
  ls-id = sy-index.
  ls-val = sy-index.
  INSERT zdbw FROM ls.
  IF sy-index <= 120.
    APPEND ls TO lt_keys.
    APPEND ls TO lt_keys.
  ENDIF.
ENDDO.
SELECT * FROM zdbw INTO TABLE lt
  FOR ALL ENTRIES IN lt_keys WHERE id = lt_keys-id AND val = lt_keys-val.
WRITE / lines( lt ).
WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("120\n120");
    });
  });

  // t100 has two rows, msgnr 000 and 123; 999 finds nothing
  const faeFound = "SELECT * FROM t100 INTO TABLE lt FOR ALL ENTRIES IN lt_k WHERE msgnr = lt_k-table_line";
  const faeSixty = "DO 60 TIMES. INSERT '999' INTO TABLE lt_k. ENDDO.";
  for (const fae of [
    {name: "rows found, sy-subrc is 0", expected: "1 0 1",
      code: `INSERT '123' INTO TABLE lt_k. INSERT '999' INTO TABLE lt_k.\n${faeFound}.`},
    {name: "rows found in the first block only, sy-subrc is 0", expected: "1 0 1",
      code: `INSERT '123' INTO TABLE lt_k. ${faeSixty}\n${faeFound}.`},
    {name: "rows found in two blocks, sy-subrc is 0", expected: "2 0 2",
      code: `INSERT '123' INTO TABLE lt_k. ${faeSixty} INSERT '000' INTO TABLE lt_k.\n${faeFound}.`},
    {name: "rows found into HASHED in the first block only, sy-subrc is 0", expected: "1 0 1",
      kind: "HASHED TABLE OF t100 WITH UNIQUE KEY sprsl arbgb msgnr",
      code: `INSERT '123' INTO TABLE lt_k. ${faeSixty}\n${faeFound}.`},
    {name: "UP TO with ORDER BY, rows found, sy-subrc is 0", expected: "1 0 1",
      code: `INSERT '123' INTO TABLE lt_k. INSERT '999' INTO TABLE lt_k.
SELECT * FROM t100 INTO TABLE lt UP TO 5 ROWS FOR ALL ENTRIES IN lt_k
  WHERE msgnr = lt_k-table_line ORDER BY PRIMARY KEY.`},
    {name: "nothing found, sy-subrc is 4 and the target is initial", expected: "0 4 0",
      code: `${faeSixty} APPEND INITIAL LINE TO lt.\n${faeFound}.`},
    {name: "UP TO with ORDER BY, nothing found, sy-subrc is 4", expected: "0 4 0",
      code: `INSERT '999' INTO TABLE lt_k. APPEND INITIAL LINE TO lt.
SELECT * FROM t100 INTO TABLE lt UP TO 5 ROWS FOR ALL ENTRIES IN lt_k
  WHERE msgnr = lt_k-table_line ORDER BY PRIMARY KEY.`},
    {name: "empty driving table, all rows and sy-subrc is 0", expected: "2 0 2",
      code: `${faeFound}.`},
  ]) {
    it("FOR ALL ENTRIES, " + fae.name, async () => {
      const code = `
DATA lt TYPE ${fae.kind ?? "STANDARD TABLE OF t100 WITH DEFAULT KEY"}.
DATA lt_k TYPE STANDARD TABLE OF t100-msgnr WITH DEFAULT KEY.
sy-dbcnt = 77.
sy-subrc = 8.
${fae.code}
WRITE |{ sy-dbcnt } { sy-subrc } { lines( lt ) }|.`;
      const files = [
        {filename: "zfoobar.prog.abap", contents: code},
        {filename: "t100.tabl.xml", contents: tabl_t100xml},
        {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
      await runAllDatabases(abap, files, () => {
        expect(abap.console.get()).to.equal(fae.expected);
      });
    });
  }

  it("FOR ALL ENTRIES, into HASHED", async () => {
    const code = `
    DATA lt_t100 TYPE HASHED TABLE OF t100 WITH UNIQUE KEY sprsl arbgb msgnr.
    DATA lt_fae TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA ls_fae LIKE LINE OF lt_fae.

    ls_fae-msgnr = '123'.
    INSERT ls_fae INTO TABLE lt_fae.

    SELECT * FROM t100 INTO TABLE lt_t100
      FOR ALL ENTRIES IN lt_fae
      WHERE msgnr = lt_fae-msgnr.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    });
  });

  it("SELECT into list of basic", async () => {
    const code = `
    DATA lv_arbgb TYPE t100-arbgb.
    DATA lv_text TYPE t100-text.

    SELECT SINGLE arbgb text INTO (lv_arbgb, lv_text) FROM t100.
    WRITE / lv_arbgb.
    WRITE / lv_text.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("ZAG_UNIT_TEST       \nhello world");
    });
  });

  it("INSERT dynamic", async () => {
    const code = `
    DATA lv_name type c length 30.
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    lv_name = 'T100'.
    APPEND INITIAL LINE TO tab.
    INSERT (lv_name) FROM TABLE tab.
    WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("0");
    }, {snowflake: false});
  });

  it("SELECT LOOP PACKAGE SIZE", async () => {
    const code = `
DATA lt TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
SELECT arbgb msgnr
    INTO CORRESPONDING FIELDS OF TABLE lt
    FROM t100
    PACKAGE SIZE 1000.
  WRITE / lines( lt ).
ENDSELECT.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("2");
    });
  });

  it("SELECT loop, PACKAGE SIZE INTO TABLE, join with aliases: rows of the target table, left to right", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         town TYPE zjadr-city,
         key  TYPE zjhead-id,
       END OF ty_row.
DATA lt_rows TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.
DATA ls_row TYPE ty_row.
SELECT a~city h~id INTO TABLE lt_rows PACKAGE SIZE 10
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  ORDER BY h~id.
  WRITE / |{ lines( lt_rows ) } { sy-dbcnt }|.
  LOOP AT lt_rows INTO ls_row.
    WRITE / |{ ls_row-key } { ls_row-town }|.
  ENDLOOP.
ENDSELECT.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("3 3\n0001 OSLO\n0002 BERGEN\n0003 ROME");
    }, {snowflake: false});
  });

  it("SELECT loop, PACKAGE SIZE INTO and APPENDING CORRESPONDING FIELDS OF TABLE, join with aliases: by name", async () => {
    const code = `
TYPES: BEGIN OF ty_row,
         city  TYPE zjadr-city,
         other TYPE c LENGTH 2,
         id    TYPE zjhead-id,
       END OF ty_row.
DATA lt_rows TYPE STANDARD TABLE OF ty_row WITH DEFAULT KEY.
DATA ls_row TYPE ty_row.
SELECT h~id a~city INTO CORRESPONDING FIELDS OF TABLE lt_rows PACKAGE SIZE 10
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  ORDER BY h~id.
  LOOP AT lt_rows INTO ls_row.
    WRITE / |{ ls_row-id } { ls_row-city }|.
  ENDLOOP.
ENDSELECT.
SELECT h~id a~city APPENDING CORRESPONDING FIELDS OF TABLE lt_rows PACKAGE SIZE 10
  FROM ( zjhead AS h INNER JOIN zjadr AS a ON h~adrnr = a~adrnr )
  WHERE h~id = '0001'.
ENDSELECT.
READ TABLE lt_rows INDEX 4 INTO ls_row.
WRITE / |{ lines( lt_rows ) } { ls_row-id } { ls_row-city }|.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("0001 OSLO\n0002 BERGEN\n0003 ROME\n4 0001 OSLO");
    }, {snowflake: false});
  });

  // ran before the buffer of an aliased join took the target table's row type and must keep its result

  it("SELECT loop, PACKAGE SIZE INTO TABLE, one table with an alias, and a join without aliases", async () => {
    const code = `
DATA lt_head TYPE STANDARD TABLE OF zjhead WITH DEFAULT KEY.
DATA ls_head TYPE zjhead.
SELECT * FROM zjhead AS h INTO TABLE lt_head PACKAGE SIZE 10 WHERE h~id <> '0001'.
  WRITE / lines( lt_head ).
ENDSELECT.
CLEAR lt_head.
SELECT zjhead~id zjhead~name INTO CORRESPONDING FIELDS OF TABLE lt_head PACKAGE SIZE 10
  FROM zjhead INNER JOIN zjadr ON zjhead~adrnr = zjadr~adrnr
  ORDER BY zjhead~id.
  LOOP AT lt_head INTO ls_head.
    WRITE / |{ ls_head-id } { ls_head-name }|.
  ENDLOOP.
ENDSELECT.`;
    await runAllDatabases(abap, joinFiles(code), () => {
      expect(abap.console.getTrimmed()).to.equal("3\n0001 ALPHA\n0002 BETA\n0003 GAMMA");
    }, {snowflake: false});
  });

  it("SINGLE star into CORRESPONDING FIELDS OF", async () => {
    const code = `
DATA: BEGIN OF res,
        arbgb TYPE t100-arbgb,
        something TYPE i,
      END OF RES.
SELECT SINGLE *
  INTO CORRESPONDING FIELDS OF res
  FROM t100
  WHERE arbgb = \`ZAG_UNIT_TEST\`.
WRITE res-arbgb.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("ZAG_UNIT_TEST");
    });
  });

  it("SINGLE field list into CORRESPONDING FIELDS OF, other fields untouched", async () => {
    const code = `
TYPES: BEGIN OF ty_wide,
         arbgb     TYPE t100-arbgb,
         untouched TYPE c LENGTH 10,
       END OF ty_wide.

DATA ls_t100 TYPE t100.
DATA ls_wide TYPE ty_wide.

ls_t100-sprsl = 'E'.
ls_t100-arbgb = 'ZREPRO'.
ls_t100-msgnr = '001'.
ls_t100-text  = 'Testing'.
MODIFY t100 FROM ls_t100.

ls_wide-untouched = 'KEEP'.

SELECT SINGLE arbgb FROM t100
  INTO CORRESPONDING FIELDS OF ls_wide
  WHERE sprsl = 'E' AND arbgb = 'ZREPRO' AND msgnr = '001'.

ASSERT sy-subrc = 0.
ASSERT ls_wide-arbgb = 'ZREPRO'.
ASSERT ls_wide-untouched = 'KEEP'.
WRITE |{ ls_wide-arbgb }-{ ls_wide-untouched }|.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("ZREPRO-KEEP");
    });
  });

  it("SELECT INTO TABLE, ORDER BY PRIMARY KEY, dynamic variable", async () => {
    const code = `
    DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA name TYPE c LENGTH 30.
    name = 'T100'.
    SELECT * FROM (name) INTO TABLE tab ORDER BY PRIMARY KEY.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    }, {snowflake: false});
  });

  it("INSERT and UPDATE quan field", async () => {
    const code = `
    DATA row TYPE zquan.
    row-keyfield = 'A'.
    row-valuefield = 2.

    INSERT zquan FROM row.
    ASSERT sy-subrc = 0.
    ASSERT sy-dbcnt = 1.

    UPDATE zquan SET valuefield = valuefield + row-valuefield WHERE keyfield = row-keyfield.
    ASSERT sy-subrc = 0.
    ASSERT sy-dbcnt = 1.

    CLEAR row.
    SELECT SINGLE * FROM zquan INTO row.
    WRITE row-valuefield.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zquan.tabl.xml", contents: zquan}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("4,00");
    });
  });

  it("star into CORRESPONDING FIELDS OF TABLE", async () => {
    const code = `
TYPES: BEGIN OF res,
        arbgb     TYPE t100-arbgb,
        something TYPE i,
      END OF RES.
DATA res TYPE STANDARD TABLE OF res WITH DEFAULT KEY.
SELECT *
  INTO CORRESPONDING FIELDS OF TABLE res
  FROM t100
  WHERE arbgb = \`ZAG_UNIT_TEST\`.
WRITE lines( res ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("2");
    });
  });

  it("star into APPENDING CORRESPONDING FIELDS OF TABLE", async () => {
    const code = `
TYPES: BEGIN OF res,
        arbgb     TYPE t100-arbgb,
        something TYPE i,
      END OF RES.
DATA res TYPE STANDARD TABLE OF res WITH DEFAULT KEY.
SELECT *
  APPENDING CORRESPONDING FIELDS OF TABLE res
  FROM t100
  WHERE arbgb = \`ZAG_UNIT_TEST\`.
WRITE lines( res ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("2");
    });
  });

  it("star into APPENDING CORRESPONDING FIELDS OF TABLE, APPENDING after FROM", async () => {
    const code = `
TYPES: BEGIN OF res,
        arbgb     TYPE t100-arbgb,
        something TYPE i,
      END OF RES.
DATA res TYPE STANDARD TABLE OF res WITH DEFAULT KEY.

SELECT *
  FROM t100
  APPENDING CORRESPONDING FIELDS OF TABLE res
  WHERE arbgb = \`ZAG_UNIT_TEST\`.

SELECT *
  FROM t100
  APPENDING CORRESPONDING FIELDS OF TABLE res
  WHERE arbgb = \`NOT_FOUND\`.

WRITE lines( res ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("2");
    });
  });

  it("expand in", async () => {
    const code = `
DATA res TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
SELECT *
  INTO TABLE res
  FROM t100
  WHERE arbgb IN ('ZAG_UNIT_TEST', 'BAR').
WRITE lines( res ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("2");
    });
  });

  it("FOR ALL ENTRIES, corresponding custom structure", async () => {
    const code = `
TYPES: BEGIN OF ty,
         text  TYPE t100-text,
         msgnr TYPE t100-msgnr,
       END OF ty.
DATA lt_t100 TYPE SORTED TABLE OF ty WITH UNIQUE KEY text.

DATA lt_fae TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA ls_fae LIKE LINE OF lt_fae.

ls_fae-msgnr = 'ZAG_UNIT_TEST'.
INSERT ls_fae INTO TABLE lt_fae.

SELECT * FROM t100
  INTO CORRESPONDING FIELDS OF TABLE lt_t100
  FOR ALL ENTRIES IN lt_fae
  WHERE arbgb = lt_fae-arbgb.
WRITE sy-dbcnt.
WRITE lines( lt_t100 ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("00");
    });
  });

  it("SELECT, IN, negative", async () => {
    const code = `
    TYPES ty_range TYPE RANGE OF t100-arbgb.
    DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA lt_range TYPE ty_range.
    DATA ls_range LIKE LINE OF lt_range.

    SELECT * FROM t100 INTO TABLE lt_t100 WHERE arbgb IN lt_range.
    WRITE / sy-dbcnt.

    ls_range-low = 'NONONONONO'.
    ls_range-sign = 'I'.
    ls_range-option = 'EQ'.
    APPEND ls_range TO lt_range.

    SELECT * FROM t100 INTO TABLE lt_t100 WHERE arbgb IN lt_range.
    WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2\n0");
    });
  });

  it("SELECT, IN, every SIGN and OPTION as measured", async () => {
    // cases measured on an ABAP 7.5x system (HANA), one line per case:
    // index:sy-subrc:matched keys
    const code = `
DATA ls TYPE zrng.
DATA lt_k TYPE STANDARD TABLE OF zrng-k WITH DEFAULT KEY.
DATA lv_k TYPE zrng-k.
DATA lv_out TYPE string.
DATA lr_c TYPE RANGE OF zrng-c.
DATA ls_c LIKE LINE OF lr_c.
DATA lr_i TYPE RANGE OF zrng-i.
DATA ls_i LIKE LINE OF lr_i.
DATA lr_n TYPE RANGE OF zrng-n.
DATA ls_n LIKE LINE OF lr_n.
ls-k = 'K01'. ls-n = '0001'. ls-i = 1. ls-c = 'A'. INSERT zrng FROM ls.
ls-k = 'K02'. ls-n = '0002'. ls-i = 2. ls-c = 'B'. INSERT zrng FROM ls.
ls-k = 'K03'. ls-n = '0003'. ls-i = 3. ls-c = 'C'. INSERT zrng FROM ls.
ls-k = 'K04'. ls-n = '0004'. ls-i = 4. ls-c = 'D'. INSERT zrng FROM ls.
ls-k = 'K05'. ls-n = '0005'. ls-i = 5. ls-c = 'M'. INSERT zrng FROM ls.
ls-k = 'K06'. ls-n = '0006'. ls-i = 6. ls-c = 'N'. INSERT zrng FROM ls.
ls-k = 'K07'. ls-n = '0007'. ls-i = 7. ls-c = 'T'. INSERT zrng FROM ls.
ls-k = 'K08'. ls-n = '0008'. ls-i = 8. ls-c = 'TA1*Z'. INSERT zrng FROM ls.
ls-k = 'K09'. ls-n = '0009'. ls-i = 9. ls-c = 'T1*Z'. INSERT zrng FROM ls.
ls-k = 'K10'. ls-n = '0010'. ls-i = 10. ls-c = 'TA1*'. INSERT zrng FROM ls.
ls-k = 'K11'. ls-n = '0011'. ls-i = 11. ls-c = 'TA1XZ'. INSERT zrng FROM ls.
ls-k = 'K12'. ls-n = '0012'. ls-i = 12. ls-c = 'TA1*ZZ'. INSERT zrng FROM ls.
ls-k = 'K13'. ls-n = '0013'. ls-i = 13. ls-c = '50%_off'. INSERT zrng FROM ls.
ls-k = 'K14'. ls-n = '0014'. ls-i = 14. ls-c = '50X_off'. INSERT zrng FROM ls.
ls-k = 'K15'. ls-n = '0015'. ls-i = 15. ls-c = '50%Xoff'. INSERT zrng FROM ls.
ls-k = 'K16'. ls-n = '0016'. ls-i = 16. ls-c = '50%_offer'. INSERT zrng FROM ls.
ls-k = 'K17'. ls-n = '0017'. ls-i = -1. ls-c = 'A_1'. INSERT zrng FROM ls.
ls-k = 'K18'. ls-n = '0018'. ls-i = 0. ls-c = 'A%1'. INSERT zrng FROM ls.
ls-k = 'K19'. ls-n = '0019'. ls-i = 100. ls-c = 'A#1'. INSERT zrng FROM ls.
ls-k = 'K20'. ls-n = '0020'. ls-i = -100. ls-c = 'A*1'. INSERT zrng FROM ls.
ls-k = 'K21'. ls-n = '0021'. ls-i = 21. ls-c = 'A+1'. INSERT zrng FROM ls.
ls-k = 'K22'. ls-n = '0022'. ls-i = 22. ls-c = 'AX1'. INSERT zrng FROM ls.
ls-k = 'K23'. ls-n = '0023'. ls-i = 23. ls-c = 'a1'. INSERT zrng FROM ls.
ls-k = 'K24'. ls-n = '0024'. ls-i = 24. ls-c = 'A1'. INSERT zrng FROM ls.
ls-k = 'K25'. ls-n = '0025'. ls-i = 25. ls-c = 'X'. INSERT zrng FROM ls.
ls-k = 'K26'. ls-n = '0026'. ls-i = 26. ls-c = 'XY'. INSERT zrng FROM ls.
ls-k = 'K27'. ls-n = '0027'. ls-i = 27. ls-c = 'x1'. INSERT zrng FROM ls.
ls-k = 'K28'. ls-n = '0028'. ls-i = 28. ls-c = ''. INSERT zrng FROM ls.
ls-k = 'K29'. ls-n = '0029'. ls-i = 29. ls-c = 'TX'. INSERT zrng FROM ls.
ls-k = 'K30'. ls-n = '0000'. ls-i = 30. ls-c = 'A B'. INSERT zrng FROM ls.
ls-k = 'K31'. ls-n = '0031'. ls-i = 31. ls-c = 'ABCDEFGHIJ'. INSERT zrng FROM ls.
* E EQ only
CLEAR lr_c.
CLEAR ls_c. ls_c-sign = 'E'. ls_c-option = 'EQ'. ls_c-low = 'A'. ls_c-high = ''. APPEND ls_c TO lr_c.
SELECT k FROM zrng INTO TABLE lt_k WHERE c IN lr_c ORDER BY k.
lv_out = |0:{ sy-subrc }:|.
LOOP AT lt_k INTO lv_k.
  lv_out = lv_out && lv_k && \`,\`.
ENDLOOP.
WRITE / lv_out.
* I BT and E EQ
CLEAR lr_c.
CLEAR ls_c. ls_c-sign = 'I'. ls_c-option = 'BT'. ls_c-low = 'A'. ls_c-high = 'M'. APPEND ls_c TO lr_c.
CLEAR ls_c. ls_c-sign = 'E'. ls_c-option = 'EQ'. ls_c-low = 'C'. ls_c-high = ''. APPEND ls_c TO lr_c.
SELECT k FROM zrng INTO TABLE lt_k WHERE c IN lr_c ORDER BY k.
lv_out = |1:{ sy-subrc }:|.
LOOP AT lt_k INTO lv_k.
  lv_out = lv_out && lv_k && \`,\`.
ENDLOOP.
WRITE / lv_out.
* I NB
CLEAR lr_c.
CLEAR ls_c. ls_c-sign = 'I'. ls_c-option = 'NB'. ls_c-low = 'B'. ls_c-high = 'D'. APPEND ls_c TO lr_c.
SELECT k FROM zrng INTO TABLE lt_k WHERE c IN lr_c ORDER BY k.
lv_out = |2:{ sy-subrc }:|.
LOOP AT lt_k INTO lv_k.
  lv_out = lv_out && lv_k && \`,\`.
ENDLOOP.
WRITE / lv_out.
* I GT
CLEAR lr_c.
CLEAR ls_c. ls_c-sign = 'I'. ls_c-option = 'GT'. ls_c-low = 'M'. ls_c-high = ''. APPEND ls_c TO lr_c.
SELECT k FROM zrng INTO TABLE lt_k WHERE c IN lr_c ORDER BY k.
lv_out = |3:{ sy-subrc }:|.
LOOP AT lt_k INTO lv_k.
  lv_out = lv_out && lv_k && \`,\`.
ENDLOOP.
WRITE / lv_out.
* I LT
CLEAR lr_c.
CLEAR ls_c. ls_c-sign = 'I'. ls_c-option = 'LT'. ls_c-low = 'B'. ls_c-high = ''. APPEND ls_c TO lr_c.
SELECT k FROM zrng INTO TABLE lt_k WHERE c IN lr_c ORDER BY k.
lv_out = |4:{ sy-subrc }:|.
LOOP AT lt_k INTO lv_k.
  lv_out = lv_out && lv_k && \`,\`.
ENDLOOP.
WRITE / lv_out.
* I BT with LOW > HIGH
CLEAR lr_c.
CLEAR ls_c. ls_c-sign = 'I'. ls_c-option = 'BT'. ls_c-low = 'M'. ls_c-high = 'A'. APPEND ls_c TO lr_c.
SELECT k FROM zrng INTO TABLE lt_k WHERE c IN lr_c ORDER BY k.
lv_out = |5:{ sy-subrc }:|.
LOOP AT lt_k INTO lv_k.
  lv_out = lv_out && lv_k && \`,\`.
ENDLOOP.
WRITE / lv_out.
* E EQ twice (no I rows)
CLEAR lr_c.
CLEAR ls_c. ls_c-sign = 'E'. ls_c-option = 'EQ'. ls_c-low = 'A'. ls_c-high = ''. APPEND ls_c TO lr_c.
CLEAR ls_c. ls_c-sign = 'E'. ls_c-option = 'EQ'. ls_c-low = 'B'. ls_c-high = ''. APPEND ls_c TO lr_c.
SELECT k FROM zrng INTO TABLE lt_k WHERE c IN lr_c ORDER BY k.
lv_out = |6:{ sy-subrc }:|.
LOOP AT lt_k INTO lv_k.
  lv_out = lv_out && lv_k && \`,\`.
ENDLOOP.
WRITE / lv_out.
* E EQ initial LOW
CLEAR lr_c.
CLEAR ls_c. ls_c-sign = 'E'. ls_c-option = 'EQ'. ls_c-low = ''. ls_c-high = ''. APPEND ls_c TO lr_c.
SELECT k FROM zrng INTO TABLE lt_k WHERE c IN lr_c ORDER BY k.
lv_out = |7:{ sy-subrc }:|.
LOOP AT lt_k INTO lv_k.
  lv_out = lv_out && lv_k && \`,\`.
ENDLOOP.
WRITE / lv_out.
* INT4 I BT
CLEAR lr_i.
CLEAR ls_i. ls_i-sign = 'I'. ls_i-option = 'BT'. ls_i-low = -1. ls_i-high = 5. APPEND ls_i TO lr_i.
SELECT k FROM zrng INTO TABLE lt_k WHERE i IN lr_i ORDER BY k.
lv_out = |8:{ sy-subrc }:|.
LOOP AT lt_k INTO lv_k.
  lv_out = lv_out && lv_k && \`,\`.
ENDLOOP.
WRITE / lv_out.
* INT4 I NB
CLEAR lr_i.
CLEAR ls_i. ls_i-sign = 'I'. ls_i-option = 'NB'. ls_i-low = 1. ls_i-high = 99. APPEND ls_i TO lr_i.
SELECT k FROM zrng INTO TABLE lt_k WHERE i IN lr_i ORDER BY k.
lv_out = |9:{ sy-subrc }:|.
LOOP AT lt_k INTO lv_k.
  lv_out = lv_out && lv_k && \`,\`.
ENDLOOP.
WRITE / lv_out.
* NUMC I BT via numc4 range
CLEAR lr_n.
CLEAR ls_n. ls_n-sign = 'I'. ls_n-option = 'BT'. ls_n-low = '5'. ls_n-high = '10'. APPEND ls_n TO lr_n.
SELECT k FROM zrng INTO TABLE lt_k WHERE n IN lr_n ORDER BY k.
lv_out = |10:{ sy-subrc }:|.
LOOP AT lt_k INTO lv_k.
  lv_out = lv_out && lv_k && \`,\`.
ENDLOOP.
WRITE / lv_out.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "zrng.tabl.xml", contents: tabl_zrng}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal([
        "0:0:K02,K03,K04,K05,K06,K07,K08,K09,K10,K11,K12,K13,K14,K15,K16,K17,K18,K19,K20,K21,K22,K23,K24,K25,K26,K27,K28,K29,K30,K31,",
        "1:0:K01,K02,K04,K05,K17,K18,K19,K20,K21,K22,K24,K30,K31,",
        "2:0:K01,K05,K06,K07,K08,K09,K10,K11,K12,K13,K14,K15,K16,K17,K18,K19,K20,K21,K22,K23,K24,K25,K26,K27,K28,K29,K30,K31,",
        "3:0:K06,K07,K08,K09,K10,K11,K12,K23,K25,K26,K27,K29,",
        "4:0:K01,K13,K14,K15,K16,K17,K18,K19,K20,K21,K22,K24,K28,K30,K31,",
        "5:4:",
        "6:0:K03,K04,K05,K06,K07,K08,K09,K10,K11,K12,K13,K14,K15,K16,K17,K18,K19,K20,K21,K22,K23,K24,K25,K26,K27,K28,K29,K30,K31,",
        "7:0:K01,K02,K03,K04,K05,K06,K07,K08,K09,K10,K11,K12,K13,K14,K15,K16,K17,K18,K19,K20,K21,K22,K23,K24,K25,K26,K27,K29,K30,K31,",
        "8:0:K01,K02,K03,K04,K05,K17,K18,",
        "9:0:K17,K18,K19,K20,",
        "10:0:K05,K06,K07,K08,K09,K10,"].join("\n"));
    });
  });

  it("SELECT, IN, structured", async () => {
    const code = `
    TYPES ty_range TYPE RANGE OF t100-arbgb.
    DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA: BEGIN OF foo,
            range TYPE ty_range,
          END OF foo.

    SELECT * FROM t100 INTO TABLE lt_t100 WHERE arbgb IN foo-range.
    WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("SELECT, IN, structured + field upper case", async () => {
    const code = `
    TYPES ty_range TYPE RANGE OF t100-arbgb.
    DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA: BEGIN OF foo,
            range TYPE ty_range,
          END OF foo.

    SELECT * FROM t100 INTO TABLE lt_t100 WHERE ARBGB IN foo-range.
    WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2");
    });
  });

  it("SELECT, NOT IN", async () => {
    const code = `
    TYPES ty_range TYPE RANGE OF t100-arbgb.
    DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA lt_range TYPE ty_range.
    DATA ls_range LIKE LINE OF lt_range.

    SELECT * FROM t100 INTO TABLE lt_t100 WHERE arbgb IN lt_range.
    WRITE / sy-dbcnt.

    ls_range-low = 'NONONONONO'.
    ls_range-sign = 'I'.
    ls_range-option = 'EQ'.
    APPEND ls_range TO lt_range.

    SELECT * FROM t100 INTO TABLE lt_t100 WHERE arbgb NOT IN lt_range.
    WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2\n2");
    });
  });

  it("FOR ALL ENTRIES, same source and target", async () => {
    const code = `
    DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA lt_fae  TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA ls_fae  LIKE LINE OF lt_fae.

    ls_fae-msgnr = '123'.
    INSERT ls_fae INTO TABLE lt_fae.

    SELECT * FROM t100
      INTO TABLE lt_fae
      FOR ALL ENTRIES IN lt_fae
      WHERE msgnr = lt_fae-msgnr.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    });
  });

  it("OPEN CURSOR", async () => {
    const code = `
DATA dbcur TYPE cursor.
DATA wa    TYPE t100.
OPEN CURSOR dbcur FOR SELECT * FROM t100.
DO.
  FETCH NEXT CURSOR dbcur INTO wa.
  IF sy-subrc <> 0.
    EXIT.
  ENDIF.
  WRITE / wa-msgnr.
ENDDO.
CLOSE CURSOR dbcur.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("000\n123");
    });
  });

  for (const {orderBy, expected} of [
    {orderBy: "msgnr DESCENDING", expected: "123\n000"},
    {orderBy: "arbgb ASCENDING, msgnr DESCENDING", expected: "123\n000"},
    {orderBy: "t100~msgnr", expected: "000\n123"},
    {orderBy: "PRIMARY KEY", expected: "000\n123"},
  ]) {
    it("OPEN CURSOR, ORDER BY " + orderBy, async () => {
      const code = `
DATA dbcur TYPE cursor.
DATA wa    TYPE t100.
OPEN CURSOR dbcur FOR SELECT * FROM t100 WHERE arbgb = 'ZAG_UNIT_TEST' ORDER BY ${orderBy}.
DO.
  FETCH NEXT CURSOR dbcur INTO wa.
  IF sy-subrc <> 0.
    EXIT.
  ENDIF.
  WRITE / wa-msgnr.
ENDDO.
CLOSE CURSOR dbcur.`;
      const files = [
        {filename: "zfoobar.prog.abap", contents: code},
        {filename: "t100.tabl.xml", contents: tabl_t100xml},
        {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
      await runAllDatabases(abap, files, () => {
        expect(abap.console.get()).to.equal(expected);
      });
    });
  }

  it("OPEN CURSOR, dynamic table with UP TO and WHERE", async () => {
    const code = `
DATA cur TYPE cursor.
DATA i_table TYPE string.
DATA row TYPE zcursor_test.
i_table = 'ZCURSOR_TEST'.
OPEN CURSOR cur
  FOR SELECT * FROM (i_table) UP TO 100 ROWS
    WHERE bstyp = 'F'.
FETCH NEXT CURSOR cur INTO row.
WRITE sy-subrc.
CLOSE CURSOR cur.`;
    const zcursorTest = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>ZCURSOR_TEST</TABNAME>
    <TABCLASS>TRANSP</TABCLASS>
   </DD02V>
   <DD03P_TABLE>
    <DD03P>
     <FIELDNAME>BSTYP</FIELDNAME>
     <KEYFLAG>X</KEYFLAG>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000004</INTLEN>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000002</LENG>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zcursor_test.tabl.xml", contents: zcursorTest},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("4");
    }, {snowflake: false});
  });

  it("INSERT CONNECTION default", async () => {
    const code = `
DATA result TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA row LIKE LINE OF result.
INSERT row INTO TABLE result.
INSERT t100 CONNECTION default FROM TABLE result.
WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("SELECT dynamic field symbol, structured", async () => {
    const code = `
DATA val TYPE t100.
DATA ls_t100 TYPE t100.
FIELD-SYMBOLS <foo_bar> LIKE val.
DATA lv_bar TYPE string.
val-arbgb = 'ZAG_UNIT_TEST'.
ASSIGN val TO <foo_bar>.
lv_bar = 'arbgb EQ <foo_bar>-arbgb'.
SELECT SINGLE * FROM t100 INTO ls_t100 WHERE (lv_bar).
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    }, {snowflake: false});
  });

  it("SELECT dynamic field symbol, structured, upper case", async () => {
    const code = `
DATA val TYPE t100.
DATA ls_t100 TYPE t100.
FIELD-SYMBOLS <foo_bar> LIKE val.
DATA lv_bar TYPE string.
val-arbgb = 'ZAG_UNIT_TEST'.
ASSIGN val TO <foo_bar>.
lv_bar = 'ARBGB EQ <FOO_BAR>-ARBGB'.
SELECT SINGLE * FROM t100 INTO ls_t100 WHERE (lv_bar).
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    }, {snowflake: false});
  });

  it("SELECT dynamic field symbol, IN", async () => {
    const code = `
DATA: BEGIN OF val,
        arbgb TYPE RANGE OF t100-arbgb,
      END OF val.
DATA ls_t100 TYPE t100.
DATA ls_row LIKE LINE OF val-arbgb.
FIELD-SYMBOLS <foo_bar> LIKE val.
DATA lv_bar TYPE string.
ls_row-low = 'ZAG_UNIT_TEST'.
ls_row-sign = 'I'.
ls_row-option = 'EQ'.
INSERT ls_row INTO TABLE val-arbgb.
ASSIGN val TO <foo_bar>.
lv_bar = 'ARBGB IN <FOO_BAR>-ARBGB'.
SELECT SINGLE * FROM t100 INTO ls_t100 WHERE (lv_bar).
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    }, {snowflake: false});
  });

  it("SELECT dynamic field symbol, structured, upper case, OR", async () => {
    const code = `
DATA: BEGIN OF val,
        arbgb1 TYPE t100-arbgb,
        arbgb2 TYPE t100-arbgb,
      END OF val.
DATA ls_t100 TYPE t100.
FIELD-SYMBOLS <foo_bar> LIKE val.
DATA lv_bar TYPE string.
val-arbgb1 = 'NOFIND'.
val-arbgb2 = 'ZAG_UNIT_TEST'.
ASSIGN val TO <foo_bar>.
lv_bar = 'ARBGB EQ <FOO_BAR>-ARBGB1 OR ARBGB EQ <FOO_BAR>-ARBGB2'.
SELECT SINGLE * FROM t100 INTO ls_t100 WHERE (lv_bar).
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    }, {snowflake: false});
  });

  it("SELECT where IS NULL", async () => {
    const code = `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb IS NULL.
    WRITE / sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("4");
    });
  });

  it("into ATted", async () => {
    const code = `
DATA result TYPE t100.
SELECT SINGLE * FROM t100 INTO CORRESPONDING FIELDS OF @result.
ASSERT result-arbgb IS NOT INITIAL.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("");
    });
  });

  it("into inline definition", async () => {
    const code = `
FORM foo.
  SELECT SINGLE * FROM t100 INTO @DATA(result).
  ASSERT result-arbgb IS NOT INITIAL.
ENDFORM.

START-OF-SELECTION.
  PERFORM foo.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("");
    });
  });

  it("into inline definition, single field", async () => {
    const code = `
FORM foo.
  SELECT SINGLE arbgb FROM t100 INTO @DATA(result).
  ASSERT result IS NOT INITIAL.
ENDFORM.

START-OF-SELECTION.
  PERFORM foo.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("");
    });
  });

  it("where ATted value", async () => {
    const code = `
FORM foo.

  DATA cond TYPE t100-arbgb.
  cond = 'MOO'.

  DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
  DATA row LIKE LINE OF tab.
  row-arbgb = cond.
  APPEND row TO tab.
  MODIFY t100 FROM TABLE tab.
  ASSERT sy-subrc = 0.

  SELECT SINGLE * FROM t100 WHERE arbgb = @cond INTO @DATA(sdf).
  WRITE / sy-subrc.

  cond = 'ASDF'.
  SELECT SINGLE * FROM t100 WHERE arbgb = @cond INTO @sdf.
  WRITE / sy-subrc.
ENDFORM.

START-OF-SELECTION.
  PERFORM foo.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("0\n4");
    });
  });

  it("basic GROUP BY", async () => {
    const code = `
FORM foo.

  TYPES: BEGIN OF ty,
           arbgb TYPE t100-arbgb,
           count TYPE i,
         END OF ty.
  DATA lt_list TYPE STANDARD TABLE OF ty WITH EMPTY KEY.

  SELECT arbgb, COUNT( * ) AS count
    FROM t100
    GROUP BY arbgb
    INTO TABLE @lt_list.
ENDFORM.

START-OF-SELECTION.
  PERFORM foo.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("");
    });
  });

  it("GROUP BY with HAVING", async () => {
    const tabl = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V><TABNAME>ZSHIP</TABNAME><TABCLASS>TRANSP</TABCLASS></DD02V>
   <DD03P_TABLE>
    <DD03P>
     <FIELDNAME>SHIP_ID</FIELDNAME><KEYFLAG>X</KEYFLAG><INTTYPE>C</INTTYPE>
     <INTLEN>000008</INTLEN><DATATYPE>CHAR</DATATYPE><LENG>000004</LENG>
    </DD03P>
    <DD03P>
     <FIELDNAME>SEQ</FIELDNAME><KEYFLAG>X</KEYFLAG><INTTYPE>X</INTTYPE>
     <INTLEN>000004</INTLEN><DATATYPE>INT4</DATATYPE><LENG>000010</LENG>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;
    const code = `
DATA ls_ship TYPE zship.
DATA lt_result TYPE STANDARD TABLE OF zship-ship_id WITH EMPTY KEY.
ls_ship-ship_id = 'P001'.
DO 3 TIMES.
  ls_ship-seq = sy-index.
  INSERT zship FROM @ls_ship.
ENDDO.
ls_ship-ship_id = 'P002'.
DO 2 TIMES.
  ls_ship-seq = sy-index.
  INSERT zship FROM @ls_ship.
ENDDO.
SELECT ship_id FROM zship
  GROUP BY ship_id HAVING COUNT( * ) > 2
  INTO TABLE @lt_result.
LOOP AT lt_result INTO DATA(lv_ship_id).
  WRITE / lv_ship_id.
ENDLOOP.`;
    const files = [
      {filename: "zship_test.prog.abap", contents: code},
      {filename: "zship.tabl.xml", contents: tabl}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("P001");
    });
  });

  it("GROUP BY with HAVING numeric host values", async () => {
    const code = `
DATA ls_row TYPE zdbw.
DATA lt_result TYPE STANDARD TABLE OF zdbw-id WITH EMPTY KEY.
DATA lv TYPE i VALUE 30.
ls_row-id = 'A'.
ls_row-val = 30.
INSERT zdbw FROM @ls_row.
ls_row-id = 'B'.
ls_row-val = 5.
INSERT zdbw FROM @ls_row.
SELECT id FROM zdbw GROUP BY id HAVING SUM( val ) >= @lv INTO TABLE @lt_result.
LOOP AT lt_result INTO DATA(lv_id).
  WRITE / lv_id.
ENDLOOP.
CLEAR lt_result.
lv = 15.
SELECT id FROM zdbw INTO TABLE lt_result GROUP BY id HAVING MAX( val ) > lv.
LOOP AT lt_result INTO lv_id.
  WRITE / lv_id.
ENDLOOP.`;
    const files = [{filename: "zdbw_having.prog.abap", contents: code},
      {filename: "zdbw.tabl.xml", contents: tabl_zdbw}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd().split("\n").map(line => line.trim()).join("\n")).to.equal("A\nA");
    });
  });

  it("basic GROUP BY with WHERE", async () => {
    const code = `
FORM foo.

  TYPES: BEGIN OF ty,
           arbgb TYPE t100-arbgb,
           count TYPE i,
         END OF ty.
  DATA lt_list TYPE STANDARD TABLE OF ty WITH EMPTY KEY.

  SELECT arbgb, COUNT( * ) AS count
    FROM t100
    WHERE arbgb = 'SDF'
    GROUP BY arbgb
    INTO TABLE @lt_list.
ENDFORM.

START-OF-SELECTION.
  PERFORM foo.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("");
    });
  });

  it("dynamic WHERE ATtted", async () => {
    const code = `
DATA ls_row TYPE t100.
DATA lv_where TYPE string.
DATA value TYPE t100.
FIELD-SYMBOLS <row> TYPE t100.
ASSIGN value TO <row>.
<row>-arbgb = 'ZAG_UNIT_TEST'.
lv_where = |arbgb = @<row>-arbgb|.
SELECT SINGLE * FROM t100 INTO @ls_row WHERE (lv_where).
WRITE / sy-subrc.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("0");
    });
  });

  it("FIELDS list", async () => {
    const code = `
DATA row TYPE t100.
SELECT SINGLE FROM t100 FIELDS arbgb INTO @row.
WRITE / sy-subrc.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("0");
    });
  });

  it("not found, INTO should not clear", async () => {
    const code = `
DATA ls_t100 TYPE t100.
ls_t100-arbgb = 'SDFSDF'.
SELECT SINGLE * FROM t100 INTO ls_t100 WHERE arbgb = ls_t100-arbgb.
ASSERT sy-subrc = 4.
ASSERT ls_t100-arbgb = 'SDFSDF'.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => { return; });
  });

  it("select abap variable", async () => {
    const code = `
DATA lv_exists TYPE abap_bool.
SELECT SINGLE @abap_true FROM t100 INTO @lv_exists.
WRITE / lv_exists.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("X");
    });
  });

  it("up to zero rows should return all", async () => {
    const code = `
DATA tab TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
SELECT * FROM t100 INTO TABLE tab UP TO 0 ROWS WHERE arbgb = 'ZAG_UNIT_TEST'.
ASSERT sy-dbcnt > 0.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => { return; });
  });

  it.skip("UNION", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH EMPTY KEY.
SELECT sprsl, arbgb, msgnr, text FROM t100 WHERE arbgb = 'ZAG_UNIT_TEST'
UNION
SELECT sprsl, arbgb, msgnr, text FROM t100 WHERE arbgb = 'Z1'
INTO TABLE @lt_t100.
WRITE / sy-dbcnt.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("2");
    }, {skipVersionCheck: true});
  });

  it("UPDATE FROM", async () => {
    const code = `
DATA ls_t100 TYPE t100.
INSERT t100 FROM ls_t100.
WRITE / sy-subrc.
UPDATE t100 FROM ls_t100.
WRITE / sy-subrc.`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("0\n0");
    });
  });

  it("UPDATE FROM, with private variable", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS run.
  PROTECTED SECTION.
  PRIVATE SECTION.
    DATA ms_t100 TYPE t100.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    INSERT t100 FROM ms_t100.
    WRITE / sy-subrc.
    UPDATE t100 FROM ms_t100.
    WRITE / sy-subrc.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl.
  CREATE OBJECT ref.
  ref->run( ).`;
    const files = [
      {filename: "zfoobar_database.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("0\n0");
    });
  });

  it("inner join, expand IN", async () => {
    const code = `
DATA lv_msgnr TYPE t100-msgnr.
DATA lt_arbgb TYPE RANGE OF t100-arbgb.
DATA ls_range LIKE LINE OF lt_arbgb.

ls_range-low = 'ZAG_UNIT_TEST'.
ls_range-sign = 'I'.
ls_range-option = 'EQ'.
APPEND ls_range TO lt_arbgb.

SELECT SINGLE t100~msgnr FROM t100
  INNER JOIN t100 AS foo
  ON t100~msgnr = foo~msgnr
  WHERE foo~arbgb IN @lt_arbgb
  INTO @lv_msgnr.
WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    }, {snowflake: false});
  });

  it("SELECT single into inline structured", async () => {
    const code = `
FORM foo.
  SELECT SINGLE sprsl, arbgb
    FROM t100
    INTO @DATA(ls_t100).
  WRITE sy-dbcnt.
ENDFORM.

START-OF-SELECTION.
  PERFORM foo.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("1");
    }, {snowflake: false});
  });

  it("SELECT, dynamic field list as table", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA lt_fields TYPE STANDARD TABLE OF string WITH DEFAULT KEY.

INSERT \`ARBGB\` INTO TABLE lt_fields.
INSERT \`MSGNR\` INTO TABLE lt_fields.

SELECT (lt_fields)
  FROM t100
  INTO CORRESPONDING FIELDS OF TABLE lt_t100
  UP TO 100 ROWS.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("");
    }, {snowflake: false});
  });

  it("SELECT, dynamic empty order by", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH EMPTY KEY.
DATA empty TYPE string.
SELECT * FROM t100 INTO TABLE lt_t100 UP TO 10 ROWS ORDER BY (empty).
WRITE sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    }, {snowflake: false});
  });

  it("SELECT, dynamic field list as table, empty", async () => {
    const code = `
DATA lt_t100 TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
DATA lt_fields TYPE STANDARD TABLE OF string WITH DEFAULT KEY.

SELECT (lt_fields)
  FROM t100
  INTO CORRESPONDING FIELDS OF TABLE lt_t100
  UP TO 100 ROWS.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("");
    }, {snowflake: false});
  });

  it("SELECT, dynamic field list as table, with sql function", async () => {
    const code = `
DATA lt_result TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
DATA lt_select TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
DATA lv TYPE string.

APPEND \`LEFT( arbgb, 3 ) AS pre\` TO lt_select.

SELECT (lt_select)
  FROM t100
  INTO CORRESPONDING FIELDS OF TABLE @lt_result
  UP TO 3 ROWS.

WRITE / sy-dbcnt.
LOOP AT lt_result INTO lv.
  WRITE / lv.
ENDLOOP.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2\nZAG\nZAG");
    }, {snowflake: false});
  });

  it("SELECT, dynamic field list as table, with RIGHT sql function", async () => {
    const code = `
DATA lt_result TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
DATA lt_select TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
DATA lv TYPE string.

APPEND \`RIGHT( msgnr, 2 ) AS suf\` TO lt_select.

SELECT (lt_select)
  FROM t100
  INTO CORRESPONDING FIELDS OF TABLE @lt_result
  UP TO 3 ROWS
  ORDER BY msgnr.

WRITE / sy-dbcnt.
LOOP AT lt_result INTO lv.
  WRITE / lv.
ENDLOOP.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
      {filename: "zag_unit_test.msag.xml", contents: msag_zag_unit_test}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("2\n00\n23");
    }, {snowflake: false});
  });

const zview_xml = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_VIEW" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD25V>
    <VIEWNAME>ZVIEW</VIEWNAME>
    <AS4LOCAL>A</AS4LOCAL>
    <DDLANGUAGE>E</DDLANGUAGE>
    <AGGTYPE>V</AGGTYPE>
    <ROOTTAB>ZTABL1</ROOTTAB>
    <DDTEXT>view</DDTEXT>
    <VIEWCLASS>D</VIEWCLASS>
    <VIEWGRANT>R</VIEWGRANT>
   </DD25V>
   <DD26V_TABLE>
    <DD26V>
     <VIEWNAME>ZVIEW</VIEWNAME>
     <TABNAME>ZTABL1</TABNAME>
     <TABPOS>0001</TABPOS>
     <FORTABNAME>ZTABL1</FORTABNAME>
    </DD26V>
    <DD26V>
     <VIEWNAME>ZVIEW</VIEWNAME>
     <TABNAME>ZTABL2</TABNAME>
     <TABPOS>0002</TABPOS>
    </DD26V>
   </DD26V_TABLE>
   <DD27P_TABLE>
    <DD27P>
     <VIEWFIELD>KEYVALUE</VIEWFIELD>
     <TABNAME>ZTABL1</TABNAME>
     <FIELDNAME>KEYVALUE</FIELDNAME>
     <KEYFLAG>X</KEYFLAG>
    </DD27P>
    <DD27P>
     <VIEWFIELD>VALUE1</VIEWFIELD>
     <TABNAME>ZTABL1</TABNAME>
     <FIELDNAME>VALUE1</FIELDNAME>
    </DD27P>
    <DD27P>
     <VIEWFIELD>VALUE2</VIEWFIELD>
     <TABNAME>ZTABL2</TABNAME>
     <FIELDNAME>VALUE2</FIELDNAME>
    </DD27P>
   </DD27P_TABLE>
   <DD28J_TABLE>
    <DD28J>
     <VIEWNAME>ZVIEW</VIEWNAME>
     <LTAB>ZTABL1</LTAB>
     <LFIELD>KEYVALUE</LFIELD>
     <OPERATOR>EQ</OPERATOR>
     <RTAB>ZTABL2</RTAB>
     <RFIELD>KEYVALUE</RFIELD>
     <SOURCE>S</SOURCE>
    </DD28J>
   </DD28J_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;
const ztabl1_xml = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>ZTABL1</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
    <DDTEXT>table1</DDTEXT>
    <CONTFLAG>A</CONTFLAG>
    <EXCLASS>1</EXCLASS>
   </DD02V>
   <DD09L>
    <TABNAME>ZTABL1</TABNAME>
    <AS4LOCAL>A</AS4LOCAL>
    <TABKAT>0</TABKAT>
    <TABART>APPL0</TABART>
    <BUFALLOW>N</BUFALLOW>
   </DD09L>
   <DD03P_TABLE>
    <DD03P>
     <FIELDNAME>KEYVALUE</FIELDNAME>
     <KEYFLAG>X</KEYFLAG>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000020</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000010</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
    <DD03P>
     <FIELDNAME>VALUE1</FIELDNAME>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000004</INTLEN>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000002</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;
const ztabl2_xml = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>ZTABL2</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
    <DDTEXT>table1</DDTEXT>
    <CONTFLAG>A</CONTFLAG>
    <EXCLASS>1</EXCLASS>
   </DD02V>
   <DD09L>
    <TABNAME>ZTABL2</TABNAME>
    <AS4LOCAL>A</AS4LOCAL>
    <TABKAT>0</TABKAT>
    <TABART>APPL0</TABART>
    <BUFALLOW>N</BUFALLOW>
   </DD09L>
   <DD03P_TABLE>
    <DD03P>
     <FIELDNAME>KEYVALUE</FIELDNAME>
     <KEYFLAG>X</KEYFLAG>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000020</INTLEN>
     <NOTNULL>X</NOTNULL>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000010</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
    <DD03P>
     <FIELDNAME>VALUE2</FIELDNAME>
     <ADMINFIELD>0</ADMINFIELD>
     <INTTYPE>C</INTTYPE>
     <INTLEN>000004</INTLEN>
     <DATATYPE>CHAR</DATATYPE>
     <LENG>000002</LENG>
     <MASK>  CHAR</MASK>
    </DD03P>
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;

  it("basic VIEW", async () => {
    const files = [
      {filename: "zview.view.xml", contents: zview_xml},
      {filename: "ztabl1.tabl.xml", contents: ztabl1_xml},
      {filename: "ztabl2.tabl.xml", contents: ztabl2_xml},
    ];
    await runAllDatabases(abap, files, () => {
// check that the view was created
    }, {snowflake: false});
  });

  it("VIEW, join condition with constant, third table joined to second", async () => {
    const code = `
DATA ls_head TYPE zhead.
DATA ls_text TYPE ztext.
DATA ls_info TYPE zinfo.
DATA lt_view TYPE STANDARD TABLE OF zv_head_text WITH DEFAULT KEY.
ls_head-id = '1'. INSERT zhead FROM ls_head.
ls_text-id = '1'. ls_text-langu = 'EN'. ls_text-descr = 'english'. INSERT ztext FROM ls_text.
ls_text-id = '1'. ls_text-langu = 'DE'. ls_text-descr = 'german'. INSERT ztext FROM ls_text.
ls_info-id = '1'. ls_info-info = 'hello'. INSERT zinfo FROM ls_info.
SELECT * FROM zv_head_text INTO TABLE lt_view.
WRITE / lines( lt_view ).
LOOP AT lt_view INTO DATA(ls_view).
  WRITE / ls_view-descr.
ENDLOOP.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zv_head_text.view.xml", contents: zvHeadText()},
      {filename: "zhead.tabl.xml", contents: zhead},
      {filename: "ztext.tabl.xml", contents: ztext},
      {filename: "zinfo.tabl.xml", contents: zinfo},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("1\nenglish");
    }, {snowflake: false});
  });

  it("CREATE DATA, TYPE STANDARD TABLE OF ddic table, SELECT into it", async () => {
    const code = `
DATA ref TYPE REF TO data.
FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
CREATE DATA ref TYPE STANDARD TABLE OF t100.
ASSIGN ref->* TO <tab>.
SELECT * FROM t100 INTO TABLE <tab>.
WRITE lines( <tab> ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("VIEW, CREATE DATA and SELECT into it", async () => {
    const code = `
DATA ref TYPE REF TO data.
FIELD-SYMBOLS <tab> TYPE STANDARD TABLE.
CREATE DATA ref TYPE STANDARD TABLE OF zview.
ASSIGN ref->* TO <tab>.
SELECT * FROM zview INTO TABLE <tab>.
WRITE lines( <tab> ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zview.view.xml", contents: zview_xml},
      {filename: "ztabl1.tabl.xml", contents: ztabl1_xml},
      {filename: "ztabl2.tabl.xml", contents: ztabl2_xml},
    ];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    }, {snowflake: false});
  });

  it("T000 populate", async () => {
    const response = await fetch("https://raw.githubusercontent.com/open-abap/open-abap-core/refs/heads/main/src/ddic/transparent/t000.tabl.xml");
    const t000 = await response.text();
    const files = [{filename: "t000.tabl.xml", contents: t000}];
    await runAllDatabases(abap, files, () => {
      // empty
    }, {snowflake: false});
  });

  // A host variable in a WHERE travels as text here, where a system binds it.
  // Only the quote needs doubling: the value x' OR '1'='1 used to match every
  // row, and a'b used to be a syntax error.
  describe("host variables with quotes", () => {
    const t100 = {filename: "t100.tabl.xml", contents: tabl_t100xml};
    // WRITE pads a CHAR field to its length
    const output = () => abap.console.get().split("\n").map(l => l.trimEnd()).join("\n");
    const rows = `
    DATA ls_row TYPE t100.
    ls_row-sprsl = 'E'.
    ls_row-arbgb = 'A''B'.
    ls_row-msgnr = '001'.
    ls_row-text = 'one'.
    INSERT t100 FROM ls_row.
    ls_row-arbgb = 'A''''B'.
    ls_row-msgnr = '002'.
    ls_row-text = 'two'.
    INSERT t100 FROM ls_row.
    ls_row-arbgb = 'A\\B'.
    ls_row-msgnr = '003'.
    ls_row-text = 'three'.
    INSERT t100 FROM ls_row.
    ls_row-arbgb = 'PLAIN'.
    ls_row-msgnr = '004'.
    ls_row-text = 'four'.
    INSERT t100 FROM ls_row.`;

    it("SELECT, a quote, two quotes and a backslash in the key", async () => {
      const code = rows + `
    DATA lv_key TYPE c LENGTH 20.
    DATA ls_result TYPE t100.
    lv_key = 'A''B'.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb = lv_key.
    WRITE / ls_result-text.
    lv_key = 'A''''B'.
    SELECT SINGLE * FROM t100 INTO @ls_result WHERE arbgb = @lv_key.
    WRITE / ls_result-text.
    lv_key = 'A\\B'.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb = lv_key.
    WRITE / ls_result-text.`;
      await runAllDatabases(abap, [{filename: "zfoobar.prog.abap", contents: code}, t100], () => {
        expect(output()).to.equal("one\ntwo\nthree");
      }, {snowflake: false});
    });

    it("SELECT, a quote in the key does not become a condition", async () => {
      const code = rows + `
    DATA lv_key TYPE c LENGTH 20.
    DATA lt_result TYPE STANDARD TABLE OF t100.
    lv_key = 'x'' OR ''1''=''1'.
    SELECT * FROM t100 INTO TABLE lt_result WHERE arbgb = lv_key.
    WRITE / sy-subrc.
    WRITE / lines( lt_result ).`;
      await runAllDatabases(abap, [{filename: "zfoobar.prog.abap", contents: code}, t100], () => {
        expect(output()).to.equal("4\n0");
      });
    });

    it("SELECT, LIKE keeps its wildcard and escapes the quote", async () => {
      const code = rows + `
    DATA lv_pattern TYPE string.
    DATA lt_result TYPE STANDARD TABLE OF t100.
    lv_pattern = 'A''%'.
    SELECT * FROM t100 INTO TABLE lt_result WHERE arbgb LIKE lv_pattern ORDER BY msgnr.
    WRITE / lines( lt_result ).
    lv_pattern = '%''''%'.
    SELECT * FROM t100 INTO TABLE lt_result WHERE arbgb LIKE lv_pattern.
    WRITE / lines( lt_result ).`;
      await runAllDatabases(abap, [{filename: "zfoobar.prog.abap", contents: code}, t100], () => {
        expect(output()).to.equal("2\n1");
      }, {snowflake: false});
    });

    it("SELECT, IN with host values and FOR ALL ENTRIES", async () => {
      const code = rows + `
    DATA lv_one TYPE c LENGTH 20.
    DATA lv_two TYPE c LENGTH 20.
    DATA lt_result TYPE STANDARD TABLE OF t100.
    DATA lt_fae TYPE STANDARD TABLE OF t100 WITH DEFAULT KEY.
    DATA ls_fae LIKE LINE OF lt_fae.
    lv_one = 'A''B'.
    lv_two = 'A\\B'.
    SELECT * FROM t100 INTO TABLE lt_result WHERE arbgb IN (lv_one, lv_two).
    WRITE / lines( lt_result ).
    ls_fae-arbgb = 'A''''B'.
    APPEND ls_fae TO lt_fae.
    SELECT * FROM t100 INTO TABLE lt_result FOR ALL ENTRIES IN lt_fae WHERE arbgb = lt_fae-arbgb.
    WRITE / lines( lt_result ).`;
      await runAllDatabases(abap, [{filename: "zfoobar.prog.abap", contents: code}, t100], () => {
        expect(output()).to.equal("2\n1");
      }, {snowflake: false});
    });

    it("UPDATE SET and UPDATE FROM touch only the quoted key", async () => {
      const code = rows + `
    DATA lv_key TYPE c LENGTH 20.
    DATA lv_text TYPE c LENGTH 73.
    DATA lt_result TYPE STANDARD TABLE OF t100.
    lv_key = 'x'' OR ''1''=''1'.
    lv_text = 'oracle'.
    UPDATE t100 SET text = lv_text WHERE arbgb = lv_key.
    WRITE / sy-dbcnt.
    lv_key = 'A''B'.
    lv_text = 'it''s'.
    UPDATE t100 SET text = lv_text WHERE arbgb = lv_key.
    WRITE / sy-dbcnt.
    ls_row-sprsl = 'E'.
    ls_row-arbgb = 'A''''B'.
    ls_row-msgnr = '002'.
    ls_row-text = 'from'.
    UPDATE t100 FROM ls_row.
    WRITE / sy-dbcnt.
    SELECT * FROM t100 INTO TABLE lt_result ORDER BY msgnr.
    LOOP AT lt_result INTO ls_row.
      WRITE / ls_row-text.
    ENDLOOP.`;
      await runAllDatabases(abap, [{filename: "zfoobar.prog.abap", contents: code}, t100], () => {
        expect(output()).to.equal("0\n1\n1\nit's\nfrom\nthree\nfour");
      });
    });

    it("DELETE WHERE a quoted key removes that row only", async () => {
      const code = rows + `
    DATA lv_key TYPE c LENGTH 20.
    DATA lt_result TYPE STANDARD TABLE OF t100.
    lv_key = 'x'' OR ''1''=''1'.
    DELETE FROM t100 WHERE arbgb = lv_key.
    WRITE / sy-dbcnt.
    lv_key = 'A''B'.
    DELETE FROM t100 WHERE arbgb = lv_key.
    WRITE / sy-dbcnt.
    SELECT * FROM t100 INTO TABLE lt_result.
    WRITE / lines( lt_result ).`;
      await runAllDatabases(abap, [{filename: "zfoobar.prog.abap", contents: code}, t100], () => {
        expect(output()).to.equal("0\n1\n3");
      });
    });

    it("a backtick literal with a quote in the WHERE", async () => {
      const code = rows + `
    DATA ls_result TYPE t100.
    SELECT SINGLE * FROM t100 INTO ls_result WHERE arbgb = \`A'B\`.
    WRITE / ls_result-text.`;
      await runAllDatabases(abap, [{filename: "zfoobar.prog.abap", contents: code}, t100], () => {
        expect(output()).to.equal("one");
      });
    });

    it("dynamic WHERE, field symbol values with $', $& and <x> in them", async () => {
      const code = rows + `
    DATA: BEGIN OF val,
            a TYPE t100-arbgb,
            b TYPE t100-arbgb,
          END OF val.
    FIELD-SYMBOLS <fs> LIKE val.
    FIELD-SYMBOLS <one> TYPE t100-arbgb.
    DATA lv_where TYPE string.
    DATA lt_result TYPE STANDARD TABLE OF t100.
    ls_row-arbgb = '$''X'.
    ls_row-msgnr = '005'.
    INSERT t100 FROM ls_row.
    ls_row-arbgb = 'Y$&'.
    ls_row-msgnr = '006'.
    INSERT t100 FROM ls_row.
    ls_row-arbgb = 'Z <one>'.
    ls_row-msgnr = '007'.
    INSERT t100 FROM ls_row.
    ASSIGN val TO <fs>.
    ASSIGN val-b TO <one>.
    val-b = 'NOPE'.
    lv_where = 'arbgb = <fs>-a OR arbgb = <fs>-b'.
    val-a = '$''X'.
    SELECT * FROM t100 INTO TABLE lt_result WHERE (lv_where).
    WRITE / lines( lt_result ).
    val-a = 'Y$&'.
    SELECT * FROM t100 INTO TABLE lt_result WHERE (lv_where).
    WRITE / lines( lt_result ).
    val-a = 'Z <one>'.
    SELECT * FROM t100 INTO TABLE lt_result WHERE (lv_where).
    WRITE / lines( lt_result ).
    val-b = '$''X'.
    lv_where = 'arbgb = <one>'.
    SELECT * FROM t100 INTO TABLE lt_result WHERE (lv_where).
    WRITE / lines( lt_result ).`;
      await runAllDatabases(abap, [{filename: "zfoobar.prog.abap", contents: code}, t100], () => {
        expect(output()).to.equal("1\n1\n1\n1");
      }, {snowflake: false});
    });
  });

  describe("SELECT with alias, range, substring, column compare and correlated NOT EXISTS", () => {
    const files = (select: string) => {
      const code = `
FORM run.
DATA lt_main TYPE STANDARD TABLE OF zsel_main WITH DEFAULT KEY.
DATA lt_excl TYPE STANDARD TABLE OF zsel_excl WITH DEFAULT KEY.
DATA r_cust TYPE RANGE OF zsel_main-loc.
DATA analysis_date TYPE d VALUE '20260101'.

* included
APPEND VALUE #( loc = '1000' item = 'ITEM0001' valid_from = '20260201' seq = '01'
  valid_to = '20261231' branch = 'B1' unit = 'PC' changed_on = '20260101' ) TO lt_main.
* included, sorts after the first by valid_from
APPEND VALUE #( loc = '1000' item = 'ITEM0001' valid_from = '20260301' seq = '01'
  valid_to = '20261231' branch = 'B1' unit = 'PC' changed_on = '20260101' ) TO lt_main.
* excluded, 8th character of item is '-'
APPEND VALUE #( loc = '1000' item = 'ABCDEFG-1' valid_from = '20260201' seq = '01'
  valid_to = '20261231' branch = 'B1' unit = 'PC' changed_on = '20260101' ) TO lt_main.
* excluded, valid_from not after changed_on
APPEND VALUE #( loc = '1000' item = 'ITEM0002' valid_from = '20251201' seq = '01'
  valid_to = '20261231' branch = 'B1' unit = 'PC' changed_on = '20260101' ) TO lt_main.
* excluded, changed_on differs from analysis_date
APPEND VALUE #( loc = '1000' item = 'ITEM0003' valid_from = '20260201' seq = '01'
  valid_to = '20261231' branch = 'B1' unit = 'PC' changed_on = '20260102' ) TO lt_main.
* excluded, loc not in range
APPEND VALUE #( loc = '2000' item = 'ITEM0001' valid_from = '20260201' seq = '01'
  valid_to = '20261231' branch = 'B1' unit = 'PC' changed_on = '20260101' ) TO lt_main.
* excluded, matching row in zsel_excl
APPEND VALUE #( loc = '1000' item = 'ITEM0004' valid_from = '20260201' seq = '01'
  valid_to = '20261231' branch = 'B1' unit = 'PC' changed_on = '20260101' ) TO lt_main.
* included, zsel_excl row has another objclass
APPEND VALUE #( loc = '3000' item = 'ITEM0005' valid_from = '20260201' seq = '02'
  valid_to = '20261231' branch = 'B2' unit = 'KG' changed_on = '20260101' ) TO lt_main.
INSERT zsel_main FROM TABLE lt_main.

APPEND VALUE #( objclass = 'OBJ1' cust = '1000' item = 'ITEM0004' ) TO lt_excl.
APPEND VALUE #( objclass = 'OBJ2' cust = '3000' item = 'ITEM0005' ) TO lt_excl.
* same item, but cust does not match the outer loc
APPEND VALUE #( objclass = 'OBJ1' cust = '9999' item = 'ITEM0001' ) TO lt_excl.
INSERT zsel_excl FROM TABLE lt_excl.

APPEND VALUE #( sign = 'I' option = 'EQ' low = '1000' ) TO r_cust.
APPEND VALUE #( sign = 'I' option = 'EQ' low = '3000' ) TO r_cust.

${select}

WRITE / lines( tab ).
LOOP AT tab INTO DATA(row).
  WRITE / |{ row-cust } { row-item } { row-valid_from } { row-valid_to } { row-branch } { row-unit } { row-seq }|.
ENDLOOP.
ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
      return [
        {filename: "zfoobar.prog.abap", contents: code},
        {filename: "zsel_main.tabl.xml", contents: tabl_zsel_main},
        {filename: "zsel_excl.tabl.xml", contents: tabl_zsel_excl},
      ];
    };

    const expected = `3
1000 ITEM0001 20260201 20261231 B1 PC 01
1000 ITEM0001 20260301 20261231 B1 PC 01
3000 ITEM0005 20260201 20261231 B2 KG 02`;

    it("full statement", async () => {
      const select = `
SELECT loc AS cust, item, valid_from, valid_to, branch, unit, seq
    FROM zsel_main AS a
    WHERE loc        IN @r_cust
      AND changed_on = @analysis_date
      AND valid_from > a~changed_on
      AND substring( item, 8, 1 ) <> '-'
      AND NOT EXISTS ( SELECT 'X' FROM zsel_excl
                              WHERE objclass = 'OBJ1'
                                AND cust     = a~loc
                                AND item     = a~item )
    ORDER BY loc, item, valid_from, valid_to, branch, unit, seq
    INTO TABLE @DATA(tab).`;
      await runAllDatabases(abap, files(select), () => {
        expect(abap.console.get().trimStart()).to.equal(expected);
      });
    });

    it("column compared to column via alias", async () => {
      const select = `
SELECT loc AS cust, item, valid_from, valid_to, branch, unit, seq
    FROM zsel_main AS a
    WHERE valid_from > a~changed_on
    ORDER BY loc, item, valid_from
    INTO TABLE @DATA(tab).`;
      await runAllDatabases(abap, files(select), () => {
        expect(abap.console.get().trimStart().split("\n")[0]).to.equal("7");
      });
    });

    it("substring in WHERE", async () => {
      const select = `
SELECT loc AS cust, item, valid_from, valid_to, branch, unit, seq
    FROM zsel_main
    WHERE substring( item, 8, 1 ) = '-'
    INTO TABLE @DATA(tab).`;
      await runAllDatabases(abap, files(select), () => {
        expect(abap.console.get().trimStart()).to.equal(`1
1000 ABCDEFG-1 20260201 20261231 B1 PC 01`);
      });
    });

    it("correlated NOT EXISTS", async () => {
      const select = `
SELECT loc AS cust, item, valid_from, valid_to, branch, unit, seq
    FROM zsel_main AS a
    WHERE NOT EXISTS ( SELECT 'X' FROM zsel_excl
                         WHERE objclass = 'OBJ1'
                           AND cust     = a~loc
                           AND item     = a~item )
    INTO TABLE @DATA(tab).`;
      await runAllDatabases(abap, files(select), () => {
        expect(abap.console.get().trimStart().split("\n")[0]).to.equal("7");
      });
    });

    it("correlated EXISTS", async () => {
      const select = `
SELECT loc AS cust, item, valid_from, valid_to, branch, unit, seq
    FROM zsel_main AS a
    WHERE EXISTS ( SELECT 'X' FROM zsel_excl
                     WHERE cust = a~loc
                       AND item = a~item )
    ORDER BY loc
    INTO TABLE @DATA(tab).`;
      await runAllDatabases(abap, files(select), () => {
        expect(abap.console.get().trimStart()).to.equal(`2
1000 ITEM0004 20260201 20261231 B1 PC 01
3000 ITEM0005 20260201 20261231 B2 KG 02`);
      });
    });
  });

  describe("SELECT DISTINCT substring field list, class constant, BETWEEN and substring IN range", () => {
    const files = (select: string) => {
      const code = `
CLASS lcl_const DEFINITION.
  PUBLIC SECTION.
    CONSTANTS c_doctype TYPE c LENGTH 2 VALUE 'AL'.
ENDCLASS.
CLASS lcl_const IMPLEMENTATION.
ENDCLASS.

FORM run.
* explicit target, abaplint does not yet infer @DATA( ) types for SQL function columns
TYPES: BEGIN OF ty_result,
         cust TYPE c LENGTH 10,
         prod TYPE c LENGTH 7,
       END OF ty_result.
DATA lt_result TYPE STANDARD TABLE OF ty_result WITH DEFAULT KEY.
DATA lt_cond TYPE STANDARD TABLE OF zsel_cond WITH DEFAULT KEY.
DATA lr_cust TYPE RANGE OF ty_result-cust.
DATA lv_created_from TYPE zsel_cond-created VALUE '20260101000000'.
DATA lv_created_to TYPE zsel_cond-created VALUE '20261231235959'.

* included
APPEND VALUE #( counter = '0001' doctype = 'AL' keyval = '0000001000PROD001' status = ' '
  created = '20260601120000' condtype = 'ZCT1' tabno = '670' ) TO lt_cond.
* included, same substrings as the first row, removed by DISTINCT
APPEND VALUE #( counter = '0002' doctype = 'AL' keyval = '0000001000PROD001X' status = ' '
  created = '20260602120000' condtype = 'ZCT1' tabno = '670' ) TO lt_cond.
* included
APPEND VALUE #( counter = '0003' doctype = 'AL' keyval = '0000001000PROD002' status = ' '
  created = '20260601120000' condtype = 'ZCT1' tabno = '670' ) TO lt_cond.
* included
APPEND VALUE #( counter = '0004' doctype = 'AL' keyval = '0000002000PROD001' status = ' '
  created = '20260601120000' condtype = 'ZCT1' tabno = '670' ) TO lt_cond.
* excluded, customer not in range
APPEND VALUE #( counter = '0005' doctype = 'AL' keyval = '0000003000PROD001' status = ' '
  created = '20260601120000' condtype = 'ZCT1' tabno = '670' ) TO lt_cond.
* excluded, doctype
APPEND VALUE #( counter = '0006' doctype = 'XX' keyval = '0000001000PROD003' status = ' '
  created = '20260601120000' condtype = 'ZCT1' tabno = '670' ) TO lt_cond.
* excluded, status not initial
APPEND VALUE #( counter = '0007' doctype = 'AL' keyval = '0000001000PROD004' status = 'X'
  created = '20260601120000' condtype = 'ZCT1' tabno = '670' ) TO lt_cond.
* excluded, created before the interval
APPEND VALUE #( counter = '0008' doctype = 'AL' keyval = '0000001000PROD005' status = ' '
  created = '20251231235959' condtype = 'ZCT1' tabno = '670' ) TO lt_cond.
* excluded, condtype
APPEND VALUE #( counter = '0009' doctype = 'AL' keyval = '0000001000PROD006' status = ' '
  created = '20260601120000' condtype = 'ZCT2' tabno = '670' ) TO lt_cond.
* excluded, tabno
APPEND VALUE #( counter = '0010' doctype = 'AL' keyval = '0000001000PROD007' status = ' '
  created = '20260601120000' condtype = 'ZCT1' tabno = '671' ) TO lt_cond.
INSERT zsel_cond FROM TABLE lt_cond.

APPEND VALUE #( sign = 'I' option = 'EQ' low = '0000001000' ) TO lr_cust.
APPEND VALUE #( sign = 'I' option = 'EQ' low = '0000002000' ) TO lr_cust.

${select}

SORT lt_result BY cust prod.
WRITE / lines( lt_result ).
LOOP AT lt_result INTO DATA(row).
  WRITE / |{ row-cust } { row-prod }|.
ENDLOOP.
ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
      return [
        {filename: "zfoobar.prog.abap", contents: code},
        {filename: "zsel_cond.tabl.xml", contents: tabl_zsel_cond},
      ];
    };

    it("full statement", async () => {
      const select = `
SELECT DISTINCT substring( keyval, 1, 10 ) AS cust,
                substring( keyval, 11, 7 ) AS prod FROM zsel_cond
    WHERE doctype   = @lcl_const=>c_doctype
      AND status    = @space
      AND created BETWEEN @lv_created_from AND @lv_created_to
      AND condtype  = 'ZCT1'
      AND tabno     = '670'
      AND substring( keyval, 1, 10 ) IN @lr_cust
    INTO TABLE @lt_result.`;
      await runAllDatabases(abap, files(select), () => {
        expect(abap.console.get().trimStart()).to.equal(`3
0000001000 PROD001
0000001000 PROD002
0000002000 PROD001`);
      });
    });

    it("DISTINCT substring field list", async () => {
      const select = `
SELECT DISTINCT substring( keyval, 1, 10 ) AS cust,
                substring( keyval, 11, 7 ) AS prod FROM zsel_cond
    WHERE counter <= '0002'
    INTO TABLE @lt_result.`;
      await runAllDatabases(abap, files(select), () => {
        expect(abap.console.get().trimStart()).to.equal(`1
0000001000 PROD001`);
      });
    });

    it("substring IN range", async () => {
      const select = `
SELECT substring( keyval, 1, 10 ) AS cust,
       substring( keyval, 11, 7 ) AS prod FROM zsel_cond
    WHERE substring( keyval, 1, 10 ) IN @lr_cust
      AND counter >= '0003'
      AND counter <= '0005'
    INTO TABLE @lt_result.`;
      await runAllDatabases(abap, files(select), () => {
        expect(abap.console.get().trimStart()).to.equal(`2
0000001000 PROD002
0000002000 PROD001`);
      });
    });

    it("BETWEEN host variables and class constant", async () => {
      const select = `
SELECT substring( keyval, 1, 10 ) AS cust,
       substring( keyval, 11, 7 ) AS prod FROM zsel_cond
    WHERE doctype = @lcl_const=>c_doctype
      AND created BETWEEN @lv_created_from AND @lv_created_to
      AND keyval LIKE '0000001000%'
    INTO TABLE @lt_result.`;
      await runAllDatabases(abap, files(select), () => {
        expect(abap.console.get().trimStart()).to.equal(`6
0000001000 PROD001
0000001000 PROD001
0000001000 PROD002
0000001000 PROD004
0000001000 PROD006
0000001000 PROD007`);
      });
    });
  });

  it("external view, VIEWCLASS X, is created as an empty table", async () => {
    const code = `
    SELECT COUNT(*) FROM zvext_prio.
    WRITE sy-dbcnt.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zvext_prio.view.xml", contents: zvExtPrio}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get()).to.equal("0");
    });
  });

  it("external view, VIEWCLASS X, typed from EXVDATATYPE, INSERT and SELECT", async () => {
    const code = `
FORM run.
  DATA row TYPE zvext_prio.
  row-item = 'ITEM0001'.
  row-ean = '4006381333931'.
  row-flag_a = 'X'.
  row-check = 'OK'.
  row-test = 42.
  row-unit = 'PC'.
  INSERT zvext_prio FROM row.
  row-item = 'ITEM0002'.
  row-check = 'KO'.
  row-test = 7.
  INSERT zvext_prio FROM row.

  SELECT * FROM zvext_prio WHERE check = 'OK' INTO TABLE @DATA(tab).
  WRITE / lines( tab ).
  LOOP AT tab INTO DATA(found).
    WRITE / |{ found-item } { found-ean } { found-flag_a } { found-check } { found-test } { found-unit }|.
  ENDLOOP.
ENDFORM.

START-OF-SELECTION.
  PERFORM run.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zvext_prio.view.xml", contents: zvExtPrio}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimStart()).to.equal("1\nITEM0001 4006381333931 X OK 42 PC");
    });
  });

  it("SELECT WHERE NUMC field = integer literal with leading zeros, strict mode", async () => {
    const tabl_zstep = tablXml("ZSTEP_TAB", [
      {name: "MANDT", key: true, type: "CHAR", leng: 3},
      {name: "ID", key: true, type: "CHAR", leng: 10},
      {name: "STEP", key: true, type: "NUMC", leng: 3},
    ]);
    const code = `
CLASS lcl_run DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS run IMPORTING iv_id TYPE zstep_tab-id.
ENDCLASS.

CLASS lcl_run IMPLEMENTATION.
  METHOD run.
    DATA ls_row TYPE zstep_tab.
    SELECT * FROM zstep_tab INTO TABLE @DATA(lt_rows)
      WHERE id = @iv_id
        AND step = 000.
    WRITE / lines( lt_rows ).
    LOOP AT lt_rows INTO ls_row.
      WRITE / ls_row-step.
    ENDLOOP.
    SELECT * FROM zstep_tab INTO TABLE @lt_rows
      WHERE id = @iv_id
        AND step = 007.
    LOOP AT lt_rows INTO ls_row.
      WRITE / ls_row-step.
    ENDLOOP.
* octal 010 would be 8
    SELECT * FROM zstep_tab INTO TABLE @lt_rows
      WHERE id = @iv_id
        AND step = 010.
    LOOP AT lt_rows INTO ls_row.
      WRITE / ls_row-step.
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA ls_row TYPE zstep_tab.
  ls_row-id = 'A'.
  ls_row-step = '000'.
  INSERT zstep_tab FROM ls_row.
  ls_row-step = '007'.
  INSERT zstep_tab FROM ls_row.
  ls_row-step = '008'.
  INSERT zstep_tab FROM ls_row.
  ls_row-step = '010'.
  INSERT zstep_tab FROM ls_row.
  ls_row-id = 'B'.
  ls_row-step = '000'.
  INSERT zstep_tab FROM ls_row.
  lcl_run=>run( 'A' ).`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "zstep_tab.tabl.xml", contents: tabl_zstep}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimStart()).to.equal("1\n000\n007\n010");
    }, {strict: true});
  });

  it("UPDATE SET, the value is another column of the row", async () => {
    const code = `
    DATA ls_t100 TYPE t100.
    ls_t100-sprsl = 'E'.
    ls_t100-arbgb = 'HELLO'.
    ls_t100-msgnr = '001'.
    ls_t100-text = 'old'.
    INSERT t100 FROM ls_t100.
    UPDATE t100 SET text = arbgb WHERE msgnr = '001'.
    SELECT SINGLE * FROM t100 INTO ls_t100 WHERE msgnr = '001'.
    WRITE ls_t100-text.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("HELLO");
    }, {postgres: false, snowflake: false, hana: false});
  });

  it("MODIFY and DELETE of a database table in the short forms, from the TABLES work area and FROM", async () => {
    const code = `
    TABLES t100.
    DATA ls_t100 TYPE t100.
    DATA lv_count TYPE i.
    t100-sprsl = 'E'.
    t100-arbgb = 'HELLO'.
    t100-msgnr = '001'.
    t100-text = 'first'.
    MODIFY t100.
    WRITE / sy-subrc.
    ls_t100 = t100.
    ls_t100-msgnr = '002'.
    MODIFY t100 FROM ls_t100.
    WRITE / sy-subrc.
    SELECT COUNT(*) FROM t100 INTO lv_count.
    WRITE / lv_count.
    DELETE t100.
    WRITE / sy-subrc.
    DELETE t100 FROM ls_t100.
    WRITE / sy-subrc.
    SELECT COUNT(*) FROM t100 INTO lv_count.
    WRITE / lv_count.
    DELETE t100.
    WRITE / sy-subrc.`;
    const files = [
      {filename: "zfoobar.prog.abap", contents: code},
      {filename: "t100.tabl.xml", contents: tabl_t100xml}];
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("0\n0\n2\n0\n0\n0\n4");
    }, {postgres: false, snowflake: false, hana: false});
  });

});

// DBTABLOG as in open-abap-core, LOGDATA is LRAW 16000
const tabl_dbtablog = `<?xml version="1.0" encoding="utf-8"?>
<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">
 <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
  <asx:values>
   <DD02V>
    <TABNAME>DBTABLOG</TABNAME>
    <DDLANGUAGE>E</DDLANGUAGE>
    <TABCLASS>TRANSP</TABCLASS>
    <CONTFLAG>L</CONTFLAG>
   </DD02V>
   <DD03P_TABLE>${[
    ["LOGDATE", true, "DATS", 8],
    ["LOGTIME", true, "TIMS", 6],
    ["LOGID", true, "CHAR", 18],
    ["TABNAME", false, "CHAR", 30],
    ["LOGKEY", false, "CHAR", 250],
    ["HOSTNAME", false, "CHAR", 20],
    ["USERNAME", false, "CHAR", 12],
    ["TCODE", false, "CHAR", 20],
    ["PROGNAME", false, "CHAR", 40],
    ["OPTYPE", false, "CHAR", 1],
    ["VERSNO", false, "CHAR", 2],
    ["LANGUAGE", false, "LANG", 1],
    ["DATALN", false, "INT2", 5],
    ["LOGDATA", false, "LRAW", 16000]].map(([name, key, datatype, leng]) => `
    <DD03P>
     <FIELDNAME>${name}</FIELDNAME>${key === true ? "\n     <KEYFLAG>X</KEYFLAG>\n     <NOTNULL>X</NOTNULL>" : ""}
     <DATATYPE>${datatype}</DATATYPE>
     <LENG>${String(leng).padStart(6, "0")}</LENG>
    </DD03P>`).join("")}
   </DD03P_TABLE>
  </asx:values>
 </asx:abap>
</abapGit>`;

const tabl_zlogged = tablXml("ZLOGGED", [
  {name: "MANDT", key: true, type: "CHAR", leng: 3},
  {name: "ID", key: true, type: "CHAR", leng: 4},
  {name: "NAME", type: "CHAR", leng: 10},
], {changeLogging: true});

const tabl_znotlogged = tablXml("ZNOTLOGGED", [
  {name: "MANDT", key: true, type: "CHAR", leng: 3},
  {name: "ID", key: true, type: "CHAR", leng: 4},
  {name: "NAME", type: "CHAR", leng: 10},
]);

const changeLogFiles = (code: string, dbtablog = true) => [
  {filename: "zfoobar.prog.abap", contents: `
DATA ls_row TYPE zlogged.
DATA lt_rows TYPE STANDARD TABLE OF zlogged WITH DEFAULT KEY.
DATA lt_log TYPE STANDARD TABLE OF dbtablog WITH DEFAULT KEY.
DATA ls_log TYPE dbtablog.
DATA lv_count TYPE i.
FORM write_log.
  SELECT * FROM dbtablog INTO TABLE lt_log ORDER BY logid.
  LOOP AT lt_log INTO ls_log.
    WRITE / |{ ls_log-optype } { ls_log-tabname } { ls_log-logkey }|.
  ENDLOOP.
ENDFORM.
${code}`},
  {filename: "zlogged.tabl.xml", contents: tabl_zlogged},
  {filename: "znotlogged.tabl.xml", contents: tabl_znotlogged},
  ...(dbtablog ? [{filename: "dbtablog.tabl.xml", contents: tabl_dbtablog}] : [])];

describe("Top level tests, Database, change logging to DBTABLOG", () => {
  let abap: ABAP;

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("INSERT, UPDATE, MODIFY and DELETE from a work area", async () => {
    const code = `
ls_row-mandt = '123'.
ls_row-id = '0001'.
ls_row-name = 'first'.
INSERT zlogged FROM ls_row.
ls_row-name = 'second'.
UPDATE zlogged FROM ls_row.
ls_row-id = '0002'.
MODIFY zlogged FROM ls_row.
ls_row-name = 'third'.
MODIFY zlogged FROM ls_row.
CLEAR ls_row-name.
DELETE zlogged FROM ls_row.
PERFORM write_log.`;
    await runAllDatabases(abap, changeLogFiles(code), () => {
      expect(abap.console.get().trimEnd()).to.equal(
        "I ZLOGGED 1230001\nU ZLOGGED 1230001\nI ZLOGGED 1230002\nU ZLOGGED 1230002\nD ZLOGGED 1230002");
    }, {snowflake: false});
  });

  it("LOGDATA, the row as a unicode character-like structure, and the other fields", async () => {
    const code = `
ls_row-mandt = '123'.
ls_row-id = '0001'.
ls_row-name = 'AB'.
INSERT zlogged FROM ls_row.
SELECT SINGLE * FROM dbtablog INTO ls_log.
WRITE / ls_log-dataln.
WRITE / ls_log-logdata(34).
WRITE / |{ ls_log-username }|.
WRITE / ls_log-language.`;
    // MANDT, ID and NAME, 17 characters in UTF-16LE, 34 bytes, NAME padded with spaces
    const image = Buffer.from("1230001AB        ", "utf16le").toString("hex").toUpperCase();
    await runAllDatabases(abap, changeLogFiles(code), () => {
      expect(abap.console.get().trimEnd()).to.equal("34\n" + image + "\nUSERNAME\nE");
    }, {snowflake: false});
  });

  it("DELETE from a work area with only the key logs the row of the database", async () => {
    const code = `
ls_row-mandt = '123'.
ls_row-id = '0001'.
ls_row-name = 'AB'.
INSERT zlogged FROM ls_row.
CLEAR ls_row-name.
DELETE zlogged FROM ls_row.
SELECT * FROM dbtablog INTO TABLE lt_log WHERE optype = 'D'.
READ TABLE lt_log INDEX 1 INTO ls_log.
WRITE / ls_log-logdata+14(2).`;
    await runAllDatabases(abap, changeLogFiles(code), () => {
      // the first character of the name, "A" in UTF-16LE
      expect(abap.console.get().trimEnd()).to.equal("4100");
    }, {snowflake: false});
  });

  it("UPDATE from a work area logs the row before the update", async () => {
    const code = `
ls_row-mandt = '123'.
ls_row-id = '0001'.
ls_row-name = 'before'.
INSERT zlogged FROM ls_row.
ls_row-name = 'after'.
UPDATE zlogged FROM ls_row.
SELECT SINGLE * FROM dbtablog INTO ls_log WHERE optype = 'U'.
WRITE / ls_log-logdata+14(2).`;
    await runAllDatabases(abap, changeLogFiles(code), () => {
      // table logging stores the before image for U, "b" of "before" in UTF-16LE
      expect(abap.console.get().trimEnd()).to.equal("6200");
    }, {snowflake: false});
  });

  it("FROM TABLE, UPDATE SET WHERE and DELETE WHERE log each row", async () => {
    const code = `
ls_row-mandt = '123'.
ls_row-id = '0001'.
APPEND ls_row TO lt_rows.
ls_row-id = '0002'.
APPEND ls_row TO lt_rows.
ls_row-id = '0003'.
APPEND ls_row TO lt_rows.
INSERT zlogged FROM TABLE lt_rows.
UPDATE zlogged SET name = 'changed' WHERE id <> '0002'.
DELETE FROM zlogged WHERE name = 'changed'.
PERFORM write_log.
SELECT SINGLE * FROM dbtablog INTO ls_log WHERE optype = 'U' AND logkey = '1230003'.
WRITE / ls_log-logdata+14(2).`;
    await runAllDatabases(abap, changeLogFiles(code), () => {
      expect(abap.console.get().trimEnd()).to.equal(
        "I ZLOGGED 1230001\nI ZLOGGED 1230002\nI ZLOGGED 1230003\n" +
        "U ZLOGGED 1230001\nU ZLOGGED 1230003\n" +
        "D ZLOGGED 1230001\nD ZLOGGED 1230003\n" +
        // the row before the update, NAME was initial, a space
        "2000");
    }, {snowflake: false});
  });

  it("sy-subrc and sy-dbcnt are those of the change, failed changes are not logged", async () => {
    const code = `
ls_row-mandt = '123'.
ls_row-id = '0001'.
INSERT zlogged FROM ls_row.
WRITE / |{ sy-subrc } { sy-dbcnt }|.
INSERT zlogged FROM ls_row.
WRITE / |{ sy-subrc } { sy-dbcnt }|.
ls_row-id = '0009'.
UPDATE zlogged FROM ls_row.
WRITE / |{ sy-subrc } { sy-dbcnt }|.
DELETE zlogged FROM ls_row.
WRITE / |{ sy-subrc } { sy-dbcnt }|.
PERFORM write_log.`;
    await runAllDatabases(abap, changeLogFiles(code), () => {
      expect(abap.console.get().trimEnd()).to.equal("0 1\n4 0\n4 0\n4 0\nI ZLOGGED 1230001");
    }, {snowflake: false});
  });

  it("tables without log data changes are not logged", async () => {
    const code = `
DATA ls_other TYPE znotlogged.
ls_other-mandt = '123'.
ls_other-id = '0001'.
INSERT znotlogged FROM ls_other.
UPDATE znotlogged FROM ls_other.
DELETE znotlogged FROM ls_other.
SELECT COUNT(*) FROM dbtablog INTO lv_count.
WRITE / lv_count.`;
    await runAllDatabases(abap, changeLogFiles(code), () => {
      expect(abap.console.get().trimEnd()).to.equal("0");
    }, {snowflake: false});
  });

  it("ROLLBACK WORK also discards the log", async () => {
    const code = `
ls_row-mandt = '123'.
ls_row-id = '0001'.
INSERT zlogged FROM ls_row.
COMMIT WORK.
ls_row-id = '0002'.
INSERT zlogged FROM ls_row.
ROLLBACK WORK.
PERFORM write_log.`;
    await runAllDatabases(abap, changeLogFiles(code), () => {
      expect(abap.console.get().trimEnd()).to.equal("I ZLOGGED 1230001");
    }, {snowflake: false});
  });

  it("without DBTABLOG nothing is logged", async () => {
    const code = `
DATA ls_other TYPE zlogged.
ls_other-mandt = '123'.
ls_other-id = '0001'.
INSERT zlogged FROM ls_other.
WRITE / sy-subrc.
SELECT COUNT(*) FROM zlogged INTO lv_count.
WRITE / lv_count.`;
    const files = changeLogFiles(code, false);
    // the program must not refer to DBTABLOG
    files[0].contents = code.replace("DATA ls_other", "DATA lv_count TYPE i.\nDATA ls_other");
    await runAllDatabases(abap, files, () => {
      expect(abap.console.get().trimEnd()).to.equal("0\n1");
    }, {snowflake: false});
  });

});
