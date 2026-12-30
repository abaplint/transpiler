import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  const js = await runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
  const f = new AsyncFunction("abap", js);
  await f(abap);
  return abap.console.get();
}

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

// expectations measured on a 7.5x system: the report ran as a background job
// step, so no selection screen was shown and only the defaults applied
describe("Running statements - PARAMETERS and SELECT-OPTIONS", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("PARAMETERS, initial without DEFAULT", async () => {
    const code = `
    PARAMETERS p_plain.
    PARAMETERS p_num TYPE i.
    WRITE |<{ p_plain }>{ p_num }|.`;
    expect(await run(code)).to.equal("<>0");
  });

  it("PARAMETERS, DEFAULT constant and field", async () => {
    const code = `
    PARAMETERS p_num TYPE i DEFAULT 5.
    PARAMETERS p_dat TYPE d DEFAULT sy-datum.
    WRITE |{ p_num } { boolc( p_dat = sy-datum AND p_dat IS NOT INITIAL ) }|.`;
    expect(await run(code)).to.equal("5 X");
  });

  it("PARAMETERS, a character DEFAULT is cut to length and upper-cased", async () => {
    const code = `
    PARAMETERS p_txt(4) DEFAULT 'abcdef'.
    PARAMETERS p_str TYPE string DEFAULT 'mixed Case'.
    WRITE |<{ p_txt }><{ p_str }>|.`;
    expect(await run(code)).to.equal("<ABCD><MIXED CASE>");
  });

  it("PARAMETERS, LOWER CASE keeps the case", async () => {
    const code = `
    PARAMETERS p_low(4) LOWER CASE DEFAULT 'abcdef'.
    WRITE |<{ p_low }>|.`;
    expect(await run(code)).to.equal("<abcd>");
  });

  it("PARAMETERS, checkboxes", async () => {
    const code = `
    PARAMETERS p_cb AS CHECKBOX.
    PARAMETERS p_cd AS CHECKBOX DEFAULT 'X'.
    WRITE |<{ p_cb }><{ p_cd }>|.`;
    expect(await run(code)).to.equal("<><X>");
  });

  it("PARAMETERS, a radio button group starts on its first button unless one has DEFAULT 'X'", async () => {
    const code = `
    PARAMETERS p_r1 RADIOBUTTON GROUP g1.
    PARAMETERS p_r2 RADIOBUTTON GROUP g1.
    PARAMETERS p_q1 RADIOBUTTON GROUP g2.
    PARAMETERS p_q2 RADIOBUTTON GROUP g2 DEFAULT 'X'.
    WRITE |{ p_r1 }-{ p_r2 }-{ p_q1 }-{ p_q2 }|.`;
    expect(await run(code)).to.equal("X---X");
  });

  it("SELECT-OPTIONS, empty without DEFAULT", async () => {
    const code = `
    DATA gi TYPE i.
    SELECT-OPTIONS s_d FOR gi.
    WRITE |{ lines( s_d[] ) } <{ s_d-sign }{ s_d-option }{ s_d-low }>|.`;
    expect(await run(code)).to.equal("0 <0>");
  });

  it("SELECT-OPTIONS, DEFAULT is I EQ, in the table and in the header line", async () => {
    const code = `
    DATA gv TYPE c LENGTH 10.
    SELECT-OPTIONS s_a FOR gv DEFAULT 'A1'.
    DATA ls LIKE LINE OF s_a.
    READ TABLE s_a INDEX 1 INTO ls.
    WRITE |{ lines( s_a[] ) } { ls-sign }{ ls-option }{ ls-low } { s_a-sign }{ s_a-option }{ s_a-low }|.`;
    expect(await run(code)).to.equal("1 IEQA1 IEQA1");
  });

  it("SELECT-OPTIONS, DEFAULT with TO is I BT", async () => {
    const code = `
    DATA gv TYPE c LENGTH 10.
    SELECT-OPTIONS s_b FOR gv DEFAULT 'B1' TO 'B9'.
    WRITE |{ lines( s_b[] ) } { s_b-sign }{ s_b-option }{ s_b-low }-{ s_b-high }|.`;
    expect(await run(code)).to.equal("1 IBTB1-B9");
  });

  it("SELECT-OPTIONS, OPTION and SIGN", async () => {
    const code = `
    DATA gv TYPE c LENGTH 10.
    SELECT-OPTIONS s_c FOR gv DEFAULT 'C*' OPTION CP SIGN E.
    WRITE |{ s_c-sign }{ s_c-option }{ s_c-low }|.`;
    expect(await run(code)).to.equal("ECPC*");
  });

  it("SELECT-OPTIONS, the LOW of a default is upper-cased unless LOWER CASE", async () => {
    const code = `
    DATA gv TYPE c LENGTH 10.
    SELECT-OPTIONS s_l FOR gv DEFAULT 'ab'.
    SELECT-OPTIONS s_m FOR gv DEFAULT 'ab' LOWER CASE.
    WRITE |{ s_l-low } { s_m-low }|.`;
    expect(await run(code)).to.equal("AB ab");
  });

  it("SELECT-OPTIONS, an integer default and IN", async () => {
    const code = `
    DATA gi TYPE i.
    SELECT-OPTIONS s_e FOR gi DEFAULT 3 NO INTERVALS NO-EXTENSION.
    WRITE |{ s_e-option }{ s_e-low } { boolc( 3 IN s_e ) }{ boolc( 4 IN s_e ) }|.`;
    expect(await run(code)).to.equal("EQ3 X ");
  });

  it("PARAMETERS, an operand named like a keyword is an operand", async () => {
    const code = `
    CONSTANTS sign TYPE c LENGTH 1 VALUE 'E'.
    CONSTANTS to TYPE c LENGTH 2 VALUE 'Z9'.
    DATA gv TYPE c LENGTH 10.
    SELECT-OPTIONS s_s FOR gv DEFAULT sign.
    SELECT-OPTIONS s_t FOR gv DEFAULT 'A1' TO to.
    PARAMETERS p_s(1) DEFAULT sign.
    WRITE |{ s_s-sign }{ s_s-option }{ s_s-low } { s_t-option }{ s_t-low }-{ s_t-high } { p_s }|.`;
    expect(await run(code)).to.equal("IEQE BTA1-Z9 E");
  });

  it("PARAMETERS, a number into a character parameter, and LOWER CASE inside a literal", async () => {
    const code = `
    PARAMETERS p_c(3) DEFAULT 1.
    PARAMETERS p_l(12) DEFAULT 'a lower case'.
    WRITE |<{ p_c }><{ p_l }>|.`;
    expect(await run(code)).to.equal("< 1><A LOWER CASE>");
  });

  it("PARAMETERS with LENGTH or DECIMALS is not supported yet", async () => {
    const code = `
    PARAMETERS p_c TYPE c LENGTH 3 DEFAULT 'abc'.
    WRITE p_c.`;
    let message = "";
    try {
      await run(code);
    } catch (e: any) {
      message = e.message;
    }
    expect(message).to.contain("not supported");
  });

  // the short form, "s_carr" is "gv_carr IN s_carr"
  const CARR = `
    DATA gv_carr TYPE c LENGTH 3.
    SELECT-OPTIONS s_carr FOR gv_carr DEFAULT 'LH'.`;

  it("SELECT-OPTIONS as a condition, matching and non-matching value", async () => {
    const code = CARR + `
    gv_carr = 'LH'.
    IF s_carr.
      WRITE / 'match'.
    ENDIF.
    gv_carr = 'AA'.
    IF s_carr.
      WRITE / 'wrong'.
    ELSE.
      WRITE / 'no match'.
    ENDIF.`;
    expect(await run(code)).to.equal("match\nno match");
  });

  it("SELECT-OPTIONS as a condition, NOT", async () => {
    const code = CARR + `
    gv_carr = 'LH'.
    IF NOT s_carr.
      WRITE / 'wrong'.
    ENDIF.
    gv_carr = 'AA'.
    IF NOT s_carr.
      WRITE / 'not'.
    ENDIF.`;
    expect(await run(code)).to.equal("not");
  });

  it("SELECT-OPTIONS as a condition, everything matches an empty selection table", async () => {
    const code = `
    DATA gv_carr TYPE c LENGTH 3.
    SELECT-OPTIONS s_carr FOR gv_carr.
    gv_carr = 'AA'.
    IF s_carr.
      WRITE / 'match'.
    ENDIF.
    IF NOT s_carr.
      WRITE / 'wrong'.
    ENDIF.`;
    expect(await run(code)).to.equal("match");
  });

  it("SELECT-OPTIONS as a condition, CHECK in a LOOP continues with the next row", async () => {
    const code = CARR + `
    DATA gt_carr LIKE STANDARD TABLE OF gv_carr WITH DEFAULT KEY.
    APPEND 'AA' TO gt_carr.
    APPEND 'LH' TO gt_carr.
    APPEND 'UA' TO gt_carr.
    LOOP AT gt_carr INTO gv_carr.
      CHECK s_carr.
      WRITE / |{ gv_carr }|.
    ENDLOOP.
    WRITE / 'end'.`;
    expect(await run(code)).to.equal("LH\nend");
  });

  it("SELECT-OPTIONS as a condition, CHECK in a FORM leaves the FORM", async () => {
    const code = CARR + `
    START-OF-SELECTION.
      gv_carr = 'AA'.
      PERFORM show.
      gv_carr = 'LH'.
      PERFORM show.
      WRITE / 'end'.
    FORM show.
      CHECK s_carr.
      WRITE / |{ gv_carr }|.
    ENDFORM.`;
    expect(await run(code)).to.equal("LH\nend");
  });

  it("SELECT-OPTIONS as a condition, FOR a structure component", async () => {
    const code = `
    DATA: BEGIN OF gs_flight,
            carrid TYPE c LENGTH 3,
          END OF gs_flight.
    SELECT-OPTIONS s_carr FOR gs_flight-carrid DEFAULT 'LH'.
    gs_flight-carrid = 'LH'.
    WRITE / boolc( s_carr ).
    IF s_carr.
      WRITE / 'match'.
    ENDIF.
    gs_flight-carrid = 'AA'.
    IF NOT s_carr.
      WRITE / 'no match'.
    ENDIF.`;
    expect(await run(code)).to.equal("X\nmatch\nno match");
  });

  it("SELECT-OPTIONS as a condition, two combined with AND", async () => {
    const code = CARR + `
    DATA gv_conn TYPE n LENGTH 4.
    SELECT-OPTIONS s_conn FOR gv_conn DEFAULT '0400'.
    gv_carr = 'LH'.
    gv_conn = '0400'.
    IF s_carr AND s_conn.
      WRITE / 'both'.
    ENDIF.
    gv_conn = '0401'.
    IF s_carr AND s_conn.
      WRITE / 'wrong'.
    ENDIF.
    gv_carr = 'AA'.
    gv_conn = '0400'.
    IF s_carr AND s_conn.
      WRITE / 'wrong'.
    ENDIF.`;
    expect(await run(code)).to.equal("both");
  });

  it("SELECT-OPTIONS as a condition, names that are javascript keywords", async () => {
    const code = `
    DATA class TYPE c LENGTH 3.
    SELECT-OPTIONS new FOR class DEFAULT 'LH'.
    class = 'AA'.
    IF NOT new.
      WRITE / 'no match'.
    ENDIF.`;
    expect(await run(code)).to.equal("no match");
  });

  it("SELECT-OPTIONS in an include, conditions in the main program and in a FORM of another include", async () => {
    const js = await runFiles(abap, [
      {filename: "zfoobar.prog.abap", contents: `REPORT zfoobar.
INCLUDE zfoobar_top.
START-OF-SELECTION.
  gs_flight-carrid = 'AA'.
  IF NOT s_carr.
    WRITE / 'main'.
  ENDIF.
  PERFORM show.
  gs_flight-carrid = 'LH'.
  PERFORM show.
INCLUDE zfoobar_f01.`},
      {filename: "zfoobar.prog.xml", contents: progXml("zfoobar", "1")},
      {filename: "zfoobar_top.prog.abap", contents: `DATA: BEGIN OF gs_flight,
        carrid TYPE c LENGTH 3,
      END OF gs_flight.
SELECT-OPTIONS s_carr FOR gs_flight-carrid DEFAULT 'LH'.`},
      {filename: "zfoobar_top.prog.xml", contents: progXml("zfoobar_top", "I")},
      {filename: "zfoobar_f01.prog.abap", contents: `FORM show.
  CHECK s_carr.
  WRITE / |{ gs_flight-carrid }|.
ENDFORM.`},
      {filename: "zfoobar_f01.prog.xml", contents: progXml("zfoobar_f01", "I")},
    ]);
    await new AsyncFunction("abap", js)(abap);
    expect(abap.console.get()).to.equal("main\nLH");
  });

  it("SELECT-OPTIONS as a condition, FOR field hidden by a local variable, fails instead of using the local", async () => {
    const code = CARR + `
    START-OF-SELECTION.
      PERFORM show.
    FORM show.
      DATA gv_carr TYPE c LENGTH 3.
      WRITE / 'before'.
      CHECK s_carr.
      WRITE / 'wrong'.
    ENDFORM.`;
    let message = "";
    try {
      await run(code);
    } catch (e: any) {
      message = e.message;
    }
    expect(message).to.equal(`Condition "s_carr", not supported, transpiler`);
    expect(abap.console.get()).to.equal("before");
  });

});
