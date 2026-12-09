import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string, skipVersionCheck = false) {
  return runFiles(abap, [{filename: "zfoobar_cast.prog.abap", contents}], {skipVersionCheck});
}

describe("Running expressions - CAST", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("basic", async () => {
    const code = `
INTERFACE lif.
ENDINTERFACE.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl.
  DATA int TYPE REF TO lif.
  CREATE OBJECT int TYPE lcl.
  ref = CAST #( int ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("call the method", async () => {
    const code = `
INTERFACE lif.
  METHODS call.
ENDINTERFACE.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD lif~call.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl.
  DATA int TYPE REF TO lif.
  CREATE OBJECT int TYPE lcl.
  ref = CAST #( int ).
  ref->lif~call( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("combined with NEW", async () => {
    const code = `
INTERFACE lif.
  METHODS stats.
ENDINTERFACE.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD lif~stats.
    WRITE / 'yes'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  CAST lif( NEW lcl( ) )->stats( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("yes");
  });

  it("CAST with LET", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA mv TYPE i VALUE 7.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA obj TYPE REF TO object.
  DATA ref TYPE REF TO lcl.
  obj = NEW lcl( ).
  ref = CAST lcl( LET o = obj IN o ).
  WRITE / ref->mv.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("7");
  });

});