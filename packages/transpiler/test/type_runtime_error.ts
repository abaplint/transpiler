import {expect} from "chai";
import {ITranspilerOptions, UnknownTypesEnum} from "../src/types";
import {runSingle} from "./_utils";

const options: ITranspilerOptions = {unknownTypes: UnknownTypesEnum.runtimeError};

describe("Unknown types, errors at runtime", () => {

  it("test 1, ok", async () => {
    const abap = `DATA foo TYPE i.`;

    const expected = `let foo = new abap.types.Integer({qualifiedName: "I"});`;

    expect(await runSingle(abap, options)).to.equal(expected);
  });

  it("test 2, error", async () => {
    const abap = `DATA foo TYPE REF TO zcl_bar.`;

    const expected = `let foo = (() => { throw new Error("Void type: ZCL_BAR") })();`;

    expect(await runSingle(abap, options)).to.equal(expected);
  });

  it("test 3, CREATE OBJECT", async () => {
    const abap = `DATA foo TYPE REF TO object.
    CREATE OBJECT foo TYPE zcl_abapgit_gui.`;

    const expected = `let foo = new abap.types.ABAPObject({qualifiedName: undefined, RTTIName: undefined});
foo.set(await (new abap.Classes['ZCL_ABAPGIT_GUI']()).constructor_());`;

    expect(await runSingle(abap, options)).to.equal(expected);
  });

  it("test 4, CREATE OBJECT something", async () => {
    const abap = `DATA foo TYPE REF TO something.
    CREATE OBJECT foo.`;

    const expected = `let foo = (() => { throw new Error("Void type: SOMETHING") })();
foo.set(await (new abap.Classes['RUNTIME_ERROR']()).constructor_());`;

    expect(await runSingle(abap, options)).to.equal(expected);
  });

  it("keeps nested unknowns inline with shared factories enabled", async () => {
    const abap = `TYPES: BEGIN OF ty_bad,
  missing TYPE REF TO zcl_missing,
END OF ty_bad.
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-DATA bad TYPE ty_bad.
ENDCLASS.
DATA first TYPE ty_bad.
DATA second TYPE ty_bad.`;
    const output = await runSingle(abap, options);
    expect(output).not.to.include("function $t_");
    expect(output).to.include(`static ATTRIBUTES = {"BAD": {"type": () => {return new abap.types.Structure({`);
    expect(output).to.include('throw new Error("Void type: ZCL_MISSING")');
  });

  it("REF # for a parameter of a void class", async () => {
    const abap = `DATA foo TYPE i.
zcl_bar=>run( data = REF #( foo ) ).`;

    const expected = `let foo = new abap.types.Integer({qualifiedName: "I"});
await abap.Classes['ZCL_BAR'].run({data: abap.statements.getReference((() => { throw new Error("Void type: zcl_bar") })(), foo)});`;

    expect(await runSingle(abap, options)).to.equal(expected);
  });

  it("SET HANDLER, method of a void class", async () => {
    const abap = `DATA foo TYPE REF TO zcl_bar.
SET HANDLER foo->on_event FOR ALL INSTANCES.`;

    const expected = `let foo = (() => { throw new Error("Void type: ZCL_BAR") })();
throw new Error("SET HANDLER, on_event not found");`;

    expect(await runSingle(abap, options)).to.equal(expected);
  });

  it("SET HANDLER, handler FOR EVENT of a void class", async () => {
    const abap = `CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS on_double_click FOR EVENT double_click OF cl_gui_alv_grid.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD on_double_click.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA foo TYPE REF TO lcl.
  CREATE OBJECT foo.
  SET HANDLER foo->on_double_click FOR ALL INSTANCES.`;
    const output = await runSingle(abap, options);
    expect(output).to.include(`throw new Error("Void type: CL_GUI_ALV_GRID");`);
  });

  it("missing method implementation is not a compile error", async () => {
    const abap = `INTERFACE lif.
  METHODS foo.
ENDINTERFACE.
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif.
    METHODS bar.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.`;
    const output = await runSingle(abap, options);
    expect(output).to.include("class lcl");
    expect(output).not.to.include("lif$foo");
  });

});
