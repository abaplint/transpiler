import {expect} from "chai";
import * as abaplint from "@abaplint/core";
import {Transpiler} from "../src";
import {IFile, ITranspilerOptions, UnknownTypesEnum} from "../src/types";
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

  describe("super class that is not known", () => {
    const voidSuper: IFile = {filename: "zcl_void_super.clas.abap", contents: `CLASS zcl_void_super DEFINITION PUBLIC INHERITING FROM /iwbep/cl_mgw_push_abs_data CREATE PUBLIC.
  PUBLIC SECTION.
    METHODS hello RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS create RETURNING VALUE(ro) TYPE REF TO zcl_void_super.
ENDCLASS.
CLASS zcl_void_super IMPLEMENTATION.
  METHOD hello.
    rv = 'hello'.
  ENDMETHOD.
  METHOD create.
    CREATE OBJECT ro.
  ENDMETHOD.
ENDCLASS.`};
    const plain: IFile = {filename: "zcl_plain.clas.abap", contents: `CLASS zcl_plain DEFINITION PUBLIC.
  PUBLIC SECTION.
    METHODS run.
ENDCLASS.
CLASS zcl_plain IMPLEMENTATION.
  METHOD run.
  ENDMETHOD.
ENDCLASS.`};

    async function transpile(files: IFile[], opt?: ITranspilerOptions) {
      const reg = new abaplint.Registry().addFiles(files.map(f => new abaplint.MemoryFile(f.filename, f.contents)));
      return new Transpiler(opt).run(reg);
    }

    it("is a compile error without the option", async () => {
      let message = "";
      try {
        await transpile([voidSuper, plain]);
      } catch (e) {
        message = (e as Error).message;
      }
      expect(message).to.include(`Super class "/iwbep/cl_mgw_push_abs_data" not found`);
    });

    it("the class is transpiled, using it fails at runtime", async () => {
      const output = await transpile([voidSuper, plain], options);
      const clas = output.objects.find(o => o.filename === "zcl_void_super.clas.mjs")!.chunk.getCode();
      expect(clas).to.include("class zcl_void_super {");
      expect(clas).to.include("static INTERNAL_NAME = 'ZCL_VOID_SUPER';");
      expect(clas).to.include(`  async constructor_(INPUT) {
    throw new Error("Void type: /IWBEP/CL_MGW_PUSH_ABS_DATA");
  }`);
      expect(clas).to.include(`  static async create() {
    throw new Error("Void type: /IWBEP/CL_MGW_PUSH_ABS_DATA");
  }`);
      expect(clas).to.include("abap.Classes['ZCL_VOID_SUPER'] = zcl_void_super;");
      expect(output.objects.find(o => o.filename === "zcl_plain.clas.mjs")).to.not.equal(undefined);
    });

    it("the super class is not imported", async () => {
      const output = await transpile([voidSuper], {...options, addCommonJS: true});
      const clas = output.objects.find(o => o.filename === "zcl_void_super.clas.mjs")!;
      expect(clas.requires).to.deep.equal([]);
      expect(clas.chunk.getCode()).to.not.include("import");
      expect(clas.chunk.getCode()).to.include("export {zcl_void_super};");
    });

    it("a class inheriting from it is a stand-in too", async () => {
      const sub: IFile = {filename: "zcl_sub.clas.abap", contents: `CLASS zcl_sub DEFINITION PUBLIC INHERITING FROM zcl_void_super.
  PUBLIC SECTION.
    METHODS hello REDEFINITION.
ENDCLASS.
CLASS zcl_sub IMPLEMENTATION.
  METHOD hello.
    rv = super->hello( ).
  ENDMETHOD.
ENDCLASS.`};
      const output = await transpile([voidSuper, sub], options);
      const clas = output.objects.find(o => o.filename === "zcl_sub.clas.mjs")!.chunk.getCode();
      expect(clas).to.include(`throw new Error("Void type: /IWBEP/CL_MGW_PUSH_ABS_DATA");`);
    });

    it("its test classes are not in the unit test script", async () => {
      const testclasses: IFile = {filename: "zcl_void_super.clas.testclasses.abap", contents: `CLASS ltcl_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.
  PRIVATE SECTION.
    METHODS test FOR TESTING.
ENDCLASS.
CLASS ltcl_test IMPLEMENTATION.
  METHOD test.
  ENDMETHOD.
ENDCLASS.`};
      const output = await transpile([voidSuper, testclasses], options);
      expect(output.objects.map(o => o.filename)).to.deep.equal(["zcl_void_super.clas.mjs"]);
      expect(output.unitTestScript).to.not.include("zcl_void_super");
      expect(output.unitTestScriptOpen).to.not.include("zcl_void_super");
    });
  });

});
