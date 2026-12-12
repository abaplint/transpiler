/* eslint-disable max-len */
import {expect} from "chai";
import {runSingle} from "./_utils";

// the ATTRIBUTES metadata of the class or interface with the given name, as an object
async function attributesOf(abap: string, name: string): Promise<any> {
  const js = await runSingle(abap);
  const start = js!.indexOf(`class ${name} `);
  expect(start).to.be.greaterThan(-1);
  const from = js!.indexOf("static ATTRIBUTES = ", start) + "static ATTRIBUTES = ".length;
  const to = js!.indexOf("};\n", from) + 1;
  // the type factories reference the runtime, they are not needed here
  return new Function("abap", "return " + js!.substring(from, to))({});
}

describe("Attribute metadata", () => {

  it("instance attribute without READ-ONLY", async () => {
    const abap = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA bar TYPE i.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.`;
    const js = await runSingle(abap);
    expect(js).to.include(`static ATTRIBUTES = {"BAR": {"type": () => {return new abap.types.Integer({qualifiedName: "I"});}, "visibility": "U", "is_constant": " ", "is_class": " ", "is_read_only": " "}};`);
  });

  it("instance attribute, READ-ONLY", async () => {
    const abap = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA mv_ro TYPE string READ-ONLY.
    DATA mv_rw TYPE string.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.`;
    const attributes = await attributesOf(abap, "lcl");
    expect(attributes.MV_RO.is_read_only).to.equal("X");
    expect(attributes.MV_RW.is_read_only).to.equal(" ");
  });

  it("static attribute, READ-ONLY", async () => {
    const abap = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-DATA gv_ro TYPE i READ-ONLY.
    CLASS-DATA gv_rw TYPE i.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.`;
    const attributes = await attributesOf(abap, "lcl");
    expect(attributes.GV_RO.is_read_only).to.equal("X");
    expect(attributes.GV_RO.is_class).to.equal("X");
    expect(attributes.GV_RW.is_read_only).to.equal(" ");
  });

  it("chained declaration, only the attribute with READ-ONLY", async () => {
    const abap = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA: first  TYPE i,
          second TYPE i READ-ONLY,
          third  TYPE c LENGTH 10 VALUE 'READ-ONLY'.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.`;
    const attributes = await attributesOf(abap, "lcl");
    expect(attributes.FIRST.is_read_only).to.equal(" ");
    expect(attributes.SECOND.is_read_only).to.equal("X");
    expect(attributes.THIRD.is_read_only).to.equal(" ");
  });

  it("structured attribute, DATA BEGIN OF ... READ-ONLY", async () => {
    const abap = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA BEGIN OF ms_ro READ-ONLY.
    DATA field TYPE i.
    DATA END OF ms_ro.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.`;
    const attributes = await attributesOf(abap, "lcl");
    expect(attributes.MS_RO.is_read_only).to.equal("X");
  });

  it("constant is not flagged READ-ONLY", async () => {
    const abap = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CONSTANTS c_value TYPE i VALUE 2.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.`;
    const attributes = await attributesOf(abap, "lcl");
    expect(attributes.C_VALUE.is_constant).to.equal("X");
    expect(attributes.C_VALUE.is_read_only).to.equal(" ");
  });

  it("protected and private attributes, READ-ONLY", async () => {
    const abap = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
  PROTECTED SECTION.
    DATA mv_prot TYPE i READ-ONLY.
  PRIVATE SECTION.
    DATA mv_priv TYPE i.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.`;
    const attributes = await attributesOf(abap, "lcl");
    expect(attributes.MV_PROT.is_read_only).to.equal("X");
    expect(attributes.MV_PRIV.is_read_only).to.equal(" ");
  });

  it("interface attribute, READ-ONLY, in the interface and in the implementing class", async () => {
    const abap = `
INTERFACE lif.
  DATA mv_ro TYPE i READ-ONLY.
  DATA mv_rw TYPE i.
ENDINTERFACE.
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.`;
    const intf = await attributesOf(abap, "lif");
    expect(intf.MV_RO.is_read_only).to.equal("X");
    expect(intf.MV_RW.is_read_only).to.equal(" ");
    const clas = await attributesOf(abap, "lcl");
    expect(clas["LIF~MV_RO"].is_read_only).to.equal("X");
    expect(clas["LIF~MV_RW"].is_read_only).to.equal(" ");
  });

});
