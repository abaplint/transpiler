import {expect} from "chai";
import {ABAP} from "../src";

describe("Type description", () => {
  const abap = new ABAP();
  const t: any = abap.types;

  const described: {[name: string]: () => any} = {
    Character: () => new t.Character(10, {description: "text"}),
    Date: () => new t.Date({description: "text"}),
    Time: () => new t.Time({description: "text"}),
    Float: () => new t.Float({description: "text"}),
    Hex: () => new t.Hex({length: 2, description: "text"}),
    HexUInt8: () => new t.HexUInt8({length: 2, description: "text"}),
    Integer: () => new t.Integer({description: "text"}),
    Integer8: () => new t.Integer8({description: "text"}),
    Numc: () => new t.Numc({length: 4, description: "text"}),
    Packed: () => new t.Packed({length: 8, decimals: 2, description: "text"}),
    String: () => new t.String({description: "text"}),
    UTCLong: () => new t.UTCLong({description: "text"}),
    XString: () => new t.XString({description: "text"}),
  };

  for (const name of Object.keys(described)) {
    it(name + ", the description option is read back, also from a clone", () => {
      const value = described[name]();
      expect(value.getDescription()).to.equal("text");
      expect(value.clone().getDescription()).to.equal("text");
    });
  }

  it("no description by default", () => {
    expect(new t.Packed({length: 8, decimals: 2}).getDescription()).to.equal(undefined);
    expect(new t.Character(10).getDescription()).to.equal(undefined);
    expect(new t.Integer().getDescription()).to.equal(undefined);
  });
});
