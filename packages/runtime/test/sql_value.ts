import {expect} from "chai";
import {sqlEscape} from "../src/sql_escape";
import {toValue} from "../src/statements/insert_database";
import {Character, FieldSymbol, Integer, Integer8, Packed} from "../src/types";

describe("values in SQL statements", () => {
  const packed = (value: string, decimals: number) => new Packed({length: 16, decimals}).set(value);

  for (const [value, decimals, expected] of [
    ["12345678901234567890.12", 2, "12345678901234567890.12"],
    ["-12345678901234567890.10", 2, "-12345678901234567890.1"],
    ["100.00", 2, "100"],
    ["100", 0, "100"],
    ["0.0000001", 7, "0.0000001"],
    ["0", 2, "0"],
  ] as [string, number, string][]) {
    it(`packed ${value}, decimals ${decimals}`, () => {
      expect(sqlEscape(packed(value, decimals))).to.equal(expected);
      expect(toValue(packed(value, decimals))).to.equal(expected);
    });
  }

  it("field symbol pointing to a packed number", () => {
    const fs = new FieldSymbol(new Packed({length: 16, decimals: 2}));
    fs.assign(packed("12345678901234567890.12", 2));
    expect(sqlEscape(fs)).to.equal("12345678901234567890.12");
  });

  it("other data objects, and plain values", () => {
    expect(sqlEscape(new Character(3).set("a'b"))).to.equal("a''b");
    expect(toValue(new Character(3).set("a'b"))).to.equal("'a''b'");
    expect(sqlEscape(new Integer().set(5))).to.equal("5");
    expect(toValue(new Integer().set(5))).to.equal(5);
    expect(sqlEscape(new Integer8().set("9007199254740993"))).to.equal("9007199254740993");
    expect(sqlEscape("a'b")).to.equal("a''b");
    expect(toValue("a'b")).to.equal("'a''b'");
  });
});
