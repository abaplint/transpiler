import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src/";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

const cxroot = `
CLASS cx_root DEFINITION PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.`;

const cxconv = `
CLASS cx_sy_conversion_no_number DEFINITION PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_sy_conversion_no_number IMPLEMENTATION.
ENDCLASS.`;

async function run(contents: string) {
  const js = await runFiles(abap, [
    {filename: "zfoobar.prog.abap", contents},
    {filename: "cx_root.clas.abap", contents: cxroot},
    {filename: "cx_sy_conversion_no_number.clas.abap", contents: cxconv}]);
  abap.Classes["CX_ROOT"] = class CxRoot {};
  abap.Classes["CX_SY_CONVERSION_NO_NUMBER"] = class CxSyConversionNoNumber extends abap.Classes["CX_ROOT"] {};
  const f = new AsyncFunction("abap", js);
  await f(abap);
}

async function runtimeError(contents: string): Promise<string | undefined> {
  try {
    await run(contents);
  } catch (e) {
    return (e as Error).message;
  }
  return undefined;
}

// A character-like operand compared with a numeric one is converted to the numeric type, like in
// a move. A text that is no number fails that conversion, and in a comparison the failure is the
// runtime error CONVT_NO_NUMBER, not the catchable CX_SY_CONVERSION_NO_NUMBER of a move
describe("Running operators - comparing a text that is no number with a number", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("generic operands, not caught by CATCH cx_root", async () => {
    const error = await runtimeError(`
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS is_equal
      IMPORTING a             TYPE any
                b             TYPE any
      RETURNING VALUE(result) TYPE abap_bool.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD is_equal.
    TRY.
        IF a = b.
          result = abap_true.
        ENDIF.
      CATCH cx_root.
        WRITE 'caught'.
    ENDTRY.
  ENDMETHOD.
ENDCLASS.

DATA num TYPE i VALUE 100.
lcl=>is_equal( a = \`LH\` b = num ).`);
    expect(abap.console.get()).to.equal("");
    expect(error).to.equal("CONVT_NO_NUMBER");
  });

  const types = ["i", "int8", "p LENGTH 8 DECIMALS 2", "f", "decfloat34"];
  const operators = ["=", "<>", "<", ">", "<=", ">=", "EQ", "NE", "LT", "GT", "LE", "GE"];
  for (const type of types) {
    for (const op of operators) {
      it(`TYPE ${type}, string ${op} number`, async () => {
        const error = await runtimeError(`
DATA num TYPE ${type} VALUE 100.
DATA txt TYPE string VALUE 'LH'.
IF txt ${op} num.
ENDIF.`);
        expect(error).to.equal("CONVT_NO_NUMBER");
      });

      it(`TYPE ${type}, number ${op} c field`, async () => {
        const error = await runtimeError(`
DATA num TYPE ${type} VALUE 100.
DATA txt TYPE c LENGTH 5 VALUE 'LH'.
IF num ${op} txt.
ENDIF.`);
        expect(error).to.equal("CONVT_NO_NUMBER");
      });
    }

    it(`TYPE ${type}, blank and empty text are 0, a number text is converted`, async () => {
      await run(`
DATA num TYPE ${type}.
DATA blank TYPE c LENGTH 5.
DATA empty TYPE string.
DATA hundred TYPE string VALUE '100'.
ASSERT num = blank.
ASSERT NOT empty > num.
ASSERT NOT num < blank.
num = 100.
ASSERT num = hundred.
ASSERT hundred = num.
ASSERT num > blank.
ASSERT empty < num.
ASSERT num <> empty.`);
    });
  }

  it("two character-like operands are compared as text", async () => {
    await run(`
DATA txt TYPE string VALUE 'LH'.
DATA chr TYPE c LENGTH 5 VALUE 'LH'.
ASSERT txt = chr.
ASSERT chr <> 'XY'.
ASSERT txt < 'XY'.`);
  });

  it("the move stays the catchable exception", async () => {
    await run(`
DATA num TYPE i.
DATA txt TYPE string VALUE 'LH'.
TRY.
    num = txt.
  CATCH cx_sy_conversion_no_number.
    WRITE 'caught'.
ENDTRY.`);
    expect(abap.console.get()).to.equal("caught");
  });

});
