import {ABAP, MemoryConsole} from "../../packages/runtime/src/";
import {AsyncFunction, runFiles} from "../_utils";

async function run(contents: string) {
  const abap = new ABAP({console: new MemoryConsole()});
  const js = await runFiles(abap, [
    {filename: "zfoobar.prog.abap", contents},
    {filename: "cx_root.clas.abap", contents: `CLASS cx_root DEFINITION PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.`},
    {filename: "cx_sy_conversion_no_number.clas.abap", contents: `CLASS cx_sy_conversion_no_number DEFINITION PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_sy_conversion_no_number IMPLEMENTATION.
ENDCLASS.`},
  ]);
  abap.Classes["CX_ROOT"] = class CxRoot {};
  abap.Classes["CX_SY_CONVERSION_NO_NUMBER"] = class CxSyConversionNoNumber extends abap.Classes["CX_ROOT"] {};
  const f = new AsyncFunction("abap", js);
  await f(abap);
}

// Keep the source typed separately so conversion takes place at runtime.
describe("Running Examples - conversions from variables", () => {
  for (const [type, text] of [["i", "abc"], ["int8", "abc"], ["f", "abc"], ["i", "1E3"], ["int8", "1E3"]]) {
    it(`raises CX_SY_CONVERSION_NO_NUMBER for '${text}' in a string assigned to ${type}`, async () => {
      await run(`
DATA lv_text TYPE string VALUE '${text}'.
DATA lv_result TYPE ${type}.
DATA lv_caught TYPE abap_bool.
TRY.
    lv_result = lv_text.
  CATCH cx_sy_conversion_no_number.
    lv_caught = abap_true.
ENDTRY.
ASSERT lv_caught = abap_true.`);
    });
  }

  it("rounds decimal strings half away from zero on assignment to i", async () => {
    await run(`
DATA lv_text TYPE string VALUE '2.5'.
DATA lv_result TYPE i.
lv_result = lv_text.
ASSERT lv_result = 3.
lv_text = '-2.5'.
lv_result = lv_text.
ASSERT lv_result = -3.`);
  });

  it("converts a negative integer to a single byte before DIV", async () => {
    await run(`
DATA minus_one TYPE i VALUE -1.
DATA crc TYPE x LENGTH 1.
crc = minus_one.
crc = crc DIV 2.
ASSERT crc = '7F'.`);
  });

  it("converts a string search key to the numeric text component", async () => {
    await run(`
TYPES: BEGIN OF ty, k TYPE n LENGTH 5, END OF ty.
DATA lt TYPE STANDARD TABLE OF ty WITH DEFAULT KEY.
DATA lt_s TYPE SORTED TABLE OF ty WITH UNIQUE KEY k.
DATA lt_h TYPE HASHED TABLE OF ty WITH UNIQUE KEY k.
DATA ls TYPE ty.
DATA lv_text TYPE string VALUE 'x10'.
ls-k = '00010'.
APPEND ls TO lt.
INSERT ls INTO TABLE lt_s.
INSERT ls INTO TABLE lt_h.
CLEAR ls.
READ TABLE lt INTO ls WITH KEY k = lv_text.
ASSERT sy-subrc = 0.
ASSERT ls-k = '00010'.
READ TABLE lt_s INTO ls WITH KEY k = lv_text.
ASSERT sy-subrc = 0.
READ TABLE lt_s INTO ls WITH TABLE KEY k = lv_text.
ASSERT sy-subrc = 0.
READ TABLE lt_h INTO ls WITH TABLE KEY k = lv_text.
ASSERT sy-subrc = 0.
CLEAR ls.
ls = VALUE #( lt[ k = lv_text ] OPTIONAL ).
ASSERT ls-k = '00010'.`);
  });
});
