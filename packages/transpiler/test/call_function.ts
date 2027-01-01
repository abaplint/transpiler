import {expect} from "chai";
import {runSingle} from "./_utils";

describe("Transpile CALL FUNCTION", () => {
  const name = "'BAR'";
  const call = `abap.FunctionModules[${name}]`;
  const illegalFunc = "abap.Classes['CX_SY_DYN_CALL_ILLEGAL_FUNC'.trimEnd()]";
  const extra = `{"INTERNAL_FILENAME": "zfoobar.prog.abap","INTERNAL_LINE": 1}`;
  // eslint-disable-next-line max-len
  const guard = `if (${call} === undefined) { if (${illegalFunc} === undefined) { throw "CX_SY_DYN_CALL_ILLEGAL_FUNC not found"; } else { if (${illegalFunc}.INTERNAL_CCTOR_DONE === false) await abap.classConstructor(${illegalFunc}); throw Object.assign(await new ${illegalFunc}().constructor_({function: new abap.types.String().set(${name})}), {EXTRA_CX: ${extra}});} }\n`;

  const tests = [
    {abap: "CALL FUNCTION 'BAR' IN UPDATE TASK.",
      js: guard + "await abap.statements.callFunction({name:'BAR',extra:" + extra + ",updateTask:true});"},
    {abap: "CALL FUNCTION 'BAR' IN UPDATE TASK EXPORTING foo = boo TABLES tab = itab.",
      js: guard + "await abap.statements.callFunction({name:'BAR',extra:" + extra + ",updateTask:true,exporting: {foo: boo}, tables: {tab: itab}});"},
    {abap: "call function 'BAR' in\nupdate task exporting foo = boo.",
      js: guard + "await abap.statements.callFunction({name:'BAR',extra:" + extra + ",updateTask:true,exporting: {foo: boo}});"},
    {abap: "CALL FUNCTION 'BAR' EXPORTING foo = boo.",
      js: guard + `await ${call}({exporting: {foo: boo}});`},
    {abap: "CALL FUNCTION 'BAR' EXPORTING update = task.",
      js: guard + `await ${call}({exporting: {update: task}});`},
    {abap: "CALL FUNCTION 'BAR' IMPORTING foo = boo TABLES TAB = itab CHANGING moo = loo.",
      js: guard + `await ${call}({importing: {foo: boo}, tables: {tab: itab}, changing: {moo: loo}});`},
    {abap: "CALL FUNCTION 'BAR' EXPORTING foo-bar = boo TABLES tab-bar = itab.",
      js: guard + `await ${call}({exporting: {"foo-bar": boo}, tables: {"tab-bar": itab}});`},
    {abap: "CALL FUNCTION 'BAR' DESTINATION 'MOO' EXPORTING foo = boo.",
      js: "await abap.statements.callFunction({name:'BAR',extra:" + extra + ",destination:'MOO',exporting: {foo: boo}});"},
    {abap: "CALL FUNCTION 'BAR' STARTING NEW TASK 'foo' CALLING return_info ON END OF TASK EXPORTING foo = boo.",
      js: "abap.statements.callFunction({name:'BAR',extra:" + extra + ",calling:this.return_info,exporting: {foo: boo}});"},
    {abap: "CALL FUNCTION 'BAR' STARTING NEW TASK 'foo' EXPORTING foo = boo.",
      js: guard + `await ${call}({exporting: {foo: boo}});`},
  ];

  for (const test of tests) {
    it(test.abap, async () => {
      expect(await runSingle(test.abap, {ignoreSyntaxCheck: true})).to.equal(test.js);
    });
  }

  it("keeps the plain call's EXCEPTIONS handling", async () => {
    const plain = await runSingle("CALL FUNCTION 'BAR' EXCEPTIONS error = 1 OTHERS = 2.", {ignoreSyntaxCheck: true});
    const update = await runSingle("CALL FUNCTION 'BAR' IN UPDATE TASK EXCEPTIONS error = 1 OTHERS = 2.",
      {ignoreSyntaxCheck: true});
    expect(update).to.equal(plain?.replace(`await ${call}({});`, "await abap.statements.callFunction({name:'BAR',extra:" + extra + ",updateTask:true,});"));
  });
});
