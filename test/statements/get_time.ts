import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Running statements - GET TIME", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("GET TIME", async () => {
    const code = `
    GET TIME.
    WRITE / sy-datlo.
    WRITE / sy-datum.
    WRITE / sy-timlo.
    WRITE / sy-uzeit.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.not.equal("");
  });

  it("GET TIME FIELD", async () => {
    const code = `
    DATA bar TYPE t.
    GET TIME FIELD bar.
    ASSERT NOT bar IS INITIAL.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("GET TIME STAMP FIELD", async () => {
    const code = `
    DATA bar TYPE p.
    GET TIME STAMP FIELD bar.
    WRITE |{ bar TIMESTAMP = ISO }|.
    ASSERT NOT bar IS INITIAL.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
//    console.dir(abap.console.get());
  });

  it("GET TIME STAMP FIELD, high resolution", async () => {
    const code = `
  DATA lv TYPE p LENGTH 11 DECIMALS 7.
  GET TIME STAMP FIELD lv.
  WRITE / lv.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
//    console.dir(abap.console.get());
  });

  describe("beginDialogStep", () => {
    const RealDate = Date;
    let fakeNow = 0;

    function setClock(iso: string) {
      fakeNow = RealDate.parse(iso);
    }

    beforeEach(() => {
      class FakeDate extends RealDate {
        public constructor(...args: any[]) {
          if (args.length === 0) {
            super(fakeNow);
          } else {
            // @ts-ignore
            super(...args);
          }
        }
        public static now() {
          return fakeNow;
        }
      }
      // @ts-ignore
      globalThis.Date = FakeDate;
    });

    afterEach(() => {
      globalThis.Date = RealDate;
    });

    const write = `
    WRITE / sy-datum.
    WRITE / sy-uzeit.
    WRITE / sy-datlo.
    WRITE / sy-timlo.`;

    it("without it, sy-datum and sy-uzeit keep the value of construction", async () => {
      setClock("2026-01-01T23:59:58Z");
      abap = new ABAP({console: new MemoryConsole()});
      const f = new AsyncFunction("abap", await run(write));
      setClock("2026-01-02T00:00:05Z");
      await f(abap);
      expect(abap.console.get()).to.equal("20260101\n235958\n20260101\n235958");
    });

    it("refreshes the time fields after midnight", async () => {
      setClock("2026-01-01T23:59:58Z");
      abap = new ABAP({console: new MemoryConsole()});
      const f = new AsyncFunction("abap", await run(write));
      setClock("2026-01-02T00:00:05Z");
      abap.beginDialogStep();
      await f(abap);
      expect(abap.console.get()).to.equal("20260102\n000005\n20260102\n000005");
    });

    it("sy-uzeit stays fixed within the step, GET TIME still refreshes it", async () => {
      setClock("2026-01-01T10:00:00Z");
      abap = new ABAP({console: new MemoryConsole()});
      const f1 = new AsyncFunction("abap", await run(`WRITE / sy-uzeit.`));
      const f2 = new AsyncFunction("abap", await run(`
    WRITE / sy-uzeit.
    GET TIME.
    WRITE / sy-uzeit.`));
      setClock("2026-01-01T11:00:00Z");
      abap.beginDialogStep();
      setClock("2026-01-01T11:00:30Z");
      await f1(abap);
      expect(abap.console.get()).to.equal("110000");
      abap.console.clear();
      setClock("2026-01-01T11:00:45Z");
      await f2(abap);
      expect(abap.console.get()).to.equal("110000\n110045");
    });
  });

});