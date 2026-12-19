import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, compileFiles, runFiles} from "../_utils";
import {UnknownTypesEnum} from "../../packages/transpiler/src/types";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Running statements - CREATE OBJECT", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("CREATE OBJECT, should create new references", async () => {
    const code = `
CLASS lcl_bar DEFINITION.
  PUBLIC SECTION.
    DATA value TYPE i.
    METHODS constructor IMPORTING val TYPE i.
ENDCLASS.
CLASS lcl_bar IMPLEMENTATION.
  METHOD constructor.
    value = val.
  ENDMETHOD.
ENDCLASS.

FORM foo.
  DATA ref TYPE REF TO lcl_bar.
  DATA tab TYPE STANDARD TABLE OF REF TO lcl_bar.
  CREATE OBJECT ref EXPORTING val = 1.
  APPEND ref TO tab.
  CREATE OBJECT ref EXPORTING val = 2.
  APPEND ref TO tab.
  LOOP AT tab INTO ref.
    WRITE / ref->value.
  ENDLOOP.
ENDFORM.

START-OF-SELECTION.
  PERFORM foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2");
  });

  it("CREATE OBJECT, exporting ref", async () => {
    const code = `
CLASS lcl_bar DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS instantiate EXPORTING ref TYPE REF TO lcl_bar.
ENDCLASS.

CLASS lcl_bar IMPLEMENTATION.
  METHOD instantiate.
    CREATE OBJECT ref.
  ENDMETHOD.
ENDCLASS.

FORM foo.
  DATA ref TYPE REF TO lcl_bar.
  lcl_bar=>instantiate( IMPORTING ref = ref ).
  ASSERT NOT ref IS INITIAL.
ENDFORM.

START-OF-SELECTION.
  PERFORM foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE OBJECT, equals", async () => {
    const code = `
  CLASS lcl_bar DEFINITION.
  ENDCLASS.

  CLASS lcl_bar IMPLEMENTATION.
  ENDCLASS.

  FORM foo.
    DATA ref1 TYPE REF TO lcl_bar.
    DATA ref2 TYPE REF TO lcl_bar.
    CREATE OBJECT ref1.
    ref2 = ref1.
    ASSERT ref1 = ref2.
  ENDFORM.

  START-OF-SELECTION.
    PERFORM foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE OBJECT, equals after append in table", async () => {
    const code = `
    CLASS lcl_bar DEFINITION.
    ENDCLASS.

    CLASS lcl_bar IMPLEMENTATION.
    ENDCLASS.

    FORM foo.
      DATA tab TYPE STANDARD TABLE OF REF TO lcl_bar.
      DATA ref1 TYPE REF TO lcl_bar.
      DATA ref2 TYPE REF TO lcl_bar.
      CREATE OBJECT ref1.
      APPEND ref1 TO tab.
      APPEND ref1 TO tab.

      READ TABLE tab INDEX 1 INTO ref1.
      READ TABLE tab INDEX 2 INTO ref2.
      ASSERT ref1 = ref2.
    ENDFORM.

    START-OF-SELECTION.
      PERFORM foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE OBJECT, determine correct class", async () => {
    const code = `
CLASS lcl_foo DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
ENDCLASS.

CLASS lcl_foo IMPLEMENTATION.
  METHOD constructor.
    WRITE 'world'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_bar DEFINITION.
  PUBLIC SECTION.
    DATA foo TYPE REF TO lcl_foo.
    METHODS constructor.
ENDCLASS.

CLASS lcl_bar IMPLEMENTATION.
  METHOD constructor.
    WRITE 'hello'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA bar TYPE REF TO lcl_bar.
  CREATE OBJECT bar.
  CREATE OBJECT bar->foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("helloworld");
  });

  it("CREATE OBJECT, attribute of a method parameter", async () => {
    const code = `
CLASS lcl_list_tree DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS get_value RETURNING VALUE(rv_value) TYPE i.
ENDCLASS.
CLASS lcl_list_tree IMPLEMENTATION.
  METHOD constructor.
    WRITE 'tree'.
  ENDMETHOD.
  METHOD get_value.
    rv_value = 42.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_base DEFINITION.
  PUBLIC SECTION.
    DATA go_list_tree TYPE REF TO lcl_list_tree.
ENDCLASS.
CLASS lcl_base IMPLEMENTATION.
ENDCLASS.

CLASS lcl_owner DEFINITION.
  PUBLIC SECTION.
    DATA go_list_tree TYPE REF TO lcl_list_tree.
    METHODS constructor.
ENDCLASS.
CLASS lcl_owner IMPLEMENTATION.
  METHOD constructor.
    WRITE 'owner'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_builder DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS build IMPORTING io_owner TYPE REF TO lcl_owner.
ENDCLASS.
CLASS lcl_builder IMPLEMENTATION.
  METHOD build.
    CREATE OBJECT io_owner->go_list_tree.
    ASSERT io_owner->go_list_tree->get_value( ) = 42.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA owner TYPE REF TO lcl_owner.
  CREATE OBJECT owner.
  lcl_builder=>build( owner ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ownertree");
  });

  it("CREATE OBJECT, dynamic attribute of a method parameter", async () => {
    const code = `
CLASS lcl_list_tree DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS get_value RETURNING VALUE(rv_value) TYPE i.
ENDCLASS.
CLASS lcl_list_tree IMPLEMENTATION.
  METHOD constructor.
    WRITE 'tree'.
  ENDMETHOD.
  METHOD get_value.
    rv_value = 42.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_base DEFINITION.
  PUBLIC SECTION.
    DATA go_list_tree TYPE REF TO lcl_list_tree.
ENDCLASS.
CLASS lcl_base IMPLEMENTATION.
ENDCLASS.

CLASS lcl_owner DEFINITION.
  PUBLIC SECTION.
    DATA go_list_tree TYPE REF TO lcl_list_tree.
    METHODS constructor.
ENDCLASS.
CLASS lcl_owner IMPLEMENTATION.
  METHOD constructor.
    WRITE 'owner'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_builder DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS build IMPORTING io_owner TYPE REF TO lcl_owner.
ENDCLASS.
CLASS lcl_builder IMPLEMENTATION.
  METHOD build.
    CREATE OBJECT io_owner->go_list_tree TYPE ('LCL_LIST_TREE').
    ASSERT io_owner->go_list_tree->get_value( ) = 42.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA owner TYPE REF TO lcl_owner.
  CREATE OBJECT owner.
  lcl_builder=>build( owner ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ownertree");
  });

  it("CREATE OBJECT, inherited attribute of a method parameter", async () => {
    const code = `
CLASS lcl_list_tree DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS get_value RETURNING VALUE(rv_value) TYPE i.
ENDCLASS.
CLASS lcl_list_tree IMPLEMENTATION.
  METHOD constructor.
    WRITE 'tree'.
  ENDMETHOD.
  METHOD get_value.
    rv_value = 42.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_base DEFINITION.
  PUBLIC SECTION.
    DATA go_list_tree TYPE REF TO lcl_list_tree.
ENDCLASS.
CLASS lcl_base IMPLEMENTATION.
ENDCLASS.

CLASS lcl_owner DEFINITION INHERITING FROM lcl_base.
  PUBLIC SECTION.

    METHODS constructor.
ENDCLASS.
CLASS lcl_owner IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    WRITE 'owner'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_builder DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS build IMPORTING io_owner TYPE REF TO lcl_owner.
ENDCLASS.
CLASS lcl_builder IMPLEMENTATION.
  METHOD build.
    CREATE OBJECT io_owner->go_list_tree.
    ASSERT io_owner->go_list_tree->get_value( ) = 42.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA owner TYPE REF TO lcl_owner.
  CREATE OBJECT owner.
  lcl_builder=>build( owner ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ownertree");
  });

  it("CREATE OBJECT, dynamic inherited attribute of a method parameter", async () => {
    const code = `
CLASS lcl_list_tree DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS get_value RETURNING VALUE(rv_value) TYPE i.
ENDCLASS.
CLASS lcl_list_tree IMPLEMENTATION.
  METHOD constructor.
    WRITE 'tree'.
  ENDMETHOD.
  METHOD get_value.
    rv_value = 42.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_base DEFINITION.
  PUBLIC SECTION.
    DATA go_list_tree TYPE REF TO lcl_list_tree.
ENDCLASS.
CLASS lcl_base IMPLEMENTATION.
ENDCLASS.

CLASS lcl_owner DEFINITION INHERITING FROM lcl_base.
  PUBLIC SECTION.

    METHODS constructor.
ENDCLASS.
CLASS lcl_owner IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    WRITE 'owner'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_builder DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS build IMPORTING io_owner TYPE REF TO lcl_owner.
ENDCLASS.
CLASS lcl_builder IMPLEMENTATION.
  METHOD build.
    CREATE OBJECT io_owner->go_list_tree TYPE ('LCL_LIST_TREE').
    ASSERT io_owner->go_list_tree->get_value( ) = 42.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA owner TYPE REF TO lcl_owner.
  CREATE OBJECT owner.
  lcl_builder=>build( owner ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ownertree");
  });

  it("CREATE OBJECT, attribute of a global owner", async () => {
    const result = await compileFiles([
      {filename: "zcl_list_tree.clas.abap", contents: `
CLASS zcl_list_tree DEFINITION PUBLIC.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS get_value RETURNING VALUE(rv_value) TYPE i.
ENDCLASS.
CLASS zcl_list_tree IMPLEMENTATION.
  METHOD constructor.
    WRITE 'tree'.
  ENDMETHOD.
  METHOD get_value.
    rv_value = 42.
  ENDMETHOD.
ENDCLASS.`},
      {filename: "zcl_owner.clas.abap", contents: `
CLASS zcl_owner DEFINITION PUBLIC.
  PUBLIC SECTION.
    DATA go_list_tree TYPE REF TO zcl_list_tree.
    METHODS constructor.
ENDCLASS.
CLASS zcl_owner IMPLEMENTATION.
  METHOD constructor.
    WRITE 'owner'.
  ENDMETHOD.
ENDCLASS.`},
      {filename: "zfoobar.prog.abap", contents: `
CLASS lcl_builder DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS build IMPORTING io_owner TYPE REF TO zcl_owner.
ENDCLASS.
CLASS lcl_builder IMPLEMENTATION.
  METHOD build.
    CREATE OBJECT io_owner->go_list_tree.
    ASSERT io_owner->go_list_tree->get_value( ) = 42.
  ENDMETHOD.
ENDCLASS.
START-OF-SELECTION.
  DATA owner TYPE REF TO zcl_owner.
  CREATE OBJECT owner.
  lcl_builder=>build( owner ).`},
    ]);
    const js = "global.abap = abap;\n" + result.objects.map(o => o.chunk.getCode()).join("\n");
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ownertree");
  });

  it("CREATE OBJECT, dynamic attribute of a global owner", async () => {
    const result = await compileFiles([
      {filename: "zcl_list_tree.clas.abap", contents: `
CLASS zcl_list_tree DEFINITION PUBLIC.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS get_value RETURNING VALUE(rv_value) TYPE i.
ENDCLASS.
CLASS zcl_list_tree IMPLEMENTATION.
  METHOD constructor.
    WRITE 'tree'.
  ENDMETHOD.
  METHOD get_value.
    rv_value = 42.
  ENDMETHOD.
ENDCLASS.`},
      {filename: "zcl_owner.clas.abap", contents: `
CLASS zcl_owner DEFINITION PUBLIC.
  PUBLIC SECTION.
    DATA go_list_tree TYPE REF TO zcl_list_tree.
    METHODS constructor.
ENDCLASS.
CLASS zcl_owner IMPLEMENTATION.
  METHOD constructor.
    WRITE 'owner'.
  ENDMETHOD.
ENDCLASS.`},
      {filename: "zfoobar.prog.abap", contents: `
CLASS lcl_builder DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS build IMPORTING io_owner TYPE REF TO zcl_owner.
ENDCLASS.
CLASS lcl_builder IMPLEMENTATION.
  METHOD build.
    CREATE OBJECT io_owner->go_list_tree TYPE ('ZCL_LIST_TREE').
    ASSERT io_owner->go_list_tree->get_value( ) = 42.
  ENDMETHOD.
ENDCLASS.
START-OF-SELECTION.
  DATA owner TYPE REF TO zcl_owner.
  CREATE OBJECT owner.
  lcl_builder=>build( owner ).`},
    ]);
    const js = "global.abap = abap;\n" + result.objects.map(o => o.chunk.getCode()).join("\n");
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ownertree");
  });

  it("CREATE OBJECT, determine correct class, interfaced", async () => {
    const code = `
CLASS lcl_foo DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
ENDCLASS.

CLASS lcl_foo IMPLEMENTATION.
  METHOD constructor.
    WRITE 'world'.
  ENDMETHOD.
ENDCLASS.

INTERFACE lif_bar.
  DATA foo TYPE REF TO lcl_foo.
ENDINTERFACE.

CLASS lcl_bar DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_bar.
    METHODS constructor.
ENDCLASS.

CLASS lcl_bar IMPLEMENTATION.
  METHOD constructor.
    WRITE 'hello'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA bar TYPE REF TO lcl_bar.
  CREATE OBJECT bar.
  CREATE OBJECT bar->lif_bar~foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("helloworld");
  });

  it("CREATE OBJECT, dynamic local scoped class name, variable", async () => {
    const code = `
CLASS lcl_foo DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
ENDCLASS.

CLASS lcl_foo IMPLEMENTATION.
  METHOD constructor.
    WRITE 'world1'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA foo TYPE REF TO object.
  DATA lv_name TYPE string.
  lv_name = 'LCL_FOO'.
  CREATE OBJECT foo TYPE (lv_name).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("world1");
  });

  it("CREATE OBJECT, dynamic local scoped class name, fixed", async () => {
    const code = `
CLASS lcl_foo DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
ENDCLASS.

CLASS lcl_foo IMPLEMENTATION.
  METHOD constructor.
    WRITE 'world2'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA foo TYPE REF TO object.
  CREATE OBJECT foo TYPE ('LCL_FOO').`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("world2");
  });

  it("CREATE OBJECT, dynamic name incompatible with the TYPED reference", async () => {
    // CREATE OBJECT into a reference with a static type must refuse a class
    // that is not compatible with it - the dynamic branch checked only that
    // the name resolves to SOMETHING, so an unrelated class was assigned and
    // the mismatch surfaced later as a raw javascript TypeError, which no
    // CATCH takes. abap2UI5 reaches this from a client-supplied class name.
    const code = `
CLASS lcl_intf_holder DEFINITION.
ENDCLASS.
CLASS lcl_intf_holder IMPLEMENTATION.
ENDCLASS.

CLASS lcl_expected DEFINITION.
  PUBLIC SECTION.
    METHODS run.
ENDCLASS.
CLASS lcl_expected IMPLEMENTATION.
  METHOD run.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA foo TYPE REF TO lcl_expected.
  DATA lv_name TYPE string.
  lv_name = 'LCL_INTF_HOLDER'.
  CREATE OBJECT foo TYPE (lv_name).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch (e) {
      expect(e.toString()).to.contain("CX_SY_CREATE_OBJECT_ERROR");
    }
  });

  it("CREATE OBJECT, dynamic name that does not implement the reference interface", async () => {
    const code = `
INTERFACE lif_bar.
  METHODS run.
ENDINTERFACE.

CLASS lcl_without DEFINITION.
ENDCLASS.
CLASS lcl_without IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA foo TYPE REF TO lif_bar.
  DATA lv_name TYPE string.
  lv_name = 'LCL_WITHOUT'.
  CREATE OBJECT foo TYPE (lv_name).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch (e) {
      expect(e.toString()).to.contain("CX_SY_CREATE_OBJECT_ERROR");
    }
  });

  it("CREATE OBJECT, dynamic name that DOES implement the reference interface", async () => {
    const code = `
INTERFACE lif_bar.
  METHODS run.
ENDINTERFACE.

CLASS lcl_with DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_bar.
ENDCLASS.
CLASS lcl_with IMPLEMENTATION.
  METHOD lif_bar~run.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA foo TYPE REF TO lif_bar.
  DATA lv_name TYPE string.
  lv_name = 'LCL_WITH'.
  CREATE OBJECT foo TYPE (lv_name).
  WRITE 'created'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("created");
  });

  it("CREATE OBJECT, in data object", async () => {
    const code = `
CLASS lcl DEFINITION.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  TYPES: BEGIN OF ty,
           instance TYPE REF TO lcl,
         END OF ty.
  DATA ld_instance TYPE REF TO ty.
  CREATE DATA ld_instance.
  CREATE OBJECT ld_instance->instance.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE OBJECT, EXCEPTIONS of the constructor set sy-subrc", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA value TYPE i.
    METHODS constructor
      IMPORTING fail TYPE i
      EXCEPTIONS failed other.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD constructor.
    CASE fail.
      WHEN 1.
        RAISE failed.
      WHEN 2.
        RAISE other.
    ENDCASE.
    value = 42.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo
    EXPORTING
      fail   = 1
    EXCEPTIONS
      failed = 4
      other  = 8.
  ASSERT sy-subrc = 4.
  ASSERT lo IS INITIAL.
  CREATE OBJECT lo
    EXPORTING
      fail   = 2
    EXCEPTIONS
      failed = 4
      OTHERS = 9.
  ASSERT sy-subrc = 9.
  ASSERT lo IS INITIAL.
  CREATE OBJECT lo
    EXPORTING
      fail   = 0
    EXCEPTIONS
      failed = 4.
  ASSERT sy-subrc = 0.
  ASSERT lo->value = 42.
  DATA keep TYPE REF TO lcl.
  keep = lo.
  CREATE OBJECT lo
    EXPORTING
      fail   = 1
    EXCEPTIONS
      failed = 4.
  ASSERT sy-subrc = 4.
  ASSERT lo = keep.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CREATE OBJECT, class with a super class that is not known, unknownTypes runtimeError", async () => {
    const result = await compileFiles([
      {filename: "zfoobar.prog.abap", contents: `
DATA ref TYPE REF TO zcl_void_super.
zcl_plain=>run( ).
CREATE OBJECT ref.
WRITE 'not reached'.`},
      {filename: "zcl_void_super.clas.abap", contents: `
CLASS zcl_void_super DEFINITION PUBLIC INHERITING FROM cl_unknown_base CREATE PUBLIC.
  PUBLIC SECTION.
    METHODS hello RETURNING VALUE(rv) TYPE string.
ENDCLASS.
CLASS zcl_void_super IMPLEMENTATION.
  METHOD hello.
    rv = 'hello'.
  ENDMETHOD.
ENDCLASS.`},
      {filename: "zcl_plain.clas.abap", contents: `
CLASS zcl_plain DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-METHODS run.
ENDCLASS.
CLASS zcl_plain IMPLEMENTATION.
  METHOD run.
    WRITE 'plain'.
  ENDMETHOD.
ENDCLASS.`},
    ], {unknownTypes: UnknownTypesEnum.runtimeError});
    // the program first, it uses the classes when it runs
    const js = "global.abap = abap;\n" + result.objects.slice(1).map(o => o.chunk.getCode()).join("\n")
      + "\n" + result.objects[0].chunk.getCode();
    const f = new AsyncFunction("abap", js);
    let message = "";
    try {
      await f(abap);
    } catch (e) {
      message = (e as Error).message;
    }
    expect(abap.console.get()).to.equal("plain");
    expect(message).to.equal("Void type: CL_UNKNOWN_BASE");
  });

  it("CREATE OBJECT, dynamic name, PARAMETER-TABLE", async () => {
    const code = `
CLASS lcl_bar DEFINITION.
  PUBLIC SECTION.
    METHODS constructor IMPORTING val TYPE i.
ENDCLASS.
CLASS lcl_bar IMPLEMENTATION.
  METHOD constructor.
    WRITE val.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  TYPES: BEGIN OF abap_parmbind,
           name  TYPE c LENGTH 30,
           kind  TYPE c LENGTH 1,
           value TYPE REF TO data,
         END OF abap_parmbind.
  TYPES abap_parmbind_tab TYPE HASHED TABLE OF abap_parmbind WITH UNIQUE KEY name.

  DATA tab TYPE abap_parmbind_tab.
  DATA row LIKE LINE OF tab.
  DATA obj TYPE REF TO object.
  row-name = 'VAL'.
  row-kind = 'E'.
  GET REFERENCE OF 5 INTO row-value.
  INSERT row INTO TABLE tab.
  CREATE OBJECT obj TYPE ('LCL_BAR') PARAMETER-TABLE tab.
  IF obj IS BOUND.
    WRITE / 'bound'.
  ENDIF.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("5\nbound");
  });

});
