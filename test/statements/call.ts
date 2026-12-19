import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, compileFiles, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Running statements - CALL", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("return value", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS foo.
    CLASS-METHODS bar RETURNING VALUE(field) TYPE string.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    DATA field TYPE string.
    CALL METHOD bar RECEIVING field = field.
    WRITE field.
  ENDMETHOD.

  METHOD bar.
    field = 'helloworld'.
  ENDMETHOD.

ENDCLASS.

START-OF-SELECTION.
  lcl=>foo( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("helloworld");
  });

  it("dynamic method call", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS foo.
    CLASS-METHODS run.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD foo.
    WRITE 'hello'.
  ENDMETHOD.

  METHOD run.
    DATA lv_bar TYPE string.
    lv_bar = 'FOO'.
    CALL METHOD lcl=>(lv_bar).
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("dynamic method call, method in this", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS foo.
    METHODS bar.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    DATA lv_str TYPE string.
    lv_str = 'BAR'.
    CALL METHOD (lv_str).
  ENDMETHOD.

  METHOD bar.
    WRITE 'hello world'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lo->foo( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello world");
  });

  it("throw CX_SY_DYN_CALL_ILLEGAL_METHOD", async () => {
    const code = `
CLASS lcl DEFINITION.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
* workaround for avoid testing a global class,
  CALL METHOD ('PROG-ZFOOBAR-LCL')=>nononono_limit.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch (e) {
      expect(e.toString()).to.contain("CX_SY_DYN_CALL_ILLEGAL_METHOD");
    }
  });

  it("call method, spaces, var", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS m1.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD m1.
    WRITE 'foo'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  DATA lv_name TYPE c LENGTH 10.
  lv_name = 'M1'.
  CREATE OBJECT lo.
  CALL METHOD lo->(lv_name).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foo");
  });

  it("call method, escape interface method name", async () => {
    const code = `
INTERFACE lif.
  CLASS-METHODS method.
ENDINTERFACE.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD lif~method.
    WRITE 'hello'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  CALL METHOD ('LCL')=>lif~method.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("dynamic static call of a local class, also an inherited method", async () => {
    const code = `
CLASS lcl_a DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS s RETURNING VALUE(r) TYPE string.
ENDCLASS.
CLASS lcl_a IMPLEMENTATION.
  METHOD s.
    r = 's'.
  ENDMETHOD.
ENDCLASS.
CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
ENDCLASS.
CLASS lcl_b IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA r1 TYPE string.
  DATA r2 TYPE string.
  DATA r3 TYPE string.
  DATA name TYPE string.
  DATA out TYPE string.
  CALL METHOD ('LCL_A')=>('S') RECEIVING r = r1.
  CALL METHOD ('LCL_B')=>('S') RECEIVING r = r2.
  name = 'LCL_B'.
  CALL METHOD (name)=>('S') RECEIVING r = r3.
  out = r1 && r2 && r3.
  ASSERT out = 'sss'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("dynamic static call of an unknown class, throw CX_SY_DYN_CALL_ILLEGAL_CLASS", async () => {
    const code = `
CLASS lcl_a DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS s.
ENDCLASS.
CLASS lcl_a IMPLEMENTATION.
  METHOD s.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  CALL METHOD ('LCL_NOT_FOUND')=>('S').`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    try {
      await f(abap);
      expect.fail();
    } catch (e) {
      expect(e.toString()).to.contain("CX_SY_DYN_CALL_ILLEGAL_CLASS");
    }
  });

  it("call method, simple parameter table", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS foo IMPORTING val TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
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
  row-name = 'VAL'.
  row-kind = 'E'.
  GET REFERENCE OF 1 INTO row-value.
  INSERT row INTO TABLE tab.
  CALL METHOD lcl=>('FOO') PARAMETER-TABLE tab.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it.skip("call method, simple parameter table, with exceptions tabl", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS foo IMPORTING val TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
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

  TYPES: BEGIN OF abap_excpbind,
           name  TYPE c LENGTH 30,
           value TYPE i,
         END OF abap_excpbind.
  TYPES abap_excpbind_tab TYPE HASHED TABLE OF abap_excpbind WITH UNIQUE KEY name.

  DATA tab TYPE abap_parmbind_tab.
  DATA etab TYPE abap_excpbind_tab.
  DATA row LIKE LINE OF tab.
  row-name = 'VAL'.
  row-kind = 'E'.
  GET REFERENCE OF 1 INTO row-value.
  INSERT row INTO TABLE tab.
  CALL METHOD lcl=>('FOO') PARAMETER-TABLE tab EXCEPTION-TABLE etab.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("dynamic method call, returning parameter", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS run.
    METHODS get RETURNING VALUE(int) TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    TYPES: BEGIN OF abap_parmbind,
             name  TYPE c LENGTH 30,
             kind  TYPE c LENGTH 1,
             value TYPE REF TO data,
           END OF abap_parmbind.
    TYPES abap_parmbind_tab TYPE HASHED TABLE OF abap_parmbind WITH UNIQUE KEY name.
    DATA lt_parameters_getter TYPE abap_parmbind_tab.
    DATA result TYPE REF TO i.

    CREATE DATA result.
    INSERT VALUE #( name = 'INT' value = result kind = 'R' ) INTO TABLE lt_parameters_getter.
    CALL METHOD me->('GET')
      PARAMETER-TABLE lt_parameters_getter.
    WRITE / result->*.
  ENDMETHOD.

  METHOD get.
    int = 2.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl.
  CREATE OBJECT ref.
  ref->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("dynamic method call, returning parameter, data reference", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS run.
    METHODS get RETURNING VALUE(ref) TYPE REF TO i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    TYPES: BEGIN OF abap_parmbind,
             name  TYPE c LENGTH 30,
             kind  TYPE c LENGTH 1,
             value TYPE REF TO data,
           END OF abap_parmbind.
    TYPES abap_parmbind_tab TYPE HASHED TABLE OF abap_parmbind WITH UNIQUE KEY name.
    DATA lt_params TYPE abap_parmbind_tab.
    DATA result TYPE REF TO i.

    INSERT VALUE #( name = 'REF' value = REF #( result ) kind = 'R' ) INTO TABLE lt_params.
    CALL METHOD me->('GET') PARAMETER-TABLE lt_params.
    WRITE / result->*.
  ENDMETHOD.

  METHOD get.
    CREATE DATA ref.
    ref->* = 7.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA o TYPE REF TO lcl.
  CREATE OBJECT o.
  o->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("7");
  });

  it("dynamic method call, returning parameter, object reference", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA value TYPE i.
    METHODS run.
    METHODS get RETURNING VALUE(obj) TYPE REF TO lcl.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    TYPES: BEGIN OF abap_parmbind,
             name  TYPE c LENGTH 30,
             kind  TYPE c LENGTH 1,
             value TYPE REF TO data,
           END OF abap_parmbind.
    TYPES abap_parmbind_tab TYPE HASHED TABLE OF abap_parmbind WITH UNIQUE KEY name.
    DATA lt_params TYPE abap_parmbind_tab.
    DATA result TYPE REF TO lcl.

    INSERT VALUE #( name = 'OBJ' value = REF #( result ) kind = 'R' ) INTO TABLE lt_params.
    CALL METHOD me->('GET') PARAMETER-TABLE lt_params.
    WRITE / result->value.
  ENDMETHOD.

  METHOD get.
    CREATE OBJECT obj.
    obj->value = 8.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA o TYPE REF TO lcl.
  CREATE OBJECT o.
  o->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("8");
  });

  it("static call, interfaced aliased method", async () => {
    const code = `
INTERFACE lif1.
  METHODS foo.
ENDINTERFACE.

INTERFACE lif2.
  INTERFACES lif1.

  ALIASES foo FOR lif1~foo.
ENDINTERFACE.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif2.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD lif1~foo.
    WRITE 'hello'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl.
  CREATE OBJECT ref.
  CALL METHOD ref->lif2~foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("dynamic call, interfaced aliased method", async () => {
    const code = `
INTERFACE lif1.
  METHODS foo.
ENDINTERFACE.

INTERFACE lif2.
  INTERFACES lif1.

  ALIASES foo FOR lif1~foo.
ENDINTERFACE.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif2.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD lif1~foo.
    WRITE 'hello'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl.
  CREATE OBJECT ref.
  CALL METHOD ref->('LIF2~FOO').`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("dynamic call, string", async () => {
    const code = `
INTERFACE lif.
  METHODS bar.
ENDINTERFACE.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD lif~bar.
    WRITE / 'foo'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  CALL METHOD lo->(\`LIF~BAR\`).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foo");
  });

  it("dynamic call, private method", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS run.
  PRIVATE SECTION.
    METHODS priv.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    DATA name TYPE string.
    DATA lo_obj TYPE REF TO lcl.
    CREATE OBJECT lo_obj.
    name = 'PRIV'.
    CALL METHOD lo_obj->(name).
  ENDMETHOD.

  METHOD priv.
    WRITE 'hello'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("dynamic call, public method fixed name accessing instance attribute", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS name RETURNING VALUE(val) TYPE i.
  PRIVATE SECTION.
    DATA foo TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD name.
    val = foo.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  CALL METHOD lo->('NAME').`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("dynamic call, interfaced method", async () => {
    const code = `
INTERFACE lif.
  METHODS foo.
ENDINTERFACE.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif.
    METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD lif~foo.
    WRITE / 'works'.
  ENDMETHOD.

  METHOD run.
    DATA lv_method TYPE string.
    lv_method = 'LIF~FOO'.
    CALL METHOD me->(lv_method).
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl.
  CREATE OBJECT ref.
  ref->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("works");
  });

  it("dynamic call, field symbol dashed", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS method_name.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD method_name.
    WRITE / 'hello'.
  ENDMETHOD.
ENDCLASS.

TYPES: BEGIN OF ty,
         obj TYPE REF TO lcl,
       END OF ty.

START-OF-SELECTION.
  DATA foo TYPE ty.
  FIELD-SYMBOLS <fs> LIKE foo.
  CREATE OBJECT foo-obj.
  ASSIGN foo TO <fs>.
  CALL METHOD <fs>-obj->('METHOD_NAME').`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("dynamic call, interfaced metho", async () => {
    const code = `
INTERFACE lif.
  METHODS _setup.
ENDINTERFACE.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD lif~_setup.
    WRITE / 'called'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo_object TYPE REF TO lif.
  CREATE OBJECT lo_object TYPE lcl.
  CALL METHOD lo_object->('_SETUP').`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("called");
  });

  it("IMPORTING by reference, the same type name, the actual itself", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES ty_flag TYPE c LENGTH 1.
    TYPES ty_amount TYPE p LENGTH 8 DECIMALS 2.
    TYPES ty_text TYPE string.
    CLASS-METHODS flag IMPORTING val TYPE ty_flag ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS amount IMPORTING val TYPE ty_amount ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS text IMPORTING val TYPE ty_text ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS echo IMPORTING val TYPE ty_flag.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD flag.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD amount.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD text.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD echo.
    WRITE / val.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
DATA flag TYPE lcl=>ty_flag.
WRITE / lcl=>flag( val = flag ref = REF #( flag ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("X");
  });

  it("IMPORTING by reference, c LENGTH 1 for a named c LENGTH 1, the actual itself", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES ty_flag TYPE c LENGTH 1.
    TYPES ty_amount TYPE p LENGTH 8 DECIMALS 2.
    TYPES ty_text TYPE string.
    CLASS-METHODS flag IMPORTING val TYPE ty_flag ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS amount IMPORTING val TYPE ty_amount ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS text IMPORTING val TYPE ty_text ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS echo IMPORTING val TYPE ty_flag.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD flag.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD amount.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD text.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD echo.
    WRITE / val.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
DATA flag TYPE c LENGTH 1.
WRITE / lcl=>flag( val = flag ref = REF #( flag ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("X");
  });

  it("IMPORTING by reference, p of the same length and decimals, the actual itself", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES ty_flag TYPE c LENGTH 1.
    TYPES ty_amount TYPE p LENGTH 8 DECIMALS 2.
    TYPES ty_text TYPE string.
    CLASS-METHODS flag IMPORTING val TYPE ty_flag ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS amount IMPORTING val TYPE ty_amount ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS text IMPORTING val TYPE ty_text ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS echo IMPORTING val TYPE ty_flag.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD flag.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD amount.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD text.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD echo.
    WRITE / val.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
DATA amount TYPE p LENGTH 8 DECIMALS 2.
WRITE / lcl=>amount( val = amount ref = REF #( amount ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("X");
  });

  it("IMPORTING by reference, string for a named string, the actual itself", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES ty_flag TYPE c LENGTH 1.
    TYPES ty_amount TYPE p LENGTH 8 DECIMALS 2.
    TYPES ty_text TYPE string.
    CLASS-METHODS flag IMPORTING val TYPE ty_flag ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS amount IMPORTING val TYPE ty_amount ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS text IMPORTING val TYPE ty_text ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS echo IMPORTING val TYPE ty_flag.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD flag.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD amount.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD text.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD echo.
    WRITE / val.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
DATA text TYPE string.
WRITE / lcl=>text( val = text ref = REF #( text ) ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("X");
  });

  it("IMPORTING by reference, a literal is still converted", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES ty_flag TYPE c LENGTH 1.
    TYPES ty_amount TYPE p LENGTH 8 DECIMALS 2.
    TYPES ty_text TYPE string.
    CLASS-METHODS flag IMPORTING val TYPE ty_flag ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS amount IMPORTING val TYPE ty_amount ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS text IMPORTING val TYPE ty_text ref TYPE REF TO data RETURNING VALUE(result) TYPE abap_bool.
    CLASS-METHODS echo IMPORTING val TYPE ty_flag.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD flag.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD amount.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD text.
    result = xsdbool( REF #( val ) = ref ).
  ENDMETHOD.
  METHOD echo.
    WRITE / val.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
lcl=>echo( 'X' ).
lcl=>echo( \`Y\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("X\nY");
  });

  it("CALL METHOD of a local class of the program by its absolute type name", async () => {
    const code = `
CLASS lcl_events DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS on_click.
ENDCLASS.
CLASS lcl_events IMPLEMENTATION.
  METHOD on_click.
    WRITE / 'clicked'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  CALL METHOD ('\\PROGRAM=ZFOOBAR\\CLASS=LCL_EVENTS')=>on_click.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("clicked");
  });

  it("CALL METHOD of a local class of a class pool by its absolute type name", async () => {
    const clas = `CLASS zcl_pool DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.
CLASS zcl_pool IMPLEMENTATION.
ENDCLASS.`;
    const locals = `CLASS lcl_events DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS on_click.
ENDCLASS.
CLASS lcl_events IMPLEMENTATION.
  METHOD on_click.
    WRITE / 'clicked'.
  ENDMETHOD.
ENDCLASS.`;
    const prog = `
DATA lv_name TYPE string.
lv_name = '\\CLASS-POOL=ZCL_POOL\\CLASS=LCL_EVENTS'.
CALL METHOD (lv_name)=>on_click.`;
    const result = await compileFiles([
      {filename: "zcl_pool.clas.abap", contents: clas},
      {filename: "zcl_pool.clas.locals_imp.abap", contents: locals},
      {filename: "zfoobar.prog.abap", contents: prog},
    ]);
    const js = "global.abap = abap;\n" + result.objects.map(o => o.chunk.getCode()).join("\n");
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("clicked");
  });

  it("CALL METHOD of a global class by its absolute type name", async () => {
    const code = `
CALL METHOD ('\\CLASS=ZCL_GLOBAL')=>run.`;
    const clas = `CLASS zcl_global DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-METHODS run.
ENDCLASS.
CLASS zcl_global IMPLEMENTATION.
  METHOD run.
    WRITE / 'global'.
  ENDMETHOD.
ENDCLASS.`;
    const result = await compileFiles([
      {filename: "zcl_global.clas.abap", contents: clas},
      {filename: "zfoobar.prog.abap", contents: code},
    ]);
    const js = "global.abap = abap;\n" + result.objects.map(o => o.chunk.getCode()).join("\n");
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("global");
  });

  // a dynamic call does not convert its actual parameters, a data object of another type than a fully
  // typed formal raises CX_SY_DYN_CALL_ILLEGAL_TYPE, generic formals and literals are not affected
  describe("dynamic call, type of the actual parameter", () => {
    const probe = `
CLASS cx_root DEFINITION ABSTRACT PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.
CLASS cx_sy_dyn_call_illegal_type DEFINITION PUBLIC INHERITING FROM cx_root.
ENDCLASS.
CLASS cx_sy_dyn_call_illegal_type IMPLEMENTATION.
ENDCLASS.

CLASS lcl_probe DEFINITION.
  PUBLIC SECTION.
    TYPES ty_c10 TYPE c LENGTH 10.
    TYPES ty_n5 TYPE n LENGTH 5.
    TYPES ty_p TYPE p LENGTH 8 DECIMALS 2.
    CONSTANTS co_c10 TYPE ty_c10 VALUE 'CONST'.
    CLASS-METHODS take_string IMPORTING iv TYPE string RETURNING VALUE(result) TYPE string.
    CLASS-METHODS take_c10 IMPORTING iv TYPE ty_c10 RETURNING VALUE(result) TYPE string.
    CLASS-METHODS take_n5 IMPORTING iv TYPE ty_n5 RETURNING VALUE(result) TYPE string.
    CLASS-METHODS take_i IMPORTING iv TYPE i RETURNING VALUE(result) TYPE string.
    CLASS-METHODS take_p IMPORTING iv TYPE ty_p RETURNING VALUE(result) TYPE string.
    CLASS-METHODS take_any IMPORTING iv TYPE any RETURNING VALUE(result) TYPE string.
    CLASS-METHODS take_data IMPORTING iv TYPE data RETURNING VALUE(result) TYPE string.
    CLASS-METHODS take_simple IMPORTING iv TYPE simple RETURNING VALUE(result) TYPE string.
    CLASS-METHODS take_clike IMPORTING iv TYPE clike RETURNING VALUE(result) TYPE string.
    CLASS-METHODS take_csequence IMPORTING iv TYPE csequence RETURNING VALUE(result) TYPE string.
    CLASS-METHODS take_c IMPORTING iv TYPE c RETURNING VALUE(result) TYPE string.
    CLASS-METHODS take_numeric IMPORTING iv TYPE numeric RETURNING VALUE(result) TYPE string.
    METHODS inst_string IMPORTING iv TYPE string RETURNING VALUE(result) TYPE string.
ENDCLASS.
CLASS lcl_probe IMPLEMENTATION.
  METHOD take_string.
    result = iv.
  ENDMETHOD.
  METHOD take_c10.
    result = iv.
  ENDMETHOD.
  METHOD take_n5.
    result = iv.
  ENDMETHOD.
  METHOD take_i.
    result = iv.
  ENDMETHOD.
  METHOD take_p.
    result = iv.
  ENDMETHOD.
  METHOD take_any.
    result = iv.
  ENDMETHOD.
  METHOD take_data.
    result = iv.
  ENDMETHOD.
  METHOD take_simple.
    result = iv.
  ENDMETHOD.
  METHOD take_clike.
    result = iv.
  ENDMETHOD.
  METHOD take_csequence.
    result = iv.
  ENDMETHOD.
  METHOD take_c.
    result = iv.
  ENDMETHOD.
  METHOD take_numeric.
    result = iv.
  ENDMETHOD.
  METHOD inst_string.
    result = iv.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lv_result TYPE string.
  DATA lo_probe TYPE REF TO lcl_probe.
  DATA lv_meth TYPE string.
  DATA lv_c10 TYPE c LENGTH 10 VALUE 'MD5'.
  DATA lv_c5 TYPE c LENGTH 5 VALUE 'MD5'.
  DATA lv_n5 TYPE n LENGTH 5 VALUE '123'.
  DATA lv_string TYPE string VALUE \`MD5\`.
  DATA lv_i TYPE i VALUE 5.
  DATA lv_p TYPE p LENGTH 8 DECIMALS 2 VALUE '1.50'.
  DATA lv_p3 TYPE p LENGTH 8 DECIMALS 3 VALUE '1.5'.
  FIELD-SYMBOLS <lv_any> TYPE any.
  CREATE OBJECT lo_probe.
  ASSIGN lv_c10 TO <lv_any>.
  TRY.
`;

    async function dyn(call: string): Promise<string> {
      const code = probe + call + `
      WRITE lv_result.
    CATCH cx_sy_dyn_call_illegal_type.
      WRITE 'illegal'.
  ENDTRY.`;
      const js = await run(code);
      const f = new AsyncFunction("abap", js);
      await f(abap);
      return abap.console.get().trimEnd();
    }

    it("c for a string raises", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_STRING') EXPORTING iv = lv_c10 RECEIVING result = lv_result.`)).to.equal("illegal");
    });

    it("string for a c raises", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_C10') EXPORTING iv = lv_string RECEIVING result = lv_result.`)).to.equal("illegal");
    });

    it("n for a c raises", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_C10') EXPORTING iv = lv_n5 RECEIVING result = lv_result.`)).to.equal("illegal");
    });

    it("c for an n raises", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_N5') EXPORTING iv = lv_c5 RECEIVING result = lv_result.`)).to.equal("illegal");
    });

    it("n for a string raises", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_STRING') EXPORTING iv = lv_n5 RECEIVING result = lv_result.`)).to.equal("illegal");
    });

    it("c of another length raises", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_C10') EXPORTING iv = lv_c5 RECEIVING result = lv_result.`)).to.equal("illegal");
    });

    it("i for a string raises", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_STRING') EXPORTING iv = lv_i RECEIVING result = lv_result.`)).to.equal("illegal");
    });

    it("i for a c raises", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_C10') EXPORTING iv = lv_i RECEIVING result = lv_result.`)).to.equal("illegal");
    });

    it("p of other decimals raises", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_P') EXPORTING iv = lv_p3 RECEIVING result = lv_result.`)).to.equal("illegal");
    });

    it("instance method, dynamic name in a variable, c for a string raises", async () => {
      expect(await dyn(`lv_meth = 'INST_STRING'.
    CALL METHOD lo_probe->(lv_meth) EXPORTING iv = lv_c10 RECEIVING result = lv_result.`)).to.equal("illegal");
    });

    it("field symbol pointing to a c, for a string raises", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_STRING') EXPORTING iv = <lv_any> RECEIVING result = lv_result.`)).to.equal("illegal");
    });

    it("same types pass", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_STRING') EXPORTING iv = lv_string RECEIVING result = lv_result.
    WRITE / lv_result.
    CALL METHOD ('LCL_PROBE')=>('TAKE_C10') EXPORTING iv = lv_c10 RECEIVING result = lv_result.
    WRITE / lv_result.
    CALL METHOD ('LCL_PROBE')=>('TAKE_N5') EXPORTING iv = lv_n5 RECEIVING result = lv_result.
    WRITE / lv_result.
    CALL METHOD ('LCL_PROBE')=>('TAKE_I') EXPORTING iv = lv_i RECEIVING result = lv_result.
    WRITE / lv_result.
    CALL METHOD ('LCL_PROBE')=>('TAKE_P') EXPORTING iv = lv_p RECEIVING result = lv_result.
    WRITE /.`)).to.equal("MD5\nMD5\n00123\n5 \n1.50");
    });

    it("generic formals are not checked", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_ANY') EXPORTING iv = lv_c10 RECEIVING result = lv_result.
    WRITE / lv_result.
    CALL METHOD ('LCL_PROBE')=>('TAKE_DATA') EXPORTING iv = lv_i RECEIVING result = lv_result.
    WRITE / lv_result.
    CALL METHOD ('LCL_PROBE')=>('TAKE_SIMPLE') EXPORTING iv = lv_n5 RECEIVING result = lv_result.
    WRITE / lv_result.
    CALL METHOD ('LCL_PROBE')=>('TAKE_CLIKE') EXPORTING iv = lv_c10 RECEIVING result = lv_result.
    WRITE / lv_result.
    CALL METHOD ('LCL_PROBE')=>('TAKE_CSEQUENCE') EXPORTING iv = lv_string RECEIVING result = lv_result.
    WRITE / lv_result.
    CALL METHOD ('LCL_PROBE')=>('TAKE_C') EXPORTING iv = lv_c5 RECEIVING result = lv_result.
    WRITE / lv_result.
    CALL METHOD ('LCL_PROBE')=>('TAKE_NUMERIC') EXPORTING iv = lv_i RECEIVING result = lv_result.
    WRITE /.`)).to.equal("MD5\n5 \n00123\nMD5\nMD5\nMD5\n5");
    });

    it("a literal is still converted", async () => {
      expect(await dyn(`CALL METHOD ('LCL_PROBE')=>('TAKE_STRING') EXPORTING iv = 'MD5' RECEIVING result = lv_result.`)).to.equal("MD5");
    });

    it("a constant is passed as before", async () => {
      expect(await dyn(`CONSTANTS lc_c10 TYPE c LENGTH 10 VALUE 'MD5'.
    CALL METHOD ('LCL_PROBE')=>('TAKE_STRING') EXPORTING iv = lc_c10 RECEIVING result = lv_result.`)).to.equal("MD5");
    });

    it("a static call is not affected", async () => {
      expect(await dyn(`lv_result = lcl_probe=>take_c10( lv_c10 ).`)).to.equal("MD5");
    });
  });

});
