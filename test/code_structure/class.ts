import {expect} from "chai";
import {ABAP, MemoryConsole} from "../../packages/runtime/src";
import {AsyncFunction, compileFiles, runFiles} from "../_utils";

let abap: ABAP;

async function run(contents: string) {
  return runFiles(abap, [{filename: "zfoobar.prog.abap", contents}]);
}

describe("Running code structure - Class", () => {

  beforeEach(async () => {
    abap = new ABAP({console: new MemoryConsole()});
  });

  it("Class, simple method call", async () => {
    const code = `
      CLASS zcl_words DEFINITION.
        PUBLIC SECTION.
          METHODS
            run.
      ENDCLASS.

      CLASS zcl_words IMPLEMENTATION.
        METHOD run.
          WRITE 'foo'.
        ENDMETHOD.
      ENDCLASS.

      DATA foo TYPE REF TO zcl_words.
      CREATE OBJECT foo.
      foo->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foo");
  });

  it("Class, call method in same class", async () => {
    const code = `
      CLASS zcl_words DEFINITION.
        PUBLIC SECTION.
          METHODS:
            run,
            bar.
      ENDCLASS.

      CLASS zcl_words IMPLEMENTATION.
        METHOD run.
          bar( ).
        ENDMETHOD.
        METHOD bar.
          WRITE 'foo'.
        ENDMETHOD.
      ENDCLASS.

      DATA foo TYPE REF TO zcl_words.
      CREATE OBJECT foo.
      foo->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foo");
  });

  it("Class, attribute", async () => {
    const code = `
      CLASS zcl_words DEFINITION.
        PUBLIC SECTION.
          DATA bar TYPE i.
          METHODS: run.
      ENDCLASS.

      CLASS zcl_words IMPLEMENTATION.
        METHOD run.
          WRITE bar.
        ENDMETHOD.
      ENDCLASS.

      DATA foo TYPE REF TO zcl_words.
      CREATE OBJECT foo.
      foo->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0");
  });

  it("Class, constructor", async () => {
    const code = `
      CLASS zcl_words DEFINITION.
        PUBLIC SECTION.
          DATA bar TYPE i.
          METHODS: constructor.
      ENDCLASS.

      CLASS zcl_words IMPLEMENTATION.
        METHOD constructor.
          bar = 2.
          WRITE bar.
        ENDMETHOD.
      ENDCLASS.

      DATA foo TYPE REF TO zcl_words.
      CREATE OBJECT foo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("CLASS-DATA", async () => {
    const code = `
      CLASS zcl_words DEFINITION.
        PUBLIC SECTION.
          CLASS-DATA bar TYPE i.
          METHODS: run.
      ENDCLASS.

      CLASS zcl_words IMPLEMENTATION.
        METHOD run.
          bar = 2.
        ENDMETHOD.
      ENDCLASS.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("CLASS-DATA, type ref", async () => {
    const code = `
      CLASS zcl_words DEFINITION.
        PUBLIC SECTION.
          CLASS-DATA bar TYPE REF TO zcl_words.
          METHODS: run.
      ENDCLASS.

      CLASS zcl_words IMPLEMENTATION.
        METHOD run.
          CREATE OBJECT bar.
        ENDMETHOD.
      ENDCLASS.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("static variable in class", async () => {
    const code = `
      CLASS lcl_bar DEFINITION.
        PUBLIC SECTION.
          CLASS-DATA foo TYPE i.
          CLASS-METHODS name.
      ENDCLASS.
      CLASS lcl_bar IMPLEMENTATION.
        METHOD name.
          CLEAR foo.
        ENDMETHOD.
      ENDCLASS.

      lcl_bar=>name( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("early RETURN in method", async () => {
    const code = `
      CLASS lcl_bar DEFINITION.
        PUBLIC SECTION.
          CLASS-METHODS bar RETURNING VALUE(ret) TYPE i.
      ENDCLASS.
      CLASS lcl_bar IMPLEMENTATION.
        METHOD bar.
          ret = 1.
          RETURN.
        ENDMETHOD.
      ENDCLASS.

        WRITE lcl_bar=>bar( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("EXPORTING value", async () => {
    const code = `
      CLASS lcl_bar DEFINITION.
        PUBLIC SECTION.
          METHODS bar EXPORTING val TYPE i.
      ENDCLASS.
      CLASS lcl_bar IMPLEMENTATION.
        METHOD bar.
          val = 2.
        ENDMETHOD.
      ENDCLASS.

      START-OF-SELECTION.
        DATA bar TYPE REF TO lcl_bar.
        CREATE OBJECT bar.
        DATA res TYPE i.
        bar->bar( IMPORTING val = res ).
        WRITE res.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("class constant from static method", async () => {
    const code = `
      CLASS lcl_bar DEFINITION.
        PUBLIC SECTION.
          CONSTANTS c TYPE i VALUE 10.
          CLASS-METHODS foo.
      ENDCLASS.
      CLASS lcl_bar IMPLEMENTATION.
        METHOD foo.
          WRITE c.
        ENDMETHOD.
      ENDCLASS.

      lcl_bar=>foo( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("10");
  });

  it("class constant from instance method", async () => {
    const code = `
      CLASS lcl_bar DEFINITION.
        PUBLIC SECTION.
          CONSTANTS c TYPE i VALUE 10.
          METHODS foo.
      ENDCLASS.
      CLASS lcl_bar IMPLEMENTATION.
        METHOD foo.
          WRITE c.
        ENDMETHOD.
      ENDCLASS.

        DATA bar TYPE REF TO lcl_bar.
        CREATE OBJECT bar.
        bar->foo( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("10");
  });

  it("class, testing me->", async () => {
    const code = `
      CLASS lcl_foo DEFINITION.
        PUBLIC SECTION.
          DATA moo TYPE i.
          METHODS constructor.
      ENDCLASS.

      CLASS lcl_foo IMPLEMENTATION.
        METHOD constructor.
          me->moo = 2.
          WRITE me->moo.
        ENDMETHOD.
      ENDCLASS.

      START-OF-SELECTION.
        DATA bar TYPE REF TO lcl_foo.
        CREATE OBJECT bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("call method in super class, no constructor", async () => {
    const code = `
      CLASS zcl_super DEFINITION.
        PUBLIC SECTION.
          METHODS method.
      ENDCLASS.

      CLASS zcl_super IMPLEMENTATION.
        METHOD method.
          WRITE 4.
        ENDMETHOD.
      ENDCLASS.

      CLASS zcl_sub DEFINITION INHERITING FROM zcl_super.
      ENDCLASS.

      CLASS zcl_sub IMPLEMENTATION.
      ENDCLASS.

      FORM run.
        DATA sub TYPE REF TO zcl_sub.
        CREATE OBJECT sub.
        sub->method( ).
      ENDFORM.

      START-OF-SELECTION.
        PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4");
  });

  it("call super in redefined method", async () => {
    const code = `
      CLASS zcl_super DEFINITION.
        PUBLIC SECTION.
          METHODS method.
      ENDCLASS.

      CLASS zcl_super IMPLEMENTATION.
        METHOD method.
          WRITE / 'b'.
        ENDMETHOD.
      ENDCLASS.

      CLASS zcl_sub DEFINITION INHERITING FROM zcl_super.
        PUBLIC SECTION.
          METHODS:
            method REDEFINITION.
      ENDCLASS.

      CLASS zcl_sub IMPLEMENTATION.
        METHOD method.
          WRITE / 'a'.
          super->method( ).
        ENDMETHOD.
      ENDCLASS.

      FORM run.
        DATA sub TYPE REF TO zcl_sub.
        CREATE OBJECT sub.
        sub->method( ).
      ENDFORM.

      START-OF-SELECTION.
        PERFORM run.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("a\nb");
  });

  it("another call super in redefined method", async () => {
    const code = `
CLASS sup DEFINITION.
  PUBLIC SECTION.
    METHODS init.
ENDCLASS.
CLASS sup IMPLEMENTATION.
  METHOD init.
    WRITE / 'hello'.
  ENDMETHOD.
ENDCLASS.

CLASS sub DEFINITION INHERITING FROM sup.
  PUBLIC SECTION.
    METHODS init REDEFINITION.
ENDCLASS.

CLASS sub IMPLEMENTATION.
  METHOD init.
    CALL METHOD super->init.
    WRITE / 'world'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO sub.
  CREATE OBJECT ref.
  ref->init( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello\nworld");
  });

  it("testing initialization of variables in constructor", async () => {
    const code = `
      CLASS zcl_super DEFINITION.
        PUBLIC SECTION.
          DATA foo TYPE i.
          METHODS constructor.
      ENDCLASS.

      CLASS zcl_super IMPLEMENTATION.
        METHOD constructor.
          foo = 1.
        ENDMETHOD.
      ENDCLASS.

      CLASS zcl_sub DEFINITION INHERITING FROM zcl_super.
        PUBLIC SECTION.
          METHODS constructor.
      ENDCLASS.

      CLASS zcl_sub IMPLEMENTATION.
        METHOD constructor.
          super->constructor( ).
          WRITE foo.
        ENDMETHOD.
      ENDCLASS.

      START-OF-SELECTION.
        DATA moo TYPE REF TO zcl_sub.
        CREATE OBJECT moo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("test refs are identical", async () => {
    const code = `
      CLASS lcl_foo DEFINITION.
      ENDCLASS.
      CLASS lcl_foo IMPLEMENTATION.
      ENDCLASS.
      DATA ref1 TYPE REF TO lcl_foo.
      DATA ref2 TYPE REF TO lcl_foo.
      CREATE OBJECT ref1.
      ref2 = ref1.
      ASSERT ref1 = ref2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("determine default parameter name", async () => {
    const code = `
      CLASS cl DEFINITION.
        PUBLIC SECTION.
          CLASS-METHODS name
            IMPORTING
              iv_url      TYPE string
              iv_validate TYPE abap_bool DEFAULT abap_false.
      ENDCLASS.
      CLASS cl IMPLEMENTATION.
        METHOD name.
          WRITE iv_url.
        ENDMETHOD.
      ENDCLASS.

      FORM bar.
        cl=>name( 'bar' ).
      ENDFORM.

      PERFORM bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("bar");
  });

  it("CREATE OBJECT with dashes/structure", async () => {
    const code = `
      CLASS lcl_bar DEFINITION.
      ENDCLASS.
      CLASS lcl_bar IMPLEMENTATION.
      ENDCLASS.
      TYPES: BEGIN OF ty_structure,
              field TYPE REF TO lcl_bar,
            END OF ty_structure.
      FORM moo.
        DATA ls_structure TYPE ty_structure.
        CREATE OBJECT ls_structure-field.
      ENDFORM.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("class constructor", async () => {
    const code = `
      CLASS lcl_bar DEFINITION.
        PUBLIC SECTION.
          CLASS-METHODS class_constructor.
      ENDCLASS.
      CLASS lcl_bar IMPLEMENTATION.
        METHOD class_constructor.
          WRITE 'hello'.
        ENDMETHOD.
      ENDCLASS.

      FORM bar.
        DATA lo_bar TYPE REF TO lcl_bar.
        CREATE OBJECT lo_bar.
      ENDFORM.

      START-OF-SELECTION.
        PERFORM bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("Method with IMPORTING default value", async () => {
    const code = `
      CLASS lcl_bar DEFINITION.
        PUBLIC SECTION.
          CLASS-METHODS moo IMPORTING bar LIKE sy-msgid DEFAULT sy-msgid.
      ENDCLASS.
      CLASS lcl_bar IMPLEMENTATION.
        METHOD moo.
          WRITE bar.
        ENDMETHOD.
      ENDCLASS.
      FORM form.
        sy-msgid = '123'.
        lcl_bar=>moo( ).
      ENDFORM.
      START-OF-SELECTION.
        PERFORM form.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get().trimEnd()).to.equal("123");
  });

  it("CALL METHOD", async () => {
    const code = `
      CLASS lcl_bar DEFINITION.
        PUBLIC SECTION.
          METHODS name.
      ENDCLASS.
      CLASS lcl_bar IMPLEMENTATION.
        METHOD name.
          WRITE / 'hello'.
        ENDMETHOD.
      ENDCLASS.
      START-OF-SELECTION.
        PERFORM bar.
      FORM bar.
        DATA bar TYPE REF TO lcl_bar.
        CREATE OBJECT bar.
        CALL METHOD bar->name( ).
        CALL METHOD bar->name.
      ENDFORM.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello\nhello");
  });

  it("CALL METHOD with EXPORTING", async () => {
    const code = `
      CLASS lcl_bar DEFINITION.
        PUBLIC SECTION.
          METHODS name IMPORTING foo TYPE i.
      ENDCLASS.
      CLASS lcl_bar IMPLEMENTATION.
        METHOD name.
          WRITE / foo.
        ENDMETHOD.
      ENDCLASS.
      START-OF-SELECTION.
        PERFORM bar.
      FORM bar.
        DATA bar TYPE REF TO lcl_bar.
        CREATE OBJECT bar.
        CALL METHOD bar->name( 1 ).
        CALL METHOD bar->name( foo = 2 ).
        CALL METHOD bar->name EXPORTING foo = 3.
      ENDFORM.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1\n2\n3");
  });

  it("call method in constructor", async () => {
    const code = `
CLASS lclas DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS foobar.
ENDCLASS.

CLASS lclas IMPLEMENTATION.
  METHOD constructor.
    foobar( ).
  ENDMETHOD.
  METHOD foobar.
    WRITE 'hello'.
  ENDMETHOD.
ENDCLASS.

FORM bar.
  DATA cl TYPE REF TO lclas.
  CREATE OBJECT cl.
  ASSERT NOT cl IS INITIAL.
ENDFORM.

START-OF-SELECTION.
  PERFORM bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("method call chain", async () => {
    const code = `
CLASS clas DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS bar1 RETURNING VALUE(ref) TYPE REF TO clas.
    CLASS-METHODS bar2 RETURNING VALUE(val) TYPE string.
ENDCLASS.
CLASS clas IMPLEMENTATION.
  METHOD bar1.
    CREATE OBJECT ref.
  ENDMETHOD.
  METHOD bar2.
    val = 'hello'.
  ENDMETHOD.
ENDCLASS.

FORM moo.
  WRITE clas=>bar1( )->bar2( ).
ENDFORM.

START-OF-SELECTION.
  PERFORM moo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("method parameter uppercase", async () => {
    const code = `
      CLASS cl DEFINITION.
        PUBLIC SECTION.
          CLASS-METHODS name
            IMPORTING
              IV_URL TYPE string.
      ENDCLASS.
      CLASS cl IMPLEMENTATION.
        METHOD name.
          WRITE / iv_url.
          WRITE / IV_URL.
          WRITE / iV_URl.
        ENDMETHOD.
      ENDCLASS.

      FORM bar.
        cl=>name( 'bar' ).
      ENDFORM.

      PERFORM bar.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("bar\nbar\nbar");
  });

  it("testing initialization of variables in constructor, with CALL METHOD", async () => {
    const code = `
      CLASS zcl_super DEFINITION.
        PUBLIC SECTION.
          DATA foo TYPE i.
          METHODS constructor.
      ENDCLASS.

      CLASS zcl_super IMPLEMENTATION.
        METHOD constructor.
          foo = 1.
        ENDMETHOD.
      ENDCLASS.

      CLASS zcl_sub DEFINITION INHERITING FROM zcl_super.
        PUBLIC SECTION.
          METHODS constructor.
      ENDCLASS.

      CLASS zcl_sub IMPLEMENTATION.
        METHOD constructor.
          CALL METHOD super->constructor( ).
          WRITE foo.
        ENDMETHOD.
      ENDCLASS.

      START-OF-SELECTION.
        DATA moo TYPE REF TO zcl_sub.
        CREATE OBJECT moo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("testing initialization of variables in constructor, with CALL METHOD 2", async () => {
    const code = `
CLASS zcl_super DEFINITION.
  PUBLIC SECTION.
    DATA foo TYPE i.
    METHODS constructor.
ENDCLASS.

CLASS zcl_super IMPLEMENTATION.
  METHOD constructor.
    foo = 1.
  ENDMETHOD.
ENDCLASS.

CLASS zcl_sub DEFINITION INHERITING FROM zcl_super.
  PUBLIC SECTION.
    METHODS constructor.
ENDCLASS.

CLASS zcl_sub IMPLEMENTATION.
  METHOD constructor.
    CALL METHOD super->constructor.
    WRITE foo.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA moo TYPE REF TO zcl_sub.
  CREATE OBJECT moo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("1");
  });

  it("attribute case, upper case FOO", async () => {
    const code = `
CLASS zcl_super DEFINITION.
  PUBLIC SECTION.
    DATA foo TYPE i.
    METHODS constructor.
ENDCLASS.

CLASS zcl_super IMPLEMENTATION.
  METHOD constructor.
    me->FOO = 1.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA moo TYPE REF TO zcl_super.
  CREATE OBJECT moo.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("implement interface, method name is js keyword", async () => {
    const code = `
INTERFACE foo.
  METHODS delete.
ENDINTERFACE.
CLASS bar DEFINITION.
  PUBLIC SECTION.
    INTERFACES foo.
ENDCLASS.
CLASS bar IMPLEMENTATION.
  METHOD foo~delete.
  ENDMETHOD.
ENDCLASS.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("method name is js keyword", async () => {
    const code = `
CLASS bar DEFINITION.
  PUBLIC SECTION.
    METHODS delete.
ENDCLASS.
CLASS bar IMPLEMENTATION.
  METHOD delete.
  ENDMETHOD.
ENDCLASS.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("class constructor, set structured var", async () => {
    const code = `
CLASS lcl_bar DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS class_constructor.
    CLASS-DATA: BEGIN OF bar,
                  field TYPE string,
                END OF bar.
ENDCLASS.
CLASS lcl_bar IMPLEMENTATION.
  METHOD class_constructor.
    bar-field = 'abc'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  WRITE lcl_bar=>bar-field.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("abc");
  });

  it("class, alias field from interface, static", async () => {
    const code = `
INTERFACE intf.
  CLASS-DATA bar TYPE i.
ENDINTERFACE.

CLASS clas DEFINITION.
  PUBLIC SECTION.
    INTERFACES intf.
    ALIASES bar FOR intf~bar.
    CLASS-METHODS run.
ENDCLASS.

CLASS clas IMPLEMENTATION.
  METHOD run.
    bar = 2.
    WRITE / bar.
    WRITE / intf~bar.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  clas=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2\n2");
  });

  it("class, alias field from interface, instance", async () => {
    const code = `
INTERFACE intf.
  DATA bar TYPE i.
ENDINTERFACE.

CLASS clas DEFINITION.
  PUBLIC SECTION.
    INTERFACES intf.
    ALIASES bar FOR intf~bar.
    METHODS inst.
    CLASS-METHODS run.
ENDCLASS.

CLASS clas IMPLEMENTATION.
  METHOD inst.
    bar = 2.
    WRITE bar.
  ENDMETHOD.
  METHOD run.
    DATA clas TYPE REF TO clas.
    CREATE OBJECT clas.
    clas->inst( ).
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  clas=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("constant defined in UPPER case", async () => {
    const code = `
CLASS clas DEFINITION.
  PUBLIC SECTION.
    CONSTANTS UPPER TYPE c LENGTH 1 VALUE 'U'.
ENDCLASS.
CLASS clas IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  WRITE clas=>upper.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("U");
  });

  it("static method in interface", async () => {
    const code = `
INTERFACE lif_test.
  CLASS-METHODS main.
ENDINTERFACE.

CLASS lcl_test DEFINITION CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES lif_test.
    CLASS-METHODS main.
ENDCLASS.

CLASS lcl_test IMPLEMENTATION.

  METHOD lif_test~main.
    WRITE 'I am from interface'.
  ENDMETHOD.

  METHOD main.
    WRITE 'I am from class'.
  ENDMETHOD.

ENDCLASS.

START-OF-SELECTION.
  lcl_test=>lif_test~main( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("I am from interface");
  });

  it("\"simple\" importing parameter", async () => {
    const code = `
CLASS lcl_bar DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS bar IMPORTING foo TYPE simple.
ENDCLASS.

CLASS lcl_bar IMPLEMENTATION.
  METHOD bar.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl_bar=>bar( 2 ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("\"numeric\" importing parameter", async () => {
    const code = `
CLASS lcl_bar DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS bar IMPORTING foo TYPE numeric.
ENDCLASS.

CLASS lcl_bar IMPLEMENTATION.
  METHOD bar.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl_bar=>bar( 2 ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("literal passed to an \"xsequence\" importing parameter is its bytes", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS describe
      IMPORTING bytes         TYPE xsequence
      RETURNING VALUE(result) TYPE string.
    CLASS-METHODS describe_value
      IMPORTING VALUE(bytes)  TYPE xsequence
      RETURNING VALUE(result) TYPE string.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD describe.
    DATA t TYPE c LENGTH 1.
    DATA second TYPE xstring.
    DESCRIBE FIELD bytes TYPE t.
    second = bytes+1(1).
    result = |{ t } { xstrlen( bytes ) } { second }|.
  ENDMETHOD.
  METHOD describe_value.
    DATA t TYPE c LENGTH 1.
    DESCRIBE FIELD bytes TYPE t.
    result = |{ t } { xstrlen( bytes ) } { bytes }|.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA x3 TYPE x LENGTH 3 VALUE '010203'.
  WRITE / lcl=>describe( x3 ).
  WRITE / lcl=>describe( '010203' ).
  WRITE / lcl=>describe( \`ABCD\` ).
  WRITE / lcl=>describe_value( '010203' ).
  WRITE / lcl=>describe( bytes = 'A0B1' ).
  WRITE / lcl=>describe_value( '012' ).
  WRITE / lcl=>describe_value( '1' ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed().split("\n")).to.deep.equal(
      ["X 3 02", "X 3 02", "X 2 CD", "X 3 010203", "X 2 B1", "X 2 0120", "X 1 10"]);
  });

  it("empty string literal passed to an \"xsequence\" importing parameter has no bytes", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS len
      IMPORTING bytes         TYPE xsequence
      RETURNING VALUE(result) TYPE i.
    CLASS-METHODS len_value
      IMPORTING VALUE(bytes)  TYPE xsequence
      RETURNING VALUE(result) TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD len.
    result = xstrlen( bytes ).
  ENDMETHOD.
  METHOD len_value.
    DATA kind TYPE c LENGTH 1.
    DATA len TYPE i.
    DESCRIBE FIELD bytes TYPE kind LENGTH len IN BYTE MODE.
    ASSERT kind = 'X'.
    ASSERT len = 0.
    result = xstrlen( bytes ).
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA empty TYPE xstring.
  WRITE / lcl=>len( empty ).
  WRITE / lcl=>len( \`\` ).
  WRITE / lcl=>len_value( \`\` ).
  WRITE / lcl=>len( \`0102\` ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed().split("\n")).to.deep.equal(["0", "0", "0", "2"]);
  });

  it("static method with constant default", async () => {
    const code = `
CLASS lcl_bar DEFINITION.
  PUBLIC SECTION.
    CONSTANTS default_height TYPE i VALUE 3.
    CLASS-METHODS create
      IMPORTING height TYPE i DEFAULT default_height.
ENDCLASS.

CLASS lcl_bar IMPLEMENTATION.
  METHOD create.
    WRITE height.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl_bar=>create( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3");
  });

  it("static method with structured constant default", async () => {
    const code = `
CLASS lcl_bar DEFINITION.
  PUBLIC SECTION.
    CONSTANTS: BEGIN OF defaults,
                 height TYPE i VALUE 3,
               END OF defaults.
    CLASS-METHODS create
      IMPORTING height TYPE i DEFAULT defaults-height.
ENDCLASS.

CLASS lcl_bar IMPLEMENTATION.
  METHOD create.
    WRITE height.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl_bar=>create( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("3");
  });

  it("CONSTANTS VALUE IS INITIAL", async () => {
    const code = `
  CLASS lcl_bar DEFINITION.
  PUBLIC SECTION.
    TYPES:
      BEGIN OF ty_dummy,
        tdate TYPE d,
      END OF ty_dummy.
    CONSTANTS c_dummy TYPE ty_dummy VALUE IS INITIAL.
ENDCLASS.

CLASS lcl_bar IMPLEMENTATION.
ENDCLASS.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("something strange", async () => {
    const zcl_abapgit_ajson = `
CLASS zcl_abapgit_ajson DEFINITION PUBLIC.
ENDCLASS.
CLASS zcl_abapgit_ajson IMPLEMENTATION.
ENDCLASS.`;

    const locals = `INTERFACE lif_kind.
  TYPES ty_kind TYPE c LENGTH 1.
  CONSTANTS: any TYPE ty_kind VALUE 'A'.
ENDINTERFACE.

CLASS lcl_json_serializer DEFINITION FINAL CREATE PRIVATE.
  PUBLIC SECTION.
    CLASS-METHODS class_constructor.
  PRIVATE SECTION.
    CLASS-DATA gv_comma_with_lf TYPE string.
ENDCLASS.

CLASS lcl_json_serializer IMPLEMENTATION.
  METHOD class_constructor.
    gv_comma_with_lf = ',' && cl_abap_char_utilities=>newline.
  ENDMETHOD.
ENDCLASS.`;

    const cl_abap_char_utilities = `CLASS cl_abap_char_utilities DEFINITION PUBLIC.
  PUBLIC SECTION.
    CONSTANTS newline TYPE c LENGTH 1 VALUE '_'.
    CLASS-METHODS class_constructor.
ENDCLASS.
CLASS cl_abap_char_utilities IMPLEMENTATION.
  METHOD class_constructor.
    WRITE '@KERNEL cl_abap_char_utilities.newline.set("\\n");'.
  ENDMETHOD.
ENDCLASS.`;

    const result = await compileFiles([
      {filename: "zcl_abapgit_ajson.clas.abap", contents: zcl_abapgit_ajson},
      {filename: "cl_abap_char_utilities.clas.abap", contents: cl_abap_char_utilities},
      {filename: "zcl_abapgit_ajson.clas.locals_imp.abap", contents: locals},
    ]);

    const js = result.objects[1].chunk.getCode();
    expect(js).to.contain("abap.Classes['CL_ABAP_CHAR_UTILITIES'].newline");
  });

  it("local abstract class, no implementation", async () => {
    const code = `
CLASS lcl_zip DEFINITION ABSTRACT.
  PUBLIC SECTION.
    METHODS read ABSTRACT.
ENDCLASS.

CLASS lcl DEFINITION INHERITING FROM lcl_zip.
  PUBLIC SECTION.
    METHODS read REDEFINITION.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD read.
  ENDMETHOD.
ENDCLASS.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("local subclass, no implementation", async () => {
    const code = `
CLASS lcl_base DEFINITION.
  PUBLIC SECTION.
    DATA name TYPE string.
    METHODS constructor.
ENDCLASS.

CLASS lcl_base IMPLEMENTATION.
  METHOD constructor.
    name = 'base'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_sub DEFINITION INHERITING FROM lcl_base FINAL.
  PUBLIC SECTION.
    DATA extra TYPE i VALUE 2.
ENDCLASS.

START-OF-SELECTION.
  DATA lo_base TYPE REF TO lcl_base.
  DATA lo_sub TYPE REF TO lcl_sub.
  CREATE OBJECT lo_sub.
  WRITE lo_sub->name.
  WRITE lo_sub->extra.
  CREATE OBJECT lo_base TYPE ('LCL_SUB').
  WRITE lo_base->name.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("base2base");
  });

  it("escaped preferred parameter, check valid JS syntax", async () => {
    const code = `
INTERFACE zif_abaplint_code_inspector.
  METHODS run
    IMPORTING
      in1 TYPE string optional
      in2 type string optional
      PREFERRED PARAMETER !in1.
endinterface.

FORM bar.
  DATA li_code_inspector TYPE REF TO zif_abaplint_code_inspector.
  li_code_inspector->run( |sdf| ).
ENDFORM.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("escaped parameter name and escaped variable in method call", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS run
      IMPORTING !foo TYPE abap_bool.
    METHODS create_2040
      IMPORTING !bar TYPE abap_bool
      RETURNING VALUE(ro_reply) TYPE string.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    DATA ro_reply TYPE string.
    ro_reply = create_2040( !bar = !foo ).
    WRITE ro_reply.
  ENDMETHOD.

  METHOD create_2040.
    ro_reply = |hello{ bar }|.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo_obj TYPE REF TO lcl.
  CREATE OBJECT lo_obj.
  lo_obj->run( abap_true ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("helloX");
  });

  it("test escaping of namespace in class constants", async () => {
    const code = `
CLASS /dsdf/sdf DEFINITION.
  PUBLIC SECTION.
    CONSTANTS: BEGIN OF pretty_mode,
                 low_case TYPE string VALUE 'low_case',
               END OF pretty_mode.
ENDCLASS.

CLASS /dsdf/sdf IMPLEMENTATION.
ENDCLASS.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("test escaping of namespace in interface constants", async () => {
    const code = `
INTERFACE /dsdf/sdf.
  CONSTANTS: BEGIN OF pretty_mode,
               low_case TYPE string VALUE 'low_case',
             END OF pretty_mode.
ENDINTERFACE.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("C type input, should accept longer than one char", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS foo IMPORTING s TYPE c.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    WRITE s.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>foo( 'hello' ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("should call super class constructor with identical input", async () => {
    const code = `
CLASS lcl_top DEFINITION.
  PUBLIC SECTION.
    METHODS constructor IMPORTING foo TYPE i.
ENDCLASS.

CLASS lcl_top IMPLEMENTATION.
  METHOD constructor.
    ASSERT foo IS NOT INITIAL.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_sub DEFINITION INHERITING FROM lcl_top.
ENDCLASS.

CLASS lcl_sub IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl_sub.
  CREATE OBJECT ref EXPORTING foo = 2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("constructor call, different input parameter names", async () => {
    const code = `
CLASS lcl_sup DEFINITION.
  PUBLIC SECTION.
    METHODS constructor IMPORTING foo TYPE i.
ENDCLASS.

CLASS lcl_sup IMPLEMENTATION.
  METHOD constructor.
    WRITE foo.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_sub DEFINITION INHERITING FROM lcl_sup.
  PUBLIC SECTION.
    METHODS constructor IMPORTING bar TYPE i.
ENDCLASS.

CLASS lcl_sub IMPLEMENTATION.
  METHOD constructor.
    super->constructor( bar ).
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA sub TYPE REF TO lcl_sub.
  CREATE OBJECT sub EXPORTING bar = 2.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("escape namespace in method name", async () => {
    const intf = `
INTERFACE /dsdf/intf PUBLIC.
  METHODS foo.
ENDINTERFACE.`;
    const clas = `
CLASS /dsdf/clas DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES /dsdf/intf.
ENDCLASS.
CLASS /dsdf/clas IMPLEMENTATION.
  METHOD /dsdf/intf~foo.
    /dsdf/intf~foo( ).
  ENDMETHOD.
ENDCLASS.`;
    const result = await compileFiles([
      {filename: "#dsdf#intf.intf.abap", contents: intf},
      {filename: "#dsdf#clas.clas.abap", contents: clas},
    ]);

    const js = result.objects[1].chunk.getCode();
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("escape namespace in intf attribute", async () => {
    const intf = `
INTERFACE /dsdf/intf PUBLIC.
  DATA bar TYPE i.
ENDINTERFACE.`;
    const clas = `
CLASS /dsdf/clas DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES /dsdf/intf.
    METHODS foo.
ENDCLASS.
CLASS /dsdf/clas IMPLEMENTATION.
  METHOD foo.
    /dsdf/intf~bar = 2.
  ENDMETHOD.
ENDCLASS.`;
    const result = await compileFiles([
      {filename: "#dsdf#intf.intf.abap", contents: intf},
      {filename: "#dsdf#clas.clas.abap", contents: clas},
    ]);

    const js = result.objects[1].chunk.getCode();
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("escape namespace in source", async () => {
    const intf = `
INTERFACE /dsdf/intf PUBLIC.
  CONSTANTS bar TYPE string VALUE 'hi'.
ENDINTERFACE.`;
    const clas = `
CLASS /dsdf/clas DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES /dsdf/intf.
    METHODS foo.
ENDCLASS.
CLASS /dsdf/clas IMPLEMENTATION.
  METHOD foo.
    DATA lv_foo TYPE string.
    CONCATENATE /dsdf/intf=>bar lv_foo INTO lv_foo.
  ENDMETHOD.
ENDCLASS.`;
    const result = await compileFiles([
      {filename: "#dsdf#intf.intf.abap", contents: intf},
      {filename: "#dsdf#clas.clas.abap", contents: clas},
    ]);

    const js = result.objects[1].chunk.getCode();
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("escape namespace in me->, source position", async () => {
    const intf = `
INTERFACE /dsdf/intf PUBLIC.
  DATA bar TYPE string.
ENDINTERFACE.`;
    const clas = `
CLASS /dsdf/clas DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES /dsdf/intf.
    METHODS foo.
ENDCLASS.
CLASS /dsdf/clas IMPLEMENTATION.
  METHOD foo.
    WRITE me->/dsdf/intf~bar.
  ENDMETHOD.
ENDCLASS.`;
    const result = await compileFiles([
      {filename: "#dsdf#intf.intf.abap", contents: intf},
      {filename: "#dsdf#clas.clas.abap", contents: clas},
    ]);

    const js = result.objects[1].chunk.getCode();
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("escape namespace in me->, target position", async () => {
    const intf = `
INTERFACE /dsdf/intf PUBLIC.
  DATA bar TYPE string.
ENDINTERFACE.`;
    const clas = `
CLASS /dsdf/clas DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES /dsdf/intf.
    METHODS foo.
ENDCLASS.
CLASS /dsdf/clas IMPLEMENTATION.
  METHOD foo.
    me->/dsdf/intf~bar = 'hello'.
  ENDMETHOD.
ENDCLASS.`;
    const result = await compileFiles([
      {filename: "#dsdf#intf.intf.abap", contents: intf},
      {filename: "#dsdf#clas.clas.abap", contents: clas},
    ]);

    const js = result.objects[1].chunk.getCode();
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("escape aliased method", async () => {
    const intf = `
INTERFACE /dsdf/intf PUBLIC.
  METHODS method1.
ENDINTERFACE.`;
    const clas = `
CLASS /dsdf/clas DEFINITION PUBLIC.
  PUBLIC SECTION.
    INTERFACES /dsdf/intf.
    ALIASES method1 FOR /dsdf/intf~method1.
ENDCLASS.
CLASS /dsdf/clas IMPLEMENTATION.
  METHOD /dsdf/intf~method1.
  ENDMETHOD.
ENDCLASS.`;
    const result = await compileFiles([
      {filename: "#dsdf#intf.intf.abap", contents: intf},
      {filename: "#dsdf#clas.clas.abap", contents: clas},
    ]);

    const js = result.objects[1].chunk.getCode();
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("local class, default from class constant", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CONSTANTS:
      BEGIN OF gc_actvt,
        create TYPE i VALUE '01',
      END OF gc_actvt.

    CLASS-METHODS check
      IMPORTING
        iv_actvt TYPE i DEFAULT GC_ACTVT-create.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD check.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>check( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("call method, find default parameter name", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS foo IMPORTING foo TYPE i.
    METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    WRITE foo.
  ENDMETHOD.

  METHOD run.
    CALL METHOD foo( 5 ) .
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lo->run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("5");
  });

  it("data with value, static", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-DATA mc_hello TYPE string READ-ONLY VALUE 'hello'.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  WRITE lcl=>mc_hello.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("data with value, instance", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    DATA mc_hello TYPE string READ-ONLY VALUE 'hello'.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA foo TYPE REF TO lcl.
  CREATE OBJECT foo.
  WRITE foo->mc_hello.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it.skip("top level constants in locals imp", async () => {
    const clas = `
CLASS zcl_alint_lexer DEFINITION PUBLIC.
  PUBLIC SECTION.
ENDCLASS.

CLASS zcl_alint_lexer IMPLEMENTATION.
ENDCLASS.`;

    const locals = `
CONSTANTS BEGIN OF mode.
  CONSTANTS normal TYPE i VALUE 1.
  CONSTANTS ping TYPE i VALUE 2.
  CONSTANTS str TYPE i VALUE 3.
CONSTANTS END OF mode.`;

    const result = await compileFiles([
      {filename: "zcl_alint_lexer.clas.abap", contents: clas},
      {filename: "zcl_alint_lexer.clas.locals_imp.abap", contents: locals},
    ]);

    const js = result.objects[1].chunk.getCode();
    expect(js).to.contain("mode");
  });

  it("CONSTANTS in the local include of a class, outside its local classes", async () => {
    const clas = `CLASS zcl_consts DEFINITION PUBLIC CREATE PUBLIC.
  PUBLIC SECTION.
    CLASS-METHODS run RETURNING VALUE(rv) TYPE string.
ENDCLASS.
CLASS zcl_consts IMPLEMENTATION.
  METHOD run.
    rv = gc_msg_class && gc_msg_form.
  ENDMETHOD.
ENDCLASS.`;
    const locals = `
CONSTANTS: gc_msg_class TYPE c LENGTH 4 VALUE 'ZMSG',
           gc_msg_form  TYPE n LENGTH 3 VALUE '001'.`;

    const result = await compileFiles([
      {filename: "zcl_consts.clas.abap", contents: clas},
      {filename: "zcl_consts.clas.locals_imp.abap", contents: locals},
    ]);

    const js = result.objects.map(o => o.chunk.getCode()).join("\n");
    expect(js).to.contain("gc_msg_class");
    expect(js).to.contain("'ZMSG'");
  });

  it("aliased redefinition", async () => {
    const code = `
INTERFACE ifile.
  METHODS getraw RETURNING VALUE(foo) TYPE string.
ENDINTERFACE.

CLASS abstractfile DEFINITION ABSTRACT.
  PUBLIC SECTION.
    INTERFACES ifile.
    ALIASES getraw FOR ifile~getraw.
ENDCLASS.
CLASS abstractfile IMPLEMENTATION.
  METHOD ifile~getraw.
  ENDMETHOD.
ENDCLASS.

CLASS memoryfile DEFINITION INHERITING FROM abstractfile.
  PUBLIC SECTION.
    METHODS getraw REDEFINITION.
ENDCLASS.
CLASS memoryfile IMPLEMENTATION.
  METHOD getraw.
    foo = |hello|.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA mf TYPE REF TO memoryfile.
  CREATE OBJECT mf.
  WRITE mf->getraw( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("hello");
  });

  it("namespace prefixed constant", async () => {
    const code = `
CLASS foo DEFINITION.
  PUBLIC SECTION.
    CONSTANTS: BEGIN OF /foo/bar,
                 msgid TYPE i VALUE 2,
               END OF /foo/bar.
    METHODS m.
ENDCLASS.

CLASS foo IMPLEMENTATION.
  METHOD m.
    DATA foo LIKE /foo/bar.
    foo = /foo/bar.
  ENDMETHOD.
ENDCLASS.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    // check no syntax errors
    await f(abap);
  });

  it("namespaced interface target variable, static", async () => {
    const code = `
INTERFACE /foo/bar.
  CLASS-DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
ENDINTERFACE.

CLASS cls DEFINITION.
  PUBLIC SECTION.
    INTERFACES /foo/bar.
    METHODS m.
ENDCLASS.

CLASS cls IMPLEMENTATION.
  METHOD m.
    DATA wa TYPE i.
    APPEND wa TO /foo/bar~tab.
  ENDMETHOD.
ENDCLASS.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    // check no syntax errors
    await f(abap);
  });

  it("early CHECK in constructor", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS out.
  PRIVATE SECTION.
    DATA val TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD constructor.
    val = 2.
    CHECK val <> 2.
  ENDMETHOD.
  METHOD out.
    WRITE val.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA foo TYPE REF TO lcl.
  CREATE OBJECT foo.
  foo->out( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("doubly implemented sub sub interface classes", async () => {
    const code = `
INTERFACE lif.
  DATA field TYPE i.
ENDINTERFACE.

INTERFACE subif.
  INTERFACES lif.
ENDINTERFACE.

CLASS top DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif.
    METHODS constructor IMPORTING foo TYPE i.
ENDCLASS.
CLASS top IMPLEMENTATION.
  METHOD constructor.
    lif~field = foo.
  ENDMETHOD.
ENDCLASS.

CLASS sub DEFINITION INHERITING FROM top.
  PUBLIC SECTION.
    INTERFACES subif.
ENDCLASS.
CLASS sub IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO sub.
  CREATE OBJECT lo EXPORTING foo = 2.
  WRITE lo->lif~field.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("structured default values", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-DATA:
      BEGIN OF gs_test_data,
        text       TYPE string VALUE 'foo',
        empty_text TYPE string VALUE '',
      END OF gs_test_data.
    CLASS-DATA bar TYPE string VALUE 'bar'.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  WRITE lcl=>gs_test_data-text.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foo");
  });

  it("importing VALUE with redefinition", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS foo IMPORTING VALUE(bar) TYPE abap_bool.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD foo.
  ENDMETHOD.
ENDCLASS.

CLASS sub DEFINITION INHERITING FROM lcl.
  PUBLIC SECTION.
    METHODS foo REDEFINITION.
ENDCLASS.
CLASS sub IMPLEMENTATION.
  METHOD foo.
    bar = abap_true.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO sub.
  CREATE OBJECT lo.
  ASSERT abap_false = ''.
  lo->foo( abap_false ).
  ASSERT abap_false = ''.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("importing VALUE with set", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS run IMPORTING VALUE(foo) TYPE abap_bool DEFAULT abap_false.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
  METHOD run.
    foo = abap_true.
    ASSERT abap_true = 'X'.
    ASSERT abap_false = ''.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it.skip("set static via instance", async () => {
    const code = `
CLASS lcl_static DEFINITION.
  PUBLIC SECTION.
    CLASS-DATA foo TYPE string.
ENDCLASS.
CLASS lcl_static IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl_static.
  CREATE OBJECT ref.
  ref->foo = 'hello'.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Class, simple method call", async () => {
    const code = `
    INTERFACE /tst/test PUBLIC.
      CONSTANTS test_constant TYPE string VALUE 'working'.
    ENDINTERFACE.


    CLASS /tst/cl_test DEFINITION.
      PUBLIC SECTION.
        INTERFACES /tst/test.

        ALIASES test_constant
          FOR /tst/test~test_constant .
        METHODS
                run.
    ENDCLASS.

    CLASS /tst/cl_test IMPLEMENTATION.
      METHOD run.
        WRITE test_constant.
      ENDMETHOD.
    ENDCLASS.

    DATA foo TYPE REF TO /tst/cl_test.
    CREATE OBJECT foo.
    foo->run( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("working");
  });

  it("Class, static attribute accessed via me", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS constructor IMPORTING foobar TYPE i.
    CLASS-DATA foobar TYPE i.
    DATA inst TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD constructor.
    me->foobar = foobar.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA obj TYPE REF TO lcl.
  CREATE OBJECT obj EXPORTING foobar = 2.
  WRITE obj->foobar.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("Class, x generic", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS run IMPORTING foobar TYPE x.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    WRITE foobar.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( 'AABB' ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("AABB");
  });

  it("Class, exporting", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS foo EXPORTING bar TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    bar = 2.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>foo( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Class, generic importing", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS foo IMPORTING bar TYPE csequence OPTIONAL.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    ASSERT bar IS INITIAL.
    ASSERT bar = ''.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>foo( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Class, ref to obj", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS foo IMPORTING bar TYPE REF TO object.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.

  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lo->foo( lo ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Class, optional", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS foo IMPORTING bar TYPE string OPTIONAL.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    ASSERT bar IS INITIAL.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>foo( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Class, convertion char to xstring when calling method", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS foo IMPORTING xstr TYPE xstring.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    DATA int TYPE i.
    int = xstr(2).
    ASSERT int = 4676.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lo->foo( '1244' ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Class, default abap_undefined", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS use_lxe
      IMPORTING iv_yes TYPE abap_bool DEFAULT abap_undefined.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD use_lxe.
    ASSERT iv_yes = abap_undefined.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO lcl.
  CREATE OBJECT lo.
  lo->use_lxe( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Class, changing with default integer", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS moo CHANGING def TYPE i DEFAULT 1.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD moo.
    def = 2.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>moo( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Class, same field input to importing and exporting", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty,
             field TYPE i,
           END OF ty.
    CLASS-METHODS foo IMPORTING bar TYPE ty
                      EXPORTING moo TYPE ty.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    WRITE / bar-field.
    WRITE / moo-field.
    CLEAR moo.
    WRITE / bar-field.
    WRITE / moo-field.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA dat TYPE lcl=>ty.
  dat-field = 2.
  lcl=>foo(
    EXPORTING bar = dat
    IMPORTING moo = dat ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("2\n2\n0\n0");
  });

  it("Class, tables in+out", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES ty TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
    CLASS-METHODS foo IMPORTING bar TYPE ty
                      EXPORTING moo TYPE ty.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    WRITE / lines( bar ).
    WRITE / lines( moo ).
    moo = bar.
    WRITE / lines( bar ).
    WRITE / lines( moo ).
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA dat TYPE lcl=>ty.
  APPEND 'sdfsdfsdf' TO dat.
  lcl=>foo(
    EXPORTING bar = dat
    IMPORTING moo = dat ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("1\n1\n1\n1");
  });

  it("Class, numeric generic, passed char", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS moo IMPORTING foo TYPE numeric.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD moo.
    DATA lv_type TYPE c LENGTH 1.
    DATA lv_decimals TYPE i.
    DESCRIBE FIELD foo TYPE lv_type.
    WRITE / lv_type.
    DESCRIBE FIELD foo DECIMALS lv_decimals.
    WRITE / lv_decimals.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>moo( '11.11' ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("P\n2");
  });

  it("Class, generic p, changing", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS double
      IMPORTING iv TYPE p
      CHANGING  cv TYPE p.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD double.
    cv = iv * 2.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lv_in2 TYPE p LENGTH 8 DECIMALS 2 VALUE '1.25'.
  DATA lv_out2 TYPE p LENGTH 8 DECIMALS 2.
  DATA lv_in0 TYPE p LENGTH 8 DECIMALS 0 VALUE 7.
  DATA lv_out0 TYPE p LENGTH 8 DECIMALS 0.
  lcl=>double( EXPORTING iv = lv_in2 CHANGING cv = lv_out2 ).
  WRITE / |{ lv_out2 }|.
  lcl=>double( EXPORTING iv = lv_in0 CHANGING cv = lv_out0 ).
  WRITE / |{ lv_out0 }|.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("2.50\n14");
  });

  it("Class, generic p, exporting not received", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS run
      EXPORTING ev TYPE p.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    ev = 3.
    WRITE / 'done'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("done");
  });

  it("Class, generic p, optional importing not supplied", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS run
      IMPORTING iv TYPE p OPTIONAL.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    DATA lv_type TYPE c LENGTH 1.
    DATA lv_decimals TYPE i.
    DESCRIBE FIELD iv TYPE lv_type.
    WRITE / lv_type.
    DESCRIBE FIELD iv DECIMALS lv_decimals.
    WRITE / lv_decimals.
    IF iv IS INITIAL.
      WRITE / 'initial'.
    ENDIF.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("P\n0\ninitial");
  });

  it("Class, tables in+out, clear", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES ty TYPE STANDARD TABLE OF string WITH DEFAULT KEY.
    CLASS-METHODS foo IMPORTING bar TYPE ty
                      EXPORTING moo TYPE ty.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD foo.
    WRITE / lines( bar ).
    WRITE / lines( moo ).
    CLEAR moo.
    WRITE / lines( bar ).
    WRITE / lines( moo ).
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA dat TYPE lcl=>ty.
  APPEND 'sdfsdfsdf' TO dat.
  lcl=>foo(
    EXPORTING bar = dat
    IMPORTING moo = dat ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.getTrimmed()).to.equal("1\n1\n0\n0");
  });

  it.skip("Class, inheritence and aliases redefintion", async () => {
    const code = `
INTERFACE lif.
  METHODS get_text.
ENDINTERFACE.

CLASS top DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif.
    ALIASES get_text FOR lif~get_text.
ENDCLASS.
CLASS top IMPLEMENTATION.
  METHOD lif~get_text.
    WRITE 'top'.
  ENDMETHOD.
ENDCLASS.

CLASS middle DEFINITION INHERITING FROM top.
ENDCLASS.
CLASS middle IMPLEMENTATION.
ENDCLASS.

CLASS sub DEFINITION INHERITING FROM middle.
  PUBLIC SECTION.
    METHODS get_text REDEFINITION.
ENDCLASS.
CLASS sub IMPLEMENTATION.
  METHOD get_text.
    WRITE 'sub'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO sub.
  CREATE OBJECT lo.
  lo->get_text( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("sub");
  });

  it("Class, inherited interface alias redefinition", async () => {
    const code = `
INTERFACE lif_message.
  METHODS get_text
    RETURNING
      VALUE(result) TYPE string.
ENDINTERFACE.

CLASS lcl_base DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_message.
    ALIASES get_text FOR lif_message~get_text.
ENDCLASS.

CLASS lcl_base IMPLEMENTATION.
  METHOD lif_message~get_text.
    result = \`base text\`.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_middle DEFINITION
  INHERITING FROM lcl_base.
ENDCLASS.

CLASS lcl_middle IMPLEMENTATION.
ENDCLASS.

CLASS lcl_child DEFINITION
  INHERITING FROM lcl_middle.

  PUBLIC SECTION.
    METHODS get_text REDEFINITION.
ENDCLASS.

CLASS lcl_child IMPLEMENTATION.
  METHOD get_text.
    result = \`child text\`.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA object TYPE REF TO lcl_child.

  object = NEW lcl_child( ).

  ASSERT object->get_text( ) = \`child text\`.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("Class, private method in inheritance", async () => {
    const code = `
CLASS top DEFINITION.
  PUBLIC SECTION.
    METHODS call_a_private_method RETURNING VALUE(result) TYPE string.
  PRIVATE SECTION.
    METHODS my_private_method RETURNING VALUE(result) TYPE string.
ENDCLASS.

CLASS top IMPLEMENTATION.
  METHOD call_a_private_method.
    result = my_private_method( ).
  ENDMETHOD.

  METHOD my_private_method.
    result = 'TOP'.
  ENDMETHOD.
ENDCLASS.

CLASS sub DEFINITION INHERITING FROM top.
  PUBLIC SECTION.
  PRIVATE SECTION.
    METHODS my_private_method RETURNING VALUE(result) TYPE string.
ENDCLASS.

CLASS sub IMPLEMENTATION.
  METHOD my_private_method.
    result = 'SUB'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO sub.
  DATA result TYPE string.
  CREATE OBJECT lo.
  result = lo->call_a_private_method( ).
  WRITE result.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("TOP");
  });

  it("Class, private method in inheritance redefined", async () => {
    const code = `

CLASS top DEFINITION.
  PUBLIC SECTION.
    METHODS call_a_private_method RETURNING VALUE(result) TYPE string.
  PRIVATE SECTION.
    METHODS my_private_method RETURNING VALUE(result) TYPE string.

ENDCLASS.
CLASS top IMPLEMENTATION.
  METHOD call_a_private_method.
    result = my_private_method( ).
  ENDMETHOD.

  METHOD my_private_method.
    result = 'TOP'.
  ENDMETHOD.
ENDCLASS.

CLASS sub DEFINITION INHERITING FROM top.
  PUBLIC SECTION.
    METHODS call_a_private_method REDEFINITION.
  PRIVATE SECTION.
    METHODS my_private_method RETURNING VALUE(result) TYPE string.

ENDCLASS.
CLASS sub IMPLEMENTATION.
  METHOD call_a_private_method.
    result = my_private_method( ).
  ENDMETHOD.

  METHOD my_private_method.
    result = 'SUB'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO sub.
  DATA result TYPE string.
  CREATE OBJECT lo.
  result = lo->call_a_private_method( ).
  WRITE result.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("SUB");
  });

  it("Class, friend access to private method on inherited instance", async () => {
    const code = `
CLASS lcl_friend DEFINITION DEFERRED.

CLASS lcl_super DEFINITION FRIENDS lcl_friend.
  PRIVATE SECTION.
    METHODS meth.
ENDCLASS.

CLASS lcl_child DEFINITION INHERITING FROM lcl_super.
ENDCLASS.

CLASS lcl_friend DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
  PRIVATE SECTION.
    DATA mo_ref TYPE REF TO lcl_super.
ENDCLASS.

CLASS lcl_friend IMPLEMENTATION.
  METHOD constructor.
    mo_ref = NEW lcl_child( ).
    mo_ref->meth( ).
  ENDMETHOD.
ENDCLASS.

CLASS lcl_super IMPLEMENTATION.
  METHOD meth.
    WRITE 'OK'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_child IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA friend TYPE REF TO lcl_friend.
  friend = NEW lcl_friend( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("OK");
  });

  it("static public calling static private", async () => {
    const code = `
CLASS ltcl_test DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS pub.
  PRIVATE SECTION.
    CLASS-METHODS pri.
ENDCLASS.

CLASS ltcl_test IMPLEMENTATION.
  METHOD pub.
    pri( ).
  ENDMETHOD.

  METHOD pri.
    WRITE 2.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  ltcl_test=>pub( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("call method private", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS run.
  PRIVATE SECTION.
    METHODS moo.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    CALL METHOD moo.
  ENDMETHOD.

  METHOD moo.
    WRITE 2.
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

  it("multiple private attributes inherited with same name", async () => {
    const code = `
CLASS top DEFINITION.
  PUBLIC SECTION.
    METHODS call RETURNING VALUE(result) TYPE i.
  PRIVATE SECTION.
    DATA foo TYPE i VALUE 2.
ENDCLASS.
CLASS top IMPLEMENTATION.
  METHOD call.
    result = foo.
  ENDMETHOD.
ENDCLASS.

CLASS sub DEFINITION INHERITING FROM top.
  PUBLIC SECTION.
  PRIVATE SECTION.
    DATA foo TYPE i VALUE 1.
ENDCLASS.
CLASS sub IMPLEMENTATION.
ENDCLASS.

START-OF-SELECTION.
  DATA lo TYPE REF TO sub.
  CREATE OBJECT lo.
  WRITE lo->call( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("2");
  });

  it("private instantiation set private var", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS create RETURNING VALUE(ref) TYPE REF TO lcl.
  PRIVATE SECTION.
    DATA mv TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD create.
    CREATE OBJECT ref.
    ref->mv = 2.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>create( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("private instantiation read private var", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS create RETURNING VALUE(ref) TYPE REF TO lcl.
  PRIVATE SECTION.
    DATA mv TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD create.
    CREATE OBJECT ref.
    WRITE ref->mv.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>create( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("read private via me", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS run.
  PRIVATE SECTION.
    DATA var TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    WRITE me->var.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl.
  CREATE OBJECT ref.
  ref->run( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("attribute friends access, source", async () => {
    const code = `
CLASS fri DEFINITION DEFERRED.

CLASS lcl DEFINITION FRIENDS fri.
  PRIVATE SECTION.
    DATA var TYPE i.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.

CLASS fri DEFINITION .
  PUBLIC SECTION.
    METHODS run.
ENDCLASS.

CLASS fri IMPLEMENTATION.
  METHOD run.
    DATA ref TYPE REF TO lcl.
    CREATE OBJECT ref.
    WRITE / ref->var.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA f TYPE REF TO fri.
  CREATE OBJECT f.
  f->run( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("attribute friends access, target", async () => {
    const code = `
CLASS fri DEFINITION DEFERRED.

CLASS lcl DEFINITION FRIENDS fri.
  PRIVATE SECTION.
    DATA var TYPE i.
ENDCLASS.
CLASS lcl IMPLEMENTATION.
ENDCLASS.

CLASS fri DEFINITION .
  PUBLIC SECTION.
    METHODS run.
ENDCLASS.

CLASS fri IMPLEMENTATION.
  METHOD run.
    DATA ref TYPE REF TO lcl.
    CREATE OBJECT ref.
    ref->var = 2.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA f TYPE REF TO fri.
  CREATE OBJECT f.
  f->run( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("attribute friends access, via structure field, source", async () => {
    const code = `
CLASS lcl_friend_test DEFINITION DEFERRED.

CLASS lcl_target DEFINITION FRIENDS lcl_friend_test.
  PUBLIC SECTION.
    METHODS constructor IMPORTING iv_secret TYPE string.
  PRIVATE SECTION.
    DATA mv_secret_data TYPE string.
ENDCLASS.

CLASS lcl_target IMPLEMENTATION.
  METHOD constructor.
    me->mv_secret_data = iv_secret.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_friend_test DEFINITION.
  PUBLIC SECTION.
    METHODS read_private_attr.
ENDCLASS.

CLASS lcl_friend_test IMPLEMENTATION.
  METHOD read_private_attr.
    TYPES: BEGIN OF ts_struct,
            o_main TYPE REF TO lcl_target,
           END OF ts_struct.

    DATA(ls_struct) = VALUE ts_struct( o_main = NEW #( '123' ) ).

    DATA(lv_extracted) = ls_struct-o_main->mv_secret_data.

    WRITE lv_extracted.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  NEW lcl_friend_test( )->read_private_attr( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("123");
  });

  it("attribute friends access, via structure field, target", async () => {
    const code = `
CLASS lcl_friend_test DEFINITION DEFERRED.

CLASS lcl_target DEFINITION FRIENDS lcl_friend_test.
  PUBLIC SECTION.
    METHODS get RETURNING VALUE(rv_val) TYPE string.
  PRIVATE SECTION.
    DATA mv_secret_data TYPE string.
ENDCLASS.

CLASS lcl_target IMPLEMENTATION.
  METHOD get.
    rv_val = mv_secret_data.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_friend_test DEFINITION.
  PUBLIC SECTION.
    METHODS write_private_attr.
ENDCLASS.

CLASS lcl_friend_test IMPLEMENTATION.
  METHOD write_private_attr.
    TYPES: BEGIN OF ts_struct,
            o_main TYPE REF TO lcl_target,
           END OF ts_struct.

    DATA ls_struct TYPE ts_struct.
    ls_struct-o_main = NEW lcl_target( ).
    ls_struct-o_main->mv_secret_data = 'abc'.

    WRITE ls_struct-o_main->get( ).
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  NEW lcl_friend_test( )->write_private_attr( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("abc");
  });

  it("attribute friends access, via object reference attribute", async () => {
    const code = `
CLASS lcl_friend_test DEFINITION DEFERRED.
CLASS lcl_target DEFINITION DEFERRED.

CLASS lcl_holder DEFINITION.
  PUBLIC SECTION.
    DATA mo_next TYPE REF TO lcl_target.
ENDCLASS.

CLASS lcl_holder IMPLEMENTATION.
ENDCLASS.

CLASS lcl_target DEFINITION FRIENDS lcl_friend_test.
  PRIVATE SECTION.
    DATA mv_secret_data TYPE string.
ENDCLASS.

CLASS lcl_target IMPLEMENTATION.
ENDCLASS.

CLASS lcl_friend_test DEFINITION.
  PUBLIC SECTION.
    METHODS run.
ENDCLASS.

CLASS lcl_friend_test IMPLEMENTATION.
  METHOD run.
    DATA lo_holder TYPE REF TO lcl_holder.
    lo_holder = NEW lcl_holder( ).
    lo_holder->mo_next = NEW lcl_target( ).
    lo_holder->mo_next->mv_secret_data = 'foo'.
    WRITE lo_holder->mo_next->mv_secret_data.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  NEW lcl_friend_test( )->run( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foo");
  });

  it("private attribute via own structure field, inside class", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS run.
  PRIVATE SECTION.
    DATA mv_secret TYPE string.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    TYPES: BEGIN OF ts_struct,
             o_main TYPE REF TO lcl,
           END OF ts_struct.
    DATA ls_struct TYPE ts_struct.
    ls_struct-o_main = me.
    ls_struct-o_main->mv_secret = 'bar'.
    WRITE ls_struct-o_main->mv_secret.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  NEW lcl( )->run( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("bar");
  });

  it("private constant via me", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    METHODS run.
  PRIVATE SECTION.
    CONSTANTS foo TYPE string VALUE 'sdf'.
    DATA bar TYPE string.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    bar = me->foo.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl.
  CREATE OBJECT ref.
  ref->run( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("access private variable via CAST", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS run IMPORTING bar TYPE REF TO object.
  PRIVATE SECTION.
    DATA value TYPE i.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    WRITE / CAST lcl( bar )->value.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA ref TYPE REF TO lcl.
  CREATE OBJECT ref.
  lcl=>run( ref ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("0");
  });

  it("test, alias via interface", async () => {
    const code = `
INTERFACE lif_interface.
  METHODS write_foo.
ENDINTERFACE.

CLASS lcl_class DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_interface.
    ALIASES write_foo FOR lif_interface~write_foo.
ENDCLASS.

CLASS lcl_class IMPLEMENTATION.
  METHOD write_foo.
    WRITE / 'foo'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.

DATA run TYPE REF TO lcl_class.
CREATE OBJECT run.
run->write_foo( ).
run->lif_interface~write_foo( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("foo\nfoo");
  });

  it("super redefinition", async () => {
    const code = `
CLASS lcl_super DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS get_result
      RETURNING VALUE(rv_result) TYPE string.
  PROTECTED SECTION.
    METHODS hook.
    DATA result TYPE string.
ENDCLASS.

CLASS lcl_sub DEFINITION INHERITING FROM lcl_super.
  PROTECTED SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_super IMPLEMENTATION.
  METHOD constructor.
    " ABAP constructor semantics require the superclass implementation here.
    hook( ).
  ENDMETHOD.

  METHOD hook.
    result = 'SUPER'.
  ENDMETHOD.

  METHOD get_result.
    rv_result = result.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_sub IMPLEMENTATION.
  METHOD hook.
    result = 'SUB'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_sub.
  DATA actual TYPE string.

  instance = NEW lcl_sub( ).
  actual = instance->get_result( ).

  WRITE / |Expected SUPER, actual { actual }|.
  ASSERT actual = 'SUPER'.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("Expected SUPER, actual SUPER");
  });

  it("constructor calling own redefinition", async () => {
    const code = `
CLASS lcl_super DEFINITION.
  PUBLIC SECTION.
    METHODS get_result
      RETURNING VALUE(rv_result) TYPE string.
  PROTECTED SECTION.
    METHODS hook.
    DATA result TYPE string.
ENDCLASS.

CLASS lcl_sub DEFINITION INHERITING FROM lcl_super.
  PUBLIC SECTION.
    METHODS constructor.
  PROTECTED SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_super IMPLEMENTATION.
  METHOD hook.
    result = 'SUPER'.
  ENDMETHOD.

  METHOD get_result.
    rv_result = result.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_sub IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    " the class redefines hook itself, so its own implementation runs
    hook( ).
  ENDMETHOD.

  METHOD hook.
    result = 'SUB'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_sub.
  instance = NEW lcl_sub( ).
  WRITE instance->get_result( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("SUB");
  });

  it("super redefinition, called via me->", async () => {
    const code = `
CLASS lcl_super DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS get_result
      RETURNING VALUE(rv_result) TYPE string.
  PROTECTED SECTION.
    METHODS hook.
    DATA result TYPE string.
ENDCLASS.

CLASS lcl_sub DEFINITION INHERITING FROM lcl_super.
  PROTECTED SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_super IMPLEMENTATION.
  METHOD constructor.
    " ABAP constructor semantics require the superclass implementation here.
    me->hook( ).
  ENDMETHOD.

  METHOD hook.
    result = 'SUPER'.
  ENDMETHOD.

  METHOD get_result.
    rv_result = result.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_sub IMPLEMENTATION.
  METHOD hook.
    result = 'SUB'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_sub.
  instance = NEW lcl_sub( ).
  WRITE instance->get_result( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("SUPER");
  });

  it("constructor calling interface method", async () => {
    const code = `
INTERFACE lif_bar.
  METHODS run.
ENDINTERFACE.

CLASS lcl_foo DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_bar.
    METHODS constructor.
ENDCLASS.

CLASS lcl_foo IMPLEMENTATION.
  METHOD constructor.
    lif_bar~run( ).
  ENDMETHOD.

  METHOD lif_bar~run.
    WRITE 'run'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA foo TYPE REF TO lcl_foo.
  foo = NEW lcl_foo( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("run");
  });

  it("constructor calling interface method, functional", async () => {
    const code = `
INTERFACE lif_bar.
  METHODS get
    RETURNING VALUE(rv_result) TYPE string.
ENDINTERFACE.

CLASS lcl_foo DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_bar.
    METHODS constructor.
ENDCLASS.

CLASS lcl_foo IMPLEMENTATION.
  METHOD constructor.
    DATA result TYPE string.
    result = lif_bar~get( ).
    WRITE result.
  ENDMETHOD.

  METHOD lif_bar~get.
    rv_result = 'got'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA foo TYPE REF TO lcl_foo.
  foo = NEW lcl_foo( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("got");
  });

  it("constructor calling aliased interface method", async () => {
    const code = `
INTERFACE lif_bar.
  METHODS run.
ENDINTERFACE.

CLASS lcl_foo DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_bar.
    ALIASES run FOR lif_bar~run.
    METHODS constructor.
ENDCLASS.

CLASS lcl_foo IMPLEMENTATION.
  METHOD constructor.
    run( ).
  ENDMETHOD.

  METHOD lif_bar~run.
    WRITE 'run'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA foo TYPE REF TO lcl_foo.
  foo = NEW lcl_foo( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("run");
  });

  it("super redefinition, called via me-> in a longer chain", async () => {
    const code = `
CLASS lcl_holder DEFINITION.
  PUBLIC SECTION.
    METHODS constructor
      IMPORTING iv_name TYPE string.
    METHODS name
      RETURNING VALUE(rv_name) TYPE string.
  PRIVATE SECTION.
    DATA mv_name TYPE string.
ENDCLASS.

CLASS lcl_super DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS get_result
      RETURNING VALUE(rv_result) TYPE string.
  PROTECTED SECTION.
    METHODS hook
      RETURNING VALUE(ro_holder) TYPE REF TO lcl_holder.
    DATA result TYPE string.
ENDCLASS.

CLASS lcl_sub DEFINITION INHERITING FROM lcl_super.
  PROTECTED SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_holder IMPLEMENTATION.
  METHOD constructor.
    mv_name = iv_name.
  ENDMETHOD.

  METHOD name.
    rv_name = mv_name.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_super IMPLEMENTATION.
  METHOD constructor.
    " only the first call in the chain is on "me", ie. the superclass hook
    result = me->hook( )->name( ).
  ENDMETHOD.

  METHOD hook.
    ro_holder = NEW lcl_holder( 'SUPER' ).
  ENDMETHOD.

  METHOD get_result.
    rv_result = result.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_sub IMPLEMENTATION.
  METHOD hook.
    ro_holder = NEW lcl_holder( 'SUB' ).
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_sub.
  instance = NEW lcl_sub( ).
  WRITE instance->get_result( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("SUPER");
  });

  it("super redefinition, CALL METHOD in constructor", async () => {
    const code = `
CLASS lcl_super DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS get_result
      RETURNING VALUE(rv_result) TYPE string.
  PROTECTED SECTION.
    METHODS hook.
    DATA result TYPE string.
ENDCLASS.

CLASS lcl_sub DEFINITION INHERITING FROM lcl_super.
  PROTECTED SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_super IMPLEMENTATION.
  METHOD constructor.
    CALL METHOD hook.
  ENDMETHOD.

  METHOD hook.
    result = 'SUPER'.
  ENDMETHOD.

  METHOD get_result.
    rv_result = result.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_sub IMPLEMENTATION.
  METHOD hook.
    result = 'SUB'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_sub.
  instance = NEW lcl_sub( ).
  WRITE instance->get_result( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("SUPER");
  });

  it("super redefinition, nested call from constructor", async () => {
    const code = `
CLASS lcl_a DEFINITION.
  PUBLIC SECTION.
    DATA mv_log TYPE string.
    METHODS constructor.
    METHODS run.
  PROTECTED SECTION.
    METHODS m1.
    METHODS m2 IMPORTING iv_text TYPE string RETURNING VALUE(rv_text) TYPE string.
ENDCLASS.

CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
  PROTECTED SECTION.
    METHODS m1 REDEFINITION.
    METHODS m2 REDEFINITION.
ENDCLASS.

CLASS lcl_a IMPLEMENTATION.
  METHOD constructor.
    m1( ).
  ENDMETHOD.
  METHOD run.
    m1( ).
  ENDMETHOD.
  METHOD m1.
    mv_log = mv_log && |A-m1 |.
    mv_log = mv_log && m2( |x| ).
  ENDMETHOD.
  METHOD m2.
    rv_text = |A-m2-{ iv_text }|.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_b IMPLEMENTATION.
  METHOD m1.
    mv_log = mv_log && |B-m1 |.
    mv_log = mv_log && m2( |y| ).
  ENDMETHOD.
  METHOD m2.
    rv_text = |B-m2-{ iv_text }|.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_b.
  CREATE OBJECT instance.
  WRITE / instance->mv_log.
  CLEAR instance->mv_log.
  instance->run( ).
  WRITE / instance->mv_log.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("A-m1 A-m2-x\nB-m1 B-m2-y");
  });

  it("super redefinition, nested calls from constructors on three levels", async () => {
    const code = `
CLASS lcl_a DEFINITION.
  PUBLIC SECTION.
    DATA mv_log TYPE string.
    METHODS constructor.
    METHODS log_hook.
  PROTECTED SECTION.
    METHODS hook RETURNING VALUE(rv_name) TYPE string.
ENDCLASS.

CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
  PUBLIC SECTION.
    METHODS constructor.
  PROTECTED SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_c DEFINITION INHERITING FROM lcl_b.
  PROTECTED SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_a IMPLEMENTATION.
  METHOD constructor.
    log_hook( ).
    IF mv_log IS NOT INITIAL.
      RETURN.
    ENDIF.
    mv_log = 'not reached'.
  ENDMETHOD.
  METHOD log_hook.
    mv_log = mv_log && hook( ).
  ENDMETHOD.
  METHOD hook.
    rv_name = 'A'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_b IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    log_hook( ).
  ENDMETHOD.
  METHOD hook.
    rv_name = 'B'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_c IMPLEMENTATION.
  METHOD hook.
    rv_name = 'C'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_c.
  CREATE OBJECT instance.
  instance->log_hook( ).
  WRITE instance->mv_log.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ABC");
  });

  it("super redefinition, nested call of interface method from constructor", async () => {
    const code = `
INTERFACE lif_hook.
  METHODS hook RETURNING VALUE(rv_name) TYPE string.
ENDINTERFACE.

CLASS lcl_a DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_hook.
    DATA mv_log TYPE string.
    METHODS constructor.
    METHODS log_hook.
ENDCLASS.

CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
  PUBLIC SECTION.
    METHODS lif_hook~hook REDEFINITION.
ENDCLASS.

CLASS lcl_a IMPLEMENTATION.
  METHOD constructor.
    log_hook( ).
  ENDMETHOD.
  METHOD log_hook.
    mv_log = mv_log && lif_hook~hook( ).
  ENDMETHOD.
  METHOD lif_hook~hook.
    rv_name = 'A'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_b IMPLEMENTATION.
  METHOD lif_hook~hook.
    rv_name = 'B'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_b.
  CREATE OBJECT instance.
  instance->log_hook( ).
  WRITE instance->mv_log.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("AB");
  });

  it("super redefinition, call from another object while the constructor runs", async () => {
    const code = `
CLASS lcl_a DEFINITION DEFERRED.

CLASS lcl_helper DEFINITION.
  PUBLIC SECTION.
    CLASS-METHODS call IMPORTING io_a TYPE REF TO lcl_a RETURNING VALUE(rv_name) TYPE string.
ENDCLASS.

CLASS lcl_a DEFINITION.
  PUBLIC SECTION.
    DATA mv_log TYPE string.
    METHODS constructor.
    METHODS hook RETURNING VALUE(rv_name) TYPE string.
ENDCLASS.

CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
  PUBLIC SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_helper IMPLEMENTATION.
  METHOD call.
    rv_name = io_a->hook( ).
  ENDMETHOD.
ENDCLASS.

CLASS lcl_a IMPLEMENTATION.
  METHOD constructor.
    mv_log = lcl_helper=>call( me ).
  ENDMETHOD.
  METHOD hook.
    rv_name = 'A'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_b IMPLEMENTATION.
  METHOD hook.
    rv_name = 'B'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_b.
  CREATE OBJECT instance.
  instance->mv_log = instance->mv_log && lcl_helper=>call( instance ).
  WRITE instance->mv_log.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("AB");
  });

  it("super redefinition, nested dynamic call from constructor", async () => {
    const code = `
CLASS lcl_a DEFINITION.
  PUBLIC SECTION.
    DATA mv_log TYPE string.
    METHODS constructor.
    METHODS log_hook.
    METHODS hook.
ENDCLASS.

CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
  PUBLIC SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_a IMPLEMENTATION.
  METHOD constructor.
    log_hook( ).
  ENDMETHOD.
  METHOD log_hook.
    CALL METHOD me->('HOOK').
  ENDMETHOD.
  METHOD hook.
    mv_log = mv_log && 'A'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_b IMPLEMENTATION.
  METHOD hook.
    mv_log = mv_log && 'B'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_b.
  CREATE OBJECT instance.
  instance->log_hook( ).
  WRITE instance->mv_log.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("AB");
  });

  it("super redefinition, interface method implemented under its alias in the superclass", async () => {
    const code = `
INTERFACE lif_hook.
  METHODS hook.
ENDINTERFACE.

CLASS lcl_a DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_hook.
    ALIASES hook FOR lif_hook~hook.
    DATA mv_log TYPE string.
    METHODS constructor.
    METHODS log_hook.
ENDCLASS.

CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
  PUBLIC SECTION.
    METHODS lif_hook~hook REDEFINITION.
ENDCLASS.

CLASS lcl_a IMPLEMENTATION.
  METHOD constructor.
    log_hook( ).
  ENDMETHOD.
  METHOD log_hook.
    hook( ).
  ENDMETHOD.
  METHOD hook.
    mv_log = mv_log && 'A'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_b IMPLEMENTATION.
  METHOD lif_hook~hook.
    mv_log = mv_log && 'B'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_b.
  CREATE OBJECT instance.
  instance->log_hook( ).
  WRITE instance->mv_log.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("AB");
  });

  it("super redefinition, interface method redefined under its alias", async () => {
    const code = `
INTERFACE lif_hook.
  METHODS hook.
ENDINTERFACE.

CLASS lcl_a DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_hook.
    ALIASES hook FOR lif_hook~hook.
    DATA mv_log TYPE string.
    METHODS constructor.
    METHODS log_hook.
ENDCLASS.

CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
  PUBLIC SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_a IMPLEMENTATION.
  METHOD constructor.
    log_hook( ).
  ENDMETHOD.
  METHOD log_hook.
    lif_hook~hook( ).
  ENDMETHOD.
  METHOD lif_hook~hook.
    mv_log = mv_log && 'A'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_b IMPLEMENTATION.
  METHOD hook.
    mv_log = mv_log && 'B'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_b.
  CREATE OBJECT instance.
  instance->log_hook( ).
  WRITE instance->mv_log.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("AB");
  });

  it("super redefinition, method abstract in the class under construction", async () => {
    // on SAP: CX_SY_DYN_CALL_ILLEGAL_METHOD, "An attempt was made in class LCL_A to call
    // non-implemented method HOOK", runtime error CALL_METHOD_NOT_IMPLEMENTED if not caught
    const code = `
CLASS cx_root DEFINITION ABSTRACT PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.

CLASS cx_sy_dyn_call_illegal_method DEFINITION PUBLIC INHERITING FROM cx_root.
  PUBLIC SECTION.
    DATA classname TYPE string.
    DATA methodname TYPE string.
    METHODS constructor IMPORTING classname TYPE string OPTIONAL methodname TYPE string OPTIONAL.
ENDCLASS.
CLASS cx_sy_dyn_call_illegal_method IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    me->classname = classname.
    me->methodname = methodname.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_a DEFINITION ABSTRACT.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS hook ABSTRACT.
ENDCLASS.

CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
  PUBLIC SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_a IMPLEMENTATION.
  METHOD constructor.
    hook( ).
  ENDMETHOD.
ENDCLASS.

CLASS lcl_b IMPLEMENTATION.
  METHOD hook.
    WRITE 'B'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_b.
  DATA lx TYPE REF TO cx_sy_dyn_call_illegal_method.
  TRY.
      CREATE OBJECT instance.
      WRITE 'no exception'.
    CATCH cx_sy_dyn_call_illegal_method INTO lx.
      WRITE lx->classname.
      WRITE lx->methodname.
  ENDTRY.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("LCL_AHOOK");
  });

  it("super redefinition, method abstract in the class under construction, without the exception class", async () => {
    const code = `
CLASS lcl_a DEFINITION ABSTRACT.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS hook ABSTRACT.
ENDCLASS.

CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
  PUBLIC SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_a IMPLEMENTATION.
  METHOD constructor.
    hook( ).
  ENDMETHOD.
ENDCLASS.

CLASS lcl_b IMPLEMENTATION.
  METHOD hook.
    WRITE 'B'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_b.
  CREATE OBJECT instance.`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    let message = "";
    try {
      await f(abap);
    } catch (e: any) {
      message = e.message;
    }
    expect(message).to.equal("CX_SY_DYN_CALL_ILLEGAL_METHOD not found, LCL_A->HOOK is not implemented");
    expect(abap.console.get()).to.equal("");
  });

  it("super redefinition, constructor ends with an exception", async () => {
    // the object stays reachable via gr_last, it must no longer count as under construction
    const code = `
CLASS cx_root DEFINITION ABSTRACT PUBLIC.
ENDCLASS.
CLASS cx_root IMPLEMENTATION.
ENDCLASS.

CLASS lcx_stop DEFINITION INHERITING FROM cx_root.
ENDCLASS.
CLASS lcx_stop IMPLEMENTATION.
ENDCLASS.

CLASS lcl_a DEFINITION.
  PUBLIC SECTION.
    CLASS-DATA gr_last TYPE REF TO lcl_a.
    METHODS constructor RAISING lcx_stop.
    METHODS hook.
ENDCLASS.

CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
  PUBLIC SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_a IMPLEMENTATION.
  METHOD constructor.
    gr_last = me.
    hook( ).
    RAISE EXCEPTION TYPE lcx_stop.
  ENDMETHOD.
  METHOD hook.
    WRITE 'A'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_b IMPLEMENTATION.
  METHOD hook.
    WRITE 'B'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_b.
  TRY.
      CREATE OBJECT instance.
    CATCH lcx_stop.
      WRITE '-'.
  ENDTRY.
  lcl_a=>gr_last->hook( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("A-B");
  });

  it("super redefinition, variable named like the class in the redefinition", async () => {
    const code = `
CLASS lcl_a DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
    METHODS hook.
ENDCLASS.

CLASS lcl_b DEFINITION INHERITING FROM lcl_a.
  PUBLIC SECTION.
    METHODS hook REDEFINITION.
ENDCLASS.

CLASS lcl_a IMPLEMENTATION.
  METHOD constructor.
    hook( ).
  ENDMETHOD.
  METHOD hook.
    WRITE 'A'.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_b IMPLEMENTATION.
  METHOD hook.
    DATA lcl_b TYPE i.
    WRITE 'B'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA instance TYPE REF TO lcl_b.
  CREATE OBJECT instance.
  instance->hook( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("AB");
  });

  it("constructor calling builtin methods", async () => {
    const code = `
CLASS lcl_foo DEFINITION.
  PUBLIC SECTION.
    METHODS constructor.
ENDCLASS.

CLASS lcl_foo IMPLEMENTATION.
  METHOD constructor.
    DATA tab TYPE STANDARD TABLE OF i WITH DEFAULT KEY.
    APPEND 2 TO tab.
    WRITE / strlen( 'abcd' ).
    WRITE / lines( tab ).
    WRITE / condense( |  bar  | ).
    IF line_exists( tab[ table_line = 2 ] ).
      WRITE / 'exists'.
    ENDIF.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA foo TYPE REF TO lcl_foo.
  foo = NEW lcl_foo( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("4\n1\nbar\nexists");
  });

  it("ALIASES with UPPERCASE interface name, structured constant", async () => {
    const code = `
INTERFACE lif_test_aliases.
  CONSTANTS: BEGIN OF mc_example,
               one TYPE string VALUE 'one',
               two TYPE string VALUE 'two',
             END OF mc_example.
  METHODS test.
ENDINTERFACE.

CLASS lcl_aliases DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif_test_aliases.
    ALIASES mc_example FOR LIF_TEST_ALIASES~mc_example.
ENDCLASS.

CLASS lcl_aliases IMPLEMENTATION.
  METHOD lif_test_aliases~test.
    WRITE mc_example-one.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  DATA lo_test TYPE REF TO lif_test_aliases.
  lo_test = NEW lcl_aliases( ).
  lo_test->test( ).`;

    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("one");
  });

  it("structured constant, namespaced components", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CONSTANTS: BEGIN OF gc,
                 /foo/comp TYPE string VALUE 'ns',
                 BEGIN OF /foo/sub,
                   /foo/deep TYPE string VALUE 'd' & 'p',
                 END OF /foo/sub,
                 plain TYPE string VALUE 'pl',
               END OF gc.
    CLASS-METHODS m RETURNING VALUE(r) TYPE string.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD m.
    r = gc-/foo/comp.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  WRITE / lcl=>m( ).
  WRITE / lcl=>gc-/foo/sub-/foo/deep.
  WRITE / lcl=>gc-plain.`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
    expect(abap.console.get()).to.equal("ns\ndp\npl");
  });

  it("structured constant, LIKE and VALUE another structured constant", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CONSTANTS: BEGIN OF source,
                 a TYPE i VALUE 7,
                 b TYPE c LENGTH 2 VALUE 'xy',
               END OF source.
    CONSTANTS copy LIKE source VALUE source.
    CLASS-METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    ASSERT copy-a = 7.
    ASSERT copy-b = 'xy'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("structured constant, TYPE and VALUE another structured constant", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty,
             a TYPE i,
             b TYPE c LENGTH 2,
           END OF ty.
    CONSTANTS: BEGIN OF source,
                 a TYPE i VALUE 7,
                 b TYPE c LENGTH 2 VALUE 'xy',
               END OF source.
    CONSTANTS copy TYPE ty VALUE source.
    CLASS-METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    ASSERT copy-a = 7.
    ASSERT copy-b = 'xy'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("structured constant, TYPE and VALUE another structured constant, other component names", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty,
             b TYPE i,
             a TYPE c LENGTH 2,
           END OF ty.
    CONSTANTS: BEGIN OF source,
                 a TYPE i VALUE 7,
                 b TYPE c LENGTH 2 VALUE 'xy',
               END OF source.
    CONSTANTS copy TYPE ty VALUE source.
    CLASS-METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    ASSERT copy-b = 7.
    ASSERT copy-a = 'xy'.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("structured constant, TYPE and VALUE another structured constant, fewer components", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty,
             z TYPE i,
           END OF ty.
    CONSTANTS: BEGIN OF source,
                 a TYPE i VALUE 7,
                 b TYPE c LENGTH 2 VALUE 'xy',
               END OF source.
    CONSTANTS copy TYPE ty VALUE source.
    CLASS-METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    ASSERT copy-z = 7.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("structured constant, VALUE another structured constant, other nested structure", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty_more,
             a TYPE i,
             BEGIN OF sub,
               q TYPE i,
               w TYPE i,
               z TYPE i,
             END OF sub,
             e TYPE i,
           END OF ty_more.
    TYPES: BEGIN OF ty_less,
             a TYPE i,
             BEGIN OF sub,
               q TYPE i,
             END OF sub,
             e TYPE i,
           END OF ty_less.
    CONSTANTS: BEGIN OF source,
                 a TYPE i VALUE 7,
                 BEGIN OF sub,
                   q TYPE i VALUE 1,
                   w TYPE i VALUE 2,
                 END OF sub,
                 e TYPE i VALUE 9,
               END OF source.
    CONSTANTS more TYPE ty_more VALUE source.
    CONSTANTS less TYPE ty_less VALUE source.
    CLASS-METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    ASSERT more-a = 7.
    ASSERT more-sub-q = 1.
    ASSERT more-sub-w = 2.
    ASSERT more-sub-z = 9.
    ASSERT more-e = 0.
    ASSERT less-a = 7.
    ASSERT less-sub-q = 1.
    ASSERT less-e = 2.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("structured constant, VALUE another structured constant, flat and longer", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty_flat,
             a TYPE i,
             q TYPE i,
             w TYPE i,
             e TYPE i,
           END OF ty_flat.
    TYPES: BEGIN OF ty_long,
             a TYPE i,
             q TYPE i,
             w TYPE i,
             e TYPE i,
             x TYPE i,
             y TYPE i,
           END OF ty_long.
    CONSTANTS: BEGIN OF source,
                 a TYPE i VALUE 7,
                 BEGIN OF sub,
                   q TYPE i VALUE 1,
                   w TYPE i VALUE 2,
                 END OF sub,
                 e TYPE i VALUE 9,
               END OF source.
    CONSTANTS flat TYPE ty_flat VALUE source.
    CONSTANTS long TYPE ty_long VALUE source.
    CLASS-METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    ASSERT flat-a = 7.
    ASSERT flat-q = 1.
    ASSERT flat-w = 2.
    ASSERT flat-e = 9.
    ASSERT long-a = 7.
    ASSERT long-e = 9.
    ASSERT long-x = 0.
    ASSERT long-y = 0.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("structured constant, VALUE another structured constant, INCLUDE TYPE AS", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty_include,
             x TYPE i,
             y TYPE i,
           END OF ty_include.
    TYPES: BEGIN OF ty,
             a TYPE i.
             INCLUDE TYPE ty_include AS g.
    TYPES:   z TYPE i,
           END OF ty.
    CONSTANTS: BEGIN OF source,
                 a TYPE i VALUE 7,
                 x TYPE i VALUE 1,
                 y TYPE i VALUE 2,
                 z TYPE i VALUE 9,
               END OF source.
    CONSTANTS group TYPE ty VALUE source.
    CONSTANTS back LIKE source VALUE group.
    CLASS-METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    ASSERT group-a = 7.
    ASSERT group-g-x = 1.
    ASSERT group-y = 2.
    ASSERT group-z = 9.
    ASSERT back-a = 7.
    ASSERT back-x = 1.
    ASSERT back-y = 2.
    ASSERT back-z = 9.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("structured constant, VALUE a nested structure, and a copy of a copy", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CONSTANTS: BEGIN OF source,
                 a TYPE i VALUE 7,
                 BEGIN OF sub,
                   b TYPE i VALUE 3,
                 END OF sub,
               END OF source.
    CONSTANTS copy LIKE source VALUE source.
    CONSTANTS again LIKE copy VALUE lcl=>copy.
    CONSTANTS sub LIKE source-sub VALUE again-sub.
    CLASS-METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    ASSERT again-a = 7.
    ASSERT again-sub-b = 3.
    ASSERT sub-b = 3.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("structured constant, VALUE a structured constant of an interface", async () => {
    const code = `
INTERFACE lif.
  CONSTANTS: BEGIN OF source,
               a TYPE i VALUE 7,
             END OF source.
ENDINTERFACE.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    INTERFACES lif.
    CONSTANTS copy1 LIKE lif=>source VALUE lif=>source.
    CONSTANTS copy2 LIKE lif~source VALUE lif~source.
    CLASS-METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    ASSERT copy1-a = 7.
    ASSERT copy2-a = 7.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("static attribute, VALUE a structured constant, copied by value", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CONSTANTS: BEGIN OF source,
                 a TYPE i VALUE 7,
                 b TYPE c LENGTH 2 VALUE 'xy',
               END OF source.
    CLASS-DATA copy LIKE source VALUE source.
    CLASS-METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    ASSERT copy-a = 7.
    copy-a = 9.
    ASSERT source-a = 7.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("structured constant, VALUE a structured constant behind a reference", async () => {
    const code = `
CLASS lcl_source DEFINITION.
  PUBLIC SECTION.
    CONSTANTS: BEGIN OF source,
                 a TYPE i VALUE 7,
                 BEGIN OF sub,
                   b TYPE i VALUE 3,
                 END OF sub,
               END OF source.
ENDCLASS.

CLASS lcl_source IMPLEMENTATION.
ENDCLASS.

CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CLASS-DATA ref TYPE REF TO lcl_source.
    CLASS-DATA: BEGIN OF group,
                  ref TYPE REF TO lcl_source,
                END OF group.
    CONSTANTS copy LIKE lcl_source=>source VALUE ref->source.
    CONSTANTS sub LIKE lcl_source=>source-sub VALUE ref->source-sub.
    CONSTANTS qualified LIKE lcl_source=>source VALUE lcl=>ref->source.
    CONSTANTS component LIKE lcl_source=>source-sub VALUE lcl=>group-ref->source-sub.
    CLASS-METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    ASSERT copy-a = 7.
    ASSERT copy-sub-b = 3.
    ASSERT sub-b = 3.
    ASSERT qualified-a = 7.
    ASSERT qualified-sub-b = 3.
    ASSERT component-b = 3.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

  it("constants in a method, VALUE a constant behind a reference", async () => {
    const code = `
CLASS lcl DEFINITION.
  PUBLIC SECTION.
    CONSTANTS: BEGIN OF source,
                 a TYPE i VALUE 7,
               END OF source.
    CONSTANTS text TYPE c LENGTH 2 VALUE 'xy'.
    CLASS-METHODS run.
ENDCLASS.

CLASS lcl IMPLEMENTATION.
  METHOD run.
    DATA ref TYPE REF TO lcl.
    CONSTANTS copy LIKE lcl=>source VALUE ref->source.
    CONSTANTS number TYPE i VALUE ref->source-a.
    DATA text TYPE c LENGTH 2 VALUE ref->text.
    CONSTANTS: BEGIN OF group,
                 a TYPE i VALUE ref->source-a,
                 b TYPE i VALUE number,
                 c TYPE c LENGTH 2 VALUE lcl=>text,
               END OF group.
    DATA: BEGIN OF row,
            a TYPE i VALUE ref->source-a,
          END OF row.
    ASSERT copy-a = 7.
    ASSERT number = 7.
    ASSERT text = 'xy'.
    ASSERT group-a = 7.
    ASSERT group-b = 7.
    ASSERT group-c = 'xy'.
    ASSERT row-a = 7.
  ENDMETHOD.
ENDCLASS.

START-OF-SELECTION.
  lcl=>run( ).`;
    const js = await run(code);
    const f = new AsyncFunction("abap", js);
    await f(abap);
  });

});
