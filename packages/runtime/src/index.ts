import {Context} from "./context";
import {OffsetLength} from "./offset_length";
import {Statements} from "./statements";
import {templateFormatting} from "./template_formatting";
import * as builtin from "./builtin";
import * as compare from "./compare";
import * as DB from "./db/db";
import * as operators from "./operators";
import * as RFC from "./rfc";
import * as types from "./types";
import {expandIN} from "./expand_in";
import {expandDynamic} from "./expand_dynamic";
import {dynamicOrderBy} from "./dynamic_order_by";
import {sqlEscape} from "./sql_escape";
import {ClassicError} from "./classic_error";
import {Console} from "./console/console";
import {StandardOutConsole} from "./console/standard_out_console";
import {MemoryConsole} from "./console/memory_console";
import {buildDbTableName} from "./prefix";
import {IntegerFactory} from "./integer_factory";
import {dynamicCallLookup, dynamicClassLookup} from "./dynamic_call_lookup";
import {CharacterFactory} from "./character_factory";
import {ABAPEventing} from "./abap_eventing";
import {isLineNotFound} from "./is_line_not_found";
import {setMethodResult} from "./set_method_result";
import {parametersCall} from "./parameters_call";
import {alphaIn} from "./alpha";
import {DatasetHost} from "./dataset/dataset";
import {throwRefIsInitial} from "./throw_error";

export {RFC, types, DB, MemoryConsole};
export type {DatasetHost, DatasetHandle, DatasetMode} from "./dataset/dataset";
export {MemoryDataset} from "./dataset/memory_dataset";

export type RuntimeDatabaseOptions = {
  /* prefix all operations with schema*/
  schemaPrefix?: string,
  /* prefix all database tables */
  tablePrefix?: string,
  /* map field names to case sensitive, postgres is case sensitive, and ABAP
     can have special characters in table names, "field" must be in lower case */
  // fieldNameMap?: {[table: string]: {[field: string]: string}},
};

export type RuntimeOptions = {
  console?: Console,
  database?: RuntimeDatabaseOptions,
  /* the file system DATASET statements read and write; without one they throw */
  dataset?: DatasetHost,
};

export class ABAP {
// global objects
  public Classes: {[name: string]: any} = {};
  public Forms: {[name: string]: any} = {};
  public DDIC: {[name: string]: any} = {};
  public FunctionModules: {[name: string]: any} = {};
  public Interfaces: {[name: string]: any} = {};
  public MSAG: {[name: string]: any} = {};
  public OA2P: {[name: string]: any} = {};
  public SMIM: {[name: string]: any} = {};
  public TypePools: {[name: string]: any} = {};
  public W3MI: {[name: string]: any} = {};

  public internalIdCounter = 1;

// stuff for runtime
  public statements;
  public types = types;
  public builtin = builtin;
  public operators = operators;
  public compare = compare;

  public readonly console: Console;
  public OffsetLength = OffsetLength;
  public templateFormatting = templateFormatting;
  public expandIN = expandIN;
  public expandDynamic = expandDynamic;
  public dynamicOrderBy = dynamicOrderBy;
  public sqlEscape = sqlEscape;
  public isLineNotFound = isLineNotFound;
  public setMethodResult = setMethodResult;
  public buildDbTableName = buildDbTableName;
  public ClassicError = ClassicError;
  public dynamicCallLookup = dynamicCallLookup;
  public dynamicClassLookup = dynamicClassLookup;
  public parametersCall = parametersCall;
  public eventing = new ABAPEventing();
  public alphaIn = alphaIn;
  public throwRefIsInitial = throwRefIsInitial;

  public IntegerFactory = IntegerFactory;
  public CharacterFactory = CharacterFactory;

  public readonly context: Context;
  public readonly dbo: RuntimeDatabaseOptions;

  public constructor(input?: RuntimeOptions) {
    this.context = new Context();
    this.console = input?.console ? input?.console : new StandardOutConsole();
    this.context.console = this.console;
    this.context.dataset = input?.dataset;

    this.dbo = input?.database || {schemaPrefix: "", tablePrefix: ""};
    if (this.dbo.schemaPrefix === undefined) {
      this.dbo.schemaPrefix = "";
    }
    if (this.dbo.tablePrefix === undefined) {
      this.dbo.tablePrefix = "";
    }

    this.statements = new Statements(this.context);

    // todo, this should not be a singleton, it should be part of this instance
    // todo, move to context
    builtin.sy.get().subrc.set(0);
    builtin.sy.get().tabix.set(0);
    builtin.sy.get().index.set(0);
    this.beginDialogStep();
  }

  /** Sets sy-datum, sy-uzeit, sy-datlo and sy-timlo to the current time, as a system does at
   *  the start of each dialog step. A long-lived host (a server, a browser page) calls this
   *  before each unit of work, eg. each request, else the fields keep the time of construction
   *  or of the last GET TIME. Within the step the fields stay fixed until GET TIME runs. */
  public beginDialogStep(): void {
    this.statements.getTime({sy: builtin.sy});
  }
}
