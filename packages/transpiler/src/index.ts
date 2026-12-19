import * as abaplint from "@abaplint/core";
import {Validation, config} from "./validation";
import {UniqueIdentifier} from "./unique_identifier";
import {UnitTest} from "./unit_test";
import {IFile, IOutput, IProgress, ITranspilerOptions, IOutputFile, UnknownTypesEnum} from "./types";
import {Chunk} from "./chunk";
import {DatabaseSetupResult} from "./db/database_setup_result";
import {DatabaseSetup} from "./db";
import {HandleTable} from "./handlers/handle_table";
import {HandleABAP} from "./handlers/handle_abap";
import {HandleDataElement} from "./handlers/handle_data_element";
import {HandleTableType} from "./handlers/handle_table_type";
import {HandleView} from "./handlers/handle_view";
import {HandleDataDefinition} from "./handlers/handle_data_definition";
import {CDSMetadata} from "./cds_metadata";
import {HandleEnqu} from "./handlers/handle_enqu";
import {HandleTypePool} from "./handlers/handle_type_pool";
import {HandleW3MI} from "./handlers/handle_w3mi";
import {HandleSMIM} from "./handlers/handle_smim";
import {HandleMSAG} from "./handlers/handle_msag";
import {HandleOA2P} from "./handlers/handle_oa2p";
import {HandleFUGR} from "./handlers/handle_fugr";
import {Initialization} from "./initialization";
import {DDIC_TYPES, OutputLayout, OutputFolders} from "./output_layout";

export {OutputLayout, OutputFolders, importPath, DDIC_MODULE} from "./output_layout";

export {config, ITranspilerOptions, IFile, IProgress, IOutputFile, IOutput,
  UnknownTypesEnum, Chunk, DatabaseSetupResult};

/** Thrown by Transpiler.run() when the registry does not validate. The message
 * is every issue formatted as "key, text, filename:row", one per line; the
 * issues themselves are kept so a host can show them without parsing the text. */
export class TranspilerValidationError extends Error {
  public readonly issues: readonly abaplint.Issue[];

  public constructor(issues: readonly abaplint.Issue[]) {
    const messages = issues.map(i => i.getKey() + ", " +
      i.getMessage() + ", " +
      i.getFilename() + ":" +
      i.getStart().getRow());
    super(messages.join("\n"));
    // both not enumerable: the CLI prints the error with console.log, which
    // would otherwise list them after the stack, the issues as a dump of
    // every Issue object
    Object.defineProperty(this, "name", {value: "TranspilerValidationError", enumerable: false, writable: true, configurable: true});
    Object.defineProperty(this, "issues", {value: issues, enumerable: false, writable: false});
  }
}

export class Transpiler {
  private readonly options: ITranspilerOptions | undefined;

  public constructor(options?: ITranspilerOptions) {
    this.options = options;
    if (this.options === undefined) {
      this.options = {};
    }
    if (this.options.unknownTypes === undefined) {
      this.options.unknownTypes = UnknownTypesEnum.compileError;
    }
  }

  // workaround for web/webpack
  public async runRaw(files: IFile[]): Promise<IOutput> {
    const memory = files.map(f => new abaplint.MemoryFile(f.filename, f.contents));
    const reg: abaplint.IRegistry = new abaplint.Registry().addFiles(memory);
    return this.run(reg);
  }

  /** Transpiles the registry. The transpiler installs its own abaplint
   * configuration (OpenABAP syntax, its rule set) on the registry for the
   * duration of the run and puts the caller's configuration back before
   * returning, also when it throws. setConfig() marks every object dirty, so
   * the registry is left unparsed: abaplint parses it again with the restored
   * configuration on the next findIssues() or parse(). */
  public async run(reg: abaplint.IRegistry, progress?: IProgress, folders?: OutputFolders): Promise<IOutput> {
    const previousConfig = reg.getConfig();
    try {
      return await this.runWithTranspilerConfig(reg, progress, folders);
    } finally {
      reg.setConfig(previousConfig);
    }
  }

  private async runWithTranspilerConfig(reg: abaplint.IRegistry, progress?: IProgress, folders?: OutputFolders): Promise<IOutput> {
    // Validation installs the transpiler configuration and findIssues() parses
    // dirty registries. Parsing before that would be wasted because setConfig()
    // marks every registry object dirty again.
    this.validate(reg);
    const layout = new OutputLayout(reg, folders);

    const dbSetup = new DatabaseSetup(reg).run(this.options);

    const output: IOutput = {
      objects: [],
      unitTestScript: new UnitTest(layout).unitTestScript(reg, this.options?.skip),
      unitTestScriptOpen: new UnitTest(layout).unitTestScriptOpen(reg, this.options?.skip),
      initializationScript: "",
      initializationScript2: "",
      databaseSetup: dbSetup,
      reg: reg,
    };

    const cdsMetadata = new CDSMetadata(reg);
    const skipped = new Map<string, number>();
    progress?.set(reg.getObjectCount().total, "Building");
    for (const obj of reg.getObjects()) {
      await progress?.tick("Building, " + obj.getName());
      // the temporary names ("unique1", ..., and the DO/WHILE sy-index backups
      // "indexBackup1", ...) are local to the module an object becomes, so each
      // object numbers its own: its output then depends on the registry alone,
      // not on the objects built before it or on an earlier run in the same process
      UniqueIdentifier.reset();
      UniqueIdentifier.resetIndexBackup();
      if (obj instanceof abaplint.Objects.TypePool) {
        output.objects.push(...new HandleTypePool(this.options).runObject(obj, reg));
      } else if (obj instanceof abaplint.Objects.FunctionGroup) {
        output.objects.push(...new HandleFUGR(this.options).runObject(obj, reg));
      } else if (obj instanceof abaplint.ABAPObject) {
        output.objects.push(...new HandleABAP(this.options, layout).runObject(obj, reg));
      } else if (obj instanceof abaplint.Objects.Oauth2Profile) {
        output.objects.push(...new HandleOA2P().runObject(obj, reg));
      } else if (obj instanceof abaplint.Objects.Table) {
        output.objects.push(...new HandleTable().runObject(obj, reg));
      } else if (obj instanceof abaplint.Objects.View) {
        output.objects.push(...new HandleView().runObject(obj, reg));
      } else if (obj instanceof abaplint.Objects.DataDefinition) {
        output.objects.push(...new HandleDataDefinition(cdsMetadata).runObject(obj, reg));
      } else if (obj instanceof abaplint.Objects.LockObject) {
        output.objects.push(...new HandleEnqu().runObject(obj, reg));
      } else if (obj instanceof abaplint.Objects.DataElement) {
        output.objects.push(...new HandleDataElement().runObject(obj, reg));
      } else if (obj instanceof abaplint.Objects.TableType) {
        output.objects.push(...new HandleTableType().runObject(obj, reg));
      } else if (obj instanceof abaplint.Objects.MIMEObject) {
        output.objects.push(...new HandleSMIM(layout).runObject(obj, reg));
      } else if (obj instanceof abaplint.Objects.WebMIME) {
        output.objects.push(...new HandleW3MI(layout).runObject(obj, reg));
      } else if (obj instanceof abaplint.Objects.MessageClass) {
        output.objects.push(...new HandleMSAG().runObject(obj, reg));
      } else {
        const type = obj.getType().toUpperCase();
        skipped.set(type, (skipped.get(type) ?? 0) + 1);
      }
    }

    this.reportUnsupportedObjectTypes(skipped);
    output.initializationScript = new Initialization(layout).script(reg, dbSetup, this.options, false);
    output.initializationScript2 = new Initialization(layout).script(reg, dbSetup, this.options, true);

    for (const file of output.objects) {
      file.filename = layout.file(file.object, file.filename);
    }
    if (layout.isGrouped()) {
      output.objects = this.mergeDDIC(reg, layout, output.objects);
    }
    return output;
  }

  private reportUnsupportedObjectTypes(skipped: ReadonlyMap<string, number>): void {
    const rows = [...skipped.entries()].sort(([a], [b]) => a.localeCompare(b));
    if (rows.length === 0) {
      return;
    }

    const messages = rows.map(([type, count]) =>
      `Unsupported object type ${type}: ${count} object${count === 1 ? "" : "s"} skipped`);
    if (this.options?.errorOnUnsupportedObjectType === true) {
      throw new Error(messages.join("\n"));
    }
    for (const message of messages) {
      console.warn("Warning: " + message);
    }
  }

  /** One module per output folder with all its DDIC definitions, which the initialization
   * scripts import. Each module is created for exactly the folders the initialization
   * derives from the registry, so no import can point to a missing module. */
  private mergeDDIC(reg: abaplint.IRegistry, layout: OutputLayout, objects: IOutputFile[]): IOutputFile[] {
    const modules = new Map<string, IOutputFile[]>();
    for (const obj of reg.getObjects()) {
      if (DDIC_TYPES.has(obj.getType())) {
        modules.set(layout.ddicModule({type: obj.getType(), name: obj.getName()}), []);
      }
    }

    const result: IOutputFile[] = [];
    for (const file of objects) {
      if (DDIC_TYPES.has(file.object.type.toUpperCase())) {
        modules.get(layout.ddicModule(file.object))!.push(file);
      } else {
        result.push(file);
      }
    }

    for (const filename of [...modules.keys()].sort()) {
      // type factory names carry their original module name, so the definitions can be
      // concatenated without clashes; sorted, so the module does not depend on file order
      const code = modules.get(filename)!
        .sort((a, b) => a.filename < b.filename ? -1 : a.filename > b.filename ? 1 : 0)
        .map(file => file.chunk.getCode()).join("\n");
      result.push({
        object: {type: "DDIC", name: filename.split("/")[0]},
        filename,
        chunk: new Chunk(code === "" ? "" : code + "\n"),
        requires: [],
        exports: [],
      });
    }
    return result;
  }

// ///////////////////////////////

  protected validate(reg: abaplint.IRegistry): void {
    const issues = new Validation(this.options).run(reg);
    if (issues.length > 0) {
      throw new TranspilerValidationError(issues);
    }
  }

}
