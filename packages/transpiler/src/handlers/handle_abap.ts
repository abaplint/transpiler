import * as abaplint from "@abaplint/core";
import {IOutputFile, ITranspilerOptions, UnknownTypesEnum} from "../types";
import {Traversal} from "../traversal";
import {Requires} from "../requires";
import {Rearranger} from "../rearranger";
import {Chunk} from "../chunk";
import {OutputLayout, importPath} from "../output_layout";
import {TypeFactoryRegistry} from "../type_factory_registry";
import {findProgramIncludes} from "../program_includes";
import {Validation} from "../validation";

interface IDeferredLocals {
  /** the module of the global class */
  main: string;
  /** the module of its locals, which requires the global class */
  locals: string;
  /** the statement registering the global class, the locals are imported after it */
  registration: string;
  /** where the locals take the global class from */
  lookup: string;
}

export class HandleABAP {
  /** the function running the program, not a name a FORM or variable can be transpiled to */
  public static readonly PROGRAM_MAIN = "$main";
  private readonly options: ITranspilerOptions | undefined;

  /** executable programs as modules, their event blocks and other executable code are wrapped in a function */
  public static wrapsMain(obj: abaplint.IObject, options: ITranspilerOptions | undefined): boolean {
    return options?.addCommonJS === true
      && obj instanceof abaplint.Objects.Program
      && obj.isInclude() === false;
  }

  public constructor(options?: ITranspilerOptions, private readonly layout = new OutputLayout()) {
    this.options = options;
  }

  public runObject(obj: abaplint.ABAPObject, reg: abaplint.IRegistry): IOutputFile[] {
    let ret: IOutputFile[] = [];
    const typeFactories = new Map<string, TypeFactoryRegistry>();
    const sequencedFiles = obj.getSequencedFiles();

    if (obj instanceof abaplint.Objects.Program && obj.isInclude() === true) {
      // includes are only compiled along with the programs where its used?
      return [];
    }

    if (obj instanceof abaplint.Objects.Class && this.options?.unknownTypes === UnknownTypesEnum.runtimeError) {
      const unknownSuper = Validation.findUnknownSuperClass(reg, obj);
      if (unknownSuper !== undefined) {
        return this.finish(obj, [this.buildVoidClass(obj, unknownSuper)], typeFactories);
      }
    }

    const spaghetti = new abaplint.SyntaxLogic(reg, obj).run().spaghetti;

    // Reserve names across every source contributing to each final module
    // before traversal assigns any helper names (notably merged class locals).
    for (const file of sequencedFiles) {
      const filename = file.getFilename().replace(".abap", ".mjs").toLowerCase();
      const registryKey = filename.replace(/\.clas\.locals_(def|imp)\.mjs$/, ".clas.locals.mjs");
      let typeFactory = typeFactories.get(registryKey);
      if (typeFactory === undefined) {
        typeFactory = new TypeFactoryRegistry(registryKey);
        typeFactories.set(registryKey, typeFactory);
      }
      typeFactory.reserveSource(file.getRaw());
    }

    for (const file of sequencedFiles) {
      const chunk = new Chunk();
      const filename = file.getFilename().replace(".abap", ".mjs").toLowerCase();
      const registryKey = filename.replace(/\.clas\.locals_(def|imp)\.mjs$/, ".clas.locals.mjs");
      const typeFactory = typeFactories.get(registryKey);

      if (this.options?.addFilenames === true) {
        chunk.appendString("// " + file.getFilename() + "\n");
      }

      if (file.getStructure() === undefined) {
        throw new Error("HandleABAP, file has no structure, probably a syntax error: " + file.getFilename());
      }

      const rearranged = new Rearranger().run(obj.getType(), file.getStructure());

      const traversal = new Traversal(spaghetti, file, obj, reg, this.options, typeFactory);
      const wrapMain = HandleABAP.wrapsMain(obj, this.options);
      if (wrapMain) {
        traversal.programMain = new Chunk();
      }
      const contents = traversal.traverse(rearranged);
      chunk.appendChunk(contents);
      if (wrapMain) {
        // the program runs when main is called, importing the module eg. for unit testing does not run it
        chunk.appendString(`async function ${HandleABAP.PROGRAM_MAIN}() {\n`);
        chunk.appendChunk(traversal.programMain!);
        chunk.appendString("}\n");
      }
      chunk.stripLastNewline();

      const exports = this.findExports(file.getStructure());
      if (obj instanceof abaplint.Objects.Program) {
        // INCLUDEs are expanded into the program, so export their contents too
        for (const include of findProgramIncludes(file, reg)) {
          exports.push(...this.findExports(include.getStructure()).filter(e => exports.includes(e) === false));
        }
      }
      if (wrapMain) {
        exports.push(HandleABAP.PROGRAM_MAIN);
      }
      const output: IOutputFile = {
        object: {
          name: obj.getName(),
          type: obj.getType(),
        },
        filename: filename,
        chunk: chunk,
        requires: new Requires(reg).find(obj, spaghetti.getTop(), file.getFilename()),
        exports: exports,
      };

      ret.push(output);
    }

    ret = this.rearrangeClassLocals(obj, ret);

    return this.finish(obj, ret, typeFactories);
  }

  private finish(obj: abaplint.ABAPObject, ret: IOutputFile[], typeFactories: Map<string, TypeFactoryRegistry>): IOutputFile[] {
    for (const output of ret) {
      const registry = typeFactories.get(output.filename);
      const code = registry?.finalize(output.chunk) ?? "";
      if (code !== "") {
        output.chunk = new Chunk(code).appendChunk(output.chunk);
      }
      output.chunk.runIndentationLogic(this.options?.ignoreSourceMap);
    }

    if (this.options?.addCommonJS === true) {
      const owner = this.findOwnerRequiredByLocals(obj, ret);
      ret.map(output => output.chunk = this.addImportsAndExports(output, owner));
    }

    return ret;
  }

  /** abaplint cannot read a class whose super class is not known, so with unknownTypes = runtimeError
   * the class is a stand-in: creating an instance or calling a static method fails when it runs, as with
   * other void types. Its locals and test classes are not transpiled */
  private buildVoidClass(obj: abaplint.Objects.Class, superClass: string): IOutputFile {
    const name = Traversal.escapeNamespace(obj.getName().toLowerCase())!;
    const error = `throw new Error("Void type: ${superClass.toUpperCase()}");`;
    const methods = (obj.getClassDefinition()?.methods ?? [])
      .map(m => m.name.toLowerCase())
      .filter(m => m !== "constructor" && m !== "class_constructor")
      .map(m => `static async ${Traversal.escapeNamespace(m)}() {\n${error}\n}\n`);
    const code = `class ${name} {
static STATIC_SUPER = undefined;
static INTERNAL_TYPE = 'CLAS';
static INTERNAL_NAME = '${obj.getName().toUpperCase()}';
static IMPLEMENTED_INTERFACES = [];
static ATTRIBUTES = {};
static METHODS = {};
async constructor_(INPUT) {
${error}
}
${methods.join("")}}
abap.Classes['${obj.getName().toUpperCase()}'] = ${name};`;
    return {
      object: {name: obj.getName(), type: obj.getType()},
      filename: obj.getMainABAPFile()!.getFilename().replace(".abap", ".mjs").toLowerCase(),
      chunk: new Chunk(code),
      requires: [],
      exports: [name],
    };
  }

  /** merges the locals def and imp into one mjs file */
  private rearrangeClassLocals(obj: abaplint.ABAPObject, output: IOutputFile[]): IOutputFile[] {
    const ret: IOutputFile[] = [];
    if (obj.getType() !== "CLAS") {
      return output;
    }

    let imp: IOutputFile | undefined = undefined;
    let def: IOutputFile | undefined = undefined;
    for (const o of output) {
      if (o.filename.endsWith(".clas.locals_imp.mjs")) {
        imp = o;
      } else if (o.filename.endsWith(".clas.locals_def.mjs")) {
        def = o;
      } else {
        ret.push(o);
      }
    }

    if (def) {
      def.filename = def.filename.replace(".locals_def.mjs", ".locals.mjs");
    }
    if (imp) {
      imp.filename = imp.filename.replace(".locals_imp.mjs", ".locals.mjs");
    }

    if (imp && def) {
// remove duplicates
      const requires = [...def.requires];
      for (const r of imp.requires) {
        if (requires.find(a => a.filename === r.filename && a.name === r.name) === undefined) {
          requires.push(r);
        }
      }

      const chunk = new Chunk().appendChunk(def.chunk).appendChunk(imp.chunk);

      ret.push({
        object: imp.object,
        filename: imp.filename,
        chunk: chunk,
        requires: requires,
        exports: def.exports.concat(imp.exports),
      });
    } else if (imp) {
      ret.push(imp);
    } else if (def) {
      ret.push(def);
    }

    return ret;
  }

  /** A local class inheriting from its own global class: the locals module needs the owner
   * defined, and the owner module awaits the locals before it is defined. Under top-level await
   * that import cycle never settles. When the locals require the owner, the locals take it from
   * abap.Classes and the owner imports its locals right after registering itself, still before its
   * static values and class constructors, which may use the locals */
  private findOwnerRequiredByLocals(obj: abaplint.ABAPObject, output: IOutputFile[]): IDeferredLocals | undefined {
    if (!(obj instanceof abaplint.Objects.Class)) {
      return undefined;
    }
    const main = obj.getMainABAPFile()?.getFilename().replace(".abap", ".mjs").toLowerCase();
    const locals = output.find(o => o.filename.endsWith(".clas.locals.mjs"));
    if (main === undefined || locals === undefined
        || locals.requires.some(r => r.filename.replace(".abap", ".mjs").toLowerCase() === main) === false) {
      return undefined;
    }
    const name = obj.getName();
    return {
      main: main,
      locals: locals.filename,
      registration: "abap.Classes['" + name.toUpperCase() + "'] = " + Traversal.escapeNamespace(name.toLowerCase()) + ";",
      lookup: "abap.Classes['" + name.toUpperCase() + "']",
    };
  }

  protected addImportsAndExports(output: IOutputFile, deferred?: IDeferredLocals): Chunk {
    const contents = new Chunk();
    const isMain = deferred !== undefined && output.filename === deferred.main;
    const isLocals = deferred !== undefined && output.filename === deferred.locals;

    for (const r of output.requires) {
      const name = r.name?.toLowerCase();
      const filename = r.filename.replace(".abap", ".mjs");
      if (filename === output.filename) {
        continue;
      }
      const specifier = importPath(this.layout.file(output.object, output.filename), this.layout.sourceModule(r.filename));
      if (isMain && filename.toLowerCase() === deferred.locals) {
        const occurrences = output.chunk.getCode().split(deferred.registration).length - 1;
        if (occurrences !== 1) {
          throw new Error("HandleABAP, class registration not found once in " + output.filename + ", cannot defer its locals");
        }
        output.chunk.replaceAll(deferred.registration, deferred.registration + "\nawait import(\"" + specifier + "\");");
        continue;
      } else if (isLocals && filename.toLowerCase() === deferred.main && name) {
        contents.appendString("const " + Traversal.escapeNamespace(name) + " = " + deferred.lookup + ";\n");
        continue;
      }
      if (name) {
        contents.appendString("const {" + Traversal.escapeNamespace(name) + "} = await import(\"" + specifier + "\");\n");
      } else {
        contents.appendString("await import(\"" + specifier + "\");\n");
      }
    }
    contents.appendChunk(output.chunk);
    if (output.exports.length > 0) {
      contents.appendString("\nexport {" + output.exports.map(Traversal.escapeNamespace).join(", ") + "};");
    }

    return contents;
  }

  protected findExports(node: abaplint.Nodes.StructureNode | undefined): string[] {
    const res: string[] = [];
    for (const c of node?.findAllStatements(abaplint.Statements.ClassDefinition) || []) {
      const e = c.findFirstExpression(abaplint.Expressions.ClassName)?.getFirstToken().getStr();
      if (e) {
        res.push(e.toLowerCase());
      }
    }
    for (const c of node?.findAllStatements(abaplint.Statements.Interface) || []) {
      const e = c.findFirstExpression(abaplint.Expressions.InterfaceName)?.getFirstToken().getStr();
      if (e) {
        res.push(e.toLowerCase());
      }
    }
    for (const c of node?.findAllStatements(abaplint.Statements.Form) || []) {
      const e = c.findFirstExpression(abaplint.Expressions.FormName);
      if (e) {
        res.push(Traversal.formName(e));
      }
    }
    return res;
  }

}
