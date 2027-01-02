import * as abaplint from "@abaplint/core";
import {IRequire} from "./types";
import {filesWithProgramIncludes} from "./program_includes";
import {constantSource} from "./constant_value";

export class Requires {
  private readonly reg: abaplint.IRegistry;

  public constructor(reg: abaplint.IRegistry) {
    this.reg = reg;
  }

  // todo, refactor this method
  public find(obj: abaplint.ABAPObject, _node: abaplint.ISpaghettiScopeNode, filename: string): readonly IRequire[] {
    const ret: IRequire[] = [];

    if (obj.getType() === "INTF") {
      return this.constantSources(obj, filename);
    }

    const add = function (req: IRequire | undefined) {
      if (req === undefined || req.filename === filename) {
        return;
      }
      // skip if already in the list
      for (const r of ret) {
        if (r.filename === req.filename && r.name === req.name) {
          return;
        }
      }
      ret.push(req);
    };

    if (obj.getType() === "CLAS") {
      // add the superclass
      const clas = obj as abaplint.Objects.Class;
      const sup = clas.getDefinition()?.getSuperClass()?.toLowerCase().replace(/\//g, "#");
      if (sup) {
        add({filename: sup + ".clas.abap", name: clas.getDefinition()?.getSuperClass()?.toLowerCase()});
      }

      for (const f of clas.getSequencedFiles()) {
        if (filename.endsWith(".testclasses.abap")) {
          // add the global class, in case its inherited by a local testclass
          add({filename: clas.getMainABAPFile()?.getFilename() || "", name: obj.getName().toLowerCase()});
        }

        if (f.getFilename() === filename
            || f.getFilename().endsWith(".clas.testclasses.abap")
            || f.getFilename().endsWith(".clas.macros.abap")
            || f.getFilename() === clas.getMainABAPFile()?.getFilename()) {
          continue;
        }
        let foo = f.getFilename();

        foo = foo.replace(".clas.locals_imp.abap", ".clas.locals.abap");
        foo = foo.replace(".clas.locals_def.abap", ".clas.locals.abap");

        let name: string | undefined = undefined;
        if (filename.endsWith(".testclasses.abap")) {
          name = f.getInfo().listClassDefinitions().map(c => c.name).join(",");
        }
        add({
          filename: foo,
          name: name,
        });
      }
    }
    /*
    else if (obj.getType() === "FUGR") {
      const fugr = obj as abaplint.Objects.FunctionGroup;
      const functionModules = fugr.getModules();
      const isFunctionModule = functionModules.find((f) => filename.includes("." + f.getName().toLowerCase() + ".")) !== undefined;
      if (isFunctionModule) {
        const name = Traversal.escapeNamespace(fugr.getName())?.toLowerCase();
        add({
          filename: name + ".fugr.sapl" + name + ".abap",
          name: undefined,
        });
      }
    }
    */

    // always add CX_ROOT, it is used for CATCH, no catches in global interfaces
    // todo, it might be possible to remove this, as CATCH uses instanceof with dynamic registered classes
    if (obj.getType() !== "INTF") {
      const cx = this.reg.getObject("CLAS", "CX_ROOT");
      if (cx && cx instanceof abaplint.ABAPObject) {
        const main = cx.getMainABAPFile()?.getFilename();
        if (main) {
          add({
            filename: main,
            name: cx.getName().toLowerCase(),
          });
        }
      }

      // include global super classes for local class definitions
      for (const f of filesWithProgramIncludes(obj, this.reg)) {
        for (const c of f.getInfo().listClassDefinitions()) {
          if (c.superClassName === undefined) {
            continue;
          }
          const found = this.reg.getObject("CLAS", c.superClassName);
          if (found && found instanceof abaplint.ABAPObject) {
            const main = found.getMainABAPFile()?.getFilename();
            if (main) {
              add({
                filename: main,
                name: found.getName().toLowerCase(),
              });
            }
          }
        }
      }
    }

    return ret;
  }

  /** the global objects whose constants an interface reads at load: a constant whose VALUE
   * leads to a class constant, or to an object no analysis knows (constant_value.ts) */
  private constantSources(obj: abaplint.ABAPObject, filename: string): IRequire[] {
    const ret: IRequire[] = [];
    for (const file of obj.getABAPFiles()) {
      for (const statement of file.getStatements()) {
        if (!(statement.get() instanceof abaplint.Statements.Constant)) {
          continue;
        }
        const chain = statement.findDirectExpression(abaplint.Expressions.Value)?.getChildren()[1];
        if (!(chain instanceof abaplint.Nodes.ExpressionNode) || !(chain.get() instanceof abaplint.Expressions.SimpleFieldChain2)) {
          continue;
        }
        const source = constantSource(this.reg, chain);
        if (source.kind !== "member" || source.object.getName().toUpperCase() === obj.getName().toUpperCase()) {
          continue;
        }
        const main = source.object.getMainABAPFile()?.getFilename();
        if (main && main !== filename && ret.some(r => r.filename === main) === false) {
          ret.push({filename: main, name: undefined});
        }
      }
    }
    return ret;
  }

}
