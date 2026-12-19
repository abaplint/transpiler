import * as abaplint from "@abaplint/core";
import {moduleBasename} from "../output_layout";
import {IOutputFile, ITranspilerOptions} from "../types";
import {Chunk} from "../chunk";
import {TranspileTypes} from "../transpile_types";
import {Traversal} from "../traversal";
import {ConstantsTranspiler} from "../structures";
import {TypeFactoryRegistry} from "../type_factory_registry";

export class HandleTypePool {

  public constructor(private readonly options?: ITranspilerOptions) {}

  public runObject(obj: abaplint.ABAPObject, reg: abaplint.IRegistry): IOutputFile[] {
    const spaghetti = new abaplint.SyntaxLogic(reg, obj).run().spaghetti;
    const spaghettiNode = spaghetti.getFirstChild()?.getFirstChild();
    if (spaghettiNode === undefined) {
      throw new Error("HandleTypePool: no spaghetti found");
    }

    const abapFile = obj.getABAPFiles()[0];
    if (abapFile === undefined) {
      throw new Error("HandleTypePool: no ABAP file found");
    }

    const chunk = new Chunk();
    chunk.appendString(`const pool = {};\n`);
    const typeFactory = new TypeFactoryRegistry(obj.getName().toLowerCase() + ".typepool.mjs");
    typeFactory.reserveSource(abapFile.getRaw());

    for (const v in spaghettiNode?.getData().vars) {
      const abs = spaghettiNode!.getData().vars[v];
      const name = `pool['${v.toLowerCase()}']`;
      chunk.appendString(`${name} = ${TranspileTypes.toType(abs.getType(), undefined, typeFactory)};\n`);
      // a BEGIN OF constant sets its values from its structure, abaplint also
      // reports them as the identifier's value, which would set them twice
      const structures = (abapFile.getStructure()?.findAllStructures(abaplint.Structures.Constants) || []).filter(cons =>
        cons.findFirstExpression(abaplint.Expressions.DefinitionName)?.getFirstToken().getStr().toLowerCase() === v.toLowerCase());
      if (structures.length === 0) {
        chunk.appendString(Traversal.setValues(abs, name));
      }
      for (const cons of structures) {
        chunk.appendString(ConstantsTranspiler.handleValues(name, cons,
          new Traversal(spaghetti, abapFile, obj, reg, this.options, typeFactory)));
      }
    }
    for (const t in spaghettiNode?.getData().types) {
      const abs = spaghettiNode!.getData().types[t];
      chunk.appendString(`pool['${t.toLowerCase()}'] = ${TranspileTypes.toType(abs.getType(), undefined, typeFactory)};\n`);
    }

    chunk.appendString(`abap.TypePools['${obj.getName()}'] = pool;`);
    const output: IOutputFile = {
      object: {
        name: obj.getName(),
        type: obj.getType(),
      },
      filename: moduleBasename(obj) + "." + obj.getType().toLowerCase() + ".mjs",
      chunk: chunk,
      requires: [],
      exports: [],
    };

    const helpers = typeFactory.finalize(output.chunk);
    if (helpers !== "") {
      output.chunk = new Chunk(helpers).appendChunk(output.chunk);
    }

    return [output];
  }

}
