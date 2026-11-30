import * as abaplint from "@abaplint/core";
import {Chunk} from "../chunk";
import {TranspileTypes} from "../transpile_types";
import {IOutputFile} from "../types";
import {TypeFactoryRegistry} from "../type_factory_registry";

export class HandleDataElement {
  public runObject(obj: abaplint.Objects.DataElement, reg: abaplint.IRegistry): IOutputFile[] {

    const filename = obj.getXMLFile()?.getFilename().replace(".xml", ".mjs").toLowerCase();
    if (filename === undefined) {
      return [];
    }

    const type = obj.parseType(reg);
    const typeFactory = new TypeFactoryRegistry(filename);

    // the domain is not given an entry of its own, abap.DDIC is keyed by type name, and a domain
    // often has the name of its data element. A domain is not a type, describe_by_name fails for it
    let fixedValues: any | undefined = undefined;
    let domainDescription: string | undefined = undefined;
    let conversionExit: string | undefined = undefined;
    if (obj.getDomainName()) {
      const doma = reg.getObject("DOMA", obj.getDomainName()) as abaplint.Objects.Domain | undefined;
      if (doma) {
        fixedValues = doma.getFixedValues();
        domainDescription = doma.getDescription();
        conversionExit = doma.getConversionExit();
      }
    }

    // field labels, DD04V SCRTEXT_S, SCRTEXT_M, SCRTEXT_L and REPTEXT, and their maximum lengths
    const maxLengths = obj.getTextMaxLengths();
    const textLengths = {
      short: this.toNumber(maxLengths?.short),
      medium: this.toNumber(maxLengths?.medium),
      long: this.toNumber(maxLengths?.long),
      heading: this.toNumber(maxLengths?.heading),
    };

    const body = `abap.DDIC["${obj.getName().toUpperCase()}"] = {
  "objectType": "DTEL",
  "type": ${TranspileTypes.toTypeFunction(type, typeFactory)},
  "domain": ${JSON.stringify(obj.getDomainName())},
  "datatype": ${JSON.stringify(obj.getDataType(reg))},
  "length": ${JSON.stringify(obj.getLength(reg))},
  "decimals": ${JSON.stringify(obj.getDecimals(reg))},
  "fixedValues": ${JSON.stringify(fixedValues)},
  "description": ${JSON.stringify(obj.getDescription())},
  "texts": ${JSON.stringify(obj.getTexts())},
  "textLengths": ${JSON.stringify(textLengths)},
  "domainDescription": ${JSON.stringify(domainDescription)},
  "conversionExit": ${JSON.stringify(conversionExit)},
};`;
    const chunk = new Chunk(body);
    const helpers = typeFactory.finalize(chunk);
    const outputChunk = helpers === "" ? chunk : new Chunk(helpers).appendChunk(chunk);

    const output: IOutputFile = {
      object: {
        name: obj.getName(),
        type: obj.getType(),
      },
      filename: filename,
      chunk: outputChunk,
      requires: [],
      exports: [],
    };

    return [output];
  }

  private toNumber(value: string | undefined): number | undefined {
    const parsed = value === undefined ? NaN : parseInt(value, 10);
    return isNaN(parsed) ? undefined : parsed;
  }
}
