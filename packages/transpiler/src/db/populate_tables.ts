/* eslint-disable max-len */
import * as abaplint from "@abaplint/core";
import {w3miObjectName} from "../w3mi_name";

/** a node of the ICF service tree, keyed by its path in upper case */
interface ICFNode {
  path: string;
  parentPath: string | undefined;
  name: string;
  origName: string;
  altName: string;
  docu: {langu: string, text: string} | undefined;
  handlers: {order: string, typ: string, handler: string}[];
  /** a node that is a SICF object itself, not only a parent of one */
  isService: boolean;
}

export class PopulateTables {
  private readonly hasICFDOCU: boolean;
  private readonly hasICFHANDLER: boolean;
  private readonly hasICFSERVICE: boolean;
  private readonly hasICFSERVLOC: boolean;
  private readonly hasREPOSRC: boolean;
  private readonly hasSEOSUBCO: boolean;
  private readonly hasSEOSUBCODF: boolean;
  private readonly hasSEOSUBCOTX: boolean;
  private readonly hasT000: boolean;
  private readonly hasT100: boolean;
  private readonly hasTADIR: boolean;
  private readonly hasWWWPARAMS: boolean;

  public constructor(reg: abaplint.IRegistry) {
    this.hasICFDOCU = reg.getObject("TABL", "ICFDOCU") !== undefined;
    this.hasICFHANDLER = reg.getObject("TABL", "ICFHANDLER") !== undefined;
    this.hasICFSERVICE = reg.getObject("TABL", "ICFSERVICE") !== undefined;
    this.hasICFSERVLOC = reg.getObject("TABL", "ICFSERVLOC") !== undefined;
    this.hasREPOSRC = reg.getObject("TABL", "REPOSRC") !== undefined;
    this.hasSEOSUBCO = reg.getObject("TABL", "SEOSUBCO") !== undefined;
    this.hasSEOSUBCODF = reg.getObject("TABL", "SEOSUBCODF") !== undefined;
    this.hasSEOSUBCOTX = reg.getObject("TABL", "SEOSUBCOTX") !== undefined;
    this.hasT000 = reg.getObject("TABL", "T000") !== undefined;
    this.hasT100 = reg.getObject("TABL", "T100") !== undefined;
    this.hasTADIR = reg.getObject("TABL", "TADIR") !== undefined;
    this.hasWWWPARAMS = reg.getObject("TABL", "WWWPARAMS") !== undefined;
  }

  public insertREPOSRC(obj: abaplint.Objects.Class | abaplint.Objects.Interface | abaplint.Objects.Program): string {
    if (!this.hasREPOSRC) {
      return "";
    }

    const name = obj.getName().toUpperCase();
    const raw = obj.getMainABAPFile()?.getRaw();
    if (raw === undefined) {
      return "";
    }

    return `INSERT INTO reposrc (progname, data) VALUES ('${name.padEnd(40, " ")}', '${this.escape(raw)}');`;
  }

  public insertT100(msag: abaplint.Objects.MessageClass): string[] {
    // ignore if T100 is unknown
    if (!this.hasT100) {
      return [];
    }
    const ret = [];
    for (const m of msag.getMessages()) {
      ret.push(`INSERT INTO "t100" ("sprsl", "arbgb", "msgnr", "text") VALUES ('E', '${
        msag.getName().padEnd(20, " ")}', '${m.getNumber()}', '${this.escape(m.getMessage().padEnd(73, " "))}');`);
    }
    return ret;
  }

  public insertSEOSUBCO(obj: abaplint.Objects.Class | abaplint.Objects.Interface): string[] {
    const def = obj.getDefinition();
    const ret = [];

    if (def === undefined || !this.hasSEOSUBCO) {
      return [];
    }

    for (const method of def.getMethodDefinitions().getAll()) {
      for (const parameter of method.getParameters().getAll()) {
        ret.push(`INSERT INTO "seosubco" ("clsname", "cmpname", "sconame") VALUES ('${
          obj.getName()}', '${method.getName().toUpperCase()}', '${parameter.getName().toUpperCase()}');`);
      }
    }

    return ret;
  }

  public insertSEOSUBCODF(obj: abaplint.Objects.Class | abaplint.Objects.Interface): string[] {
    const def = obj.getDefinition();
    const ret = [];

    if (def === undefined || !this.hasSEOSUBCODF) {
      return [];
    }

    for (const method of def.getMethodDefinitions().getAll()) {
      let editorder = 0;
      const optionalParameters = method.getParameters().getOptional();

      for (const parameter of method.getParameters().getAll()) {
        editorder++;

        let pardecltyp = "";
        if (parameter.getMeta().includes(abaplint.IdentifierMeta.MethodImporting)) {
          pardecltyp = "0";
        } else if (parameter.getMeta().includes(abaplint.IdentifierMeta.MethodChanging)) {
          pardecltyp = "2";
        } else if (parameter.getMeta().includes(abaplint.IdentifierMeta.MethodReturning)) {
          pardecltyp = "3";
        } else if (parameter.getMeta().includes(abaplint.IdentifierMeta.MethodExporting)) {
          pardecltyp = "1";
        }

        const name = parameter.getName().toUpperCase();
        const paroptionl = (optionalParameters.some(o => o.toUpperCase() === name) || method.getParameters().getParameterDefault(name) !== undefined) ? "X" : " ";
        const type = parameter.getType().getQualifiedName()?.toUpperCase() || "";
        const parvalue = method.getParameters().getParameterDefault(name)?.concatTokens() || "";

        ret.push(`INSERT INTO "seosubcodf" ("clsname", "cmpname", "sconame", "version", "editorder", "pardecltyp", "type", "paroptionl", "parvalue") VALUES ('${
          obj.getName()}', '${method.getName().toUpperCase()}', '${name}', '1', ${editorder}, '${pardecltyp}', '${type}', '${paroptionl}', '${this.escape(parvalue)}');`);
      }
    }

    return ret;
  }

  public insertSEOSUBCOTX(obj: abaplint.Objects.Class | abaplint.Objects.Interface): string[] {
    const def = obj.getDefinition();
    const ret = [];

    if (def === undefined || !this.hasSEOSUBCOTX) {
      return [];
    }

    const descriptions: any[] = [];
    const xml = obj.getXML();
    if (xml) {
      const parsed: any = (obj as any).parseRaw2();
      const sub = parsed?.abapGit["asx:abap"]["asx:values"]?.DESCRIPTIONS?.SEOSUBCOTX;
      if (sub) {
        if (Array.isArray(sub)) {
          descriptions.push(...sub);
        } else {
          descriptions.push(sub);
        }
      }
    }

    for (const method of def.getMethodDefinitions().getAll()) {
      for (const parameter of method.getParameters().getAll()) {
        const mName = method.getName().toUpperCase();
        const pName = parameter.getName().toUpperCase();
        let descript = "";
        for (const d of descriptions) {
          if (d.CMPNAME?.toUpperCase() === mName && d.SCONAME?.toUpperCase() === pName) {
            descript = d.DESCRIPT || "";
            break;
          }
        }

        ret.push(`INSERT INTO "seosubcotx" ("clsname", "cmpname", "sconame", "langu", "descript") VALUES ('${
          obj.getName()}', '${mName}', '${pName}', 'E', '${this.escape(descript)}');`);
      }
    }

    return ret;
  }

  public insertT000(): string {
    if (!this.hasT000) {
      return "";
    }

    // todo, this should take the client number from the json abap_transpile.json settings
    return `INSERT INTO t000 ("mandt", "cccategory", "ccnocliind") VALUES ('123', '', '');`;
  }

  public insertTADIR(obj: abaplint.IObject): string {
    if (!this.hasTADIR) {
      return "";
    }

    const type = obj.getType().toUpperCase();
    const name = obj instanceof abaplint.Objects.WebMIME
      ? w3miObjectName(obj)
      : obj.getName().toUpperCase();
    return `INSERT INTO "tadir" ("pgmid", "object", "obj_name", "devclass", "korrnum", "srcsystem", "delflag", "genflag", "edtflag", "masterlang")
      VALUES ('R3TR', '${type}', '${this.escape(name)}', '$TMP', '', 'ABC', '', '', '', 'E');`;
  }

  public insertWWWPARAMS(obj: abaplint.Objects.WebMIME): string[] {
    if (!this.hasWWWPARAMS) {
      return [];
    }

    const ret = [];
    const name = w3miObjectName(obj);
    for (const [key, value] of Object.entries(obj.getParameters())) {
      ret.push(`INSERT INTO "wwwparams" ("relid", "objid", "name", "value") VALUES ('MI', '${name}', '${this.escape(key)}', '${this.escape(value)}');`);
    }

    const value = obj.getDataFile()?.getRaw().length.toString() || "0";
    ret.push(`INSERT INTO "wwwparams" ("relid", "objid", "name", "value") VALUES ('MI', '${name}', 'filesize', '${this.escape(value)}');`);

    const desc = obj.getDescription() || "";
    ret.push(`INSERT INTO "wwwparams" ("relid", "objid", "name", "value") VALUES ('MI', '${name}', 'description', '${this.escape(desc)}');`);

    return ret;
  }

  /** the ICF service tree of the SICF objects, in the tables of express-icf-shim: every
   * service is below the virtual host DEFAULT_HOST, with a node for each segment of its URL */
  public insertSICF(services: readonly abaplint.Objects.ICFService[]): string[] {
    if (!this.hasICFSERVICE) {
      return [];
    }

    const nodes = new Map<string, ICFNode>();
    for (const service of services) {
      this.addICFService(service, nodes);
    }
    if (nodes.size === 0) {
      return [];
    }

    // a path is a prefix of the paths below it, so a parent sorts before its children.
    // The GUIDs are numbered in that order, the same for the same services; the parent
    // of DEFAULT_HOST is all zeros, as in SAP
    const sorted = Array.from(nodes.values()).sort((a, b) => a.path < b.path ? -1 : a.path > b.path ? 1 : 0);
    const noParent = "0".repeat(25);
    const defaultHost = "1".padStart(25, "0");
    const guids = new Map<string, string>();
    sorted.forEach((node, index) => guids.set(node.path, String(index + 2).padStart(25, "0")));

    const ret: string[] = [];
    const insertNode = (name: string, parguid: string, nodguid: string, origName: string, altName: string) => {
      ret.push(`INSERT INTO "icfservice" ("icf_name", "icfparguid", "icfnodguid", "orig_name", "icfaltnme") VALUES ('${
        this.escape(name)}', '${parguid}', '${nodguid}', '${this.escape(origName)}', '${this.escape(altName)}');`);
      if (this.hasICFSERVLOC) {
        ret.push(`INSERT INTO "icfservloc" ("icf_name", "icfparguid", "icfactive") VALUES ('${
          this.escape(name)}', '${parguid}', 'X');`);
      }
    };

    insertNode("DEFAULT_HOST", noParent, defaultHost, "", "");
    for (const node of sorted) {
      const parguid = node.parentPath === undefined ? defaultHost : guids.get(node.parentPath)!;
      insertNode(node.name, parguid, guids.get(node.path)!, node.origName, node.altName);

      if (this.hasICFDOCU && node.docu !== undefined) {
        ret.push(`INSERT INTO "icfdocu" ("icf_name", "icfparguid", "icf_langu", "icf_docu") VALUES ('${
          this.escape(node.name)}', '${parguid}', '${this.escape(node.docu.langu)}', '${this.escape(node.docu.text)}');`);
      }
      if (this.hasICFHANDLER) {
        for (const h of node.handlers) {
          ret.push(`INSERT INTO "icfhandler" ("icf_name", "icfparguid", "icforder", "icftyp", "icfhandler") VALUES ('${
            this.escape(node.name)}', '${parguid}', '${this.escape(h.order)}', '${this.escape(h.typ)}', '${this.escape(h.handler)}');`);
        }
      }
    }

    return ret;
  }

  private addICFService(service: abaplint.Objects.ICFService, nodes: Map<string, ICFNode>): void {
    const text = (value: unknown): string => typeof value === "string" ? value.trim() : "";

    // a segment longer than an ICF name cannot be a node
    const segments = text(service.getURL()).split("/").filter(s => s !== "");
    if (segments.length === 0 || segments.some(s => s.length > 15)) {
      return;
    }

    const values = (service as any).parseRaw2()?.abapGit?.["asx:abap"]?.["asx:values"];
    let parentPath: string | undefined = undefined;
    for (const segment of segments) {
      const path: string = (parentPath ?? "") + "/" + segment.toUpperCase();
      let node = nodes.get(path);
      if (node === undefined) {
        node = {path, parentPath, name: segment.toUpperCase(), origName: segment, altName: "",
          docu: undefined, handlers: [], isService: false};
        nodes.set(path, node);
      }
      parentPath = path;
    }

    // the last node is the service, a second SICF object with the same URL is skipped
    const node = nodes.get(parentPath!)!;
    if (node.isService) {
      return;
    }
    node.isService = true;

    const name = text(values?.ICFSERVICE?.ICF_NAME).toUpperCase();
    if (name !== "") {
      node.name = name;
    }
    const origName = text(values?.ICFSERVICE?.ORIG_NAME);
    if (origName !== "") {
      node.origName = origName;
    }
    node.altName = text(values?.ICFSERVICE?.ICFALTNME).toUpperCase();

    const docu = text(values?.ICFDOCU?.ICF_DOCU);
    if (docu !== "") {
      node.docu = {langu: text(values?.ICFDOCU?.ICF_LANGU) || "E", text: docu};
    }

    const handlers = values?.ICFHANDLER_TABLE?.ICFHANDLER;
    const list: any[] = handlers === undefined ? [] : Array.isArray(handlers) ? handlers : [handlers];
    list.forEach((h, index) => {
      const handler = text(h?.ICFHANDLER).toUpperCase();
      if (handler !== "") {
        node.handlers.push({
          order: (text(h?.ICFORDER) || String(index + 1)).padStart(2, "0"),
          typ: text(h?.ICFTYP),
          handler,
        });
      }
    });
  }

  private escape(value: string): string {
    let ret = value.replace(/\'/g, "''");
    // statements are inside a javascript string stemplate
    ret = ret.replace(/\\/g, "\\\\");
    ret = ret.replace(/`/g, "\\`");
    ret = ret.replace(/\${/g, "\\${");
    return ret;
  }
}
