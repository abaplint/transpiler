import {Issue, IRegistry, Config, IConfig, Version, SyntaxLogic, BasicTypes, ABAPObject, ISpaghettiScope, Statements, Objects} from "@abaplint/core";
import {ITranspilerOptions, UnknownTypesEnum} from "./types";

const defaultAllowedObjectTypes = [
  "ACID",
  "APIS",
  "APLO",
  "AQBG",
  "AQQU",
  "AQSG",
  "AREA",
  "AUTH",
  "AVAR",
  "AVAS",
  "BDEF",
  "CHDO",
  "CHKC",
  "CHKO",
  "CHKV",
  "CLAS",
  "CMOD",
  "CUS0",
  "CUS1",
  "DCLS",
  "DDLS",
  "DDLX",
  "DEVC",
  "DIAL",
  "DOCT",
  "DOCV",
  "DOMA",
  "DSYS",
  "DTEL",
  "ECSD",
  "ENHC",
  "ENHO",
  "ENHS",
  "ENQU",
  "FORM",
  "FUGR",
  "G4BA",
  "HTTP",
  "IARP",
  "IASP",
  "IATU",
  "IDOC",
  "IEXT",
  "INTF",
  "IOBJ",
  "IWMO",
  "IWOM",
  "IWPR",
  "IWSG",
  "IWSV",
  "IWVB",
  "MSAG",
  "NROB",
  "NSPC",
  "OA2P",
  "PARA",
  "PDTS",
  "PINF",
  "PROG",
  "SAJC",
  "SAJT",
  "SCO2",
  "SCP1",
  "SCVI",
  "SFPF",
  "SFPI",
  "SHI3",
  "SHI5",
  "SMTG",
  "SOBJ",
  "SPPF",
  "SSFO",
  "SSST",
  "STVI",
  "STYL",
  "SUCU",
  "WAPA",
  "SHLP",
  "SHMA",
  "SIA6",
  "SICF",
  "SMBC",
  "SMIM",
  "SPLO",
  "SPRX",
  "SRFC",
  "SRVB",
  "SRVD",
  "SUSC",
  "SUSH",
  "SUSO",
  "SXCI",
  "TABL",
  "TOBJ",
  "TRAN",
  "TTYP",
  "TYPE",
  "VCLS",
  "VIEW",
  "W3HT",
  "W3MI",
  "WDCA",
  "WDCC",
  "WDYA",
  "WDYN",
  "WEBI",
  "XINX",
  "XSLT",
  "ZN01",
  "ZN02",
  "ZN03",
  "ZN04",
  "ZN05",
  "ZN06",
  "ZN07",
  "ZN08",
  "ZN09",
  "ZN10",
  "ZN11",
  "ZN12",
  "ZN13",
  "ZN14",
  "ZN15",
  "ZN16",
  "ZN17",
  "ZN18",
  "ZN19",
  "ZN20",
  "ZN21",
  "ZN22",
];

export const config: IConfig = {
  "global": {
    "files": "/**/*.*",
    "skipDependencyProcedures": false,
  },
  "syntax": {
    "version": Version.OpenABAP,
    "errorNamespace": ".",
  },
  "rules": {
    "when_others_last": true,
    "avoid_use": {
      "execSQL": true,
      "kernelCall": true,
      "communication": true,
      "systemCall": true,
      "break": false,
      "statics": false,
      "endselect": false,
      "defaultKey": false,
    },
    "parser_error": true,
    "allowed_object_types": {
      "allowed": defaultAllowedObjectTypes,
    },
    "unknown_types": true,
    "ambiguous_statement": true,
    "implement_methods": true,
    "begin_end_names": true,
    "check_syntax": true,
    "form_no_dash": true,
    "forbidden_identifier": {
      "check": [],
    },
    "forbidden_kernel_write": false,
  },
};


// todo, make sure nothing is overloaded, eg "lines()", there is a rule for this in abaplint now
// hmm this ^ is okay? since lines will be prefixed with "abap.builtin"?

export class Validation {

  private readonly options: ITranspilerOptions | undefined;
  private readonly scopes = new Map<ABAPObject, ISpaghettiScope>();

  public constructor(options?: ITranspilerOptions) {
    this.options = options;
  }

  /** Installs the transpiler configuration on the registry and runs the
   * abaplint checks. The configuration stays installed because the transpile
   * that follows depends on it; Transpiler.run() restores the caller's. */
  public run(reg: IRegistry): readonly Issue[] {
    if (this.options?.ignoreSyntaxCheck === true) {
      config.rules["check_syntax"] = false;
    } else {
      config.rules["check_syntax"] = true;
    }

    config.rules["forbidden_identifier"]["check"] = ["^unique\\d+$"];

    // WRITE '@KERNEL ...' is emitted as raw JavaScript, see statements/write.ts. In the rule an
    // empty allow list allows everything, here it allows nothing, "^$" matches no object name
    const allow = this.options?.kernel?.allow;
    if (allow === undefined) {
      config.rules["forbidden_kernel_write"] = false;
    } else {
      config.rules["forbidden_kernel_write"] = {allow: allow.length === 0 ? ["^$"] : allow};
    }

    if (this.options?.unknownTypes === UnknownTypesEnum.runtimeError) {
      // this is not a constant, just a regex that happens to not match anything
      config.syntax.errorNamespace = "VOID_EVERYTHING";
      // missing method implementations fail when called, "is not a function"
      config.rules["implement_methods"] = false;
    } else {
      config.rules["implement_methods"] = true;
    }

    if (this.options?.skipVersionCheck === true) {
      // todo, set it to abaplint default version
      config.syntax.version = Version.v758;
    } else {
      config.syntax.version = Version.OpenABAP;
    }

    const conf = new Config(JSON.stringify(config));
    reg.setConfig(conf);
    const issues = reg.findIssues();
    return issues
      .filter(i => i.getKey() !== "ambiguous_statement" || this.isUnambiguous(reg, i) === false)
      .filter(i => this.isUnknownSuperClass(reg, i) === false);
  }

  /** Returns the super class that is not known, directly or further up, if the global class inherits from one */
  public static findUnknownSuperClass(reg: IRegistry, obj: Objects.Class): string | undefined {
    const seen = new Set<string>();
    let sup = obj.getClassDefinition()?.superClassName;
    while (sup !== undefined && seen.has(sup.toUpperCase()) === false) {
      seen.add(sup.toUpperCase());
      const found = reg.getObject("CLAS", sup);
      if (!(found instanceof Objects.Class)) {
        return sup;
      }
      sup = found.getClassDefinition()?.superClassName;
    }
    return undefined;
  }

  /** with unknownTypes = runtimeError a global class with a super class that is not known is transpiled
   * to a class that fails when it is used, see HandleABAP, so the syntax error abaplint reports for it is dropped */
  private isUnknownSuperClass(reg: IRegistry, issue: Issue): boolean {
    if (this.options?.unknownTypes !== UnknownTypesEnum.runtimeError || issue.getKey() !== "check_syntax") {
      return false;
    }
    const match = issue.getMessage().match(/^Super class "(.+)" not found or contains errors$/);
    const file = reg.getFileByName(issue.getFilename());
    const obj = file ? reg.findObjectForFile(file) : undefined;
    if (match === null || !(obj instanceof Objects.Class)
        || obj.getClassDefinition()?.superClassName?.toUpperCase() !== match[1].toUpperCase()) {
      return false;
    }
    return Validation.findUnknownSuperClass(reg, obj) !== undefined;
  }

  /** DELETE name., DELETE name FROM x., MODIFY name. and MODIFY name FROM x. read two ways, so abaplint calls them
   * ambiguous. ABAP decides by the name: a variable of table type is the internal table, anything else the database table */
  private isUnambiguous(reg: IRegistry, issue: Issue): boolean {
    const file = reg.getFileByName(issue.getFilename());
    const obj = file ? reg.findObjectForFile(file) : undefined;
    if (!(obj instanceof ABAPObject)) {
      return false;
    }
    const statement = obj.getABAPFileByName(issue.getFilename())?.getStatements()
      .find(s => s.getStart().equals(issue.getStart()));
    const token = statement?.getTokens()[1];
    if (statement === undefined || token === undefined || token.getStr().toUpperCase() === "TABLE") {
      return false;
    }
    const modify = statement.getFirstToken().getStr().toUpperCase() === "MODIFY";
    if (modify === false && !(statement.get() instanceof Statements.DeleteInternal)) {
      return false;
    }
    let spaghetti = this.scopes.get(obj);
    if (spaghetti === undefined) {
      spaghetti = new SyntaxLogic(reg, obj).run().spaghetti;
      this.scopes.set(obj, spaghetti);
    }
    const variable = spaghetti.lookupPosition(token.getStart(), issue.getFilename())?.findVariable(token.getStr());
    if (variable?.getType() instanceof BasicTypes.TableType) {
      return true;
    }
    return variable !== undefined || statement.findExpressionAfterToken("FROM") !== undefined;
  }

}
