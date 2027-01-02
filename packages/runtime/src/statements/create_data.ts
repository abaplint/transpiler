import {throwError} from "../throw_error";
import {ABAPObject, Character, DataReference, Date, String, FieldSymbol, Float, HashedTable, Integer, Structure, Table, Time, XString, Hex, Packed, Numc, Integer8, UTCLong, DecFloat34, DecFloat16, ITableOptions, TableKeyType} from "../types";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";
import {ABAP} from "..";

declare const abap: ABAP;

type PointerType = INumeric | Table | ICharacter | ABAPObject | undefined | Structure | FieldSymbol;

export interface ICreateDataOptions {
  table?: boolean,
  name?: string,
  type?: PointerType,
  typeName?: string,
  length?: INumeric,
  decimals?: INumeric,
  likeLineOf?: FieldSymbol | Table,
  typeLineOf?: boolean,
  refTo?: boolean,
  like?: any,
}

const tableOptions: ITableOptions = {withHeader: false, keyType: TableKeyType.default};


/** CREATE DATA ... TYPE REF TO <name>, both the static and the dynamic spelling.
 * "REF TO data" is the generic case: the created data object is itself an
 * unbound data reference, so the target points at a DataReference. Anything
 * else names a class or interface. */
function createDataRefTo(target: DataReference, name: string) {
  if (name.toUpperCase() === "DATA") {
    // a DataReference pointing at a DataReference, same shape GET REFERENCE OF
    // a "REF TO data" variable produces - the declared types do not model the
    // nesting, so this mirrors get_reference's cast
    target.assign(new DataReference(undefined) as any);
    return;
  }

  if (abap.Classes[name.toUpperCase()] === undefined) {
    throwError("CX_SY_CREATE_DATA_ERROR");
  }

  target.assign(new abap.types.ABAPObject({qualifiedName: name, RTTIName: name}));
}

/** CREATE DATA ... LIKE dobj takes the type of dobj, never its content: the
 * created data object starts initial. A table is created empty right away
 * instead of copying its rows first. */
function initialLike(like: any) {
  if (like instanceof Table || like instanceof HashedTable) {
    const TableType = like.constructor as typeof Table;
    return new TableType(like.getRowType(), like.getOptions(), like.getQualifiedName());
  }
  const copy = like.clone();
  copy.clear();
  return copy;
}

export function createData(target: DataReference | FieldSymbol, options?: ICreateDataOptions) {
  // console.dir(options);

  if (target instanceof FieldSymbol) {
    createData(target.getPointer(), options);
    return;
  } else if (!(target instanceof DataReference)) {
    throw new Error("CREATE_DATA_REFERENCE_EXPECTED");
  }
  if (options?.name && options?.table) {
    const name = options.name.trimEnd().toUpperCase();
    if (abap.DDIC[name] === undefined) {
      throwError("CX_SY_CREATE_DATA_ERROR");
    }
    target.assign(new abap.types.Table(abap.DDIC[name].type(), tableOptions));
  } else if (options?.name !== undefined) {
    // a type name is not case-sensitive: TYPE ('utclong') is TYPE ('UTCLONG')
    const name = options.name.trimEnd().toUpperCase();
    if (abap.DDIC[name]) {
      target.assign(abap.DDIC[name].type().clone());
    } else if (name.includes("=>")) {
      const [className, typeName] = name.split("=>");

      if (abap.Classes[className] === undefined) {
        throwError("CX_SY_CREATE_DATA_ERROR");
      }
      if (abap.Classes[className][typeName.toLowerCase()] === undefined) {
        throwError("CX_SY_CREATE_DATA_ERROR");
      }

      target.assign(abap.Classes[className][typeName.toLowerCase()].clone());
    } else if (options.name.startsWith("\\TYPE=%")) {
      // currently, only the runtime knows the references to the anonymous types
      const clas = abap.Classes["KERNEL_CREATE_DATA_HANDLE"];
      if (clas === undefined) {
        throw new Error("CreateData, kernel class missing");
      }
      clas.anonymous({name: options.name.trimEnd(), dref: target});
    } else if (name === "SYST") {
      // the DDIC structure behind sy, the runtime defines it as abap.builtin.sy: a new data object
      // of that type, initial like any other CREATE DATA
      const fields: {[key: string]: any} = {};
      for (const [key, value] of Object.entries(abap.builtin.sy.get())) {
        fields[key] = (value as any).clone();
      }
      const syst = new Structure(fields, "SYST", "SYST");
      syst.clear();
      target.assign(syst);
    } else if (name === "ABAP_BOOL") {
// ABAP_BOOL is special, its not part of the type pool, its built-into abaplint
      target.assign(new Character(1, {qualifiedName: "ABAP_BOOL", ddicName: "ABAP_BOOL"}));
    } else if (name === "STRING") {
      target.assign(new String());
    } else if (name === "XSTRING") {
      target.assign(new XString());
    } else if (name === "UTCLONG") {
      target.assign(new UTCLong());
    } else if (name === "I") {
      target.assign(new Integer());
    } else if (name === "T") {
      target.assign(new Time());
    } else if (name === "D") {
      target.assign(new Date());
    } else if (name === "F") {
      target.assign(new Float());
    } else if (name === "INT8") {
      target.assign(new Integer8());
    } else if (name === "DECFLOAT16") {
      target.assign(new DecFloat16());
    } else if (options.refTo === true) {
      createDataRefTo(target, options.name);
    } else if (name === "DECFLOAT34") {
      target.assign(new DecFloat34());
    } else {
      throwError("CX_SY_CREATE_DATA_ERROR");
    }
    if (options.typeLineOf === true) {
      // @ts-ignore
      target.assign(target.getPointer().getRowType().clone());
    }
  } else if (options?.typeName) {
    switch (options.typeName) {
      case "C":
        {
          let length = 1;
          if (options.length) {
            length = options.length.get();
          }
          target.assign(new Character(length));
        }
        break;
      case "N":
        {
          let length = 1;
          if (options.length) {
            length = options.length.get();
          }
          target.assign(new Numc({length: length}));
        }
        break;
      case "X":
        {
          let length = 1;
          if (options.length) {
            length = options.length.get();
          }
          target.assign(new Hex({length: length}));
        }
        break;
      case "P":
        {
          let length = 1;
          if (options.length) {
            length = options.length.get();
          }
          let decimals = 0;
          if (options.decimals) {
            decimals = options.decimals.get();
          }
          target.assign(new Packed({length: length, decimals: decimals}));
        }
        break;
      case "F":
        target.assign(new Float());
        break;
      case "D":
        target.assign(new Date());
        break;
      case "T":
        target.assign(new Time());
        break;
      case "I":
        target.assign(new Integer());
        break;
      case "STRING":
        target.assign(new String());
        break;
      case "INT8":
        target.assign(new Integer8());
        break;
      case "XSTRING":
        target.assign(new XString());
        break;
      case "UTCLONG":
        target.assign(new UTCLong());
        break;
      case "DECFLOAT34":
        target.assign(new DecFloat34());
        break;
      case "DECFLOAT16":
        target.assign(new DecFloat16());
        break;
      default:
        if (abap.DDIC[options.typeName.trimEnd()] && options.table) {
          // static "TYPE STANDARD TABLE OF <ddic>", same as the dynamic name variant above
          target.assign(new abap.types.Table(abap.DDIC[options.typeName.trimEnd()].type(), tableOptions));
        } else if (abap.DDIC[options.typeName.trimEnd()]) {
          target.assign(abap.DDIC[options.typeName.trimEnd()].type().clone());
        } else if (options.typeName.includes("=>")) {
          const [className, typeName] = options.typeName.toUpperCase().split("=>");

          if (abap.Classes[className] === undefined) {
            throwError("CX_SY_CREATE_DATA_ERROR");
          }
          if (abap.Classes[className][typeName.toLowerCase().trimEnd()] === undefined) {
            throwError("CX_SY_CREATE_DATA_ERROR");
          }

          target.assign(abap.Classes[className][typeName.toLowerCase().trimEnd()].clone());
        } else if (options.refTo === true) {
          // statically written "TYPE REF TO ...", the dynamic "TYPE REF TO (name)"
          // variant is handled in the options.name branch above
          createDataRefTo(target, options.typeName.trimEnd());
        } else {
          throw new Error("CREATE DATA, unknown type " + options.typeName);
        }
    }
  } else if (options?.type) {
    target.assign(options.type.clone() as any);
  } else if (options?.likeLineOf) {
    if (options.likeLineOf instanceof FieldSymbol) {
      options.likeLineOf = options.likeLineOf.getPointer() as Table;
    }
    target.assign(options.likeLineOf.getRowType().clone());
  } else if (options?.like) {
    if (options.like instanceof FieldSymbol) {
      options.like = options.like.getPointer();
    }
    if (options.table === true) {
      target.assign(new abap.types.Table(initialLike(options.like), tableOptions));
    } else {
      target.assign(initialLike(options.like));
    }
  } else {
    target.assign(target.getType()?.clone());
  }
}
