import {throwError} from "./throw_error";
import {ICharacter} from "./types/_character";
import {ABAP} from ".";
import {Character, Date, FieldSymbol, Float, Hex, HexUInt8, Integer, Integer8, Numc, Packed, String, Time, XString} from "./types";

declare const abap: ABAP;

function findInterfaceMethod(obj: any, name: string): any {
  const suffix = "$" + name;
  const found: any[] = [];
  const seen = new Set<string>();

  let current = obj;
  while (current !== undefined && current !== null) {
    for (const key of Object.getOwnPropertyNames(current)) {
      if (seen.has(key)) {
        continue;
      }
      seen.add(key);
      if (key.endsWith(suffix) && typeof obj[key] === "function") {
        found.push(obj[key]);
      }
    }
    current = Object.getPrototypeOf(current);
  }

  return found.length === 1 ? found[0] : undefined;
}

function findFriendInterfaceMethod(obj: any, name: string): any {
  const suffix = "$" + name;
  const found = Object.keys(obj.FRIENDS_ACCESS_INSTANCE || {})
    .filter(key => key.endsWith(suffix))
    .map(key => obj.FRIENDS_ACCESS_INSTANCE[key]);

  return found.length === 1 ? found[0] : undefined;
}

/** the description in the static METHODS of the class that declares the method found as obj[name],
 *  undefined when it is not found there, then the signature is not known */
function findMethodDescription(obj: any, name: string, method: any): any {
  const isStatic = typeof obj === "function";
  let current = isStatic ? obj : obj.constructor;
  const upper = name.toUpperCase();
  while (typeof current === "function" && current !== Function.prototype) {
    if (Object.hasOwn(current, "METHODS") && current.METHODS?.[upper] !== undefined) {
      const holder = isStatic ? current : current.prototype;
      if (Object.hasOwn(holder, name) === false || holder[name] !== method) {
        return undefined;
      }
      return current.METHODS[upper];
    }
    current = Object.getPrototypeOf(current);
  }
  return undefined;
}

/** a formal of these types is fully typed, the actual must have the same technical type */
const CHECKED_FORMAL_TYPES = new Set(["CharacterType", "NumericType", "HexType", "PackedType", "IntegerType",
  "Integer8Type", "StringType", "XStringType", "FloatType", "DateType", "TimeType"]);

function sameTechnicalType(formal: any, actual: any): boolean {
  if (formal instanceof Hex || formal instanceof HexUInt8) {
    return (actual instanceof Hex || actual instanceof HexUInt8) && actual.getLength() === formal.getLength();
  } else if (formal instanceof Character || formal instanceof Numc) {
    return actual?.constructor === formal.constructor && actual.getLength() === formal.getLength();
  } else if (formal instanceof Packed) {
    return actual instanceof Packed && actual.getLength() === formal.getLength() && actual.getDecimals() === formal.getDecimals();
  } else if (formal instanceof Integer || formal instanceof Integer8 || formal instanceof String
      || formal instanceof XString || formal instanceof Float || formal instanceof Date || formal instanceof Time) {
    return actual?.constructor === formal.constructor;
  }
  // not an elementary type known here, not checked
  return true;
}

/** a dynamic call does not convert its actual parameters, a data object for a fully typed IMPORTING formal
 *  must have the same technical type, else CX_SY_DYN_CALL_ILLEGAL_TYPE, checked are the parameters
 *  the transpiler lists, the ones whose actual is a variable or a field symbol, not a literal */
function checkParameterTypes(description: any, checked: string[], input: any): void {
  for (const name of checked) {
    const formal = description.parameters?.[name.toUpperCase()];
    if (formal === undefined || formal.parm_kind !== "I" || CHECKED_FORMAL_TYPES.has(formal.type_name) === false) {
      continue;
    }
    let actual = input?.[name];
    if (actual instanceof FieldSymbol) {
      if (actual.isCasting() === true) {
        continue;
      }
      actual = actual.getPointer();
    }
    if (actual === undefined || actual === null) {
      continue;
    }
    if (sameTechnicalType(formal.type(), actual) === false) {
      throwError("CX_SY_DYN_CALL_ILLEGAL_TYPE");
    }
  }
}

/** @param checked lower case names of the EXPORTING parameters whose type is checked, see checkParameterTypes */
export function dynamicCallLookup(obj: any, methodName: string | ICharacter, checked?: string[]): any {
  if (obj === undefined) {
    // "CALL METHOD ref->(name)" with an initial reference
    throwError("CX_SY_REF_IS_INITIAL");
  }
  let name = typeof methodName === "string" ? methodName.toLowerCase().trimEnd() : methodName.get().toLowerCase().trimEnd();
  name = name.replaceAll("~", "$").replaceAll("/", "$");

  let ret = obj[name];

  if (ret !== undefined) {
    const description = checked !== undefined && checked.length > 0 && name.includes("$") === false
      ? findMethodDescription(obj, name, ret) : undefined;
    const bound = ret.bind(obj);
    ret = description === undefined ? bound : (input: any) => {
      checkParameterTypes(description, checked!, input);
      return bound(input);
    };
  } else if (obj.FRIENDS_ACCESS_INSTANCE !== undefined) {
    // it might be private, note this currently does not respect encapsulation properly
    // FRIENDS_ACCESS_INSTANCE is already .bind()'ed
    ret = obj.FRIENDS_ACCESS_INSTANCE[name];
  }
  if (ret === undefined && name.includes("$") === false) {
    ret = findInterfaceMethod(obj, name);
    if (ret !== undefined) {
      ret = ret.bind(obj);
    } else if (obj.FRIENDS_ACCESS_INSTANCE !== undefined) {
      ret = findFriendInterfaceMethod(obj, name);
    }
  }

  if (ret === undefined) {
    throwError("CX_SY_DYN_CALL_ILLEGAL_METHOD");
  }

  return ret;
}

/** the class of a dynamic class name, "CALL METHOD (name)=>meth": a local class of the current program or
 *  class pool (prefix), a global class, or a class by its absolute type name, "\\CLASS=ZCL_FOO",
 *  "\\CLASS-POOL=ZCL_FOO\\CLASS=LCL_BAR" or "\\PROGRAM=ZFOO\\CLASS=LCL_BAR", a local class is registered
 *  as "CLAS-ZCL_FOO-LCL_BAR" or "PROG-ZFOO-LCL_BAR" */
export function dynamicClassLookup(prefix: string, name: string): any {
  const trimmed = name.trimEnd();
  const found = abap.Classes[prefix + trimmed] ?? abap.Classes[trimmed];
  if (found !== undefined) {
    return found;
  }
  const upper = trimmed.toUpperCase();
  const local = /^\\(CLASS-POOL|PROGRAM)=([^\\]+)\\CLASS=([^\\]+)$/.exec(upper);
  if (local !== null) {
    return abap.Classes[(local[1] === "PROGRAM" ? "PROG" : "CLAS") + "-" + local[2] + "-" + local[3]];
  }
  const global = /^\\CLASS=([^\\]+)$/.exec(upper);
  if (global !== null) {
    return abap.Classes[global[1]];
  }
  return undefined;
}
