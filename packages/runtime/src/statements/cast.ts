import {ExtraCX, throwError} from "../throw_error";
import {ABAPObject, DataReference, FieldSymbol} from "../types";
import {ABAP} from "..";

declare const abap: ABAP;

// todo, field symbols as input?
// check with javascript instanceof?
// handling interfaces?
// todo: remove the "async"
export async function cast(target: ABAPObject | FieldSymbol, source: ABAPObject, extra?: ExtraCX) {
  if (source instanceof ABAPObject && source.get() === undefined) {
    target.clear();
    return;
  }

  // eslint-disable-next-line prefer-const
  let checkIntf = true;

  if (source instanceof FieldSymbol) {
    if (source.getPointer() === undefined) {
      throw new Error("GETWA_NOT_ASSIGNED");
    }
    await cast(target, source.getPointer(), extra);
    return;
  } else if (target instanceof FieldSymbol && target.getPointer() === undefined) {
    throw new Error("GETWA_NOT_ASSIGNED");
  }

  // ?= between data references: no static check (that is what makes it a cast), the object the source points to
  // must fit the target's type instead
  const targetRef = target instanceof FieldSymbol ? target.getPointer() : target;
  if (targetRef instanceof DataReference && (source as any) instanceof DataReference) {
    const pointer = (source as any as DataReference).getPointer();
    const type = targetRef.getType();
    if (pointer !== undefined && targetRef.isGeneric() === false && type !== undefined
        && type.constructor !== pointer.constructor) {
      throwError("CX_SY_MOVE_CAST_ERROR", extra);
    }
    targetRef.assign(pointer);
    return target;
  }

  let targetName: string | undefined = undefined;
  if (target.getQualifiedName) {
    targetName = target.getQualifiedName()?.toUpperCase();
  }

  let targetClass = abap.Classes[targetName!];
  if (targetClass === undefined) {
    // todo, for unit testing,
    targetClass = abap.Classes["PROG-ZFOOBAR-" + targetName];
  }
  if (targetClass === undefined && target instanceof ABAPObject) {
    // local class, RTTI name "\CLASS-POOL=ZCL_FOO\CLASS=LCL_BAR" is registered as "CLAS-ZCL_FOO-LCL_BAR"
    const match = /^\\(CLASS-POOL|PROGRAM)=([^\\]+)\\CLASS=(.+)$/.exec(target.getRTTIName()?.toUpperCase() || "");
    if (match) {
      const prefix = match[1] === "PROGRAM" ? "PROG" : "CLAS";
      targetClass = abap.Classes[prefix + "-" + match[2] + "-" + match[3]];
    }
  }

  if (targetClass?.INTERNAL_TYPE === "CLAS") {
    // using "instanceof" is probably wrong in some cases,
    // https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Operators/instanceof
    if (source.get() instanceof targetClass === false) {
      throwError("CX_SY_MOVE_CAST_ERROR", extra);
    }
  } else if (checkIntf === true && targetClass?.INTERNAL_TYPE === "INTF") {
    const list: string[] = source.get().constructor.IMPLEMENTED_INTERFACES;
    const isImplemented = list.some(i => i === targetName);
    if (isImplemented === false) {
      throwError("CX_SY_MOVE_CAST_ERROR", extra);
    }
  }
  target.set(source);

  return target;
}