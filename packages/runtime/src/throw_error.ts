import {ABAP} from ".";
import {classConstructor} from "./class_constructor";

declare const abap: ABAP;

export async function throwErrorWithParameters(name: string, parameters?: object): Promise<never> {
  if (abap.Classes[name] !== undefined) {
    // raising the exception creates an instance of its class, see classConstructor
    await classConstructor(abap.Classes[name]);
    throw await new abap.Classes[name]().constructor_(parameters);
  } else {
    throw new Error(`Global class ${name} not found`);
  }
}

/** source position of the raising statement, read by CX_ROOT->GET_SOURCE_POSITION */
export type ExtraCX = {INTERNAL_FILENAME: string, INTERNAL_LINE: number};

/** synchronous, it cannot run the class constructors of the exception class: the generated CATCH and CLEANUP
 *  blocks run them before the exception is used, see TryTranspiler */
export function throwError(name: string, extra?: ExtraCX): never {
  if (abap.Classes[name] !== undefined) {
    const error = new abap.Classes[name]();
    if (extra !== undefined) {
      error.EXTRA_CX = extra;
    }
    throw error;
  } else {
    throw new Error(`Global class ${name} not found`);
  }
}

/** a method is called through an initial object reference, used as "(ref.get() ?? abap.throwRefIsInitial())" */
export function throwRefIsInitial(): never {
  throwError("CX_SY_REF_IS_INITIAL");
}
