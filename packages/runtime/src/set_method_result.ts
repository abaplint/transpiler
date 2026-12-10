import {ABAP} from ".";

declare const abap: ABAP;

// the conversion exceptions, and the runtime errors they are on a system when the
// RETURNING value of a functional method is converted into its receiver
const RUNTIME_ERRORS: [string, string][] = [
  ["CX_SY_CONVERSION_NO_NUMBER", "CONVT_NO_NUMBER"],
  ["CX_SY_CONVERSION_OVERFLOW", "CONVT_OVERFLOW"],
];

/** target = meth( ), and CALL METHOD ... RECEIVING r = target: the kernel converts the RETURNING
 *  value into the target as the method returns, and a conversion that fails there is a runtime
 *  error, which no CATCH handles. On a system the same conversion from a data object,
 *  target = obj->get( )->attr, or as an operand, meth( ) + 1, raises the catchable exception */
export function setMethodResult(target: {set: (value: any) => any}, value: any) {
  try {
    target.set(value);
  } catch (error) {
    for (const [exception, runtimeError] of RUNTIME_ERRORS) {
      const clas = abap.Classes[exception];
      if (clas !== undefined && error instanceof clas) {
        throw new Error(runtimeError, {cause: error});
      }
    }
    throw error;
  }
}
