import {FieldSymbol, Integer, Integer8} from "../types";
import {int8Result} from "../types/integer8";
import {throwError} from "../throw_error";
import {ICharacter} from "../types/_character";
import {INumeric} from "../types/_numeric";

type Operand = number | string | ICharacter | INumeric | Integer8;

export function ipow(input: {base: Operand, exp: Operand}) {
  let operand: unknown = input.base;
  while (operand instanceof FieldSymbol) {
    operand = operand.getPointer();
  }
  if (operand instanceof Integer8) {
    const exponent = new Integer().set(input.exp).get();
    if (exponent >= 0) {
      const value = operand.get();
      // Any base outside -1..1 raised to more than 63 cannot fit in int8.
      if (exponent > 63 && (value < -1n || value > 1n)) {
        throwError("CX_SY_ARITHMETIC_OVERFLOW");
      }
      return int8Result(value ** BigInt(exponent));
    }
  }

  let base: number | undefined = undefined;
  if (typeof input.base === "number") {
    base = input.base;
  } else if ( typeof input.base === "string") {
    base = parseFloat(input.base);
  } else {
    base = parseFloat(input.base.get().toString());
  }

  let exp: number | undefined = undefined;
  if (typeof input.exp === "number") {
    exp = input.exp;
  } else if ( typeof input.exp === "string") {
    exp = parseFloat(input.exp);
  } else {
    exp = parseFloat(input.exp.get().toString());
  }

  return Math.pow(base, exp).toFixed(0);
}