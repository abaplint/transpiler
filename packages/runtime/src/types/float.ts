import {throwError} from "../throw_error";
import {Date} from "./date";
import {Hex} from "./hex";
import {XString} from "./xstring";
import {ICharacter} from "./_character";
import {INumeric} from "./_numeric";
import {Integer8} from "./integer8";
import {DecFloat34} from "./decfloat34";
import {Time} from "./time";
import {FieldSymbol} from "./field_symbol";

// A float writes itself out with a comma for the decimal separator, so
// reading one back has to accept a comma. Both are allowed rather than only
// the comma: ABAP source literals carry a point, `CONV f( '0.25' )` is
// everywhere, and a separator that is legal on the way out and illegal on the
// way in is not a rule, it is a trap.
const FLOAT_DIGITS = /^\s*[+-]?(\d+[.,]?\d*|[.,]\d+)([eE][+-]?\d+)? *$/;

/** text that a move converts to f, see set( ): blanks are 0, the sign may trail */
export function isFloatText(value: string): boolean {
  if (value.trim().length === 0) {
    return true;
  }
  if (value.endsWith("-")) {
    value = "-" + value.substring(0, value.length - 1);
  }
  return FLOAT_DIGITS.test(value);
}

/*
function getNumberParts(x: number) {
  if(isNaN(x)) {
    throw new Error("Float NaN";
  }
  const sig = x > 0 ? 1 : -1;
  if (!isFinite(x)) {
    throw new Error("Float not finite";
  }
  x = Math.abs(x);
  const exp = Math.floor(Math.log(x) * Math.LOG2E) - 52;
  const man = x / Math.pow(2, exp);
  return {mantissa: sig * man, exponent: exp};
}
*/

export class Float {
  private value: number;
  private integerCalculationType = false;
  private readonly qualifiedName: string | undefined;
  /** short text of a DDIC table field typed with a built-in type, DD03P-DDTEXT */
  private readonly description: string | undefined;

  public constructor(input?: {qualifiedName?: string, description?: string}) {
    this.value = 0;
    this.qualifiedName = input?.qualifiedName;
    this.description = input?.description;
  }

  public clone(): Float {
    const n = new Float({qualifiedName: this.qualifiedName, description: this.description});
    n.value = this.value;
    return n;
  }

  /** ABAP calculates in type i if all operands are integers, ie. "3 / 2" is 2. The exact value is
   * kept here, so assigning to a float or packed target, which raises the calculation type, still
   * gives the exact result. Consumers without a target type must use getCalculationValue() */
  public setIntegerCalculationType(): Float {
    this.integerCalculationType = true;
    return this;
  }

  /** value as seen by the calculation type, ie. rounded if the calculation type is integer */
  public getCalculationValue(): number {
    if (this.integerCalculationType === true) {
      // ABAP rounds half away from zero
      return this.value < 0 ? -Math.round(-this.value) : Math.round(this.value);
    }
    return this.value;
  }

  public getQualifiedName() {
    return this.qualifiedName;
  }

  public getDescription() {
    return this.description;
  }

  public set(value: INumeric | ICharacter | Hex | string | number) {
    if (typeof value === "number") {
      // every f calculation builds its result here, a result beyond the double range is an
      // overflow, and the target keeps its old value
      if (value === Infinity || value === -Infinity) {
        throwError("CX_SY_ARITHMETIC_OVERFLOW");
      }
      this.value = value;
    } else if (typeof value === "string" && value.trim().length === 0) {
      this.value = 0;
    } else if (typeof value === "string") {
      if (value.endsWith("-")) {
        value = "-" + value.substring(0, value.length - 1);
      }
      if (FLOAT_DIGITS.test(value) === false) {
        // a system clears the target before it raises, so the handler sees it initial
        this.value = 0;
        throwError("CX_SY_CONVERSION_NO_NUMBER");
      }
      this.value = parseFloat(value.replace(",", "."));
    } else if (value instanceof Integer8) {
      this.value = Number(value.get());
    } else if (value instanceof Date) {
// d is converted to the number of days since 01.01.0001, not the YYYYMMDD digits
      this.value = value.getNumeric();
    } else if (value instanceof Float || value instanceof DecFloat34) {
      this.value = value.getRaw();
    } else if (value instanceof FieldSymbol) {
// dispatch on the type the field symbol points to, get() would only give its plain value
      if (value.getPointer() === undefined) {
        throw new Error("GETWA_NOT_ASSIGNED");
      }
      this.set(value.getPointer());
    } else if (value instanceof Time) {
// t is converted to the number of seconds since midnight, not the HHMMSS digits
      this.value = value.getNumeric();
    } else if (value instanceof Hex || value instanceof XString) {
// todo, how/if should this work?
      this.set(parseInt(value.get(), 16));
    } else {
      this.set(value.get());
    }
    return this;
  }

  public clear(): void {
    this.value = 0;
  }

  public getRaw(): number {
    return this.value;
  }

  public get(): string {
    let text = new Number(this.value).toExponential(16);
    text = text.replace(".", ",");
    if (text.includes("e+")) {
      const split = text.split("e+");
      const mantissa = split[0];
      const exponent = split[1].padStart(2, "0");
      return mantissa + "E+" + exponent;
    } else {
      const split = text.split("e-");
      const mantissa = split[0];
      const exponent = split[1].padStart(2, "0");
      return mantissa + "E-" + exponent;
    }
  }
}
