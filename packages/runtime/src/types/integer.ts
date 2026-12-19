import {throwError} from "../throw_error";
import {Date} from "./date";
import {Float} from "./float";
import {Hex} from "./hex";
import {XString} from "./xstring";
import {ICharacter} from "./_character";
import {INumeric} from "./_numeric";
import {Integer8} from "./integer8";
import {HexUInt8} from "./hex_uint8";
import {Character} from "./character";
import {String} from "./string";
import {DecFloat34} from "./decfloat34";
import {Time} from "./time";
import {FieldSymbol} from "./field_symbol";

export const DIGITS = new RegExp(/^\s*-?\+?\d+\.?\d* *$/i);

export const MAX_INTEGER = 2147483647;
export const MIN_INTEGER = -2147483648;

export function toInteger(value: string, exception = true): number {
  if (value.endsWith("-")) {
    value = "-" + value.substring(0, value.length - 1);
  }

  if (DIGITS.test(value) === false) {
    if (value.trim().length === 0) {
      value = "0";
    } else if (exception === true) {
      throwError("CX_SY_CONVERSION_NO_NUMBER");
    } else {
      throw new Error("CONVT_NO_NUMBER");
    }
  }
  return roundHalfAwayFromZero(parseFloat(value));
}

/** text that a move converts to i, see toInteger: blanks are 0, the sign may trail */
export function isIntegerText(value: string): boolean {
  if (value.endsWith("-")) {
    value = "-" + value.substring(0, value.length - 1);
  }
  return DIGITS.test(value) || value.trim().length === 0;
}

// ABAP rounds a half away from zero when a float is moved to an integer,
// on both sides: 0.5 is 1 and -0.5 is -1. Math.round rounds a half towards
// positive infinity, so -0.5 was 0 (and -0 at that)
export function roundHalfAwayFromZero(value: number): number {
  const rounded = value < 0 ? -Math.round(-value) : Math.round(value);
  return rounded === 0 ? 0 : rounded;
}

export class Integer implements INumeric {
  private value: number;
  private constant: boolean = false;
  private integerCalculationType = true;
  private readonly qualifiedName: string | undefined;
  /** short text of a DDIC table field typed with a built-in type, DD03P-DDTEXT */
  private readonly description: string | undefined;

  public constructor(input?: {qualifiedName?: string, description?: string}) {
    this.value = 0;
    this.qualifiedName = input?.qualifiedName;
    this.description = input?.description;
  }

  /** ABAP determines the calculation type from the operand types, character-like operands raise it
   * above type i even if the intermediate result is integer, ie. "'1.0' * 18 / 16" is not rounded */
  public clearIntegerCalculationType(): Integer {
    this.integerCalculationType = false;
    return this;
  }

  public isIntegerCalculationType(): boolean {
    return this.integerCalculationType;
  }

  public getQualifiedName() {
    return this.qualifiedName;
  }

  public getDescription() {
    return this.description;
  }

  public clone(): Integer {
    const n = new Integer({qualifiedName: this.qualifiedName, description: this.description});
    // set without trigger checks and padding
    n.value = this.value;
    return n;
  }

  public setConstant() {
    this.constant = true;
    return this;
  }

  /** The result of + - * DIV MOD on integer operands, not checked against the range of i:
   * the calculation type depends on the target as well, f = i * i is computed in f on a
   * system, and the runtime does not know the target here. The check is made where the
   * result is moved to an i, see set( ) */
  public static arithmeticResult(value: number): Integer {
    const n = new Integer();
    n.value = value;
    return n;
  }

  private fromText(text: string): number {
    try {
      return toInteger(text);
    } catch (e) {
      // a system clears the target before it raises, so the handler sees it initial
      this.value = 0;
      throw e;
    }
  }

  public set(value: INumeric | ICharacter | Hex | string | number | Integer | Float | DecFloat34 | Integer8) {
    if (this.constant === true) {
      throw new Error("Changing constant");
    }

    const before = this.value;
    if (typeof value === "number") {
      this.value = roundHalfAwayFromZero(value);
    } else if (value instanceof Integer) {
      // an i always fits; a value outside the range is the result of + - * in calculation
      // type i, which a system raises as CX_SY_ARITHMETIC_OVERFLOW, 2147483647 + 1 does not wrap
      const number = value.get();
      if (number > MAX_INTEGER || number < MIN_INTEGER) {
        throwError("CX_SY_ARITHMETIC_OVERFLOW");
      }
      this.value = number;
    } else if (value instanceof Character) {
      this.value = this.fromText(value.get());
    } else if (value instanceof String) {
      this.value = this.fromText(value.get());
    } else if (value instanceof Integer8) {
      this.set(Number(value.get()));
    } else if (value instanceof FieldSymbol) {
// dispatch on the type the field symbol points to, get() would only give its plain value
      if (value.getPointer() === undefined) {
        throw new Error("GETWA_NOT_ASSIGNED");
      }
      this.set(value.getPointer());
    } else if (value instanceof Time) {
// t is converted to the number of seconds since midnight, not the HHMMSS digits
      this.value = value.getNumeric();
    } else if (value instanceof Float || value instanceof DecFloat34) {
      this.set(roundHalfAwayFromZero(value.getRaw()));
    } else if (value instanceof Date) {
// d is converted to the number of days since 01.01.0001, not the YYYYMMDD digits
      this.value = value.getNumeric();
    } else if (value instanceof Hex || value instanceof XString || value instanceof HexUInt8) {
// the last four bytes, 00 on the left, as a signed integer; an empty xstring is 0
      const hex = value.get().slice(-8);
      let num = hex === "" ? 0 : parseInt(hex, 16);
      if (hex.length === 8 && num > 0x7FFFFFFF) {
        num = num - 0x100000000;
      }
      this.set(num);
    } else if (typeof value === "string") {
      this.value = this.fromText(value);
    } else {
      this.set(value.get());
    }

    // a value that does not fit into i raises, a system does not wrap: 10000000000 from a
    // p, an f, an int8 or text is CX_SY_CONVERSION_OVERFLOW, and the target keeps its value.
    // An x is read as the last four bytes in two's complement above, which always fits
    if (this.value > MAX_INTEGER || this.value < MIN_INTEGER) {
      this.value = before;
      throwError("CX_SY_CONVERSION_OVERFLOW");
    }
    return this;
  }

  public clear(): void {
    this.value = 0;
  }

  public get(): number {
    return this.value;
  }
}
