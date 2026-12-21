import {throwError} from "../throw_error";
import {Date} from "./date";
import {Float} from "./float";
import {Hex} from "./hex";
import {XString} from "./xstring";
import {ICharacter} from "./_character";
import {INumeric} from "./_numeric";
import {Integer, roundHalfAwayFromZero} from "./integer";
import {HexUInt8} from "./hex_uint8";
import {DecFloat34} from "./decfloat34";
import {Time} from "./time";
import {FieldSymbol} from "./field_symbol";
import {Packed} from "./packed";
import {roundToBigInt} from "./_decimal";

const digits = new RegExp(/^\s*-?\+?\d+\.?\d* *$/i);

/** text that a move converts to int8, see set( ): blanks are 0, the sign may trail */
export function isInteger8Text(value: string): boolean {
  if (value.endsWith("-")) {
    value = "-" + value.substring(0, value.length - 1);
  }
  return value.trim().length === 0 || digits.test(value);
}

/** the result of an operation in calculation type int8: outside -2^63 .. 2^63-1 it is CX_SY_ARITHMETIC_OVERFLOW */
export function int8Result(value: bigint): Integer8 {
  if (value !== BigInt.asIntN(64, value)) {
    throwError("CX_SY_ARITHMETIC_OVERFLOW");
  }
  return new Integer8().set(value);
}

export class Integer8 {
  private value: bigint;
  private readonly qualifiedName: string | undefined;
  /** short text of a DDIC table field typed with a built-in type, DD03P-DDTEXT */
  private readonly description: string | undefined;

  public constructor(input?: {qualifiedName?: string, description?: string}) {
    this.value = 0n;
    this.qualifiedName = input?.qualifiedName;
    this.description = input?.description;
  }

  public clone(): Integer8 {
    const n = new Integer8({qualifiedName: this.qualifiedName, description: this.description});
    // set without trigger checks and padding
    n.value = this.value;
    return n;
  }

  public getQualifiedName() {
    return this.qualifiedName;
  }

  public getDescription() {
    return this.description;
  }

  public set(value: INumeric | ICharacter | Hex | string | number | bigint | Integer8 | Integer | Float | DecFloat34) {
    if (typeof value === "number") {
      this.value = BigInt(roundHalfAwayFromZero(value));
    } else if (typeof value === "bigint") {
      this.value = value;
    } else if (typeof value === "string") {
      if (value.endsWith("-")) {
        value = "-" + value.substring(0, value.length - 1);
      }
      if (value.trim().length === 0) {
        value = "0";
      } else if (digits.test(value) === false) {
        // a system clears the target before it raises, so the handler sees it initial
        this.value = 0n;
        throwError("CX_SY_CONVERSION_NO_NUMBER");
      }
      // Round the magnitude from the first fractional digit, keeping the whole part exact.
      const point = value.indexOf(".");
      if (point === -1) {
        this.value = BigInt(value);
      } else {
        this.value = BigInt(value.substring(0, point));
        if (value.charAt(point + 1) >= "5") {
          this.value += value.trimStart().startsWith("-") ? -1n : 1n;
        }
      }
    } else if (value instanceof Date) {
// d is converted to the number of days since 01.01.0001, not the YYYYMMDD digits
      this.value = BigInt(value.getNumeric());
    } else if (value instanceof DecFloat34) {
// exact, getRaw() would go through a double
      this.value = roundToBigInt(value.getDecimal());
    } else if (value instanceof Packed) {
// exact and rounded half away from zero, get() would go through a double
      const rounded = BigInt(value.toFixed(0));
      if (rounded !== BigInt.asIntN(64, rounded)) {
        throwError("CX_SY_ARITHMETIC_OVERFLOW");
      }
      this.value = rounded;
    } else if (value instanceof Float) {
      this.set(roundHalfAwayFromZero(value.getRaw()));
    } else if (value instanceof FieldSymbol) {
// dispatch on the type the field symbol points to, get() would only give its plain value
      if (value.getPointer() === undefined) {
        throw new Error("GETWA_NOT_ASSIGNED");
      }
      this.set(value.getPointer());
    } else if (value instanceof Time) {
// t is converted to the number of seconds since midnight, not the HHMMSS digits
      this.value = BigInt(value.getNumeric());
    } else if (value instanceof Hex || value instanceof XString || value instanceof HexUInt8) {
// the last eight bytes, two's complement; a shorter source is zero padded on the left, so it is never negative
      const hex = value.get();
      this.value = hex === "" ? 0n : BigInt.asIntN(64, BigInt("0x" + hex));
    } else {
      this.set(value.get());
    }
    return this;
  }

  public clear(): void {
    this.value = 0n;
  }

  public get(): bigint {
    return this.value;
  }
}
