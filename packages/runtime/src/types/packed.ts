import {Float} from "./float";
import {Date} from "./date";
import {INumeric} from "./_numeric";
import {throwError} from "../throw_error";
import {Integer8} from "./integer8";
import {DecFloat34} from "./decfloat34";
import {Time} from "./time";
import {FieldSymbol} from "./field_symbol";
import {roundHalfAwayFromZero} from "./integer";

const digits = new RegExp(/^\s*-?\+?\d*\.?\d*(?:E[+-]?\d+)? *$/i);

/** text that a move converts to p, see set( ): blanks are 0 */
export function isPackedText(value: string): boolean {
  return value.trim().length === 0 || digits.test(value);
}

// the largest scaled value per length
const MAXIMUM = new Map<number, bigint>();

function pow10(exp: number): bigint {
  return 10n ** BigInt(exp);
}

// rescale a non-negative magnitude from fromScale to toScale decimal places,
// rounding half away from zero
function rescale(mag: bigint, fromScale: number, toScale: number): bigint {
  if (toScale >= fromScale) {
    return mag * pow10(toScale - fromScale);
  }
  const div = pow10(fromScale - toScale);
  const q = mag / div;
  const r = mag % div;
  return r * 2n >= div ? q + 1n : q;
}

// format a non-negative magnitude at the given scale as a decimal string
function formatMag(mag: bigint, scale: number): string {
  let s = mag.toString();
  if (scale === 0) {
    return s;
  }
  while (s.length <= scale) {
    s = "0" + s;
  }
  const intPart = s.slice(0, s.length - scale);
  const fracPart = s.slice(s.length - scale);
  return intPart + "." + fracPart;
}

export class Packed implements INumeric {
  // value holds the number scaled by 10^decimals, as a bigint, to keep full precision
  private value: bigint;
  private readonly length: number;
  private readonly decimals: number;
  private readonly qualifiedName: string | undefined;
  /** short text of a DDIC table field typed with a built-in type, DD03P-DDTEXT */
  private readonly description: string | undefined;

  public constructor(input?: {length?: number, decimals?: number, qualifiedName?: string, description?: string}) {
    this.value = 0n;

    this.length = 666;
    if (input?.length) {
      this.length = input.length;
    }

    this.decimals = 0;
    if (input?.decimals) {
      this.decimals = input.decimals;
    }

    this.qualifiedName = input?.qualifiedName;
    this.description = input?.description;
  }

  public clone(): Packed {
    const n = new Packed({length: this.length, decimals: this.decimals, qualifiedName: this.qualifiedName, description: this.description});
    n.value = this.value;
    return n;
  }

  public getQualifiedName() {
    return this.qualifiedName;
  }

  public getDescription() {
    return this.description;
  }

  /** the result of a calculation in type p: it may hold more than the 31 digits of its
   * length, the target checks its own length */
  public static calculated(scaled: bigint, decimals: number): Packed {
    const ret = new Packed({length: 16, decimals});
    ret.value = scaled;
    return ret;
  }

  /** the value multiplied by 10 ** decimals */
  public getScaled(): bigint {
    return this.value;
  }

  private numberToScaled(value: number): bigint {
    const factor = Math.pow(10, this.decimals);
    // a half is rounded away from zero, also for negative values: -1.125 is -1.13
    return BigInt(roundHalfAwayFromZero(value * factor));
  }

  private stringToScaled(input: string): bigint {
    let str = input.trim();

    let negative = false;
    while (str.length > 0 && (str[0] === "+" || str[0] === "-")) {
      if (str[0] === "-") {
        negative = true;
      }
      str = str.slice(1);
    }

    if (/[eE]/.test(str)) {
      // scientific notation, fall back to floating point parsing
      return this.numberToScaled(parseFloat((negative ? "-" : "") + str));
    }

    let intPart = str;
    let fracPart = "";
    const dot = str.indexOf(".");
    if (dot >= 0) {
      intPart = str.slice(0, dot);
      fracPart = str.slice(dot + 1);
    }
    if (intPart === "") {
      intPart = "0";
    }

    const kept = fracPart.slice(0, this.decimals).padEnd(this.decimals, "0");
    let scaled = BigInt(intPart + kept);
    // round half up based on the first dropped fractional digit
    if (fracPart.length > this.decimals && fracPart[this.decimals] >= "5") {
      scaled += 1n;
    }

    return negative ? -scaled : scaled;
  }

  public set(value: INumeric | number | string) {
    const before = this.value;
    if (typeof value === "number") {
      this.value = this.numberToScaled(value);
    } else if (typeof value === "string") {
      if (value.trim().length === 0) {
        this.value = 0n;
        return this;
      } else if (digits.test(value) === false) {
        // a system clears the target before it raises, so the handler sees it initial
        this.value = 0n;
        throwError("CX_SY_CONVERSION_NO_NUMBER");
      }

      this.value = this.stringToScaled(value);
    } else if (value instanceof Packed) {
// exact, get() would go through a double and lose digits beyond 2^53
      this.value = this.stringToScaled(value.toFixed(value.getDecimals()));
    } else if (value instanceof Integer8) {
      this.value = (value.get() as unknown as bigint) * pow10(this.decimals);
    } else if (value instanceof Date) {
// d is converted to the number of days since 01.01.0001, not the YYYYMMDD digits
      this.value = BigInt(value.getNumeric()) * pow10(this.decimals);
    } else if (value instanceof DecFloat34) {
// exact, getRaw() would go through a double
      this.value = this.stringToScaled(value.toText());
    } else if (value instanceof Float) {
      this.value = this.numberToScaled(value.getRaw());
    } else if (value instanceof FieldSymbol) {
// dispatch on the type the field symbol points to, get() would only give its plain value
      if (value.getPointer() === undefined) {
        throw new Error("GETWA_NOT_ASSIGNED");
      }
      this.set(value.getPointer());
    } else if (value instanceof Time) {
// t is converted to the number of seconds since midnight, not the HHMMSS digits
      this.value = BigInt(value.getNumeric()) * pow10(this.decimals);
    } else {
      this.set(value.get());
    }

    // LENGTH n holds 2n - 1 digits, including the decimals
    if (this.value > this.maximum() || this.value < -this.maximum()) {
      this.value = before;
      throwError("CX_SY_CONVERSION_OVERFLOW");
    }
    return this;
  }

  private maximum(): bigint {
    let maximum = MAXIMUM.get(this.length);
    if (maximum === undefined) {
      maximum = pow10(this.length * 2 - 1) - 1n;
      MAXIMUM.set(this.length, maximum);
    }
    return maximum;
  }

  public getLength() {
    return this.length;
  }

  public getDecimals() {
    return this.decimals;
  }

  // returns the value as a fixed decimal string with the given number of
  // decimals, keeping full precision (unlike get() which is limited to double)
  public toFixed(decimals: number): string {
    const negative = this.value < 0n;
    const mag = negative ? -this.value : this.value;
    const scaled = rescale(mag, this.decimals, decimals);
    const formatted = formatMag(scaled, decimals);
    return (negative ? "-" : "") + formatted;
  }

  public clear(): void {
    this.value = 0n;
  }

  public get(): number {
    return Number(this.value) / Math.pow(10, this.decimals);
  }
}
