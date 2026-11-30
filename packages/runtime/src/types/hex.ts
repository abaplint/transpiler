import {parse} from "../operators/_parse";
import {Float} from "./float";
import {Integer} from "./integer";
import {XString} from "./xstring";
import {ICharacter} from "./_character";
import {INumeric} from "./_numeric";
import {throwError} from "../throw_error";
import {Integer8} from "./integer8";

const HEX_PREFIX = /^[A-F0-9]*/;

export class Hex implements ICharacter {
  private value: string;
  private readonly length: number;
  private readonly qualifiedName: string | undefined;
  /** short text of a DDIC table field typed with a built-in type, DD03P-DDTEXT */
  private readonly description: string | undefined;

  public constructor(input?: {length?: number, qualifiedName?: string, description?: string}) {
    this.length = input?.length ? input?.length : 1;
    this.qualifiedName = input?.qualifiedName;
    this.description = input?.description;
    this.clear();
  }

  public clone(): Hex {
    const n = new Hex({length: this.length, qualifiedName: this.qualifiedName, description: this.description});
    n.value = this.value;
    return n;
  }

  public getQualifiedName() {
    return this.qualifiedName;
  }

  public getDescription() {
    return this.description;
  }

  public set(value: ICharacter | INumeric | string | number | Integer | Integer8 | Float | Hex | XString): Hex {
    const doubleLength = this.length * 2;
    if (typeof value === "string") {
      this.value = value;
    } else if (typeof value === "number") {
      const maxVal = Math.pow(2, this.length * 8);
      if (value < 0) {
        let hex = Math.round(value + 0x100000000).toString(16).toUpperCase();
        if (hex.length > doubleLength) {
          hex = hex.substring(hex.length - doubleLength);
        }
        this.value = hex;
      } else if (value >= maxVal) {
        const sub = value % maxVal;
        this.value = Math.round(sub).toString(16).toUpperCase();
      } else {
        this.value = Math.round(value).toString(16).toUpperCase();
      }
      this.value = this.value.padStart(doubleLength, "0");
    } else if (value instanceof Integer8) {
      // the eight bytes in two's complement, right aligned: a shorter target keeps
      // the last bytes, a longer one is zero padded on the left
      const hex = BigInt.asUintN(64, value.get()).toString(16).toUpperCase();
      return this.set(hex.slice(-doubleLength).padStart(doubleLength, "0"));
    } else if (value instanceof Hex || value instanceof XString) {
      this.value = value.get();
    } else {
      const v = value.get();
      if (value instanceof Float) {
        return this.set(value.getRaw());
      } else if (typeof v === "number") {
        return this.set(v);
      } else {
        // c -> x: the leading hexadecimal digits, upper case only, and a
        // trailing half byte padded with 0; the first other character ends
        // the conversion, so "ABG1" is AB, "0a1B" is 00
        this.value = HEX_PREFIX.exec(v)![0];
        if (this.value.length % 2 === 1) {
          this.value += "0";
        }
      }
    }

    if (this.value.length > doubleLength) {
      this.value = this.value.substr(0, doubleLength);
    } else if (this.value.length < doubleLength) {
      this.value = this.value.padEnd(doubleLength, "0");
    }
//    this.value = this.value.toUpperCase(); // todo, for some reason abapNTLM needs this? investigate
    return this;
  }

  public getLength() {
    return this.length;
  }

  public clear(): void {
    this.value = "0".repeat(this.length * 2);
  }

  public get(): string {
    return this.value;
  }

  public getOffset(input: {offset?: number | INumeric | Hex | Integer8, length?: number | INumeric | Hex | Integer8}) {
    let offset = input?.offset;
    if (offset) {
      if (offset instanceof Integer8) {
        offset = Number(offset.get());
      } else {
        offset = parse(offset);
      }
      if (offset * 2 > this.value.length
          || offset < 0) {
        throwError("CX_SY_RANGE_OUT_OF_BOUNDS");
      }
    }

    let length = input?.length;
    if (length) {
      if (length instanceof Integer8) {
        length = Number(length.get());
      } else {
        length = parse(length);
      }
      if (length * 2 > this.value.length
          || length < 0) {
        throwError("CX_SY_RANGE_OUT_OF_BOUNDS");
      }
    }

    // NOTE: this only copies the minimal length of the string,
    if (offset !== undefined && length !== undefined) {
      if (offset * 2 + length * 2 > this.value.length) {
        throwError("CX_SY_RANGE_OUT_OF_BOUNDS");
      }
      return new XString().set(this.value.substr(offset * 2, length * 2));
    } else if (offset !== undefined) {
      return new XString().set(this.value.substr(offset * 2));
    } else if (length !== undefined) {
      return new XString().set(this.value.substr(0, length * 2));
    } else {
      throw new Error("hex: getOffset, unexpected");
    }
  }
}