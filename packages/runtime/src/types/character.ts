import {parse} from "../operators/_parse";
import {throwError} from "../throw_error";
import {FieldSymbol} from "./field_symbol";
import {Hex} from "./hex";
import {String} from "./string";
import {Structure} from "./structure";
import {AbstractTypeData} from "./_abstract_type_data";
import {ICharacter} from "./_character";
import {INumeric} from "./_numeric";
import {Integer} from "./integer";
import {Integer8} from "./integer8";
import {Float} from "./float";

const TRIMREGEX = / *$/;

const initialValues: {[length: number]: string} = {};

export class Character implements ICharacter {
  private value: string;
  private constant: boolean = false;
  /** the value as a number, filled by getNumeric() only when this is a constant.
   * set() cannot invalidate it because set() throws on a constant; clear() can,
   * and does, because it is not covered by that check. */
  private numeric: number | undefined = undefined;
  private readonly length: number;
  private readonly extra: AbstractTypeData | undefined;

  public constructor(length?: number, extra?: AbstractTypeData) {
    this.length = length || 1;
    if (typeof this.length === "object") {
      throw new Error("Character, invalid length, object: " + JSON.stringify(this.length));
    } else if (this.length <= 0) {
      throw new Error("Character, invalid length, less than zero");
    }
    this.extra = extra;
    this.clear();
  }

  public clone(): Character {
    const n = new Character(this.length, this.extra);
    // set without trigger checks and padding
    n.value = this.value;
    return n;
  }

  public setConstant() {
    this.constant = true;
    return this;
  }

  public set(value: ICharacter | string | Structure | FieldSymbol | Integer | Integer8) {
    if (this.constant === true) {
      throw new Error("Changing constant");
    }

    if (typeof value === "string") {
      this.value = value;
    } else if (typeof value === "number") {
      this.value = value + "";
    } else if (value instanceof FieldSymbol) {
      if (value.getPointer() === undefined) {
        throw new Error("GETWA_NOT_ASSIGNED");
      }
      this.set(value.getPointer());
      return this;
    } else if (value instanceof Structure) {
      this.set(value.getCharacter());
      return this;
    } else if (value instanceof String) {
      // an enumerated value becomes the name of its constant
      this.value = value.getText();
    } else if (value instanceof Integer) {
      const int = value.get();
      this.value = this.integerText(Math.abs(int) + "", int < 0);
    } else if (value instanceof Integer8) {
      // as for i; bigint keeps the int8 minimum exact
      const int8 = value.get();
      this.value = this.integerText((int8 < 0n ? -int8 : int8) + "", int8 < 0n);
    } else if (value instanceof Float) {
      // right-aligned, with a decimal point; Float.get() writes a comma
      this.value = value.get().replace(",", ".").padStart(this.length, " ");
    } else {
      this.value = value.get() + "";
    }

    if (this.value.length > this.length) {
      this.value = this.value.substr(0, this.length);
    } else if (this.value.length < this.length) {
      this.value = this.value.padEnd(this.length, " ");
    }
    return this;
  }

  /** an integer as text: right-aligned, the sign last, a blank in its place when positive.
   * When the digits and the minus sign do not fit, the right end is kept and the first
   * character is "*", ie. 12345 into c LENGTH 4 is "*345", -1234 is "*34-" */
  private integerText(digits: string, negative: boolean): string {
    const text = digits + (negative ? "-" : "");
    if (text.length > this.length) {
      return "*" + text.substring(text.length - this.length + 1);
    }
    return (negative ? text : text + " ").padStart(this.length, " ");
  }

  public getQualifiedName() {
    return this.extra?.qualifiedName;
  }

  public getConversionExit() {
    return this.extra?.conversionExit;
  }

  public getDDICName() {
    return this.extra?.ddicName;
  }

  public getDescription() {
    return this.extra?.description;
  }

  public getLength() {
    return this.length;
  }

  public clear(): void {
    if (initialValues[this.length] === undefined) {
      initialValues[this.length] = " ".repeat(this.length);
    }
    this.value = initialValues[this.length];
    this.numeric = undefined;
  }

  /** The value as a number. A constant cannot change, so it is parsed once and
   * remembered: a character literal is how ABAP writes a non integer constant,
   * ie. "lv_x = lv_y * '0.5'", and every arithmetic operation on one used to
   * trim the string and parse it again. */
  public getNumeric(): number {
    let numeric = this.numeric;
    if (numeric === undefined) {
      numeric = parse(this.value);
      if (this.constant === true) {
        this.numeric = numeric;
      }
    }
    return numeric;
  }

  public get(): string {
    return this.value;
  }

  public getTrimEnd(): string {
    if (this.value.endsWith(" ") === true) {
      return this.value.replace(TRIMREGEX, "");
    } else {
      return this.value;
    }
  }

  public getOffset(input: {offset?: number | INumeric | Hex, length?: number | INumeric | Hex}) {
    let offset = input?.offset;
    if (offset) {
      offset = parse(offset);
    }

    let length = input?.length;
    if (length) {
      length = parse(length);
    }

    if ((offset && offset >= this.length)
        || (length && length > this.length)
        || (offset && length && offset + length > this.length)
        || (offset && offset < 0)
        || (length && length < 0)) {
      throwError("CX_SY_RANGE_OUT_OF_BOUNDS");
    }

    let ret = this.value;
    if (offset) {
      ret = ret.substr(offset);
    }
    if (length !== undefined) {
      ret = ret.substr(0, length);
    }
    const r = new Character(ret.length);
    r.set(ret);
    return r;
  }
}