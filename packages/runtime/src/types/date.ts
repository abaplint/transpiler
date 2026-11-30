import {Hex} from "./hex";
import {ICharacter} from "./_character";
import {INumeric} from "./_numeric";
import {String} from "./string";
import {getDateFromNumber, getNumberFromDate} from "./_date_helper";
import {Float} from "./float";
import {Integer8} from "./integer8";
import {Packed} from "./packed";
import {parse} from "../operators/_parse";

export class Date implements ICharacter {
  private value: string;
  private readonly qualifiedName: string | undefined;
  /** short text of a DDIC table field typed with a built-in type, DD03P-DDTEXT */
  private readonly description: string | undefined;

  public constructor(input?: {qualifiedName?: string, description?: string}) {
    this.clear();
    this.qualifiedName = input?.qualifiedName;
    this.description = input?.description;
  }

  public clone(): Date {
    const n = new Date({qualifiedName: this.qualifiedName, description: this.description});
    n.value = this.value;
    return n;
  }

  public getQualifiedName() {
    return this.qualifiedName;
  }

  public getDescription() {
    return this.description;
  }

  public set(value: INumeric | ICharacter | Hex | string | number) {
    if (typeof value === "number") {
      if (value <= 0 || value > 3652060) {
        this.value = "00000000";
      } else {
        this.value = getDateFromNumber(value);
      }
    } else if (value instanceof Float) {
      this.set(Math.round(value.getRaw()));
    } else if (value instanceof Integer8) {
      // int8 converts as i does, from its lower 4 bytes as a signed integer
      this.set(Number(BigInt.asIntN(32, (value as Integer8).get())));
    } else if (value instanceof Packed) {
      // rounded as f is, set(number) would cut the decimals off
      this.set(Math.round(value.get()));
    } else if (value instanceof String) {
      // an empty string is the initial date, a shorter one is filled with blanks
      const str = value.get();
      this.value = str === "" ? "00000000" : str;
    } else if (typeof value === "string") {
      // raw character results, eg. from CONCATENATE, are filled with blanks
      this.value = value;
    } else {
      this.set(value.get());
    }

    if (this.value.length > 8) {
      this.value = this.value.substr(0, 8);
    } else if (this.value.length < 8) {
      this.value = this.value.padEnd(8, " ");
    }

    return this;
  }

  public clear(): void {
    this.value = "00000000";
  }

  public get(): string {
    return this.value;
  }

  public getNumeric(): number {
// the initial date and content that is not a date, eg. blanks, convert to 0
    if (this.value === "00000000" || /^\d{8}$/.test(this.value) === false) {
      return 0;
    }
    return getNumberFromDate(this.value);
  }

  public getOffset(input: {offset?: number | INumeric | Hex, length?: number | INumeric | Hex}) {
    if (input?.offset) {
      input.offset = parse(input.offset);
    }
    if (input?.length) {
      input.length = parse(input.length);
    }
    let ret = this.value;
    if (input?.offset) {
      // @ts-ignore
      ret = ret.substr(input.offset);
    }
    if (input?.length !== undefined) {
      // @ts-ignore
      ret = ret.substr(0, input.length);
    }
    const r = new String();
    r.set(ret);
    return r;
  }
}