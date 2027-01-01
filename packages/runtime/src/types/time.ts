import {Hex} from "./hex";
import {ICharacter} from "./_character";
import {INumeric} from "./_numeric";
import {String} from "./string";
import {Character, Float, Integer8, Packed} from ".";
import {parse} from "../operators/_parse";

export class Time implements ICharacter {
  private value: string;
  private readonly qualifiedName: string | undefined;
  /** short text of a DDIC table field typed with a built-in type, DD03P-DDTEXT */
  private readonly description: string | undefined;

  public constructor(input?: {qualifiedName?: string, description?: string}) {
    this.clear();
    this.qualifiedName = input?.qualifiedName;
    this.description = input?.description;
  }

  public clone(): Time {
    const n = new Time({qualifiedName: this.qualifiedName, description: this.description});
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
      const date = new Date();
      date.setTime(value * 1000);
      this.value = date.getUTCHours().toString().padStart(2,"0") +
                   date.getUTCMinutes().toString().padStart(2,"0") +
                   date.getUTCSeconds().toString().padStart(2,"0");
    } else if (typeof value === "string") {
      this.value = value;
      if (this.value.length > 6) {
        this.value = this.value.substring(0, 6);
      }
    } else if (value instanceof String) {
      this.set(value.get().padEnd(6, "0"));
    } else if (value instanceof Float) {
      this.set(Math.round(value.getRaw()));
    } else if (value instanceof Integer8) {
      // int8 converts as i does, seconds modulo 86400; reduce as bigint, the full range does not fit a number
      let seconds = (value as Integer8).get() % 86400n;
      if (seconds < 0n) {
        seconds += 86400n;
      }
      this.set(Number(seconds));
    } else if (value instanceof Packed) {
      // rounded as f is, set(number) would cut the decimals off
      this.set(Math.round(value.get()));
    } else if (value instanceof Character && value.get().trim() !== "") {
      // trailing blanks are passed, a shorter text is padded with "0" on the right
      this.set(value.get().padEnd(6, "0"));
    } else {
      this.set(value.get());
    }
    return this;
  }

  public clear(): void {
    this.value = "000000";
  }

  public get(): string {
    return this.value;
  }

  public getNumeric(): number {
// content that is not a time, eg. blanks, converts to 0
    if (/^\d{6}$/.test(this.value) === false) {
      return 0;
    }
    const hours = parseInt(this.value.substr(0,2),10);
    const minutes = parseInt(this.value.substr(2,2),10);
    const seconds = parseInt(this.value.substr(4,2),10);
    return hours * 3600 + minutes * 60 + seconds;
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