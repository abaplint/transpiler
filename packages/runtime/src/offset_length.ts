import {Character, FieldSymbol, Hex, HexUInt8, Integer, Numc, Structure, Time, XString} from "./types";
import {throwError} from "./throw_error";
import {ICharacter} from "./types/_character";
import {INumeric} from "./types/_numeric";

export interface IOffsetLengthOptions {
  length?: INumeric | number,
  offset?: INumeric | number,
}

export class OffsetLength {
  private readonly obj: ICharacter | Character | Hex | XString | Structure;
  private readonly offset?: number;
  private readonly length?: number;
  private readonly isHex: boolean;

  public constructor(obj: ICharacter | Character | Hex | XString | Structure | FieldSymbol, options: IOffsetLengthOptions) {
    this.obj = obj as any;

    if (this.obj instanceof FieldSymbol) {
      this.obj = this.obj.getPointer();
      if (this.obj === undefined) {
        throw new Error("GETWA_NOT_ASSIGNED");
      }
    }

    this.isHex = this.obj instanceof Hex || this.obj instanceof XString || this.obj instanceof HexUInt8;

    if (options.offset) {
      if (typeof options.offset === "number") {
        this.offset = options.offset;
      } else {
        this.offset = Number(options.offset.get());
      }
      if (this.isHex) {
        this.offset *= 2;
      }
    }

    if (options.length || (this.obj instanceof Numc && options.length === 0)) {
      if (typeof options.length === "number") {
        this.length = options.length;
      } else {
        this.length = Number(options.length.get());
      }
      if (this.isHex) {
        this.length *= 2;
      }
    }
  }

  public get() {
    if (this.isHex) {
      let offset = this.offset;
      if (offset) {
        offset = offset / 2;
      }
      let length = this.length;
      if (length) {
        length = length / 2;
      }
      return this.obj.getOffset({offset: offset, length: length}).get();
    } else {
      return this.obj.getOffset({offset: this.offset, length: this.length}).get();
    }
  }

  public set(value: ICharacter | string | Hex | XString) {
    if (this.obj instanceof Numc) {
      const offset = this.offset ?? 0;
      const length = this.length ?? this.obj.getLength() - offset;
      if (offset < 0 || length < 0 || offset + length > this.obj.getLength()) {
        throwError("CX_SY_RANGE_OUT_OF_BOUNDS");
      }
      if (length === 0) {
        return;
      }
      const part = new Numc({length}).set(value);
      const old = this.obj.get();
      this.obj.set(old.substring(0, offset) + part.get() + old.substring(offset + length), true);
      return;
    }

    let val: string;
    if (typeof value === "string") {
      val = value;
    } else if (typeof value === "number") {
      val = value + "";
    } else if (value instanceof Integer) {
      val = value.get() + "";
      if (this.isHex) {
        val = Number(val).toString(16).toUpperCase();
      }
    } else {
      val = value.get() + "";
    }

    if (this.length) {
      val = val.substr(0, this.length);
      if (this.isHex || this.obj instanceof Time) {
        val = val.padStart(this.length, "0");
      } else if (val.length < this.length) {
        val = val.padEnd(this.length, " ");
      }
    }

    if (this.isHex === true && this.obj instanceof HexUInt8) {
      let base = this.offset ? this.offset / 2 : 0;
      for (let current = 0; current < val.length; current += 2) {
        const v = Number.parseInt(val.substr(current, 2), 16);
        this.obj.setOffset(base, v);
        base++;
      }
    } else {
      let old = this.obj instanceof Structure ? this.obj.getCharacter() : this.obj.get();
      if (this.length && this.offset) {
        old = old.substr(0, this.offset) + val + old.substr(this.offset + this.length);
      } else if (this.length) {
        old = val + old.substr(this.length);
      } else if (this.offset) {
        old = old.substr(0, this.offset) + val;
      }

      this.obj.set(old);
    }
  }
}