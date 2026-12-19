import {INumeric} from "./_numeric";
import {ICharacter} from "./_character";
import {ABAPObject} from "./abap_object";
import {Table} from "./table";
import {String} from "./string";
import {Structure} from "./structure";
import {Float} from "./float";
import {Hex} from "./hex";
import {parse} from "../operators/_parse";
import {FieldSymbol} from "./field_symbol";
import {Integer8} from "./integer8";
import {DecFloat34} from "./decfloat34";

type PointerType = INumeric | Table | ICharacter | ABAPObject | Integer8 | undefined | Structure | Float |DecFloat34;

export class DataReference  {
  private pointer: PointerType;
  private readonly type: PointerType;
  // REF TO data / REF TO any: the transpiler supplies a Character(4) as the type, this tells the two apart
  private readonly generic: boolean;
  // points to a data object derived from an IMPORTING parameter passed by reference
  private readOnly = false;

  public constructor(type: PointerType, extra?: {generic?: boolean}) {
    this.pointer = undefined;
    this.type = type;
    this.generic = extra?.generic === true;
  }

  public clone(): DataReference {
    const n = new DataReference(this.type, {generic: this.generic});
    n.pointer = this.pointer;
    n.readOnly = this.readOnly;
    return n;
  }

  public getType(): PointerType {
    return this.type;
  }

  public isGeneric(): boolean {
    return this.generic;
  }

  /** MOVE (=) between data references, the source's static type must be the target's or more specific,
   *  otherwise the kernel stops with OBJECTS_NOT_COMPATIBLE. Only decided where both static types are known,
   *  structures and tables are compared by kind only */
  private checkMove(source: DataReference) {
    if (this.generic === true || this.type === undefined || source.getType() === undefined) {
      return;
    }
    if (source.isGeneric() === true
        || this.type.constructor !== source.getType()!.constructor) {
      throw new Error("OBJECTS_NOT_COMPATIBLE");
    }
  }

  public assign(pointer: PointerType, readOnly?: boolean) {
    this.pointer = pointer;
    this.readOnly = readOnly === true;
    return this;
  }

  /** the reference points to a write-protected data object, see assign */
  public pointsToReadOnly(): boolean {
    return this.readOnly;
  }

  public unassign(): void {
    this.pointer = undefined;
    this.readOnly = false;
  }

  public getPointer() {
    return this.pointer;
  }

  /** ref->*, a write-protected data object is handed out as a write-protected field symbol */
  public dereference() {
    if (this.readOnly === true && this.pointer !== undefined) {
      const fs = new FieldSymbol(this.pointer as any);
      fs.assign(this.pointer as any, true);
      return fs;
    }
    return this.pointer;
  }

///////////////

  public clear() {
    this.unassign();
//    return this.pointer?.clear();
  }

  public get() {
    if (this.pointer === this) {
      throw new Error("Cyclic data reference");
    }
    // @ts-ignore
    return this.pointer?.get();
  }

  public array() {
    // @ts-ignore
    return this.pointer?.array();
  }

  public getArrayLength() {
    // @ts-ignore
    return this.pointer?.getArrayLength();
  }

  public set(value: any) {
    if (value instanceof DataReference) {
      this.checkMove(value);
      this.pointer = value.getPointer();
      this.readOnly = value.pointsToReadOnly();
      return this;
    } else if (value instanceof FieldSymbol) {
      if (value.getPointer() === undefined) {
        throw new Error("GETWA_NOT_ASSIGNED");
      } else if (value.getPointer() instanceof DataReference) {
        this.checkMove(value.getPointer());
        this.pointer = value.getPointer().getPointer();
        this.readOnly = value.getPointer().pointsToReadOnly();
        return this;
      } else {
        throw new Error("OBJECTS_MOVE_NOT_SUPPORTED");
      }
    }
    return this.pointer?.set(value);
  }

  public getOffset(input: {offset?: number | INumeric | Hex, length?: number | INumeric | Hex}) {
    if (input?.offset) {
      input.offset = parse(input.offset);
    }
    if (input?.length) {
      input.length = parse(input.length);
    }
    // Assuming we're interested in Strings here, for now...
    let ret = this.get();
    if (input?.offset) {
      ret = ret.substr(input.offset);
    }
    if (input?.length !== undefined) {
      ret = ret.substr(0, input.length);
    }
    const r = new String();
    r.set(ret);
    return r;
  }
}