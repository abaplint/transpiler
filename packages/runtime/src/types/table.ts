import {INumeric} from "./_numeric";
import {ICharacter} from "./_character";
import {Integer} from "./integer";
import {Float} from "./float";
import {ABAPObject} from "./abap_object";
import {String} from "./string";
import {Structure} from "./structure";
import {FieldSymbol} from "./field_symbol";
import {DataReference} from "./data_reference";
import {referenceIdentity} from "./_reference_identity";
import {insertInternal} from "../statements/insert_internal";
import {compareRows, sort} from "../statements/sort";
import {Character} from "./character";
import {Hex} from "./hex";
import {HexUInt8} from "./hex_uint8";
import {ABAP} from "..";

declare const abap: ABAP;

/* VALUE #( ( LINES OF src [FROM idx1] [TO idx2] ) ), appends the rows via appendThis */
function appendLinesOf(target: Table | HashedTable, source: Table | HashedTable | FieldSymbol,
                       from?: ICharacter | INumeric, to?: ICharacter | INumeric) {
  if (source instanceof FieldSymbol) {
    const pointer = source.getPointer();
    if (pointer === undefined) {
      throw new Error("LINES OF, fs not assigned");
    }
    source = pointer as Table | HashedTable;
  }
  const rows = source.array();
  const low = from ? parseInt(from.get() + "", 10) : 1;
  const high = to ? parseInt(to.get() + "", 10) : rows.length;
  for (let index = Math.max(low, 1); index <= Math.min(high, rows.length); index++) {
    target.appendThis(rows[index - 1]);
  }
  return target;
}

export enum TableAccessType {
  standard = "STANDARD",
  sorted = "SORTED",
  hashed = "HASHED",
  index = "INDEX",
  any = "ANY",
}

export enum TableKeyType {
  default = "DEFAULT",
  user = "USER",
  empty = "EMPTY",
}

/* rows are handed to a sorted secondary key in table order, and a duplicate of a
 * non-unique key goes in front of its equals, as INSERT ... INTO TABLE does: reversed
 * before the stable sort, the later of two equal rows comes first */
function secondaryDuplicatesFirst(rows: any[], key: ITableKey): any[] {
  if (key.type === TableAccessType.sorted && key.isUnique !== true) {
    rows.reverse();
  }
  return rows;
}

/** first position in rows, sorted by keyFields, whose key is not less than the key of row */
function lowerBound(rows: TableRowType[], row: any, keyFields: readonly string[]): number {
  let low = 0;
  let high = rows.length;
  while (low < high) {
    const middle = Math.floor((low + high) / 2);
    if (compareRows(rows[middle], row, keyFields) < 0) {
      low = middle + 1;
    } else {
      high = middle;
    }
  }
  return low;
}

/* the rows sorted by each unique secondary key, so INSERT finds a duplicate key by
 * binary search instead of comparing every row of the table. Built on the first
 * lookup, then kept up to date as rows are inserted and deleted, and dropped on
 * anything else. A key field changed in place, by MODIFY or via a field symbol or
 * data reference, leaves the order stale: MODIFY drops it, a field symbol is not seen */
class UniqueKeyIndexes {
  private readonly keys: ITableKey[];
  private indexes: TableRowType[][] | undefined;

  public static create(options: ITableOptions | undefined): UniqueKeyIndexes | undefined {
    const keys = (options?.secondary ?? []).filter(k => k.isUnique === true);
    return keys.length > 0 ? new UniqueKeyIndexes(keys) : undefined;
  }

  private constructor(keys: ITableKey[]) {
    this.keys = keys;
  }

  public hasDuplicate(rows: () => TableRowType[], row: any): boolean {
    if (this.indexes === undefined) {
      this.indexes = this.keys.map(key => [...rows()].sort((a, b) => compareRows(a, b, key.keyFields)));
    }
    const indexes = this.indexes;
    return this.keys.some((key, i) => {
      const index = indexes[i];
      const position = lowerBound(index, row, key.keyFields);
      return position < index.length && compareRows(index[position], row, key.keyFields) === 0;
    });
  }

  public add(row: TableRowType) {
    if (this.indexes === undefined) {
      return;
    }
    for (let i = 0; i < this.keys.length; i++) {
      const index = this.indexes[i];
      index.splice(lowerBound(index, row, this.keys[i].keyFields), 0, row);
    }
  }

  public remove(row: TableRowType) {
    if (this.indexes === undefined) {
      return;
    }
    for (let i = 0; i < this.keys.length; i++) {
      const index = this.indexes[i];
      const keyFields = this.keys[i].keyFields;
      let position = lowerBound(index, row, keyFields);
      while (position < index.length && index[position] !== row && compareRows(index[position], row, keyFields) === 0) {
        position++;
      }
      if (index[position] !== row) {
        // not where its key says, the index is stale
        this.invalidate();
        return;
      }
      index.splice(position, 1);
    }
  }

  public invalidate() {
    this.indexes = undefined;
  }
}

export class LoopController {
  public index: number;
  public loopTo: number;
  public array: any[];

  public constructor(from: number, loopTo: number, array: any[]) {
    this.index = from;
    this.loopTo = loopTo;
    this.array = array;
  }
}

export type ITableKey = {
  name: string,
  type?: TableAccessType,
  keyFields: string[],
  isUnique: boolean,
};

export type ITableOptions = {
  withHeader: boolean,
  keyType: TableKeyType,
  primaryKey?: ITableKey,
  secondary?: ITableKey[],
};

export type TableRowType = INumeric | Structure | ICharacter | Table | ABAPObject;

interface ITable {
  getQualifiedName(): string | undefined;
  getOptions(): ITableOptions | undefined;
  getRowType(): TableRowType;
  getArrayLength(): number;
  clear(): void;
  set(tab: Table | HashedTable | TableRowType): ITable;
  getHeader(): TableRowType;
}

export class TableFactory {
  public static construct(rowType: TableRowType, options?: ITableOptions, qualifiedName?: string) {
    if (options === undefined) {
      options = {
        primaryKey: {
          name: "primary_key",
          type: TableAccessType.standard,
          keyFields: [],
          isUnique: false,
        },
        keyType: TableKeyType.default,
        withHeader: false,
      };
    }

    if (options.primaryKey?.type === TableAccessType.hashed) {
      return new HashedTable(rowType, options, qualifiedName);
    } else {
      return new Table(rowType, options, qualifiedName);
    }
  }
}

/*
export class SortedTable {
  // todo
}
*/

/** The secondary key a key name selects, as ABAP reads the name: without the
 *  blanks a c field pads it with, in any case - and undefined for the primary
 *  key, which primary_key names however it is written, and so does an initial
 *  name (a dynamic USING KEY ( name ) that is empty). */
export function secondaryKeyName(name: string | undefined): string | undefined {
  const trimmed = name?.trimEnd();
  return trimmed === undefined || trimmed === "" || trimmed.toLowerCase() === "primary_key" ? undefined : trimmed;
}

export class HashedTable implements ITable {
  private value: {[hash: string]: TableRowType};
  private readonly header: TableRowType | undefined;
  private readonly rowType: TableRowType;
  private readonly loops: Set<LoopController>;
  private readonly options: ITableOptions;
  private readonly qualifiedName: string | undefined;
  private readonly isStructured: boolean;
  private secondaryIndexes: {[name: string]: TableRowType[]};
  private readonly uniqueKeyIndexes: UniqueKeyIndexes | undefined;

  public constructor(rowType: TableRowType, options: ITableOptions, qualifiedName?: string) {
    this.value = {};
    this.secondaryIndexes = {};
    this.uniqueKeyIndexes = UniqueKeyIndexes.create(options);
    this.loops = new Set();
    this.rowType = rowType;
    this.options = options;
    this.isStructured = rowType instanceof Structure;

    if (options?.withHeader === true) {
      this.header = this.rowType.clone();
    }

    this.qualifiedName = qualifiedName?.toUpperCase();
  }

  public clone() {
    const copy = new HashedTable(this.rowType, this.options, this.qualifiedName);
    for (const hash in this.value) {
      copy.value[hash] = this.value[hash].clone();
    }
    return copy;
  }

  public getArrayLength() {
    return Object.keys(this.value).length;
  }

  public getKeyByName(name: string) {
    return this.getOptions()?.secondary?.find(s => s.name.toUpperCase() === name.trimEnd().toUpperCase());
  }

  /** true when a row has the key of row, for one of the unique secondary keys */
  public hasDuplicateSecondaryKey(row: any): boolean {
    return this.uniqueKeyIndexes?.hasDuplicate(() => this.array(), row) === true;
  }

  /** the rows were changed in place, their unique secondary key order is not known */
  public rowsModified() {
    this.uniqueKeyIndexes?.invalidate();
  }

  public getSecondaryIndex(name: string) {
    if (this.secondaryIndexes[name.trimEnd().toUpperCase()]) {
      return this.secondaryIndexes[name.trimEnd().toUpperCase()];
    }

    const secondary = this.getKeyByName(name);
    if (secondary === undefined) {
      throw `Table, secondary key "${name}" not found`;
    }
    // note, array() already is a copy, so it can be used,
    const copy = secondaryDuplicatesFirst(this.array(), secondary);
    sort(copy as any, {by: secondary.keyFields.map(k => {return {component: k.toLowerCase()};})});

    this.secondaryIndexes[name.trimEnd().toUpperCase()] = copy;
    return copy;
  }

  public buildHashFromData(data: TableRowType): string {
    let hash = "";
    for (const k of this.options.primaryKey!.keyFields) {
      if (k === "TABLE_LINE") {
        if (data instanceof Structure) {
          hash += k + ":" + data.getCharacter(true) + "|";
        } else if (data instanceof ABAPObject) {
          const moo = data.getInternalID();
          hash += k + ":" + moo + "|";
        } else if (data instanceof DataReference) {
          hash += k + ":ref#" + referenceIdentity(data.getPointer()) + "|";
        } else {
          // @ts-ignore
          hash += k + ":" + data.get() + "|";
        }
      } else {
        // @ts-ignore
        let val = data.get()[k.toLowerCase()];
        if (val instanceof Structure) {
          val = val.getCharacter(true);
        } else if (val instanceof ABAPObject) {
          val = val.getInternalID();
        } else if (val instanceof DataReference) {
          val = "ref#" + referenceIdentity(val.getPointer());
        } else {
          val = val.get();
        }
        hash += k + ":" + val + "|";
      }
    }
    return hash;
  }

  public deleteIndex(_index: number) {
    throw new Error("HashedTable, deleteIndex");
  }

  /** the row the one LOOP over this table stands on, for the short form DELETE itab */
  public getCurrentLoopRow(): TableRowType {
    if (this.loops.size !== 1) {
      throw new Error("More than one LOOP");
    }
    const loop = Array.from(this.loops)[0];
    return loop.array[loop.index];
  }

  /** returns true if a row with the key of the given row was found and deleted */
  public deleteFrom(row: TableRowType): boolean {
    const hash = this.buildHashFromData(row);
    const existing = this.value[hash];
    if (existing === undefined) {
      return false;
    }
    this.secondaryIndexes = {};
    this.uniqueKeyIndexes?.remove(existing);
    delete this.value[hash];
    return true;
  }

  public buildHashFromSimple(data: {[key: string]: any}): string {
    let hash = "";
    const tableRowType = this.getRowType();
    const isStructured = tableRowType instanceof Structure;
    for (const k of this.options.primaryKey!.keyFields) {
      let val = data[k.toLowerCase()];

      if (val === undefined
          && tableRowType.get()[k.toLowerCase()] instanceof Structure
          && Object.keys(tableRowType.get()[k.toLowerCase()].get()).length === 1) {
// todo: this might need to be extended and fixed
        val = data[Object.keys(tableRowType.get()[k.toLowerCase()].get())[0]];
      }

      // convert to correct type, eg Chars have specific length, or rounding,
      if (k === "TABLE_LINE" && val instanceof DataReference) {
        val = "ref#" + referenceIdentity(val.getPointer());
      } else if (k === "TABLE_LINE") {
        const row = tableRowType.clone() as any;
        row.set(val.get());
        val = row.get();
      } else if (isStructured === true) {
        const field = tableRowType.get()[k.toLowerCase()];
        // if types match, there is no need to clone
        if (field instanceof String && val instanceof String) {
          val = val.get();
        } else if (field instanceof Character && val instanceof Character && field.getLength() === val.getLength()) {
          val = val.get();
        } else if (field instanceof Hex && val instanceof Hex && field.getLength() === val.getLength()) {
          val = val.get();
        } else if (field instanceof HexUInt8 && val instanceof HexUInt8 && field.getLength() === val.getLength()) {
          val = val.get();
        } else if (val instanceof ABAPObject) {
          val = val.getInternalID();
        } else if (val instanceof DataReference) {
          val = "ref#" + referenceIdentity(val.getPointer());
        } else if (val instanceof Structure) {
          val = val.getCharacter(true);
        } else {
          // convert
          const row = field.clone() as any;
          row.set(val.get());
          val = row.get();
        }
      } else {
        throw new Error("HashedTable, buildHashFromSimple, unexpected type");
      }

      hash += k + ":" + val + "|";
    }
    return hash;
  }

  public read(hash: string): TableRowType | undefined {
    return this.value[hash];
  }

  public insert(data: TableRowType): {value: TableRowType | undefined, subrc: number} {
    const hash = this.buildHashFromData(data);

    if (this.value[hash] !== undefined) {
      return {value: undefined, subrc: 4};
    } else {
      const val = this.cloneRow(data);

      for (const loopController of this.loops.values()) {
        loopController.array.push(val);
      }

      this.secondaryIndexes = {};
      this.uniqueKeyIndexes?.add(val);
      this.value[hash] = val;
      return {value: val, subrc: 0};
    }
  }

  public appendThis(data: TableRowType) {
    this.insert(data);
    return this;
  }

  public appendLines(source: Table | HashedTable | FieldSymbol, from?: ICharacter | INumeric, to?: ICharacter | INumeric) {
    return appendLinesOf(this, source, from, to);
  }

  public array(): any[] {
    // used for LOOP
    const ret = [];
    for (const hash in this.value) {
      ret.push(this.value[hash]);
    }
    return ret;
  }

  public startLoop(from: number, to: number, array: any[]): LoopController {
    const l = new LoopController(from, to, array);
    this.loops.add(l);
    return l;
  }

  public unregisterLoop(loop: LoopController) {
    this.loops.delete(loop);
  }

  public insertIndex(_item: TableRowType, _index: number) {
    throw new Error("Hash table insert index");
  }

  public append(_item: TableRowType) {
    throw new Error("Hash table append");
  }

  public getQualifiedName(): string | undefined {
    return this.qualifiedName;
  }

  public getOptions(): ITableOptions {
    return this.options;
  }

  public getRowType(): TableRowType {
    return this.rowType;
  }

  public clear(): void {
    this.value = {};
    this.secondaryIndexes = {};
    this.uniqueKeyIndexes?.invalidate();
  }

  public set(tab: HashedTable | TableRowType): ITable {
    if (tab instanceof FieldSymbol) {
      if (tab.getPointer() === undefined) {
        throw new Error("GETWA_NOT_ASSIGNED");
      }
      return this.set(tab.getPointer());
    }

    if (tab === this) {
      return this;
    }

    this.clear();
    if (tab instanceof Table || tab instanceof HashedTable) {
      for (const a of tab.array()) {
        this.insert(a);
      }
      return this;
    } else {
      throw new Error("Method not implemented, set hashed table");
    }
  }

  public getHeader(): TableRowType {
    if (this.header === undefined) {
      throw new Error("table, getHeader");
    }
    return this.header;
  }

  ///////////////////////////

  private cloneRow(item: TableRowType) {
    // make sure to do conversion if needed
    if (typeof item === "number") {
      // a raw number is what the numeric built-ins return (sin, cos, sqrt,
      // abs, floor, ...): a whole one is an integer, anything else is a
      // float, and wrapping every one as an Integer first rounded a sine
      // table to zeros before the row ever saw the value
      const tmp = this.getRowType().clone();
      tmp.set(Number.isInteger(item) ? new Integer().set(item) : new Float().set(item));
      return tmp;
    } else if (typeof item === "string") {
      const tmp = this.getRowType().clone();
      tmp.set(new String().set(item));
      return tmp;
    // @ts-ignore
    } else if (this.isStructured === true && item.getQualifiedName && this.rowType.getQualifiedName && item.getQualifiedName() !== "" && item.getQualifiedName() === this.rowType.getQualifiedName()) {
    // types match, so no need to do conversions, just clone the item
      const val = item.clone();
      return val;
    } else {
      const tmp = this.getRowType().clone();
      tmp.set(item);
      return tmp;
    }
  }
}

export class Table implements ITable {
  private value: TableRowType[];
  private readonly header: TableRowType | undefined;
  private readonly rowType: TableRowType;
  private readonly loops: Set<LoopController>;
  private readonly options: ITableOptions;
  private readonly qualifiedName: string | undefined;
  private readonly isStructured: boolean;
  private secondaryIndexes: {[name: string]: TableRowType[]};
  private readonly uniqueKeyIndexes: UniqueKeyIndexes | undefined;

  public constructor(rowType: TableRowType, options: ITableOptions, qualifiedName?: string) {
    this.value = [];
    this.secondaryIndexes = {};
    this.uniqueKeyIndexes = UniqueKeyIndexes.create(options);
    this.loops = new Set();
    this.rowType = rowType;
    this.options = options;
    this.isStructured = rowType instanceof Structure;

    if (options?.withHeader === true) {
      this.header = this.rowType.clone();
    }

    this.qualifiedName = qualifiedName?.toUpperCase();
  }

  public clone() {
    const copy = new Table(this.rowType, this.options, this.qualifiedName);
    for (const val of this.value) {
      // @ts-ignore
      copy.value.push(val.clone());
    }
    return copy;
  }

  public getArrayLength() {
    return this.value.length;
  }

  public getKeyByName(name: string) {
    return this.getOptions()?.secondary?.find(s => s.name.toUpperCase() === name.trimEnd().toUpperCase());
  }

  /** true when a row has the key of row, for one of the unique secondary keys */
  public hasDuplicateSecondaryKey(row: any): boolean {
    return this.uniqueKeyIndexes?.hasDuplicate(() => this.value, row) === true;
  }

  /** the rows were changed in place, their unique secondary key order is not known */
  public rowsModified() {
    this.uniqueKeyIndexes?.invalidate();
  }

  public getSecondaryIndex(name: string) {
    if (this.secondaryIndexes[name.trimEnd().toUpperCase()]) {
      return this.secondaryIndexes[name.trimEnd().toUpperCase()];
    }

    const secondary = this.getKeyByName(name);
    if (secondary === undefined) {
      throw `Table, secondary key "${name}" not found`;
    }
    const copy = secondaryDuplicatesFirst([...this.value], secondary);
    sort(copy as any, {by: secondary.keyFields.map(k => {return {component: k.toLowerCase()};}), skipSortedCheck: true});

    this.secondaryIndexes[name.trimEnd().toUpperCase()] = copy;
    return copy;
  }

  public getQualifiedName() {
    return this.qualifiedName;
  }

  public getOptions() {
    return this.options;
  }

  public startLoop(from: number, to: number, array: any[]): LoopController {
    const l = new LoopController(from, to, array);
    this.loops.add(l);
    return l;
  }

  /** how many LOOPs over this table are running */
  public getLoopCount(): number {
    return this.loops.size;
  }

  public getCurrentLoopIndex() {
    if (this.loops.size !== 1) {
      throw new Error("More than one LOOP");
    }

    return Array.from(this.loops)[0].index;
  }

  public unregisterLoop(loop: LoopController) {
    this.loops.delete(loop);
  }

  public getRowType() {
    return this.rowType;
  }

  // Modifications to the array must be done inside this class, in order to keep track of LOOP indexes
  public array(): any[] {
    return this.value;
  }

  public clear(): void {
    this.value = [];
    this.secondaryIndexes = {};
    this.uniqueKeyIndexes?.invalidate();
  }

  public set(tab: Table | HashedTable | TableRowType) {
    this.secondaryIndexes = {};
    if (this.options?.withHeader === true) {
      this.header?.set(tab);
    } else {
      if (tab instanceof FieldSymbol) {
        tab = tab.getPointer();
      }

      if (!(tab instanceof Table)
          && !(tab instanceof HashedTable)) {
        throw new Error("Table, set error, " + tab?.constructor.name);
      }

      if (tab === this) {
        return this;
      }

      this.clear();

      // this clones the values, and add sorting if required
      insertInternal({table: this, data: tab, lines: true});
    }
    return this;
  }

  public getHeader(): TableRowType {
    if (this.header === undefined) {
      throw new Error("table, getHeader");
    }
    return this.header;
  }

  public get(): TableRowType {
    if (this.header === undefined) {
      throw new Error("table, no header line");
    }
    return this.header.get();
  }

  public insertIndex(item: TableRowType, index: number, noClone = false) {
    this.secondaryIndexes = {};

    if (item instanceof FieldSymbol) {
      const p = item.getPointer();
      if (p === undefined) {
        throw new Error("insertIndex, fs not assigned");
      }
      this.insertIndex(p, index);
      return p;
    }

    let val: TableRowType;
    if (noClone === false) {
      val = this.cloneRow(item);
    } else {
      val = item;
    }

    if (index === 0) {
      this.value.unshift(val);
    } else if (index === this.value.length) {
      this.value.push(val);
    } else {
      this.value.splice(index, 0, val);
    }
    this.uniqueKeyIndexes?.add(val);

    for (const loopController of this.loops.values()) {
      if (index <= loopController.index) {
        loopController.index++;
      }
    }
    return val;
  }

  public insertSorted(
      item: TableRowType,
      compare: (a: TableRowType, b: TableRowType) => number,
      unique: boolean,
      noClone = false): {value: TableRowType | undefined, subrc: number} {
    if (item instanceof FieldSymbol) {
      const pointer = item.getPointer();
      if (pointer === undefined) {
        throw new Error("insertSorted, fs not assigned");
      }
      return this.insertSorted(pointer, compare, unique, noClone);
    }

    const val = noClone === true ? item : this.cloneRow(item);
    const lastIndex = this.value.length - 1;

    if (lastIndex < 0) {
      return {value: this.insertIndex(val, 0, true), subrc: 0};
    }

    const lastComparison = compare(this.value[lastIndex], val);
    if (lastComparison < 0) {
      return {value: this.insertIndex(val, this.value.length, true), subrc: 0};
    } else if (lastComparison === 0 && unique === true) {
      return {value: undefined, subrc: 4};
    }

    let low = 0;
    let high = this.value.length;
    while (low < high) {
      const middle = Math.floor((low + high) / 2);
      // a duplicate of a non-unique key goes in front of the rows it duplicates
      if (compare(this.value[middle], val) < 0) {
        low = middle + 1;
      } else {
        high = middle;
      }
    }

    if (unique === true && low < this.value.length && compare(this.value[low], val) === 0) {
      return {value: undefined, subrc: 4};
    }

    return {value: this.insertIndex(val, low, true), subrc: 0};
  }

  /** index = javascript indexed */
  public deleteIndex(index: number) {
    this.secondaryIndexes = {};
    if (index > this.value.length) {
      return;
    }
    if (this.value[index] !== undefined) {
      this.uniqueKeyIndexes?.remove(this.value[index]);
    }
    if (index === this.value.length - 1) {
      this.value.pop(); // pop'ing is faster than splice
    } else if (index === 0) {
      this.value.shift();
    } else {
      this.value.splice(index, 1);
    }
    for (const l of this.loops.values()) {
      if (l.index >= index) {
        l.index--;
      }
    }
  }

  public append(item: TableRowType) {
    if (item === undefined) {
      throw new Error("APPEND, item is undefined");
    }

    this.secondaryIndexes = {};
    if (item instanceof FieldSymbol) {
      const p = item.getPointer();
      if (p === undefined) {
        throw new Error("APPEND, fs not assigned");
      }
      this.append(p);
      return p;
    } else if (item instanceof DataReference) {
      const ref = new DataReference(item.getType());
      ref.assign(item.getPointer());
      this.value.push(ref);
      this.uniqueKeyIndexes?.add(ref);
      return ref;
    } else {
      const val = this.cloneRow(item);
      this.value.push(val);
      this.uniqueKeyIndexes?.add(val);
      return val;
    }
  }

  /* appends and returns this - how VALUE #( ) builds a table, row by row.
   * A sorted table gets each row at its sorted place, as INSERT ... INTO
   * TABLE puts it: pushed, it was in insertion order until something
   * assigned it, so a VALUE #( ) handed straight to a method or looped over
   * was a SORTED table unsorted, and every binary search on it could miss.
   * A duplicate of a unique key is kept, as before */
  public appendThis(item: TableRowType) {
    const primary = this.getOptions()?.primaryKey;
    if (primary?.type === TableAccessType.sorted && !(item instanceof DataReference)) {
      this.insertSorted(item, (a, b) => compareRows(a, b, primary.keyFields), false);
      return this;
    }
    this.append(item);
    return this;
  }

  public appendLines(source: Table | HashedTable | FieldSymbol, from?: ICharacter | INumeric, to?: ICharacter | INumeric) {
    return appendLinesOf(this, source, from, to);
  }

  public appendInitial() {
    this.secondaryIndexes = {};
    // note that this will clone the object
    this.append(this.rowType);
    abap.builtin.sy.get().tabix.set(this.value.length);
    return this.value[this.value.length - 1];
  }

  public sort(compareFn: (a: TableRowType, b: TableRowType) => number) {
    this.value.sort(compareFn);
  }

///////////////////////////

  private cloneRow(item: TableRowType) {
    // make sure to do conversion if needed
    if (typeof item === "number") {
      // a raw number is what the numeric built-ins return (sin, cos, sqrt,
      // abs, floor, ...): a whole one is an integer, anything else is a
      // float, and wrapping every one as an Integer first rounded a sine
      // table to zeros before the row ever saw the value
      const tmp = this.getRowType().clone();
      tmp.set(Number.isInteger(item) ? new Integer().set(item) : new Float().set(item));
      return tmp;
    } else if (typeof item === "string") {
      const tmp = this.getRowType().clone();
      tmp.set(new String().set(item));
      return tmp;
    // @ts-ignore
    } else if (this.isStructured === true && item.getQualifiedName && this.rowType.getQualifiedName && item.getQualifiedName() !== "" && item.getQualifiedName() === this.rowType.getQualifiedName()) {
    // types match, so no need to do conversions, just clone the item
      const val = item.clone();
      return val;
    } else {
      const tmp = this.getRowType().clone();
      tmp.set(item);
      return tmp;
    }
  }

}
