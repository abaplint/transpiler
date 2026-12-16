import {FieldSymbol, HashedTable, Structure, Table} from "../types";
import {eq} from "../compare";
import {primaryKeyValues} from "../primary_key";
import {INumeric} from "../types/_numeric";
import {loop} from "./loop";
import {ABAP} from "..";

declare const abap: ABAP;

export interface IDeleteInternalOptions {
  where?: (i: any) => Promise<boolean>,
  index?: INumeric,
  adjacent?: boolean,
  comparing?: string[],
  allFields?: boolean,
  fromValue?: any,
  /** DELETE TABLE ... WITH TABLE KEY: only the first row found is deleted */
  withTableKey?: boolean,
  from?: any,
  to?: any,
}

export async function deleteInternal(target: Table | HashedTable | FieldSymbol, options?: IDeleteInternalOptions): Promise<void> {
  let index: number;

  if (target instanceof FieldSymbol) {
    target = target.getPointer() as Table;
    if (target === undefined) {
      throw new Error("deleteInternal, FS not assigned");
    }
  }

  if (options?.index
      && options?.where === undefined
      && options?.adjacent === undefined
      && options?.fromValue === undefined
      && options?.from === undefined
      && options?.to === undefined) {
    if (options.index.get() === 0) {
      throw new Error("TABLE_INVALID_INDEX");
    }

    if (target.array()[options.index.get() - 1] === undefined) {
      abap.builtin.sy.get().subrc.set(4);
      return;
    } else {
      target.deleteIndex(options.index.get() - 1);
      abap.builtin.sy.get().subrc.set(0);
      return;
    }
  }

  if (options?.to && options?.where === undefined) {
    const from = options.from?.get() ?? 1;
    const to = Math.min(options.to.get(), target.array().length);
    let removed = 0;
    for (let i = to; i >= from; i--) {
      target.deleteIndex(i - 1);
      removed++;
    }
    abap.builtin.sy.get().subrc.set(removed > 0 ? 0 : 4);
    return;
  }

  if (options?.adjacent === true) {
    if (target instanceof HashedTable) {
      throw new Error("delete adjacent, hashed table");
    }

    const array = target.array();
    const before = array.length;

    for (let index = array.length - 1; index > 0; index--) {

      const prev = array[ index - 1];
      const i = array[ index ];

      if (options?.allFields === true) {
        if (eq(prev, i) === true) {
          target.deleteIndex(index);
        }
      } else if (options?.comparing) {
        let match = false;
        for (const compareField of options.comparing) {
          match = eq(comparedValue(prev, compareField), comparedValue(i, compareField));
          if (!match) {
            break;
          }
        }
        if (match) {
          target.deleteIndex(index);
        }
      } else {
        // without COMPARING, rows are compared by the primary key, nothing is deleted if the key is empty
        const prevKey = primaryKeyValues(target, prev);
        const key = primaryKeyValues(target, i);
        if (key.length > 0 && key.every((value, n) => eq(prevKey[n], value))) {
          target.deleteIndex(index);
        }
      }
    }
    abap.builtin.sy.get().subrc.set(target.array().length < before ? 0 : 4);
    return;
  }

  // DELETE TABLE itab FROM wa: the first row with the primary key of wa, the first row of all when the key is empty
  if (options?.fromValue !== undefined) {
    let value = options.fromValue;
    if (value instanceof FieldSymbol) {
      value = value.getPointer();
    }
    if (target instanceof HashedTable) {
      abap.builtin.sy.get().subrc.set(target.deleteFrom(value) ? 0 : 4);
      return;
    }
    const key = primaryKeyValues(target, value);
    const array = target.array();
    for (let i = 0; i < array.length; i++) {
      const rowKey = primaryKeyValues(target, array[i]);
      if (key.every((k, n) => eq(rowKey[n], k))) {
        target.deleteIndex(i);
        abap.builtin.sy.get().subrc.set(0);
        return;
      }
    }
    abap.builtin.sy.get().subrc.set(4);
    return;
  }

  // short form, "DELETE tab"; a hashed table has no index, its current row goes by its key
  if (options === undefined && target instanceof HashedTable) {
    target.deleteFrom(target.getCurrentLoopRow());
    return;
  } else if (options === undefined) {
    target.deleteIndex((target as Table).getCurrentLoopIndex());
    return;
  }

  // FROM idx1 TO idx2 WHERE: only the rows in the index range are checked, the
  // positions are those of the table before the first row is deleted
  const first = options?.from?.get() ?? 1;
  const last = options?.to?.get() ?? Number.MAX_SAFE_INTEGER;
  let position = 0;
  let deleted = 0;
  for await (const i of loop(target)) {
    index = abap.builtin.sy.get().tabix.get() - 1;
    position++;

    if (options?.where) {
      if (position < first) {
        continue;
      } else if (position > last) {
        break;
      }
      const row = i instanceof Structure ? i.get() : {table_line: i};
      if (await options.where(row) === true) {
        if (target instanceof HashedTable) {
          target.deleteFrom(i);
        } else {
          target.deleteIndex(index);
        }
        deleted++;
        if (options.withTableKey === true) {
          break;
        }
      }
    } else if (options?.from && options.from.get() <= index + 1) {
      target.deleteIndex(index);
      deleted++;
    }
  }

  if (options?.where || options?.from) {
    abap.builtin.sy.get().subrc.set(deleted > 0 ? 0 : 4);
  }
}

/** The value a COMPARING field refers to; table_line is the whole row, also for elementary row types */
function comparedValue(row: any, field: string): any {
  return field.toLowerCase() === "table_line" ? row : row.get()[field];
}
