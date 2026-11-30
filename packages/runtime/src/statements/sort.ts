import {FieldSymbol, HashedTable, Structure, Table, TableAccessType, TableKeyType, TableRowType} from "../types";
import {eq, lt, compareText} from "../compare";
import {primaryKeyValues} from "../primary_key";

export interface ISortOptions {
  descending?: boolean,
  /** AS TEXT, character-like values are sorted by the text environment */
  text?: boolean,
  skipSortedCheck?: boolean,
  by?: {component: string, descending?: boolean, text?: boolean}[],
}

function compare(a: any, b: any, input: {component: string, descending?: boolean, text?: boolean}) {
  const componentName = input.component;
  const descending = input.descending;

  let vala: any = undefined;
  let valb: any = undefined;

  if (componentName === "table_line") {
    vala = a.get();
    valb = b.get();
  } else if (componentName.includes("->")) {
    const sub = componentName.split("->");
    vala = a;
    valb = b;
    for (const s of sub) {
      if (s === "table_line") {
        continue;
      }

      if (vala.get()[s] !== undefined) {
        vala = vala.get()[s];
      } else {
        vala = vala.get().FRIENDS_ACCESS_INSTANCE[s];
      }

      if (valb.get()[s] !== undefined) {
        valb = valb.get()[s];
      } else {
        valb = valb.get().FRIENDS_ACCESS_INSTANCE[s];
      }
    }
  } else if (componentName.includes("-")) {
    const sub = componentName.split("-");
    vala = a;
    valb = b;
    for (const s of sub) {
      vala = vala.get()[s];
      valb = valb.get()[s];
    }
  } else {
    vala = a.get()[componentName];
    valb = b.get()[componentName];
  }
  if (vala === undefined || valb === undefined) {
    throw new Error("sort compare, wrong component name, " + componentName);
  }

  return compareValues(vala, valb, input.text, descending);
}

/** -1, 0 or 1, reversed for descending; AS TEXT compares character-like values by the text environment */
function compareValues(a: TableRowType, b: TableRowType, text?: boolean, descending?: boolean): number {
  let result: number;
  if (text === true) {
    result = compareText(a, b);
  } else if (eq(a, b)) {
    result = 0;
  } else if (lt(a, b)) {
    result = -1;
  } else {
    result = 1;
  }
  return descending === true && result !== 0 ? -result : result;
}

export function compareRows(a: TableRowType, b: TableRowType, keyFields: readonly string[]): number {
  if (keyFields.length > 0) {
    for (const keyField of keyFields) {
      const component = keyField.toLowerCase();
      const result = component === "table_line"
        ? compareValues(a, b)
        : compare(a, b, {component});
      if (result !== 0) {
        return result;
      }
    }
    return 0;
  } else {
    return compareValues(a, b);
  }
}

export function sort(input: Table | FieldSymbol | any[], options?: ISortOptions) {
//  console.dir(input);

  if (input instanceof FieldSymbol) {
    const pnt = input.getPointer();
    if (pnt === undefined) {
      throw new Error("GETWA_NOT_ASSIGNED");
    }
    sort(pnt, options);
    return;
  } else if (options?.skipSortedCheck !== true
      && input instanceof Table
      && input.getOptions()?.primaryKey?.type === TableAccessType.sorted) {
    throw new Error("SORT called on sorted table");
  }

  if (input instanceof HashedTable) {
    throw new Error("Sort hashed table, ugh?");
  }

  if (options?.by) {
    if (options.by.length === 0) {
      throw new Error("SortByLengthZero");
    }

    input.sort((a, b) => {
      for (const c of options.by || []) {
        const res = compare(a, b, c);
        if (res !== 0) {
          return res;
        }
      }
      return 0;
    });

  } else if (input instanceof Table && input.getOptions()?.keyType === TableKeyType.empty) {
    // without BY the rows are sorted by the primary key, an empty key keeps their order
    return;
  } else if (input instanceof Table && input.getRowType() instanceof Structure) {
    // without BY, rows of a structure are sorted by the primary key
    const keys = new Map<TableRowType, any[]>();
    for (const row of input.array()) {
      keys.set(row, primaryKeyValues(input, row));
    }
    input.sort((a: TableRowType, b: TableRowType) => {
      const keyA = keys.get(a)!;
      const keyB = keys.get(b)!;
      for (let i = 0; i < keyA.length; i++) {
        const result = compareValues(keyA[i], keyB[i], options?.text, options?.descending);
        if (result !== 0) {
          return result;
        }
      }
      return 0;
    });
  } else {
    input.sort((a: TableRowType, b: TableRowType) => compareValues(a, b, options?.text, options?.descending));
  }

}
