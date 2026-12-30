import {Context} from "../context";
import {DatabaseRows, SelectDatabaseOptions, SelectRuntimeOptions} from "../db/db";
import {FieldSymbol, HashedTable, Structure, Table} from "../types";
import {ABAP} from "..";

declare const abap: ABAP;

export async function select(target: Structure | Table | HashedTable | FieldSymbol,
                             input: SelectDatabaseOptions,
                             runtimeOptions: SelectRuntimeOptions,
                             context: Context) {
  const {rows: rows} = await context.defaultDB().select(input);

  if (target instanceof FieldSymbol) {
    if (target.isAssigned() === false) {
      throw new Error("GETWA_NOT_ASSIGNED");
    }
    target = target.getPointer();
  }

  if (rows.length === 0) {
    // INTO TABLE always initializes the target, also when nothing is found;
    // a work area is left untouched instead
    if (runtimeOptions?.appending !== true
        && (target instanceof Table || target instanceof HashedTable)) {
      target.clear();
    }
    abap.builtin.sy.get().dbcnt.set(0);
    abap.builtin.sy.get().subrc.set(4);
    return;
  }

  // INTO CORRESPONDING FIELDS OF only assigns the identically named components,
  // the rest of the work area is left untouched
  const keepTarget = runtimeOptions?.corresponding === true && target instanceof Structure;

  if (runtimeOptions?.appending !== true && keepTarget === false) {
    if (Array.isArray(target)) {
      target.forEach(f => f.clear());
    } else {
      target?.clear();
    }
  }

  rowsToTarget(target, rows, runtimeOptions?.positional === true, runtimeOptions?.columns);

  if (target === undefined && rows.length === 1) {
    abap.builtin.sy.get().dbcnt.set(Object.values(rows[0])[0]);
  } else {
    abap.builtin.sy.get().dbcnt.set(rows.length);
  }
  abap.builtin.sy.get().subrc.set(0);
}

export function rowsToTarget(target: Structure | Table | HashedTable | FieldSymbol, rows: DatabaseRows, positional = false,
                             columnCount?: number) {
  if (target instanceof Structure) {
    const result: any = {};
    for (const column in rows[0]) {
      if (rows[0][column] === null || target.get()[column] === undefined) {
        continue;
      }
      result[column] = target.get()[column].clone().set(rows[0][column]);
    }
    abap.statements.moveCorresponding(new Structure(result), target);
  } else if (target instanceof Table || target instanceof HashedTable) {
    for (const row of rows) {
      const targetRow = target.getRowType().clone();
      if (positional === true && targetRow instanceof Structure) {
        // the n-th column goes into the n-th component, as INTO (list) assigns
        const components = Object.values(targetRow.get());
        const columns = Object.keys(row);
        if (columns.length !== (columnCount ?? components.length) || columns.length > components.length) {
          // the rows are keyed by column name, so two columns of one name
          // come back as one; filling by position would shift every later target
          throw new Error(`SELECT INTO, by position: ${columns.length} columns for ${components.length} components`);
        }
        for (let index = 0; index < columns.length; index++) {
          const value = row[columns[index]];
          if (value === null) {
            components[index].clear();
          } else {
            components[index].set(value);
          }
        }
      } else if (targetRow instanceof Structure) {
        for (let columnName in row) {
          columnName = columnName.toLowerCase();
          if (row[columnName] === null) {
            targetRow.get()[columnName]?.clear();
            continue;
          }
          targetRow.get()[columnName]?.set(row[columnName]);
        }
      } else {
        const columnName = Object.keys(row)[0];
        if (row[columnName] === null) {
          targetRow.clear();
        } else {
          targetRow.set(row[columnName]);
        }
      }

      abap.statements.insertInternal({table: target, data: targetRow, noClone: true});
    }
  } else if (Array.isArray(target)) {
    for (let index = 0; index < target.length; index++) {
      const element = target[index];
      const value = rows[0][Object.keys(rows[0])[index]];
      if (value === null) {
        element.clear();
      } else {
        element.set(value);
      }
    }
  } else if (target !== undefined) {
    // its a simple type
    const value = rows[0][Object.keys(rows[0])[0]];
    if (value === null) {
      target.clear();
    } else {
      target.set(value);
    }
  }
}
