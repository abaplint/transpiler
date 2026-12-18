import {Context} from "../context";
import {buildDbTableName} from "../prefix";
import {FieldSymbol, String, Structure, Table} from "../types";
import {ICharacter} from "../types/_character";
import {toValue} from "./insert_database";
import {ABAP} from "..";
import {throwErrorWithParameters} from "../throw_error";
import {isChangeLogged, readRowsForChangeLog, rereadRowsForChangeLog, writeChangeLog} from "../change_log";

declare const abap: ABAP;

export interface IUpdateDatabaseOptions {
  from?: Structure | FieldSymbol,
  table?: Table | FieldSymbol,
  set?: string[],
  where?: string,
}

export async function updateDatabase(table: string | ICharacter, options: IUpdateDatabaseOptions, context: Context) {
  if (options.table instanceof FieldSymbol) {
    options.table = options.table.getPointer() as Table;
  }
  if (options.from instanceof FieldSymbol) {
    options.from = options.from.getPointer() as Structure;
  }

  if (typeof table !== "string") {
    table = table.get();
  }

  if (options.table !== undefined) {
    // row by row, as a work area each: sy-subrc 4 when a row found nothing
    // to update, sy-dbcnt the rows updated
    let subrc = 0;
    let dbcnt = 0;
    for (const row of options.table.array()) {
      await updateDatabase(table, {from: row}, context);
      subrc = Math.max(subrc, abap.builtin.sy.get().subrc.get());
      dbcnt += abap.builtin.sy.get().dbcnt.get();
    }
    abap.builtin.sy.get().subrc.set(subrc);
    abap.builtin.sy.get().dbcnt.set(dbcnt);
    return subrc;
  }

  const tabl = abap.DDIC[table.toUpperCase()];
  if (tabl === undefined) {
    await throwErrorWithParameters("CX_SY_DYNAMIC_OSQL_SEMANTICS", {sqlmsg: new String().set(`Table ${table} not found`)});
  }

  const keys: string[] = tabl.keyFields;
  const where: string[] = [];
  const set: string[] = [];

  if (options.from) {
    const structure = options.from.get();
    for (const k of Object.keys(structure)) {
      const str = k + " = " + toValue(structure[k].get());
      if (keys.includes(k.toUpperCase())) {
        where.push(str);
      } else {
        set.push(str);
      }
    }
  } else if (options.set) {
    if (options.where) {
      where.push(options.where);
    }
    set.push(...options.set);
  } else {
    console.dir(table);
    console.dir(options);
    throw new Error("updateDatabase, todo");
  }

  const db = context.defaultDB();
  const logged = isChangeLogged(table);
  // UPDATE SET: the rows found before the update, their keys find them again after it,
  // also when the update changes fields of the condition
  const changing = logged && options.from === undefined
    ? await readRowsForChangeLog(table, where.join(" AND "), db)
    : [];

  const {subrc, dbcnt} = await db.update({
    table: buildDbTableName(table),
    where: where.join(" AND "),
    set,
  });

  if (logged && dbcnt > 0) {
    const changed = options.from !== undefined
      ? [options.from as Structure]
      : await rereadRowsForChangeLog(table, changing, db);
    await writeChangeLog(table, "U", changed, db);
  }

  abap.builtin.sy.get().subrc.set(subrc);
  abap.builtin.sy.get().dbcnt.set(dbcnt);
  return subrc;
}