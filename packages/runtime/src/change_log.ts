import {ABAP} from ".";
import {DatabaseClient, DatabaseRows} from "./db/db";
import {buildDbTableName} from "./prefix";
import {toValue} from "./statements/insert_database";
import {sqlEscape} from "./sql_escape";
import {Character, Date, Float, Hex, HexUInt8, Integer, Integer8, Numc, Packed, String, Structure, Time, XString} from "./types";

declare const abap: ABAP;

// "log data changes" in the technical settings of a table, DD09L-PROTOKOLL, the transpiler
// puts it into abap.DDIC as changeLogging; each changed row is written to DBTABLOG, through
// the same connection as the change, so the log rows are committed and rolled back with it

export type ChangeLogOperation = "I" | "U" | "D";

const LOGTABLE = "DBTABLOG";
/** DBTABLOG-LOGDATA is LRAW 16000 */
const MAX_LOGDATA_BYTES = 16000;
/** DBTABLOG-LOGKEY is CHAR 250 */
const MAX_LOGKEY = 250;

let logIdCounter = 0;

/** the table has "log data changes" switched on, and there is a DBTABLOG to write to */
export function isChangeLogged(table: string): boolean {
  return abap.DDIC[table.trimEnd().toUpperCase()]?.changeLogging === true
    && abap.DDIC[LOGTABLE] !== undefined;
}

export function changeLogKeyFields(table: string): string[] {
  return abap.DDIC[table.trimEnd().toUpperCase()]?.keyFields ?? [];
}

/** writes one DBTABLOG row per changed row, does not touch sy-subrc or sy-dbcnt */
export async function writeChangeLog(table: string, operation: ChangeLogOperation, rows: Structure[], db: DatabaseClient) {
  if (rows.length === 0 || isChangeLogged(table) === false) {
    return;
  }
  table = table.trimEnd().toUpperCase();
  const keyFields = changeLogKeyFields(table).map(k => k.toLowerCase());

  for (const row of rows) {
    const now = new globalThis.Date();
    const sy = abap.builtin.sy.get();
    const image = rowImage(row);
    const log: Structure = abap.DDIC[LOGTABLE].type().clone();
    const fields = log.get();
    fields.logdate.set(now.getUTCFullYear() + pad(now.getUTCMonth() + 1, 2) + pad(now.getUTCDate(), 2));
    fields.logtime.set(pad(now.getUTCHours(), 2) + pad(now.getUTCMinutes(), 2) + pad(now.getUTCSeconds(), 2));
    fields.logid.set(newLogId());
    fields.tabname.set(table);
    fields.logkey.set(logKey(row, keyFields));
    fields.hostname.set(sy.host.get());
    fields.username.set(sy.uname.get());
    fields.tcode.set(sy.tcode.get());
    fields.progname.set(sy.cprog.get());
    fields.optype.set(operation);
    fields.language.set(sy.langu.get());
    fields.dataln.set(image.length / 2);
    fields.logdata.set(image);

    const columns: string[] = [];
    const values: string[] = [];
    for (const name of Object.keys(fields)) {
      columns.push(name);
      values.push(toValue(fields[name].get()));
    }
    await db.insert({table: buildDbTableName(LOGTABLE), columns, values});
  }
}

/** reads the rows of a table matching a condition, the condition in the syntax of the WHERE of a
 *  SELECT, an empty condition reads all rows */
export async function readRowsForChangeLog(table: string, where: string, db: DatabaseClient): Promise<Structure[]> {
  const select = "SELECT * FROM " + buildDbTableName(table) + (where === "" ? "" : " WHERE " + where);
  const {rows} = await db.select({select});
  return toStructures(table, rows);
}

/** the condition selecting the row with the key of the given row */
export function keyCondition(table: string, row: Structure): string {
  const values = row.get();
  return changeLogKeyFields(table)
    .map(k => k.toLowerCase())
    .filter(k => values[k] !== undefined)
    .map(k => `"${k}" = '${sqlEscape(values[k].get())}'`)
    .join(" AND ");
}

/** reads the rows of the table with the keys of the given rows, eg. the rows after an update */
export async function rereadRowsForChangeLog(table: string, rows: Structure[], db: DatabaseClient): Promise<Structure[]> {
  const ret: Structure[] = [];
  for (const row of rows) {
    const condition = keyCondition(table, row);
    if (condition === "") {
      continue;
    }
    ret.push(...await readRowsForChangeLog(table, condition, db));
  }
  return ret;
}

///////////////////////////

function toStructures(table: string, rows: DatabaseRows): Structure[] {
  const ret: Structure[] = [];
  for (const dbRow of rows) {
    const row: Structure = abap.DDIC[table.trimEnd().toUpperCase()].type().clone();
    const fields = row.get();
    for (const column of Object.keys(dbRow)) {
      const target = fields[column.toLowerCase()];
      if (target !== undefined && dbRow[column] !== null) {
        target.set(dbRow[column]);
      }
    }
    ret.push(row);
  }
  return ret;
}

function pad(value: number, length: number): string {
  return (value + "").padStart(length, "0");
}

/** DBTABLOG-LOGID, CHAR 18, unique together with the date and time of the log row */
function newLogId(): string {
  logIdCounter = (logIdCounter + 1) % 36 ** 6;
  let random = "";
  while (random.length < 12) {
    random += Math.floor(Math.random() * 36).toString(36);
  }
  return (logIdCounter.toString(36).padStart(6, "0") + random).toUpperCase();
}

/** the key fields of the row, character-like, one after the other, each in its full length */
function logKey(row: Structure, keyFields: string[]): string {
  const values = row.get();
  let ret = "";
  for (const k of keyFields) {
    const field = values[k];
    if (field === undefined) {
      continue;
    }
    const length = charLength(field);
    const value = field.get() + "";
    ret += length === undefined ? value : value.padEnd(length, " ");
  }
  return ret.substring(0, MAX_LOGKEY);
}

function charLength(field: any): number | undefined {
  if (field instanceof Character || field instanceof Numc) {
    return field.getLength();
  } else if (field instanceof Date) {
    return 8;
  } else if (field instanceof Time) {
    return 6;
  }
  return undefined;
}

/** DBTABLOG-LOGDATA, the row as bytes, laid out like a flat structure in a unicode system:
 *  character-like fields in UTF-16LE in their full length, numbers little endian, packed numbers
 *  as BCD, each component aligned as ABAP aligns it, returned as upper case hex */
export function rowImage(row: Structure): string {
  const bytes: number[] = [];
  appendStructure(row, bytes);
  return Buffer.from(bytes.slice(0, MAX_LOGDATA_BYTES)).toString("hex").toUpperCase();
}

function align(bytes: number[], alignment: number) {
  while (bytes.length % alignment !== 0) {
    bytes.push(0);
  }
}

function appendStructure(structure: Structure, bytes: number[]) {
  const fields = structure.get();
  for (const name of Object.keys(fields)) {
    const field = fields[name];
    if (field instanceof Structure) {
      appendStructure(field, bytes);
      continue;
    }

    const length = charLength(field);
    if (length !== undefined) {
      align(bytes, 2);
      bytes.push(...Buffer.from((field.get() + "").padEnd(length, " ").substring(0, length), "utf16le"));
    } else if (field instanceof Hex || field instanceof HexUInt8) {
      bytes.push(...Buffer.from(field.get(), "hex"));
    } else if (field instanceof Integer) {
      align(bytes, 4);
      const buf = Buffer.alloc(4);
      buf.writeInt32LE(field.get());
      bytes.push(...buf);
    } else if (field instanceof Integer8) {
      align(bytes, 8);
      const buf = Buffer.alloc(8);
      buf.writeBigInt64LE(BigInt(field.get()));
      bytes.push(...buf);
    } else if (field instanceof Float) {
      align(bytes, 8);
      const buf = Buffer.alloc(8);
      buf.writeDoubleLE(field.getRaw());
      bytes.push(...buf);
    } else if (field instanceof Packed) {
      bytes.push(...Buffer.from(packedBCD(field), "hex"));
    } else if (field instanceof String) {
      bytes.push(...Buffer.from(field.get(), "utf16le"));
    } else if (field instanceof XString) {
      bytes.push(...Buffer.from(field.get(), "hex"));
    } else {
      // decfloats and others, as their character representation
      align(bytes, 2);
      bytes.push(...Buffer.from(field.get() + "", "utf16le"));
    }
  }
}

/** the digits of the packed number, then the sign half byte, C for positive and D for negative */
function packedBCD(field: Packed): string {
  const fixed = field.toFixed(field.getDecimals());
  const negative = fixed.startsWith("-");
  const digits = fixed.replace("-", "").replace(".", "");
  const nibbles = field.getLength() * 2 - 1;
  return digits.padStart(nibbles, "0").slice(-nibbles) + (negative ? "D" : "C");
}
