import initSqlJs, {Database, QueryExecResult, Statement, SqlValue, SqlJsConfig} from "sql.js";
import {ABAP, DB} from "@abaplint/runtime";

declare const abap: ABAP;

export interface SQLiteDatabaseClientOptions {
  /** log every statement to the console */
  trace?: boolean;
  /** passed to initSqlJs() as is, eg. locateFile or wasmBinary to tell sql.js
   * where its .wasm is when the page is not served from the site root */
  sqlJs?: Partial<SqlJsConfig>;
}

export class SQLiteDatabaseClient implements DB.DatabaseClient {
  public readonly name = "sqlite";
  private readonly trace: boolean;
  private readonly sqlJs: Partial<SqlJsConfig> | undefined;
  private sqlite: Database | undefined = undefined;
  private inTransaction = false;

  public constructor(input?: SQLiteDatabaseClientOptions) {
    this.trace = input?.trace === true;
    this.sqlJs = input?.sqlJs;
  }

  public async connect(data?: ArrayLike<number> | Buffer | null) {
    // @types/sql.js marks useOldExtensionFunctions as required, sql.js itself defaults it
    const SQL = await initSqlJs(this.sqlJs as SqlJsConfig | undefined);
    this.sqlite = new SQL.Database(data);

    if (abap?.context?.databaseConnections
        && abap.context.databaseConnections["DEFAULT"] === this) {
      abap.builtin.sy.get().dbsys?.set(this.name);
    }
  }

  public async disconnect() {
    // ending the session performs an implicit commit
    await this.commit();
    this.sqlite!.close();
    this.sqlite = undefined;
  }

  public async execute(sql: string | string[]): Promise<void> {
    if (typeof sql === "string") {
      if (sql === "") {
        return;
      }
      this.sqlite!.run(sql);
    } else {
      for (const s of sql) {
        await this.execute(s);
      }
    }
  }

  public export() {
    // export() closes and reopens the database, which would roll back any
    // uncommitted changes, so end the current transaction first
    this.endTransaction("COMMIT");
    return this.sqlite?.export();
  }

  public async beginTransaction() {
    if (this.inTransaction === true) {
      return;
    }
    this.sqlite!.run("BEGIN TRANSACTION");
    this.inTransaction = true;
  }

  public async commit() {
    this.endTransaction("COMMIT");
  }

  public async rollback() {
    this.endTransaction("ROLLBACK");
  }

  private endTransaction(sql: "COMMIT" | "ROLLBACK") {
    if (this.inTransaction === false) {
      return;
    }
    this.sqlite!.run(sql);
    this.inTransaction = false;
  }

  public async delete(options: DB.DeleteDatabaseOptions) {
    await this.beginTransaction();

    let sql = `DELETE FROM ${options.table}`;
    if (options.where !== "") {
      sql += ` WHERE ${options.where}`;
    }

    let subrc = 0;
    let dbcnt = 0;
    try {
      if (this.trace === true) {
        console.log(sql);
      }

      this.sqlite!.exec(sql);

// https://www.sqlite.org/c3ref/changes.html
      const chg = this.sqlite!.exec("SELECT changes()");
      dbcnt = chg[0]["values"][0][0] as number;
      if (dbcnt === 0) {
        subrc = 4;
      }
    } catch (error) {
      subrc = 4;
    }

    return {subrc, dbcnt};
  }

  public async update(options: DB.UpdateDatabaseOptions) {
    await this.beginTransaction();

    const sql = `UPDATE ${options.table} SET ${options.set.join(", ")} WHERE ${options.where}`;

    let subrc = 0;
    let dbcnt = 0;
    try {
      if (this.trace === true) {
        console.log(sql);
      }

      this.sqlite!.exec(sql);

      // https://www.sqlite.org/c3ref/changes.html
      const chg = this.sqlite!.exec("SELECT changes()");
      dbcnt = chg[0]["values"][0][0] as number;
      if (dbcnt === 0) {
        subrc = 4;
      }
    } catch (error) {
      subrc = 4;
    }

    return {subrc, dbcnt};
  }

  public async insert(options: DB.InsertDatabaseOptions) {
    await this.beginTransaction();

    const sql = `INSERT INTO ${options.table} (${options.columns.map(c => "'" + c + "'").join(",")}) VALUES (${options.values.join(",")})`;

    let subrc = 0;
    let dbcnt = 0;
    try {
      if (this.trace === true) {
        console.log(sql);
      }

      this.sqlite!.exec(sql);
      dbcnt = 1;
    } catch (error) {
      if (this.trace === true) {
        console.dir(error);
      }
      // eg "UNIQUE constraint failed" errors
      subrc = 4;
    }
    return {subrc, dbcnt};
  }

  // // https://www.sqlite.org/lang_select.html
  // todo: forUpdate is spelled out, the package compiles against a released runtime that does not declare it yet
  public async select(options: DB.SelectDatabaseOptions & {forUpdate?: boolean}) {
    if (options.forUpdate === true) {
      throw new Error("SELECT SINGLE FOR UPDATE, not supported by sqlite, there are no row locks");
    }
    let res: undefined | QueryExecResult[];

    options.select = this.rewrite(options);

    if (this.trace === true) {
      console.log(options.select);
    }

    try {
      res = this.sqlite!.exec(options.select);
    } catch (error) {
      // @ts-ignore
      if (abap.Classes["CX_SY_DYNAMIC_OSQL_SEMANTICS"] !== undefined) {
        // @ts-ignore
        throw await new abap.Classes["CX_SY_DYNAMIC_OSQL_SEMANTICS"]().constructor_({sqlmsg: error.message || ""});
      }
      throw error;
    }

    const rows = this.convert(res);

    return {rows: rows};
  }

  private convert(res: QueryExecResult[]): DB.DatabaseRows {
    if (res === undefined || res.length === 0) {
      return [];
    }

    const rows: DB.DatabaseRows = [];
    for (const sqliteRow of res[0].values) {
      const row: DB.DatabaseRow = {};
      let i = 0;
      for (const columnName of res[0].columns) {
        row[columnName] = sqliteRow[i];
        i++;
      }
      rows.push(row);
    }
    return rows;
  }

  /** ABAP SQL as the runtime emits it, into what the database takes */
  private rewrite(options: DB.SelectDatabaseOptions): string {
    let select = options.select;
    select = select.replace(/ UP TO (\d+) ROWS(.*)/i, "$2 LIMIT $1");
    if (options.primaryKey) {
      select = select.replace(/ ORDER BY PRIMARY KEY/i, " ORDER BY " + options.primaryKey.join(", "));
    } else {
      select = select.replace(/ ORDER BY PRIMARY KEY/i, "");
    }
    select = select.replace(/ ASCENDING/ig, " ASC");
    select = select.replace(/ DESCENDING/ig, " DESC");
    select = select.replace(/~/g, ".");
    select = select.replace(/ LIMIT 0/g, ""); // hack, todo
    // SQLite has no LEFT()/RIGHT() functions, translate to substr()
    select = select.replace(/\bLEFT\s*\(\s*(.+?)\s*,\s*(\d+)\s*\)/ig, "substr($1, 1, $2)");
    select = select.replace(/\bRIGHT\s*\(\s*(.+?)\s*,\s*(\d+)\s*\)/ig, "substr($1, -$2)");
    return select;
  }

  public async openCursor(options: DB.SelectDatabaseOptions): Promise<DB.DatabaseCursorCallbacks> {
    const select = this.rewrite(options);
    const statement = this.sqlite!.prepare(select, null);
    return {
      fetchNextCursor: (packageSize: number) => this.fetchNextCursor.bind(this)(packageSize, statement),
      closeCursor: () => this.closeCursor.bind(this)(statement),
    };
  }

  private async fetchNextCursor(packageSize: number, statement: Statement): Promise<DB.SelectDatabaseResult> {
    const values: SqlValue[][] = [];

    while (statement.step()) {
      values.push(statement.get());
      if (values.length === packageSize) {
        return {rows: this.convert([{columns: statement.getColumnNames(), values}])};
      }
    }

    return {rows: []};
  }

  private async closeCursor(statement: Statement): Promise<void> {
    statement.free();
  }
}
