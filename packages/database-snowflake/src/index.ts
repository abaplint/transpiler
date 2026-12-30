/* eslint-disable @typescript-eslint/no-unused-expressions */
import {DB} from "@abaplint/runtime";
import * as snowflake from "snowflake-sdk";

export class SnowflakeDatabaseClient implements DB.DatabaseClient {
  public readonly name = "snowflake";
  private connection: snowflake.Connection;
  private readonly config: snowflake.ConnectionOptions;
  private readonly trace: boolean | undefined;
  private inTransaction = false;

  public constructor(input: snowflake.ConnectionOptions & {trace?: boolean, checkAtInsert?: boolean}) {
    this.config = input;
    this.trace = input.trace;
    if (input.checkAtInsert === true) {
      throw new Error("SnowflakeDatabaseClient, todo checkAtInsert");
    }
  }

  public async connect(): Promise<void> {
    snowflake.configure({
      logLevel: "ERROR",
    });

    this.connection = snowflake.createConnection({
      ...this.config,
      clientSessionKeepAlive: true,
    });

    await new Promise((resolve, reject) =>
      this.connection.connectAsync((err, conn) => {
        err ? reject(err) : resolve(conn);
      })
    );
  }

  public async disconnect() {
    // ending the session performs an implicit commit
    await this.commit();
    await new Promise((resolve, reject) =>
      this.connection.destroy((err, conn) => {
        err ? reject(err) : resolve(conn);
      })
    );
  }

  public async execute(sql: string | string[]): Promise<void> {
    if (typeof sql === "string") {
      if (sql === "") {
        return;
      }
      await new Promise((resolve, reject) =>
        this.connection.execute({
          sqlText: sql,
          complete: function (err, _stmt, rows) {
            err ? reject(err) : resolve(rows);
          }}));
    } else {
      for (const s of sql) {
        if (s.trim() === "") {
          continue;
        }
        await new Promise((resolve, reject) =>
          this.connection.execute({
            sqlText: s,
            complete: function (err, _stmt, rows) {
              err ? reject(err) : resolve(rows);
            }}));
      }
    }
  }

  public async beginTransaction() {
    if (this.inTransaction === true) {
      return;
    }
    // note: a failing statement does not abort the transaction in snowflake
    await this.execute("BEGIN");
    this.inTransaction = true;
  }

  public async commit() {
    await this.endTransaction("COMMIT");
  }

  public async rollback() {
    await this.endTransaction("ROLLBACK");
  }

  private async endTransaction(sql: "COMMIT" | "ROLLBACK") {
    if (this.inTransaction === false) {
      return;
    }
    await this.execute(sql);
    this.inTransaction = false;
  }

  public async delete(options: DB.DeleteDatabaseOptions): Promise<{subrc: number, dbcnt: number}> {
    await this.beginTransaction();

    const sql = `DELETE FROM ${options.table} WHERE ${options.where}`;

    let subrc = 0;
    let dbcnt = 0;
    try {
      if (this.trace === true) {
        console.log(sql);
      }

      const res: any = await new Promise((resolve, _reject) =>
        this.connection.execute({
          sqlText: sql,
          complete: function (err, stmt, rows) {
            if (err) {
            // for now, show the error and return zero results,
              console.dir(stmt.getSqlText());
              console.dir(err.message);
              subrc = 4;
              resolve([]);
            } else {
              resolve(rows);
            }
          }}));
      dbcnt = res[0]["number of rows deleted"];
      if (dbcnt === 0) {
        subrc = 4;
      }
    } catch (error) {
      subrc = 4;
    }

    return {subrc, dbcnt};
  }

  public async update(options: DB.UpdateDatabaseOptions): Promise<{subrc: number, dbcnt: number}> {
    await this.beginTransaction();

    const sql = `UPDATE ${options.table} SET ${options.set.join(", ")} WHERE ${options.where}`;

    let subrc = 0;
    let dbcnt = 0;
    try {
      if (this.trace === true) {
        console.log(sql);
      }

      const res: any = await new Promise((resolve, _reject) =>
        this.connection.execute({
          sqlText: sql,
          complete: function (err, stmt, rows) {
            if (err) {
            // for now, show the error and return zero results,
              console.dir(stmt.getSqlText());
              console.dir(err.message);
              subrc = 4;
              resolve([]);
            } else {
              resolve(rows);
            }
          }}));

      dbcnt = res[0]["number of rows updated"];
      if (dbcnt === 0) {
        subrc = 4;
      }
    } catch (error) {
      subrc = 4;
    }

    return {subrc, dbcnt};
  }

  public async insert(options: DB.InsertDatabaseOptions): Promise<{subrc: number, dbcnt: number}> {
    await this.beginTransaction();

    const sql = `INSERT INTO ${options.table} (${options.columns.map(c => "\"" + c + "\"").join(",")}) VALUES (${options.values.join(",")})`;

    let subrc = 0;
    let dbcnt = 0;
    try {
      if (this.trace === true) {
        console.log(sql);
      }

      await new Promise((resolve, _reject) =>
        this.connection.execute({
          sqlText: sql,
          complete: function (err, stmt, rows) {
            if (err) {
            // for now, show the error and return zero results,
              console.dir(stmt.getSqlText());
              console.dir(err.message);
              subrc = 4;
              resolve([]);
            } else {
              resolve(rows);
            }
          }}));

      dbcnt = 1;
    } catch (error) {
// note: snowflake does not enforce PRIMARY KEY
      subrc = 4;
    }
    return {subrc, dbcnt};
  }

  // todo: forUpdate is spelled out, the package compiles against a released runtime that does not declare it yet
  public async select(options: DB.SelectDatabaseOptions & {forUpdate?: boolean}): Promise<DB.SelectDatabaseResult> {
    if (options.forUpdate === true) {
      throw new Error("SELECT SINGLE FOR UPDATE, not supported by snowflake, the row lock is not taken");
    }
    options.select = this.rewrite(options);

    if (this.trace === true) {
      console.log(options.select);
    }

    const rows = await new Promise((resolve, _reject) =>
      this.connection.execute({
        sqlText: options.select,
        complete: function (err, stmt, rows) {
          if (err) {
            // for now, show the error and return zero results,
            console.dir(stmt.getSqlText());
            console.dir(err.message);
            resolve([]);
          } else {
            resolve(rows);
          }
        }}));

    return {rows: rows as any};
  }

  /** ABAP SQL as the runtime emits it, into what the database takes */
  private rewrite(options: DB.SelectDatabaseOptions): string {
    let select = options.select;
    select = select.replace(/ UP TO (\d+) ROWS(.*)/i, "$2 LIMIT $1");
    if (options.primaryKey) {
      select = select.replace(/ ORDER BY PRIMARY KEY/i, " ORDER BY " + options.primaryKey.map(e => `"${e}"`).join(", "));
    } else {
      select = select.replace(/ ORDER BY PRIMARY KEY/i, "");
    }
    select = select.replace(/ ASCENDING/ig, " ASC");
    select = select.replace(/ DESCENDING/ig, " DESC");
    select = select.replace(/~/g, ".");
    return select;
  }

  public async openCursor(options: DB.SelectDatabaseOptions): Promise<DB.DatabaseCursorCallbacks> {
    const outer = this;
    const counter = {counter: 0};
    const select = this.rewrite(options);

    return new Promise((resolve, reject) => {
      this.connection.execute({
        sqlText: select,
        streamResult: true,
        complete: function (err, stmt) {
          if (err) {
            reject(err);
          }
          resolve({
            fetchNextCursor: (packageSize: number) => outer.fetchNextCursor(packageSize, stmt, counter),
            closeCursor: () => outer.closeCursor(),
          });
        },
      });
    });

  }

  private async fetchNextCursor(
    packageSize: number,
    stmt: snowflake.RowStatement,
    counter: {counter: number}): Promise<DB.SelectDatabaseResult> {

    return new Promise((resolve, reject) => {
      const rows: any[] = [];
      stmt.streamRows({
        start: counter.counter,
        end: counter.counter + packageSize - 1,
      }).on("error", (err) => {
        reject(err);
      }).on("data", (row) => {
        rows.push(row);
      }).on("end", () => {
        counter.counter = counter.counter + packageSize;
        resolve({rows: rows});
      });
    });
  }

  private async closeCursor(): Promise<void> {
    return;
  }

}
