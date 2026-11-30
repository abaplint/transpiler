import {Transpiler} from "../packages/transpiler/src/";
import {ABAP} from "../packages/runtime/src/";
import {SQLiteDatabaseClient} from "../packages/database-sqlite/src/";
import {PostgresDatabaseClient} from "../packages/database-pg/src";
import {HanaDatabaseClient} from "../packages/database-hdb/src";
import {SnowflakeDatabaseClient} from "../packages/database-snowflake/src";
import * as abaplint from "@abaplint/core";
import * as crypto from "node:crypto";
import {IFile, ITranspilerOptions} from "../packages/transpiler/src/types";

try {
  process.loadEnvFile();
} catch {
  // ignore
}

// see https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/AsyncFunction
// eslint-disable-next-line @typescript-eslint/no-empty-function
export const AsyncFunction = Object.getPrototypeOf(async ()=> {}).constructor;

export async function runFiles(abap: ABAP, files: IFile[], options?: ITranspilerOptions & {skipDatabaseSetup?: boolean}) {
  const memory = files.map(f => new abaplint.MemoryFile(f.filename, f.contents));
  const reg: abaplint.IRegistry = new abaplint.Registry().addFiles(memory);
  if (options?.skipVersionCheck === true) {
    console.warn("Skipping version check, " + files[0].filename);
  }
  const res = await new Transpiler(options).run(reg);
  abap.console.clear();
  if (res.databaseSetup.schemas.sqlite.length > 0 && options?.skipDatabaseSetup !== true) {
    const trace = false;
    abap.context.databaseConnections["DEFAULT"] = new SQLiteDatabaseClient({trace: trace});
    await abap.context.databaseConnections["DEFAULT"].connect();
    await abap.context.databaseConnections["DEFAULT"].execute(res.databaseSetup.schemas.sqlite);
    await abap.context.databaseConnections["DEFAULT"].execute(res.databaseSetup.insert);
  }
  let pre = "";
  for (const o of res.objects) {
    if (o.object.type === "TABL" || o.object.type === "TTYP" || o.object.type === "VIEW" || o.object.type === "DDLS") {
      pre += o.chunk.getCode() + "\n";
    }
  }
  return "global.abap = abap;\n" + pre + res.objects[0].chunk.getCode();
}

// the databases runFilesPostgres created, dropped by dropPostgresDatabases once the
// program has disconnected; left behind they pile up over runs, and the server slows
// down and resets connections
const createdPostgresDatabases: string[] = [];

export async function dropPostgresDatabases() {
  if (createdPostgresDatabases.length === 0) {
    return;
  }
  const client = new PostgresDatabaseClient({
    user: "postgres",
    host: "localhost",
    database: "postgres",
    password: "postgres",
    port: 5432,
  });
  await client.connect();
  try {
    while (createdPostgresDatabases.length > 0) {
      const dbName = createdPostgresDatabases.pop()!;
      await client.execute(`DROP DATABASE IF EXISTS "${dbName}" WITH (FORCE);`);
    }
  } finally {
    await client.disconnect();
  }
}

export async function runFilesPostgres(abap: ABAP, files: IFile[]) {
  const memory = files.map(f => new abaplint.MemoryFile(f.filename, f.contents));
  const reg: abaplint.IRegistry = new abaplint.Registry().addFiles(memory);
  const res = await new Transpiler().run(reg);
  abap.console.clear();
  if (res.databaseSetup.schemas.pg.length > 0) {
    const dbName = "transpiler-" + crypto.randomBytes(10).toString("hex");
    abap.context.databaseConnections["DEFAULT"] = new PostgresDatabaseClient({
      user: "postgres",
      host: "localhost",
      database: "postgres",
      password: "postgres",
      port: 5432,
    });
    await abap.context.databaseConnections["DEFAULT"].connect();
    await abap.context.databaseConnections["DEFAULT"].execute(`CREATE DATABASE "${dbName}";`);
    await abap.context.databaseConnections["DEFAULT"].disconnect();
    createdPostgresDatabases.push(dbName);

    abap.context.databaseConnections["DEFAULT"] = new PostgresDatabaseClient({
      user: "postgres",
      host: "localhost",
      database: dbName,
      password: "postgres",
      port: 5432,
    });
    await abap.context.databaseConnections["DEFAULT"].connect();
    await abap.context.databaseConnections["DEFAULT"].execute(res.databaseSetup.schemas.pg);
    await abap.context.databaseConnections["DEFAULT"].execute(res.databaseSetup.insert);
  }
  let pre = "";
  for (const o of res.objects) {
    if (o.object.type === "TABL") {
      pre = o.chunk.getCode() + "\n";
    }
  }
  return "global.abap = abap;\n" + pre + res.objects[0].chunk.getCode();
}

export async function runFilesHana(abap: ABAP, files: IFile[]) {
  const memory = files.map(f => new abaplint.MemoryFile(f.filename, f.contents));
  const reg: abaplint.IRegistry = new abaplint.Registry().addFiles(memory);
  const res = await new Transpiler().run(reg);
  abap.console.clear();
  if (res.databaseSetup.schemas.hdb.length > 0) {
    const schema = "transpiler_" + crypto.randomBytes(10).toString("hex");
    abap.context.databaseConnections["DEFAULT"] = new HanaDatabaseClient({
      host: process.env.HANA_HOST!,
      port: Number(process.env.HANA_PORT ?? 39017),
      user: process.env.HANA_USER!,
      password: process.env.HANA_PASSWORD!,
      schema,
    });
    await abap.context.databaseConnections["DEFAULT"].connect();
    await abap.context.databaseConnections["DEFAULT"].execute(res.databaseSetup.schemas.hdb);
    await abap.context.databaseConnections["DEFAULT"].execute(res.databaseSetup.insert);
  }
  let pre = "";
  for (const o of res.objects) {
    if (o.object.type === "TABL") {
      pre = o.chunk.getCode() + "\n";
    }
  }
  return "global.abap = abap;\n" + pre + res.objects[0].chunk.getCode();
}

export async function runFilesSnowflake(abap: ABAP, files: IFile[]) {
  const memory = files.map(f => new abaplint.MemoryFile(f.filename, f.contents));
  const reg: abaplint.IRegistry = new abaplint.Registry().addFiles(memory);
  const res = await new Transpiler().run(reg);
  abap.console.clear();
  if (res.databaseSetup.schemas.snowflake.length > 0) {
    const dbName = "transpiler-" + crypto.randomBytes(10).toString("hex");
    abap.context.databaseConnections["DEFAULT"] = new SnowflakeDatabaseClient({
      account: process.env.SNOWFLAKE_ACCOUNT!,
      username: process.env.SNOWFLAKE_USERNAME!,
      database: process.env.SNOWFLAKE_DATABASE,
      password: process.env.SNOWFLAKE_PASSWORD,
    });
    await abap.context.databaseConnections["DEFAULT"].connect();
    await abap.context.databaseConnections["DEFAULT"].execute(`CREATE SCHEMA "${dbName}";`);
    await abap.context.databaseConnections["DEFAULT"].execute(`USE SCHEMA "${dbName}";`);
    await abap.context.databaseConnections["DEFAULT"].execute(res.databaseSetup.schemas.snowflake);
    await abap.context.databaseConnections["DEFAULT"].execute(res.databaseSetup.insert);
  }
  let pre = "";
  for (const o of res.objects) {
    if (o.object.type === "TABL") {
      pre = o.chunk.getCode() + "\n";
    }
  }
  return "global.abap = abap;\n" + pre + res.objects[0].chunk.getCode();
}

export async function compileFiles(files: IFile[], options?: ITranspilerOptions) {
  const memory = files.map(f => new abaplint.MemoryFile(f.filename, f.contents));
  const reg: abaplint.IRegistry = new abaplint.Registry().addFiles(memory);
  const res = await new Transpiler(options).run(reg);
  return res;
}
