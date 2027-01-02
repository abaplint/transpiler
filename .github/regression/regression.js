'use strict';
const fs = require("fs");
const os = require("os");
const util = require("util");
const crypto = require("crypto");
const childProcess = require("child_process");

const exec = util.promisify(childProcess.exec);

// Usage: node regression.js [group]
// Runs the repositories of the group, or all if no group is given. The result is written to
// comment-regression-[group].json, use comment.js to build the comment from the results.

// group:  runs in its own job in the workflow, the default is "other"
// serial: repositories with the same value never run at the same time, eg. if they use the same port
const allRepos = [
  {name: "abap-openapi/abap-openapi",           command: "npm test"},
  {name: "abapGit/abapGit",                     command: "npm run unit"},
//  {name: "dominikpanzer/cacamber-BDD-for-ABAP", command: "npm test"},
  {name: "heliconialabs/abap-opentelemetry",    command: "npm test"},
  {name: "heliconialabs/abap-protobuf",         command: "npm test"},
  {name: "larshp/abap-advent-2020",             command: "npm test"},
  {name: "larshp/abap-wasm",                    command: "npm run unit"},
  {name: "larshp/abapNTLM",                     command: "npm test"},
  {name: "larshp/abapPGP",                      command: "npm test"},
  {name: "oisee/zork-abap",                     command: "npm test"},
  {name: "open-abap/open-abap-core",            command: "npm test"},
  {name: "open-abap/open-abap-gui",             command: "npx playwright install --with-deps chromium && npm test", group: "gui"},
  {name: "open-abap/open-abap-jobs",            command: "npm run docker:start && npm test", cleanup: "npm run docker:stop", serial: "postgres"},
  {name: "open-abap/open-abap-lock",            command: "npm run docker:start && npm test", cleanup: "npm run docker:stop", serial: "postgres"},
  {name: "open-abap/open-abap-odata",           command: "npm test"},
  {name: "open-abap/open-table-maintenance",    command: "npm test"},
  {name: "SAP/abap-file-formats-tools",         command: "npm test"},
  {name: "Sumu-Ning/AES",                       command: "npm test"},
];

const group = process.argv[2];
const repos = allRepos.filter(r => group === undefined || (r.group ?? "other") === group);
if (repos.length === 0) {
  throw new Error("No repositories in group " + group);
}

const CWD = "./.github/regression/";

// the output is collected in "log", so output from different repositories is not mixed
async function run(command, cwd, log) {
  const promise = exec("(" + command + ") 2>&1", {cwd, maxBuffer: Infinity});
  promise.child.stdin.end();
  try {
    log.push((await promise).stdout);
  } catch (e) {
    log.push(e.stdout);
    throw new Error("Command failed, exit code " + e.code + ": " + command);
  }
}

// clones to a new folder, and installs the transpiler version from NPM or fixed in the repo
async function setup(repo, log) {
  const folderName = "regression-" + crypto.randomBytes(4).toString("hex");
  await run("git clone --depth=1 --recurse-submodules https://github.com/" + repo.name + ".git " + folderName, CWD, log);
  await run("npm install", CWD + folderName, log);
  return CWD + folderName;
}

async function runTests(repo, cwd, log) {
  const start = new Date();
  let success = true;
  try {
    await run(repo.command, cwd, log);
  } catch (e) {
    log.push("ERROR ERROR ERROR", e.message);
    success = false;
  }
  const runtime = Math.round((new Date() - start) / 1000);

  if (repo.cleanup !== undefined) {
    // also after failures, the containers of different repos use the same port
    try {
      await run(repo.cleanup, cwd, log);
    } catch (e) {
      log.push("ERROR ERROR ERROR", e.message);
      success = false;
    }
  }
  return {success, runtime};
}

async function runRepo(repo) {
  console.log("Start: " + repo.name);
  const log = [];
  try {
    log.push("New Version: " + repo.name);
    const cwd = await setup(repo, log);
    // link both in one call, a second "npm link" reinstalls from package.json and drops the first link
    await run("npm link @abaplint/transpiler-cli @abaplint/runtime", cwd, log);
    const result = {name: repo.name, ...await runTests(repo, cwd, log)};

    if (result.success === false) {
      // only run the old version if needed, it shows if the failure is caused by the changes.
      // in a new clone, as the first one is linked to the new version
      log.push("Old Version: " + repo.name);
      result.oldSuccess = (await runTests(repo, await setup(repo, log), log)).success;
    }
    return result;
  } finally {
    console.log("::group::" + repo.name + "\n" + log.join("\n") + "\n::endgroup::");
  }
}

async function runAll() {
  // each entry in the queue is a list of repositories to run one after the other
  const queue = [];
  const serial = {};
  for (const repo of repos) {
    if (repo.serial === undefined) {
      queue.push([repo]);
    } else if (serial[repo.serial] === undefined) {
      serial[repo.serial] = [repo];
      queue.push(serial[repo.serial]);
    } else {
      serial[repo.serial].push(repo);
    }
  }

  const results = [];
  const worker = async () => {
    while (queue.length > 0) {
      for (const repo of queue.shift()) {
        const result = await runRepo(repo);
        console.log((result.success ? "Success: " : "FAILED: ") + repo.name + ", " + result.runtime + "s");
        results.push(result);
      }
    }
  };
  // half the number of cores, the tests also start processes of their own
  const workers = Math.max(1, Math.floor(os.availableParallelism() / 2));
  await Promise.all(Array.from({length: workers}, worker));
  return results;
}

// compile local/new version
childProcess.execSync("npm run install", {stdio: "inherit"});
childProcess.execSync("npm run link-local", {stdio: "inherit"});
childProcess.execSync("npm run compile", {stdio: "inherit"});
childProcess.execSync("npm run link-local", {stdio: "inherit"});

runAll().then((results) => {
  fs.writeFileSync("comment-regression-" + (group ?? "all") + ".json", JSON.stringify(results, null, 2));
}).catch((error) => {
  console.error(error);
  process.exit(1);
});
