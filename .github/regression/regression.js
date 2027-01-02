'use strict';
const fs = require("fs");
const crypto = require("crypto");
const childProcess = require("child_process");

const repos = [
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
  {name: "open-abap/open-abap-gui",             command: "npx playwright install --with-deps chromium && npm test"},
  {name: "open-abap/open-abap-jobs",            command: "npm run docker:start && npm test", cleanup: "npm run docker:stop"},
  {name: "open-abap/open-abap-lock",            command: "npm run docker:start && npm test", cleanup: "npm run docker:stop"},
  {name: "open-abap/open-abap-odata",           command: "npm test"},
  {name: "open-abap/open-table-maintenance",    command: "npm test"},
  {name: "SAP/abap-file-formats-tools",         command: "npm test"},
  {name: "Sumu-Ning/AES",                       command: "npm test"},
];

const CWD = "./.github/regression/";

// clones to a new folder, and installs the transpiler version from NPM or fixed in the repo
function setup(repo) {
  const folderName = "regression-" + crypto.randomBytes(4).toString("hex");
  childProcess.execSync("git clone --depth=1 --recurse-submodules https://github.com/" + repo.name + ".git " + folderName, {stdio: "inherit", cwd: CWD});
  childProcess.execSync("npm install", {stdio: "inherit", cwd: CWD + folderName});
  return CWD + folderName;
}

function runTests(repo, cwd) {
  const start = new Date();
  let success = true;
  try {
    childProcess.execSync(repo.command, {stdio: "inherit", cwd});
  } catch (e) {
    console.log("ERROR ERROR ERROR");
    console.dir(e);
    success = false;
  }
  const runtime = Math.round((new Date() - start) / 1000);

  if (repo.cleanup !== undefined) {
    // also after failures, the containers of different repos use the same port
    try {
      childProcess.execSync(repo.cleanup, {stdio: "inherit", cwd});
    } catch (e) {
      console.dir(e);
      success = false;
    }
  }
  return {success, runtime};
}

// compile local/new version
childProcess.execSync("npm run install", {stdio: "inherit"});
childProcess.execSync("npm run link-local", {stdio: "inherit"});
childProcess.execSync("npm run compile", {stdio: "inherit"});
childProcess.execSync("npm run link-local", {stdio: "inherit"});

for (const repo of repos) {
  console.dir("New Version: " + repo.name);
  const cwd = setup(repo);
  // link both in one call, a second "npm link" reinstalls from package.json and drops the first link
  childProcess.execSync("npm link @abaplint/transpiler-cli @abaplint/runtime", {stdio: "inherit", cwd});
  const result = runTests(repo, cwd);
  repo.success = result.success;
  repo.runtime = result.runtime;

  if (repo.success === false) {
    // only run the old version if needed, it shows if the failure is caused by the changes.
    // in a new clone, as the first one is linked to the new version
    console.dir("Old Version: " + repo.name);
    repo.oldSuccess = runTests(repo, setup(repo)).success;
  }
}

// ============================

let comment = "Regression test results:\n";

comment += "| Repository | Result | Runtime |\n";
comment += "| :--- | :---: | ---: |\n";
for (const repo of repos) {
  const link = "[" + repo.name + "](https://github.com/" + repo.name + ")"
  if (repo.success === true) {
    comment += "| " + link + " | :green_circle: | " + repo.runtime + "s |\n";
  } else if (repo.oldSuccess === false) {
    comment += "| " + link + " | :yellow_circle: also fails with the old version | " + repo.runtime + "s |\n";
  } else {
    comment += "| " + link + " | :red_circle: | " + repo.runtime + "s |\n";
  }
}
comment += "\n";

console.dir(comment);

fs.writeFileSync("comment-regression.txt", comment);