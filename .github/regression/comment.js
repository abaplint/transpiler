'use strict';
const fs = require("fs");

// Usage: node comment.js [result files from regression.js]
// Builds comment-regression.txt

const results = process.argv.slice(2).flatMap(f => JSON.parse(fs.readFileSync(f, "utf-8")));
if (results.length === 0) {
  throw new Error("No regression results");
}

// the repositories finish in random order
const key = (r) => r.name.toLowerCase();
results.sort((a, b) => key(a) < key(b) ? -1 : 1);

let comment = "Regression test results:\n";

comment += "| Repository | Result | Runtime |\n";
comment += "| :--- | :---: | ---: |\n";
for (const repo of results) {
  const link = "[" + repo.name + "](https://github.com/" + repo.name + ")";
  let result = ":red_circle:";
  if (repo.success === true) {
    result = ":green_circle:";
  } else if (repo.oldSuccess === false) {
    result = ":yellow_circle: also fails with the old version";
  }
  comment += "| " + link + " | " + result + " | " + repo.runtime + "s |\n";
}
comment += "\n";

console.log(comment);

fs.writeFileSync("comment-regression.txt", comment);
