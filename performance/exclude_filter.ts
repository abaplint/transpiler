import {performance} from "node:perf_hooks";
import {compileExcludeFilter} from "../packages/cli/src/exclude_filter";

// Filtering only, all paths and patterns are synthetic: no file discovery, reading, or transpilation.
//   npm run compile && node build/performance/exclude_filter.js [paths] [runs] [scenario]
// Each strategy filters every path unless its warmup shows that to take too long, then an evenly
// spaced sample is used and the time scaled to all paths, see the "sampled" column.

type Matcher = (filename: string) => boolean;

const AREAS = ["fi", "mm", "sd", "core", "util", "http", "json", "ui"];
const TYPES = ["clas.abap", "clas.xml", "prog.abap", "intf.abap", "tabl.xml", "clas.testclasses.abap", "dtel.xml"];
const MAX_RUN_MS = 1500;

function makePaths(count: number): string[] {
  return Array.from({length: count}, (_, i) => {
    const name = `zcl_${AREAS[i % 8]}_object_${String(Math.floor(i / 8)).padStart(5, "0")}.${TYPES[i % 7]}`;
    return `/work/synthetic/src/${AREAS[i % 8]}/pkg${i % 97}/${i % 5 === 0 ? name.toUpperCase() : name}`;
  });
}

/** most paths are misses, the hits are spread from the first to the last pattern, some prefixes overlap */
function names(count: number): string[] {
  return Array.from({length: count}, (_, i) => i % 10 === 9
    ? `zcl_${AREAS[i % 8]}_object_${String(i).padStart(5, "0").substring(0, 4)}`
    : `${i % 3 === 0 ? "ZCL" : "zcl"}_${AREAS[i % 8]}_object_${String(i * 3).padStart(5, "0")}\\.`);
}

const SCENARIOS: {[name: string]: string[]} = {
  "literal, 10": names(10).map(n => "/" + n),
  "literal, 100": names(100).map(n => "/" + n),
  "literal, 1200": names(1200).map(n => "/" + n),
  "literal, 5000": names(5000).map(n => "/" + n),
  "early match, 1200": ["/zcl_", ...names(1199)],
  "late match, 1200": [...names(1199).map(n => "/y" + n), "/zcl_"],
  "mixed, 1200": names(1200).map((n, i) => i % 100 === 0 ? `(z)cl_.*\\1${i}` : "/" + n),
  "wildcards, 100": names(100).map(n => "^.*/" + n + ".*$"),
};

const STRATEGIES: {[name: string]: (patterns: string[]) => Matcher} = {
  "loop (before)": patterns => {
    const filters = patterns.map(p => new RegExp(p, "i"));
    return f => filters.some(a => a.test(f));
  },
  // for comparison, does not handle backreferences
  "one alternation": patterns => {
    const filter = new RegExp(patterns.join("|"), "i");
    return f => filter.test(f);
  },
  "CLI (after)": compileExcludeFilter,
};

function median(values: number[]): number {
  return [...values].sort((a, b) => a - b)[Math.floor(values.length / 2)];
}

function format(values: number[]): string {
  return `${median(values).toFixed(2)} (${Math.min(...values).toFixed(2)}-${Math.max(...values).toFixed(2)})`;
}

function main() {
  const paths = makePaths(Number(process.argv[2]) || 64000);
  const runs = Math.max(3, Number(process.argv[3]) || 5);
  console.log(`node ${process.version}, ${paths.length} paths, ${runs} runs, milliseconds as median (min-max)`);
  console.log("V8 generates code at first use, that cost is part of matching\n");
  console.log("| scenario | strategy | compile | match | sampled | excluded |\n|---|---|---|---|---|---|");
  for (const [scenario, patterns] of Object.entries(SCENARIOS)) {
    if (process.argv[4] !== undefined && scenario !== process.argv[4]) {
      continue;
    }
    const loop = STRATEGIES["loop (before)"](patterns);
    for (const [strategy, create] of Object.entries(STRATEGIES)) {
      const probe = paths.filter((_, i) => i % Math.ceil(paths.length / 200) === 0);
      const warm = create(patterns);
      probe.forEach(warm); // code generation, not to be scaled
      const probeStart = performance.now();
      probe.forEach(warm);
      const estimate = (performance.now() - probeStart) / probe.length * paths.length;
      // odd step, so the sample does not follow the period of the areas
      const step = estimate > MAX_RUN_MS ? Math.ceil(estimate / MAX_RUN_MS / 2) * 2 + 1 : 1;
      const sample = paths.filter((_, i) => i % step === 0);

      const compile: number[] = [];
      const match: number[] = [];
      let excluded: string[] = [];
      for (let run = 0; run < runs; run++) {
        const start = performance.now();
        const matcher = create(patterns);
        const compiled = performance.now();
        excluded = sample.filter(matcher);
        match.push((performance.now() - compiled) * paths.length / sample.length);
        compile.push(compiled - start);
      }
      const check = sample.filter((_, i) => i % Math.ceil(sample.length / 2000) === 0);
      const hits = new Set(excluded);
      const same = check.every(f => loop(f) === hits.has(f));
      console.log(`| ${scenario} | ${strategy} | ${format(compile)} | ${format(match)} | 1/${step} | ${
        excluded.length}/${sample.length}${same ? "" : " DIFFERS"} |`);
    }
  }
}

if (require.main === module) {
  main();
}
