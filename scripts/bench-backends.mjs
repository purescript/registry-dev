import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { closeSync, globSync, openSync, readFileSync, writeFileSync } from "node:fs";
import { join } from "node:path";

const main = "Registry.Scripts.BenchBackends";
const out = "output/bench-backends";
const options = ["-p", "registry-scripts", "-o", out];
const root = process.argv[2];

// Read the index once. Both executables parse exactly the same solver inputs.
const rows = [];
if (root) {
  const files = globSync(["[12]/*", "3/*/*", "??/*/*"], { cwd: root });
  assert(files.length > 0, `No package entries under ${root}`);
  for (const file of files.sort()) {
    for (const line of readFileSync(join(root, file), "utf8").trim().split("\n")) {
      const { name, version, dependencies } = JSON.parse(line);
      const deps = Object.entries(dependencies).map(([pkg, range]) => `${pkg}:${range}`);
      rows.push([name, version, ...deps].join("\t"));
    }
  }
  console.error(`${rows.length} manifests`);
}

execFileSync("iris", ["build", "--backend", "javascript", ...options], { stdio: "inherit" });
execFileSync("esbuild", ["--bundle", "--platform=node", "--packages=external", `--outfile=${out}/run.cjs`], {
  input: `import { main } from "./${out}/${main}"; main();`,
});
// Only `iris run` accepts an explicit entry module for a native build.
execFileSync("iris", ["run", "--backend", "native", ...options, "--main", main], {
  stdio: ["ignore", "ignore", "inherit"],
});

// A large synchronous read can hit EAGAIN on Node's nonblocking child pipes.
const input = `${out}/dependencies.tsv`;
writeFileSync(input, rows.join("\n"));
let results;
function measure(command, args, samples) {
  const fd = openSync(input, "r");
  let output;
  try {
    output = execFileSync(command, args, { stdio: [fd, "pipe", "inherit"], encoding: "utf8" });
  } finally {
    closeSync(fd);
  }
  const current = new Map();
  for (const line of output.trim().split("\n")) {
    const timing = /^(\S+): (\d+(?:\.\d+)?)(ms|s)$/.exec(line);
    if (timing) {
      const [, label, value, unit] = timing;
      samples.get(label).push(Number(value) * (unit === "s" ? 1000 : 1));
    } else {
      const label = line.slice(0, line.indexOf("="));
      assert(line.includes("=") && !current.has(label), line);
      current.set(label, line);
      if (!samples.has(label)) samples.set(label, []);
    }
  }
  assert.equal(current.size, root ? 10 : 6);
  results ??= current;
  assert.deepEqual(current, results, "Resolutions or diagnostics differ");
}

function median(times) {
  assert.equal(times.length, 120);
  times.sort((a, b) => a - b);
  const mid = times.length / 2;
  return (times[mid - 1] + times[mid]) / 2;
}

const js = new Map();
const native = new Map();
const runJs = () => measure(process.execPath, [`${out}/run.cjs`], js);
const runNative = () => measure(`${out}/native/${main}`, [], native);
for (const run of [runJs, runNative, runNative, runJs, runJs, runNative]) run();

console.log("Workload\tNode (ms)\tNative (ms)\tNode / native");
for (const [label, times] of js) {
  const before = median(times);
  const after = median(native.get(label));
  console.log(`${label}\t${before.toFixed(4)}\t${after.toFixed(4)}\t${(before / after).toFixed(2)}x`);
}
