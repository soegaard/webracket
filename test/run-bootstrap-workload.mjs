#!/usr/bin/env node

// Run the generated bootstrap workload in native Racket and a chosen Wasm
// runtime layout to verify initialization and instance isolation. For example,
// two imports of the split loader must each produce the same ordered results
// from fresh provider state.

import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const repo = fileURLToPath(new URL("../", import.meta.url));
const [racket, output, count, mode, lane] = process.argv.slice(2);
const laneFlags = new Map([
  ["monolithic", ["--no-split-runtime"]],
  ["split", ["--split-runtime"]],
  ["cache-reference", ["--split-runtime", "--split-runtime-cache-reference"]],
  ["provider-runtime", ["--split-runtime", "--split-runtime-provider-runtime"]],
]);
if (process.argv.length !== 7 || !laneFlags.has(lane)) {
  throw new Error(
    "Usage: node test/run-bootstrap-workload.mjs RACKET OUTPUT COUNT retain|call "
      + "monolithic|split|cache-reference|provider-runtime",
  );
}

const outputDir = path.resolve(output);
const cacheDir = path.join(path.dirname(outputDir), "cache");
mkdirSync(outputDir, { recursive: true });
const packageRoot = path.join(repo, "pkgs");
const inheritedCollections = (process.env.PLTCOLLECTS ?? "").split(path.delimiter);
const env = {
  ...process.env,
  PLTCOLLECTS: [
    packageRoot,
    ...inheritedCollections.filter((entry) => path.resolve(entry) !== packageRoot),
  ].join(path.delimiter),
};

function run(name, executable, args) {
  const result = spawnSync(executable, args, { cwd: repo, env, encoding: "utf8" });
  writeFileSync(path.join(outputDir, `${name}.stdout.log`), result.stdout ?? "");
  writeFileSync(path.join(outputDir, `${name}.stderr.log`), result.stderr ?? "");
  if (result.error) throw result.error;
  assert.equal(result.status, 0, `${name} failed: ${result.stderr}`);
  return result.stdout;
}

run("generate", racket, [
  path.join(repo, "test", "generate-bootstrap-workload.rkt"), outputDir, count, mode,
]);
const program = path.join(outputDir, "bootstrap-program.rkt");
const expected = readFileSync(path.join(outputDir, "expected.txt"), "utf8").trim();
assert.equal(run("native", racket, [program]).trim(), expected);
run("compile", racket, [
  path.join(repo, "webracket.rkt"),
  ...laneFlags.get(lane),
  "--dest", outputDir,
  "--wat-file", path.join(outputDir, "bootstrap-program.wat"),
  "--provider-cache-dir", path.join(cacheDir, "provider"),
  "--runtime-provider-cache-dir", path.join(cacheDir, "runtime"),
  program,
]);

// Evaluate the same loader twice in one process so each run must construct a
// fresh program and runtime instance with independent provider and program state.
const repeatedImports = `
  import { pathToFileURL } from "node:url";
  const url = pathToFileURL(process.argv[1]);
  for (const instance of [1, 2]) {
    url.searchParams.set("instance", instance);
    await import(url.href);
  }
`;
const instanceOutput = run("instances", process.execPath, [
  "--input-type=module", "--eval", repeatedImports, path.join(outputDir, "bootstrap-program.js"),
]);
assert.deepEqual(instanceOutput.trim().split("\n"), [
  expected, "#<void>", expected, "#<void>",
]);
console.log(`PASS ${lane} ${mode} ${count} ${expected}`);
