#!/usr/bin/env node

// Verify that known closure allocations skip redundant value checks and entry
// helpers share a result local while preserving checks and evaluation order.
// For example, a local `lambda` needs no result check, while the result of an
// indirect call still needs one.

import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const repo = fileURLToPath(new URL("../", import.meta.url));
const [racket, output, lane] = process.argv.slice(2);
const runtimeFlags = new Map([
  ["split", "--split-runtime"],
  ["monolithic", "--no-split-runtime"],
]);
if (process.argv.length !== 5 || !runtimeFlags.has(lane)) {
  throw new Error("Usage: node test/run-known-closure-single-value.mjs RACKET LOCAL_OUTPUT split|monolithic");
}
const outputDir = path.resolve(output);
assert(outputDir.startsWith(path.join(repo, "local") + path.sep), "write test artifacts under local/");
mkdirSync(outputDir, { recursive: true });
const packageRoot = path.join(repo, "pkgs");
const collections = (process.env.PLTCOLLECTS ?? "").split(path.delimiter);
const env = {
  ...process.env,
  PLTCOLLECTS: [
    packageRoot,
    ...collections.filter((entry) => path.resolve(entry) !== packageRoot),
  ].join(path.delimiter),
};

function run(name, executable, args) {
  const result = spawnSync(executable, args, { cwd: repo, env, encoding: "utf8" });
  writeFileSync(path.join(outputDir, name + ".stdout.log"), result.stdout ?? "");
  writeFileSync(path.join(outputDir, name + ".stderr.log"), result.stderr ?? "");
  if (result.error) throw result.error;
  return result;
}

function compileAndRun(stem, source) {
  const program = path.join(outputDir, stem + ".rkt");
  const watFile = path.join(outputDir, stem + ".wat");
  writeFileSync(program, source);
  const compiled = run(stem + "-compile", racket, [
    path.join(repo, "webracket.rkt"), "--no-stdlib", runtimeFlags.get(lane),
    "--dest", outputDir, "--wat-file", watFile,
    "--provider-cache-dir", path.join(outputDir, "cache", "provider"),
    "--runtime-provider-cache-dir", path.join(outputDir, "cache", "runtime"),
    program,
  ]);
  assert.equal(compiled.status, 0, compiled.stderr);
  return {
    native: run(stem + "-native", racket, ["-f", program]),
    wasm: run(stem + "-node", process.execPath, [path.join(outputDir, stem + ".js")]),
    wat: readFileSync(watFile, "utf8").replace(/\s+/g, " "),
  };
}

// Force several entry initializer helpers and read the previous boxed result
// before advancing the counter in each RHS.
const chainLength = 260;
const orderedDefinitions = Array.from({ length: chainLength }, (_, i) => {
  const previous = i === 0 ? "7" : `scratch-result-${i - 1}`;
  return `(define scratch-result-${i} (advance ${i} ${previous}))`;
});
const success = compileAndRun("bindings", [
  "(define (make-two base)",
  "  (let-values ([(single-maker) (lambda (value) (+ base value))]",
  "               [(case-maker) (case-lambda [() base] [(value) (+ base value)])])",
  "    (vector single-maker case-maker)))",
  "(define (unknown-result make)",
  "  (let-values ([(callback) (make)])",
  "    (callback 1)))",
  "(define top-case (case-lambda [() 40] [(value) value]))",
  "(define pair (make-two 40))",
  "(define calls 0)",
  "(define from-call",
  "  (unknown-result (lambda ()",
  "                    (set! calls (+ calls 1))",
  "                    (lambda (x) (+ x 5)))))",
  "(displayln (list ((vector-ref pair 0) 2)",
  "                 ((vector-ref pair 1))",
  "                 ((vector-ref pair 1) 2)",
  "                 (top-case) (top-case 42)",
  "                 from-call calls))",
  "(define scratch-calls (box 0))",
  "(define (advance index value)",
  "  (unless (= (unbox scratch-calls) index)",
  "    (error 'advance \"unexpected RHS order at ~a\" index))",
  "  (set-box! scratch-calls (+ index 1))",
  "  (values (+ value 1)))",
  ...orderedDefinitions,
  "(define-values () (values))",
  `(define-values (last-result result-count) (values scratch-result-${chainLength - 1} (unbox scratch-calls)))`,
  "(displayln (list last-result result-count))",
  "",
].join("\n"));
const expected = `(42 40 42 40 42 6 1)\n(${7 + chainLength} ${chainLength})`;
assert.equal(success.native.status, 0, success.native.stderr);
assert.equal(success.native.stdout.trim(), expected);
assert.equal(success.wasm.status, 0, success.wasm.stderr);
assert.equal(success.wasm.stdout.trim(), expected + "\n#<void>");

// Match the named destinations so that library code cannot satisfy these checks.
const lambdaAllocation = /\(local\.set \$\$single-maker\.\d+ \(block \(result \(ref \$Closure[1-3]?\)\)/;
const caseAllocation = /\(local\.set \$\$case-maker\.\d+ \(block \(result \(ref \$CaseClosure\)\)/;
const closureCheck = /\(call \$expect-one-value \(local\.get \$\$(single-maker|case-maker)\.\d+\)\)/;
const callbackCheck = /\(call \$expect-one-value \(local\.get \$\$callback\.\d+\)\)/;
assert(lambdaAllocation.test(success.wat), "expected a local lambda allocation");
assert(caseAllocation.test(success.wat), "expected a local case-lambda allocation");
assert(!closureCheck.test(success.wat), "a local closure allocation retained a single-value check");
assert(callbackCheck.test(success.wat), "an indirect call lost its single-value check");

const globalStore = /\(struct\.set \$Boxed \$v \(ref\.cast \(ref \$Boxed\) \(global\.get \$\$(?<name>[^ ()]+)\)\) (?<check>\(call \$expect-one-value )?\(local\.get (?<result>\$[^ ()]+)\)/g;
const scratch = "$entry-result-scratch";
const globalStores = new Map(
  Array.from(success.wat.matchAll(globalStore), ({ groups }) => [groups.name, groups]),
);
for (const [name, checked] of [["make-two", false], ["top-case", false], ["pair", true]]) {
  assert.equal(globalStores.get(name)?.result, scratch, `${name} uses the shared result`);
  assert.equal(Boolean(globalStores.get(name).check), checked, `${name} single-value check`);
}

const entryHelpers = success.wat.match(/\(func \$entry-initialize\d+ .+?(?=\(func \$)/g) ?? [];
let helpersWithResults = 0;
const assignedResults = new Set();
for (const helper of entryHelpers) {
  const stores = [...helper.matchAll(globalStore)].map(({ groups }) => groups)
    .filter(({ name }) => /^scratch-result-\d+$/.test(name));
  if (stores.length === 0) continue;
  helpersWithResults += 1;
  assert.equal(helper.split(`(local ${scratch} (ref eq))`).length - 1, 1, "helper declares one scratch");
  assert(!helper.includes(`(local.set ${scratch} (global.get $undefined))`), "scratch needs no prefill");
  for (const { name, result, check } of stores) {
    assert.equal(result, scratch, `${name} reuses the helper's scratch`);
    assert(check, `${name} keeps its single-value check`);
    assert(!assignedResults.has(name), `${name} is stored only once`);
    assignedResults.add(name);
  }
}
assert(helpersWithResults > 1, "definitions span multiple initializer helpers");
assert.equal(assignedResults.size, chainLength, "all result definitions are boxed stores");
assert(entryHelpers.some(helper => /\(call \$expect-zero-values \(local\.get \$\$vals\.\d+\)\)/.test(helper)),
  "zero-target definition keeps its check and private result");
assert(entryHelpers.some(helper => /\(call \$expect-n-values \(local\.get \$\$vals\.\d+\) \(i32\.const 2\)\)/.test(helper)),
  "two-target definition keeps its check and private result");

function checkArityError(stem, count, source) {
  const failure = compileAndRun(stem, [
    ...source, '(error \'unexpected-continuation "executed")', "",
  ].join("\n"));
  const error = new RegExp("result arity mismatch;\\n[^\\n]+\\n +expected: 1\\n +received: " + count + "\\b");
  assert.equal(failure.native.status, 1);
  assert.match(failure.native.stderr, error);
  assert.equal(failure.wasm.status, 1);
  assert.match(failure.wasm.stdout, /exn:fail:contract:arity/);
  assert.match(failure.wasm.stdout, error);
  assert.match(failure.wasm.stderr, /WebAssembly\.Exception/);
}

for (const [count, values] of [[0, "(values)"], [2, "(values (lambda () 1) (lambda () 2))"]]) {
  checkArityError("let-values-" + count, count, [
    "(define (receive producer)",
    "  (let-values ([(value) (producer)])",
    "    (error 'unexpected-binding-body \"received ~a\" value)))",
    "(receive (lambda () " + values + "))",
  ]);
}

for (const [count, values] of [[0, "(values)"], [2, "(values (lambda () 1) (lambda () 2))"]]) {
  checkArityError("define-values-" + count, count, [
    "(define (produce thunk) (thunk))",
    "(define previous (produce (lambda () (values 1))))",
    "(define-values (value)",
    `  (produce (lambda () (if (= previous 1) ${values} 1))))`,
  ]);
}

console.log("PASS", lane, "closure allocations, entry initializer result scratch and value-count diagnostics");
