#!/usr/bin/env node

// Check that startup calls can bypass module-bridge wrappers while preserving
// exports, debug probe order, and boxed results. For example, entry helpers
// store a `module-variable-make` result directly and keep its wrapper exported.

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
  throw new Error("Usage: node test/run-module-bridge-startup-bypass.mjs RACKET LOCAL_OUTPUT split|monolithic");
}

const outputDir = path.resolve(output);
assert(outputDir.startsWith(path.join(repo, "local") + path.sep), "write test artifacts under local/");
mkdirSync(outputDir, { recursive: true });
const env = {
  ...process.env,
  PLTCOLLECTS: [path.join(repo, "pkgs"), process.env.PLTCOLLECTS ?? ""].join(path.delimiter),
};

function run(name, executable, args) {
  const result = spawnSync(executable, args, { cwd: repo, env, encoding: "utf8" });
  writeFileSync(path.join(outputDir, name + ".stdout.log"), result.stdout ?? "");
  writeFileSync(path.join(outputDir, name + ".stderr.log"), result.stderr ?? "");
  if (result.error) throw result.error;
  return result;
}

const provider = path.join(outputDir, "provider.rkt");
const consumer = path.join(outputDir, "main.rkt");
const watFile = path.join(outputDir, "main.wat");
writeFileSync(provider, `#lang webracket/base
(provide counter next!)
(define counter (box 40))
(define (next!)
  (set-box! counter (+ (unbox counter) 1))
  (unbox counter))
`);
writeFileSync(consumer, `#lang webracket/base
(require "provider.rkt")
(define result (list (unbox counter) (next!) (next!) (unbox counter)
                     (regexp-match? #rx"ab" "abc")))
(displayln result)
`);

const compiled = run("compile", racket, [
  path.join(repo, "webracket.rkt"), "--node", "--webracket-module-bridge",
  "--no-stdlib", runtimeFlags.get(lane), "--dest", outputDir, "--wat-file", watFile,
  "--provider-cache-dir", path.join(outputDir, "cache", "provider"),
  "--runtime-provider-cache-dir", path.join(outputDir, "cache", "runtime"), consumer,
]);
assert.equal(compiled.status, 0, compiled.stderr);

const native = run("native", racket, [consumer]);
const wasm = run("node", process.execPath, [path.join(outputDir, "main.js")]);
assert.equal(native.status, 0, native.stderr);
assert.equal(native.stdout.trim(), "(40 41 42 42 #t)");
assert.equal(wasm.status, 0, wasm.stderr);
assert.equal(wasm.stdout.trim(), native.stdout.trim() + "\n#<void>");

// Return the immediate folded forms, ignoring parentheses inside WAT strings.
function children(form) {
  const result = [];
  let depth = 0;
  let start = 0;
  for (const match of form.matchAll(/"(?:\\.|[^"\\])*"|[()]/g)) {
    if (match[0] === "(") {
      if (depth === 1) start = match.index;
      depth += 1;
    } else if (match[0] === ")") {
      depth -= 1;
      if (depth === 1) result.push(form.slice(start, match.index + 1));
      if (depth === 0) break;
    }
  }
  return result;
}

const wat = readFileSync(watFile, "utf8").split("\n").filter(line => !line.startsWith(";;")).join(" ")
  .replace(/\s+/g, " ");
const functions = new Map();
for (const form of children(wat)) {
  const name = /^\(func (\$[^ ()]+)/.exec(form)?.[1];
  if (name) functions.set(name, form);
}
const module = new WebAssembly.Module(readFileSync(path.join(outputDir, "main.wasm")));
const exports = new Set(WebAssembly.Module.exports(module)
  .filter(({ kind }) => kind === "function").map(({ name }) => name));
const startup = [...functions.entries()]
  .filter(([name]) => /^\$entry-initialize\d+$/.test(name))
  .map(([, form]) => form);

const allocationProbe = "(call $debug-allocation-tick (i32.const 5))";
const procedure = "(global.set $debug-current-procedure (global.get $false))";
const invocation = "(call $debug-invoke-tick)";
const boxedStore = /^\(struct\.set \$Boxed \$v \(ref\.cast \(ref \$Boxed\) \(global\.get \$\$([^ ()]+)\)\) /;
const aliasRead = /^\(struct\.get \$Boxed \$v \(ref\.cast \(ref \$Boxed\) \(global\.get \$\$webify-export-value\d+\$\d+\)\)\)$/;
const seen = new Set();
let retainedNontrivialCall = false;

function readBypass(rhs) {
  const [type, allocate, name, reset, tick, operation, trailing] = children(rhs);
  assert.equal(type, "(result (ref eq))");
  assert.equal(allocate, allocationProbe, "the allocation probe runs directly before invocation setup");
  assert.doesNotMatch(rhs, /\(array\.new(?:_fixed)? \$Args\b/, "the copied operation needs only the probe");
  const label = /^\(global.set \$debug-current-procedure-name \(global.get \$symbol:(label\.\d+)\)\)$/.exec(name)?.[1];
  assert(label, "invocation keeps the original wrapper's debug label");
  assert.equal(reset, procedure);
  assert.equal(tick, invocation);
  assert.equal(trailing, undefined);
  return { label, name, operation };
}

function verifyWrapper({ label, name, operation }, primitive, scratch) {
  assert(exports.has(label), `${label} remains a Wasm function export`);
  const wrapper = functions.get(`$${label}`);
  assert(wrapper?.startsWith(`(func $${label} (export "${label}") (type $ClosureCode) `));
  assert(wrapper.includes(`${name} ${procedure} ${invocation}`));
  assert(wrapper.includes("(call $raise-arity-mismatch/proc "));
  const original = children(wrapper).at(-1);
  if (primitive) {
    assert(original.startsWith(`(return_call ${primitive} `));
    assert.equal(operation,
      original.replace("(return_call ", "(call ").replace(/\$\$top-val\.\d+/g, scratch),
      `${label} keeps the primitive operands and checked read`);
  } else {
    assert.equal(original, `(return ${operation})`, `${label} keeps the alias read`);
  }
}

for (const helper of startup) {
  for (const block of children(helper)) {
    if (!block.startsWith("(block ")) continue;
    const [assignment, store, extra] = children(block);
    const target = boxedStore.exec(store ?? "");
    if (!target) continue;
    const kind = /^webify-export-(cell|value)\d+\$\d+$/.exec(target[1])?.[1];
    const [rhs] = children(assignment ?? "");
    if (!kind && !aliasRead.test(children(rhs ?? "").at(-1) ?? "")) continue;
    assert.equal(extra, undefined, "bridge definition keeps the write followed by its boxed store");
    const storeValue = store.slice(target[0].length);
    const checkedValue = "(call $expect-one-value (local.get $entry-result-scratch)))";
    assert(assignment.startsWith("(local.set $entry-result-scratch "));
    const calledLabel = /^\(call \$(label\.\d+) /.exec(rhs)?.[1];
    if (calledLabel) {
      assert.equal(storeValue, checkedValue);
      const wrapper = functions.get(`$${calledLabel}`);
      assert.match(wrapper, /\(return_call_ref \$ProcedureInvoker /, "only the nontrivial bridge call remains");
      assert(exports.has(calledLabel));
      retainedNontrivialCall = true;
      continue;
    }
    assert(rhs.startsWith("(block (result (ref eq)) "), "bridge thunk is bypassed at startup");
    const bypass = readBypass(rhs);
    const primitive = kind === "cell" ? "$module-variable-make"
      : kind === "value" ? "$module-variable-ref"
      : undefined;
    if (kind === "value") {
      assert.match(bypass.operation,
        /\(then \(drop \(call \$raise-private-unbound-variable-reference \(i32\.const \d+\) \(i32\.const \d+\)\)\)\)/);
    }
    verifyWrapper(bypass, primitive, "$entry-result-scratch");
    assert.equal(storeValue, kind === "cell" ? "(local.get $entry-result-scratch))" : checkedValue);
    assert(!startup.some(form => form.includes(`(call $${bypass.label} `)),
      `${bypass.label} has no internal startup call`);
    seen.add(kind ?? "alias");
  }
}
assert.deepEqual(seen, new Set(["cell", "value", "alias"]), "fixture exercises cell creation, checked reads, and aliases");
assert(retainedNontrivialCall, "fixture retains a module-initializer wrapper with other work");

const linkletRoot = /\(global.get \$symbol:webify-linklet-proc\$\d+\) \(ref.i31 \(i32.const \d+\)\) \(global.get \$the-racket-realm\) \(ref.func \$invoke-closure\) \(global.get \$symbol:label\.\d+\) \(ref.func (\$label\.\d+)\)/g;
const roots = [...new Set([...wat.matchAll(linkletRoot)].map(match => match[1]))]
  .map(label => functions.get(label));
const rootPrimitives = new Set();
const readScratch = "$linklet-cell-read-scratch";
for (const root of roots) {
  let readsCell = false;
  for (const match of root.matchAll(/\(block \(local.set \$\$[^ ()]+ \(call \$expect-one-value \(block \(result \(ref eq\)\) (?:\(drop \(block \(result \(ref \$Args\)\)|\(call \$debug-allocation-tick \(i32.const 5\)\))/g)) {
    const [assignment, extra] = children(root.slice(match.index));
    const [check] = children(assignment);
    const [rhs] = children(check);
    const bypass = readBypass(rhs);
    const primitive = /^\(call (\$module-variable-(?:ref\/no-check|make)) /.exec(bypass.operation)?.[1];
    assert(primitive, "the linklet initializer bypasses a checked cell read or constructor");
    assert.equal(check, `(call $expect-one-value ${rhs})`);
    assert.equal(extra, undefined);
    verifyWrapper(bypass, primitive, readScratch);
    assert(!roots.some(form => form.includes(`(call $${bypass.label} `)),
      `${bypass.label} has no direct call from a linklet initializer`);
    if (primitive === "$module-variable-ref/no-check") {
      assert(bypass.operation.includes(`(if (ref.eq (local.get ${readScratch}) (global.get $undefined))`));
      assert.match(bypass.operation,
        /\(then \(drop \(call \$raise-private-unbound-variable-reference \(i32\.const \d+\) \(i32\.const \d+\)\)\)\)/);
      readsCell = true;
    }
    rootPrimitives.add(primitive);
  }
  if (readsCell) {
    assert.equal(children(root).filter(form => form === `(local ${readScratch} (ref eq))`).length, 1);
  }
}
assert.deepEqual(rootPrimitives, new Set(["$module-variable-ref/no-check", "$module-variable-make"]),
  "fixture exercises both linklet initializer bypasses");
console.log("PASS", lane, "module-bridge startup and linklet bypasses preserve exports, stores, checks, and probes");
