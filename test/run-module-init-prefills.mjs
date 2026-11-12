#!/usr/bin/env node

// Verify that linklet initializers remove redundant prefills and combine result
// checks with their stores while preserving evaluation order and errors. For
// example, `ordered` needs no prefill, and a closure that reads `future` before
// its assignment still raises an undefined-binding error.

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
  throw new Error("Usage: node test/run-module-init-prefills.mjs RACKET LOCAL_OUTPUT split|monolithic");
}

const outputDir = path.resolve(output);
assert(outputDir.startsWith(path.join(repo, "local") + path.sep), "write test artifacts under local/");
const env = {
  ...process.env,
  PLTCOLLECTS: [path.join(repo, "pkgs"), process.env.PLTCOLLECTS ?? ""].join(path.delimiter),
};

function run(dir, name, executable, args) {
  const result = spawnSync(executable, args, { cwd: repo, env, encoding: "utf8" });
  writeFileSync(path.join(dir, name + ".stdout.log"), result.stdout ?? "");
  writeFileSync(path.join(dir, name + ".stderr.log"), result.stderr ?? "");
  if (result.error) throw result.error;
  return result;
}

function compileAndRun(name, providerSource, consumerSource) {
  const dir = path.join(outputDir, name);
  mkdirSync(dir, { recursive: true });
  const main = path.join(dir, "main.rkt");
  const watFile = path.join(dir, "main.wat");
  writeFileSync(path.join(dir, "provider.rkt"), "#lang webracket/base\n" + providerSource);
  writeFileSync(main, '#lang webracket/base\n(require "provider.rkt")\n' + consumerSource);
  const compiled = run(dir, "compile", racket, [
    path.join(repo, "webracket.rkt"), "--node", "--webracket-module-bridge",
    "--no-stdlib", runtimeFlags.get(lane), "--dest", dir, "--wat-file", watFile,
    "--provider-cache-dir", path.join(outputDir, "cache", "provider"),
    "--runtime-provider-cache-dir", path.join(outputDir, "cache", "runtime"), main,
  ]);
  assert.equal(compiled.status, 0, compiled.stderr);
  return {
    native: run(dir, "native", racket, [main]),
    wasm: run(dir, "node", process.execPath, [path.join(dir, "main.js")]),
    wat: readFileSync(watFile, "utf8").replace(/\s+/g, " "),
  };
}

const success = compileAndRun("ordered", `(provide ordered delayed)
(define log (box '()))
(define (mark x)
  (set-box! log (cons x (unbox log)))
  x)
(define ordered
  (let-values ([(ordinary-first) (mark 1)]
               [(ordinary-second) (mark 2)])
    (list ordinary-first ordinary-second (unbox log))))
(define delayed
  (letrec-values ([(read-later) (lambda () later)]
                  [(later) (mark 3)])
    (list (read-later) (unbox log))))
`, "(displayln (list ordered delayed))\n");

assert.equal(success.native.status, 0, success.native.stderr);
assert.equal(success.wasm.status, 0, success.wasm.stderr);
assert.equal(success.native.stdout.trim(), "((1 2 (2 1)) (3 (3 2 1)))");
assert.equal(success.wasm.stdout.trim(), success.native.stdout.trim() + "\n#<void>");

function providerInitializer(wat, bindings) {
  const moduleInitializer = /\(global.get \$symbol:webify-linklet-proc\$\d+\) \(ref.i31 \(i32.const \d+\)\) \(global.get \$the-racket-realm\) \(ref.func \$invoke-closure\) \(global.get \$symbol:label\.\d+\) \(ref.func (\$label\.\d+)\)/g;
  const roots = new Set([...wat.matchAll(moduleInitializer)].map(match => match[1]));
  const root = wat.split(/(?=\(func \$)/).find(form => {
    const name = /^\(func (\$label\.\d+) /.exec(form)?.[1];
    return roots.has(name) && bindings.every(binding => form.includes(`(local $$${binding}.`));
  });
  assert(root, "the fixture contains a provider module initializer");
  return root;
}

function checkFusedBinding(root, binding) {
  const local = new RegExp(`\\(local (\\$\\$${binding}\\.\\d+) \\(ref eq\\)\\)`).exec(root)?.[1];
  assert(local, `${binding} is a local in the initializer`);
  assert(root.includes(`(local.set ${local} (call $expect-one-value (`), `${binding} stores the checked RHS`);
  assert(!root.includes(`(call $expect-one-value (local.get ${local}))`), `${binding} no longer reloads the raw RHS`);
  return local;
}

const root = providerInitializer(success.wat, ["ordered", "mark"]);
const ordered = checkFusedBinding(root, "ordered");
checkFusedBinding(root, "delayed");
const mark = /\(local (\$\$mark\.\d+) \(ref eq\)\)/.exec(root)?.[1];
assert(mark);
const undefinedValue = "(ref.i31 (i32.const 79))";
assert(!root.includes(`(local.set ${ordered} ${undefinedValue})`), "omit the definitely assigned prefill");
assert(root.includes(`(local.set ${mark} ${undefinedValue})`), "retain the prefill for a read in a sibling block");

const earlyRead = compileAndRun("early-read", `(provide observed)
(define observed
  (letrec-values ([(get-future) (lambda () future)]
                  [(early) (get-future)]
                  [(future) 17])
    early))
`, "(displayln observed)\n");

assert.equal(earlyRead.native.status, 1);
assert.match(earlyRead.native.stderr, /future: undefined;\s+cannot use before initialization/);
assert.equal(earlyRead.wasm.status, 1);
assert.match(earlyRead.wasm.stdout, /exn:fail:contract .*?contract violation\s+expected: undefined; use before initialization/);
assert.match(earlyRead.wasm.stderr, /WebAssembly\.Exception/);

for (const count of [0, 2]) {
  const failure = compileAndRun(`arity-${count}`, `(provide observed later)
(define calls (box 0))
(define (produce)
  (unless (= (unbox calls) 0) (error 'produce "RHS ran twice"))
  (set-box! calls 1)
  (displayln "RHS ran")
  ${count === 0 ? "(values)" : "(values 1 2)"})
(define observed (produce))
(define later (error 'later "ran after a failed initializer"))
`, "(displayln (list observed later))\n");

  const error = new RegExp(`result arity mismatch;\\n[^\\n]+\\n +expected: 1\\n +received: ${count}\\b`);
  assert.equal(failure.native.status, 1);
  assert.equal(failure.native.stdout.trim(), "RHS ran");
  assert.match(failure.native.stderr, error);
  assert.equal(failure.wasm.status, 1);
  assert.match(failure.wasm.stdout, /exn:fail:contract:arity/);
  assert.match(failure.wasm.stdout, error);
  assert.match(failure.wasm.stderr, /WebAssembly\.Exception/);
  checkFusedBinding(providerInitializer(failure.wat, ["observed", "produce"]), "observed");
}

console.log("PASS", lane, "module initializer store fusion, initialization order, value-count errors, and recursive placeholders");
