#!/usr/bin/env node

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

const moduleInitializer = /\(global.get \$symbol:webify-linklet-proc\$\d+\) \(ref.i31 \(i32.const \d+\)\) \(global.get \$the-racket-realm\) \(ref.func \$invoke-closure\) \(global.get \$symbol:label\.\d+\) \(ref.func (\$label\.\d+)\)/g;
const roots = new Set([...success.wat.matchAll(moduleInitializer)].map(match => match[1]));
const root = success.wat.split(/(?=\(func \$)/).find(form => {
  const name = /^\(func (\$label\.\d+) /.exec(form)?.[1];
  return roots.has(name) && form.includes("(local $$ordered.") && form.includes("(local $$mark.");
});
assert(root, "the fixture contains a provider module initializer");
const ordered = /\(local (\$\$ordered\.\d+) \(ref eq\)\)/.exec(root)?.[1];
const mark = /\(local (\$\$mark\.\d+) \(ref eq\)\)/.exec(root)?.[1];
assert(ordered && mark);
const undefinedValue = "(ref.i31 (i32.const 79))";
assert(!root.includes(`(local.set ${ordered} ${undefinedValue})`), "omit the definitely assigned prefill");
assert(root.includes(`(local.set ${ordered} (call `));
assert(root.includes(`(call $expect-one-value (local.get ${ordered}))`));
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

console.log("PASS", lane, "module initializer prefills, initialization order, and recursive placeholders");
