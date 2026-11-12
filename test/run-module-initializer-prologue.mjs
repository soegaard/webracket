#!/usr/bin/env node

// Inspect generated module initializer prologues to verify that unused loads
// disappear while arity checks and caller evaluation order are preserved. In the
// synthetic fixture, both explicit arguments log their evaluation and the
// initializer loads only the argument at index 2.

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
  throw new Error("Usage: node test/run-module-initializer-prologue.mjs RACKET LOCAL_OUTPUT split|monolithic");
}
const outputDir = path.resolve(output);
const localDir = path.join(repo, "local");
assert(outputDir.startsWith(localDir + path.sep), "write test artifacts under local/");
const packageRoot = path.join(repo, "pkgs");
const collections = (process.env.PLTCOLLECTS ?? "").split(path.delimiter);
const env = {
  ...process.env,
  PLTCOLLECTS: [
    packageRoot,
    ...collections.filter((entry) => path.resolve(entry) !== packageRoot),
  ].join(path.delimiter),
};

function run(dir, name, executable, args) {
  const result = spawnSync(executable, args, { cwd: repo, env, encoding: "utf8" });
  writeFileSync(path.join(dir, name + ".stdout.log"), result.stdout ?? "");
  writeFileSync(path.join(dir, name + ".stderr.log"), result.stderr ?? "");
  if (result.error) throw result.error;
  assert.equal(result.status, 0, name + " failed: " + result.stderr);
  return result.stdout.trim();
}

function checkProgram(dir, nativeArgs, expected, flags = []) {
  const program = path.join(dir, "consumer.rkt");
  const watFile = path.join(dir, "consumer.wat");
  assert.equal(run(dir, "native", racket, [...nativeArgs, program]), expected);
  run(dir, "compile", racket, [
    path.join(repo, "webracket.rkt"), runtimeFlags.get(lane), ...flags,
    "--dest", dir,
    "--wat-file", watFile,
    "--provider-cache-dir", path.join(outputDir, "cache", "provider"),
    "--runtime-provider-cache-dir", path.join(outputDir, "cache", "runtime"),
    program,
  ]);
  assert.equal(run(dir, "node", process.execPath, [path.join(dir, "consumer.js")]),
    expected + "\n#<void>");
  return readFileSync(watFile, "utf8").replace(/\s+/g, " ");
}

// The closure constructor identifies the generated function and its encoded
// fixed arity without depending on a particular lifted label number.
function closures(wat) {
  const constructor = new RegExp([
    /\(global\.get \$symbol:(webify-linklet-proc\$\d+|second-argument)\)/.source,
    /\(ref\.i31 \(i32\.const (\d+)\)\)/.source,
    /\(global\.get \$the-racket-realm\)/.source,
    /\(ref\.func \$invoke-closure\)/.source,
    /\(global\.get \$symbol:label\.\d+\)/.source,
    /\(ref\.func (\$label\.\d+)\)/.source,
  ].join(" "), "g");
  return Array.from(wat.matchAll(constructor), ([, name, arity, label]) => {
    const start = wat.indexOf("(func " + label + " ");
    assert(start >= 0, "missing generated function " + label);
    const end = wat.indexOf("(func $", start + 1);
    const body = end < 0 ? wat.slice(start) : wat.slice(start, end);
    return { name, arity: Number(arity) / 2, body };
  });
}

function checkArity({ name, arity, body }) {
  assert(body.includes("(type $ClosureCode) (param $clos (ref $Closure)) (param $args (ref $Args))"), name);
  const guard = "(if (i32.eqz (i32.eq (array.len (local.get $args)) (i32.const "
    + arity + "))) (then (call $raise-arity-mismatch/proc (local.get $clos) "
    + "(array.len (local.get $args))) (unreachable)))";
  const position = body.indexOf(guard);
  assert(position >= 0, name + " lost its checked arity");
  return position + guard.length;
}

function argumentLoads(body) {
  const load = /\(local\.set (\$[^ )]+) \(array\.get \$Args \(local\.get \$args\) \(i32\.const (\d+)\)\)\)/g;
  return Array.from(body.matchAll(load), (match) => ({
    local: match[1],
    index: Number(match[2]),
    position: match.index,
  }));
}

function checkInitializer(initializer) {
  const { name, body, arity } = initializer;
  const guardEnd = checkArity(initializer);
  assert(!body.includes("(local $free "), name + " retained an unused closure field local");
  assert(!body.includes("(struct.get $Closure $free (local.get $clos))"), name + " still loads its unused closure field");
  for (const { local, index, position } of argumentLoads(body)) {
    assert(index < arity, name + " loaded a slot outside its checked arity");
    assert(position >= guardEnd, name + " loaded an argument before checking arity");
    assert(body.includes("(local.get " + local + ")"), name + " still loads an unused argument");
  }
}

const synthetic = path.join(outputDir, "synthetic");
mkdirSync(synthetic, { recursive: true });
// Generate the actual adapter wrapper with one effectful argument whose
// formal is unused and one whose original argument-array index must survive.
const adapter = run(synthetic, "generate", racket, ["-e", [
  '(require "pkgs/webracket-lib/compiler/webify/module-adapter.rkt")',
  "(write (first-slice->top-level-datum/imports",
  "  '(lambda (instance ignored kept) (note! 'initializer kept))",
  "  '((note! 'first-argument 100) (note! 'second-argument 42)) '()))",
].join("\n")]);
writeFileSync(path.join(synthetic, "consumer.rkt"), [
  "(define events '())",
  "(define (note! tag value) (set! events (cons (cons tag value) events)) value)",
  adapter,
  "(displayln (reverse events))",
  "",
].join("\n"));
const syntheticWat = checkProgram(synthetic, ["-f"],
  "((first-argument . 100) (second-argument . 42) (initializer . 42))", ["--no-stdlib"]);
const generated = closures(syntheticWat).filter(({ body }) => body.includes("(global.get $$note!)"));
assert.equal(generated.length, 1);
assert.equal(generated[0].arity, 3);
checkInitializer(generated[0]);
assert.deepEqual(argumentLoads(generated[0].body).map(({ index }) => index), [2]);
assert.doesNotMatch(generated[0].body, /\(local \$\$(?:instance|ignored)\./);

const modules = path.join(outputDir, "modules");
mkdirSync(modules, { recursive: true });
writeFileSync(path.join(modules, "provider.rkt"), [
  "#lang webracket/base",
  "(provide initial-value note! event-order)",
  "(define events '())",
  "(define (note! tag value) (set! events (cons tag events)) value)",
  "(define (event-order) (reverse events))",
  "(define initial-value (note! 'provider 40))",
  "",
].join("\n"));
writeFileSync(path.join(modules, "consumer.rkt"), [
  "#lang webracket/base",
  '(require "provider.rkt")',
  "(provide second-argument)",
  "(define unread (note! 'unused-binding 99))",
  "(define (second-argument ignored kept) kept)",
  "(define (make-reader offset) (lambda () (+ initial-value offset)))",
  "(define read-answer (make-reader 2))",
  "(define answer",
  "  (second-argument (note! 'first-argument 100) (note! 'second-argument (read-answer))))",
  "(writeln (list answer (procedure-arity second-argument) (event-order)))",
  "",
].join("\n"));
const moduleWat = checkProgram(modules, [], "(42 2 (provider unused-binding first-argument second-argument))");
const moduleClosures = closures(moduleWat);
const ordinary = moduleClosures.filter(({ name }) => name === "second-argument");
assert.equal(ordinary.length, 1);
assert.equal(ordinary[0].arity, 2);
checkArity(ordinary[0]);
assert(argumentLoads(ordinary[0].body).some(({ index }) => index === 1));
const initializers = moduleClosures.filter(({ name }) => name !== "second-argument");
assert(initializers.length >= 2, "expected separate provider and consumer initializer bodies");
for (const initializer of initializers) checkInitializer(initializer);
assert(initializers.some(({ arity, body }) => argumentLoads(body).length < arity));
assert(initializers.some(({ body }) => argumentLoads(body).length > 0));
console.log("PASS", lane, "module initializer loads, arity, and evaluation order");
