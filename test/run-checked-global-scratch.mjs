#!/usr/bin/env node

// Check that each generated function shares one local for checked global reads
// and that deferring private diagnostic symbols preserves the error. One fixture
// reads an initialized global and then reports the exact name of `mañána/β?`
// when its binding is still undefined.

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
  throw new Error("Usage: node test/run-checked-global-scratch.mjs RACKET LOCAL_OUTPUT split|monolithic");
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

function compile(stem, source, flags = []) {
  const program = path.join(outputDir, stem + ".rkt");
  const watFile = path.join(outputDir, stem + ".wat");
  writeFileSync(program, source);
  const result = run(stem + "-compile", racket, [
    path.join(repo, "webracket.rkt"), "--no-stdlib", runtimeFlags.get(lane), ...flags,
    "--dest", outputDir, "--wat-file", watFile,
    "--provider-cache-dir", path.join(outputDir, "cache", "provider"),
    "--runtime-provider-cache-dir", path.join(outputDir, "cache", "runtime"),
    program,
  ]);
  assert.equal(result.status, 0, result.stderr);
  return { program, wat: readFileSync(watFile, "utf8").replace(/\s+/g, " ") };
}

// Recognize reads using the checked-global scratch. Bridge startup reads
// use a separate result scratch and are covered by the bridge harness.
const checkedRead = new RegExp([
  /\(block \(result \(ref eq\)\)/.source,
  /\(local\.set (?<scratch>\$\$top-val\.\d+) \(struct\.get \$Boxed \$v \(ref\.cast \(ref \$Boxed\) \(global\.get (?<binding>\$\$[^ ()]+|\$"\$[^"\\]+")\)\)\)\)/.source,
  /\(if \(ref\.eq \(local\.get \k<scratch>\) \(global\.get \$undefined\)\)/.source,
  /\(then \(drop \(call \$raise-private-unbound-variable-reference \(i32\.const (?<offset>\d+)\) \(i32\.const (?<length>\d+)\)\)\)\)\)/.source,
  /\(local\.get \k<scratch>\)\)/.source,
].join(" "), "g");

function diagnosticTable(wat) {
  const encoded = /\(data \$bytes-data:private-undefined-binding-names "((?:\\.|[^"\\])*)"\)/.exec(wat)?.[1];
  assert(encoded, "expected one passive data segment for the private binding names");
  // Names in this fixture use printable ASCII and UTF-8 byte escapes.
  return Buffer.from(Array.from(encoded.matchAll(/\\([\da-f]{2})|([^\\])/gi),
    ([, hex, ascii]) => hex ? Number.parseInt(hex, 16) : ascii.charCodeAt(0)));
}

function checkScratchReuse(wat) {
  const names = diagnosticTable(wat);
  assert.match(wat,
    /\(return_call \$raise-unbound-variable-reference \(call \$string->symbol \(call \$i8array->string \(array\.new_data \$I8Array \$bytes-data:private-undefined-binding-names /,
    "intern the original name in the error helper before raising the same exception");
  const declarations = Array.from(wat.matchAll(/\(func (\$[^ ()]+)(?= )/g));
  const functions = [];
  for (const [index, { index: start, 1: name }] of declarations.entries()) {
    const body = wat.slice(start, declarations[index + 1]?.index);
    const reads = Array.from(body.matchAll(checkedRead), ({ groups }) => groups);
    const scratchDeclarations = Array.from(
      body.matchAll(/\(local (\$\$top-val\.\d+) \(ref eq\)\)/g),
      (match) => match[1],
    );
    assert(scratchDeclarations.every((name) => name === reads[0]?.scratch),
      name + " retained an extra checked-read declaration");
    if (reads.length === 0) continue;

    const scratch = reads[0].scratch;
    assert(reads.every((read) => read.scratch === scratch), name + " used multiple checked-read locals");
    assert.equal(body.split("(local " + scratch + " (ref eq))").length - 1, 1,
      name + " must declare its scratch exactly once");
    const operations = Array.from(body.matchAll(/\(local\.(get|set|tee) (\$[^ ()]+)/g))
      .filter((operation) => operation[2] === scratch)
      .map((operation) => operation[1]);
    assert.deepEqual(operations, reads.flatMap(() => ["set", "get", "get"]),
      name + " must assign before each read without a prologue store");
    const bindings = reads.map(({ binding, offset, length }) => {
      const quoted = binding.startsWith('$"');
      const name = quoted ? binding.slice(3, -1) : binding.slice(2);
      const eager = quoted ? `$"symbol:wr-top-level/${name}"` : `$symbol:wr-top-level/${name}`;
      assert(!wat.includes(`(global ${eager} `), `${name} must not have an eager symbol global`);
      const start = Number(offset);
      assert.equal(names.subarray(start, start + Number(length)).toString("utf8"), name,
        "the checked read selects its own binding name from the table");
      return name;
    });
    functions.push({ name, bindings });
  }
  return functions;
}

// Forward references mark both bindings for checking. Exercise multiple
// closures and enough initialization forms to use more than one entry batch.
const readCount = 140;
const reads = compile("reads", [
  "(require racket/unsafe/undefined)",
  "(define (sum-future) (+ future-alpha future-beta))",
  "(define (difference-future) (- future-alpha future-beta))",
  "(define (call-sequence proc) (+ future-alpha (proc) future-beta))",
  "(define (read-future-unsafe) future-unsafe)",
  "(define future-alpha 40)",
  "(define future-beta 2)",
  "(define future-unsafe unsafe-undefined)",
  "(define total 0)",
  ...Array(readCount).fill("(set! total (+ total future-alpha future-beta))"),
  "(displayln (list future-alpha future-beta (sum-future) (call-sequence difference-future)",
  "                 total (eq? (read-future-unsafe) unsafe-undefined)))",
  "",
].join("\n"));
const native = run("reads-native", racket, ["-f", reads.program]);
const wasm = run("reads-node", process.execPath, [path.join(outputDir, "reads.js")]);
const expected = "(40 2 42 80 " + (42 * readCount) + " #t)";
assert.equal(native.status, 0, native.stderr);
assert.equal(native.stdout.trim(), expected);
assert.equal(wasm.status, 0, wasm.stderr);
assert.equal(wasm.stdout.trim(), expected + "\n#<void>");
const functions = checkScratchReuse(reads.wat);
const readsBoth = ({ bindings }) => bindings.includes("future-alpha") && bindings.includes("future-beta");
assert(functions.filter((fn) => fn.name.startsWith("$label.") && readsBoth(fn)).length >= 2,
  "expected two separate lifted functions with checked reads of both globals");
assert(functions.filter((fn) => fn.name.startsWith("$entry-initialize") && readsBoth(fn)).length >= 2,
  "expected checked reads of both globals in separate initializer batches");
assert(functions.some(({ name, bindings }) => name.startsWith("$label.") && bindings.includes("future-unsafe")),
  "expected a checked read of the binding initialized to unsafe-undefined");

// Let the uncaught undefined-reference error reach the host. The successful
// read of ready immediately before it must not hide or misname the error.
const missing = compile("undefined", [
  "(define (read-incomplete) (+ ready mañána/β?))",
  "(define ready 40)",
  "(read-incomplete)",
  "(define mañána/β? 2)",
  '(displayln "unexpected continuation")',
  "",
].join("\n"));
assert(checkScratchReuse(missing.wat).some(({ bindings }) =>
  bindings.includes("ready") && bindings.includes("mañána/β?")));
const nativeError = run("undefined-native", racket, ["-f", missing.program]);
const wasmError = run("undefined-node", process.execPath, [path.join(outputDir, "undefined.js")]);
assert.equal(nativeError.status, 1);
assert.match(nativeError.stderr, /^mañána\/β\?: undefined;/m);
assert.equal(wasmError.status, 1);
assert.match(wasmError.stdout,
  /^#\(struct exn:fail:contract:variable mañána\/β\? #<continuation-mark-set> mañána\/β\?\)$/m);
assert.match(wasmError.stderr, /WebAssembly\.Exception/);
assert.doesNotMatch(wasmError.stdout, /unexpected continuation/);

const shared = compile("console-shared", [
  "(define (read-shared) shared-future)",
  "(define shared-future 42)",
  "(displayln (read-shared))",
  "",
].join("\n"), ["--console-bridge"]);
assert.match(shared.wat, /\(global\.set \$symbol:wr-top-level\/shared-future \(call \$string->symbol /,
  "console bridge names still intern during initialization");
assert.match(shared.wat,
  /\(call \$raise-unbound-variable-reference \(global\.get \$symbol:wr-top-level\/shared-future\)\)/,
  "the checked read still uses the console bridge's shared symbol");
const sharedResult = run("console-shared-node", process.execPath, [path.join(outputDir, "console-shared.js")]);
assert.equal(sharedResult.status, 0, sharedResult.stderr);
assert.equal(sharedResult.stdout.trim(), "42\n#<void>");

console.log("PASS", lane, "checked global scratch reuse and lazy undefined-binding diagnostics");
