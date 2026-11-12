#!/usr/bin/env node
// Compare two verified math-editor demo builds in managed Chromium. Using
// the same tracer and Brotli server isolates differences in the served builds.
// For example, --lanes cold,profile --samples 3 runs three cold startup
// comparisons and collects separate traces for Wasm compilation attribution.

import { spawn } from "node:child_process";
import { createHash } from "node:crypto";
import { once } from "node:events";
import { mkdir, readFile, readdir, writeFile } from "node:fs/promises";
import { dirname, resolve, sep } from "node:path";
import { pathToFileURL } from "node:url";
import { parseArgs } from "node:util";

const { values: options } = parseArgs({ options: {
  baseline: { type: "string" },
  "baseline-manifest-sha256": { type: "string" },
  candidate: { type: "string" },
  out: { type: "string" },
  editor: { type: "string" },
  "playwright-module": { type: "string" },
  "playwright-managed-executable": { type: "string" },
  samples: { type: "string", default: "5" },
  lanes: { type: "string", default: "cold,warm,network,profile" },
  port: { type: "string", default: "8793" },
  "dry-run": { type: "boolean" },
  help: { type: "boolean" },
} });

if (options.help) {
  console.log(`Usage: node tools/measure-editor-bootstrap.mjs \\
  --baseline SITE --baseline-manifest-sha256 SHA256 --candidate SITE \\
  --out NEW_LOCAL_DIRECTORY --playwright-managed-executable CHROMIUM

Optional flags: --editor PATH --playwright-module PATH --samples N
  --lanes cold,warm,network,profile --port N --dry-run`);
  process.exit(0);
}

for (const required of ["baseline", "baseline-manifest-sha256", "candidate", "out",
  "playwright-managed-executable"]) {
  if (!options[required]) throw new Error(`--${required} is required`);
}

const root = resolve(import.meta.dirname, "..");
const local = resolve(root, "local");
const out = resolve(options.out);
if (!out.startsWith(`${local}${sep}`)) throw new Error("--out must be below WebRacket local/");
const editor = resolve(options.editor ?? resolve(root, "../math-editor"));
const editorSource = resolve(editor, "examples/math-editor-a1");
const editorTools = resolve(editorSource, "tools");
const playwright = resolve(options["playwright-module"] ?? resolve(root, ".local-tools/node_modules/playwright"));
const browser = resolve(options["playwright-managed-executable"]);
const samples = Number(options.samples);
const port = Number(options.port);
const lanes = options.lanes.split(",");
if (!Number.isSafeInteger(samples) || samples < 1) throw new Error("--samples must be a positive integer");
if (!Number.isSafeInteger(port) || port < 1024 || port > 65535) throw new Error("--port must be from 1024 to 65535");
if (lanes.some((lane) => !["cold", "warm", "network", "profile"].includes(lane))
    || new Set(lanes).size !== lanes.length) throw new Error("--lanes must name distinct supported lanes");

const manifestName = "direct-build-manifest.json";
const tracerSource = resolve(editorTools, "trace-g08-direct-startup-phases.mjs");
const serverSource = resolve(editorTools, "serve-g08-cacheable.mjs");
const memoryGuard = resolve(editorTools, "browser-memory-guard.mjs");
const hash = (algorithm, bytes) => createHash(algorithm).update(bytes).digest("hex");

async function readArtifact(label, path) {
  const site = resolve(path);
  const bytes = await readFile(resolve(site, manifestName));
  const manifestSha256 = hash("sha256", bytes);
  const manifest = JSON.parse(bytes);
  if (manifest.example !== "demo") throw new Error(`${label}: expected a direct demo manifest`);
  return { label, site, manifest, manifestSha256 };
}

async function stageArtifact(artifact, stageRoot) {
  const stage = resolve(stageRoot, artifact.label);
  const wasm = [];
  for (const asset of artifact.manifest.emittedAssets) {
    const source = resolve(artifact.site, asset.path);
    const target = resolve(stage, asset.path);
    if (!source.startsWith(`${artifact.site}${sep}`) || !target.startsWith(`${stage}${sep}`)) {
      throw new Error(`${artifact.label}: asset path escapes its site: ${asset.path}`);
    }
    if (asset.path.endsWith(".wat") || asset.path.endsWith(".wasm.map.sexp")) continue;
    const bytes = await readFile(source);
    if (bytes.length !== asset.bytes || hash("sha1", bytes) !== asset.sha1) {
      throw new Error(`${artifact.label}: asset differs from manifest: ${asset.path}`);
    }
    if (asset.path.endsWith(".wasm")) wasm.push({ ...asset, sha256: hash("sha256", bytes) });
    if (!options["dry-run"]) {
      await mkdir(dirname(target), { recursive: true });
      await writeFile(target, bytes, { flag: "wx" });
    }
  }
  if (wasm.length !== 3) throw new Error(`${artifact.label}: expected program, core and FFI Wasm`);
  return wasm;
}

function replaceExactly(source, before, after) {
  if (source.split(before).length !== 2) throw new Error(`Startup tracer changed near ${before}`);
  return source.replace(before, after);
}

function withInteractionTiming(source) {
  const sourceWithImports = replaceExactly(source, '"./browser-memory-guard.mjs"',
    JSON.stringify(pathToFileURL(memoryGuard).href));
  // Retain the editor's typing and preview oracle. Capture key delivery and
  // the exact committed export in the browser clock domain, without polling.
  const focus = `      await page.locator('textarea[aria-label="Expression"]').focus();`;
  const withObserver = replaceExactly(sourceWithImports, focus, `      await page.evaluate(() => {
        const output = document.querySelector("#latex-demo-output");
        const input = document.querySelector('textarea[aria-label="Expression"]');
        const timing = {};
        globalThis.__webracketFirstInput = timing;
        window.addEventListener("focus", (event) => {
          if (event.target === input) timing.focusAtMs ??= event.timeStamp;
        }, { capture: true });
        window.addEventListener("keydown", (event) => {
          if (event.target === input) {
            if (event.key === "End") timing.firstKeyAtMs ??= event.timeStamp;
            if (event.key === "+") timing.firstTypedKeyAtMs ??= event.timeStamp;
            if (event.key === "2") timing.finalTypedKeyAtMs ??= event.timeStamp;
          }
        }, { capture: true });
        const observer = new MutationObserver(() => {
          if (output.textContent === "x+1+2") {
            timing.committedExportAtMs = performance.now();
            observer.disconnect();
          }
        });
        observer.observe(output, { childList: true, characterData: true, subtree: true });
      });
${focus}`);
  return replaceExactly(withObserver, '      demoInputCheck = { before, after:', `      const interaction = await page.evaluate(() => {
        const timing = globalThis.__webracketFirstInput;
        return {
          ...timing,
          firstKeyToExportMs: timing.committedExportAtMs - timing.firstKeyAtMs,
          firstTypedKeyToExportMs: timing.committedExportAtMs - timing.firstTypedKeyAtMs,
          finalTypedKeyToExportMs: timing.committedExportAtMs - timing.finalTypedKeyAtMs,
        };
      });
      const { firstKeyToExportMs, firstTypedKeyToExportMs, finalTypedKeyToExportMs } = interaction;
      if (!(firstKeyToExportMs >= firstTypedKeyToExportMs
          && firstTypedKeyToExportMs >= finalTypedKeyToExportMs && finalTypedKeyToExportMs >= 0)) {
        throw new Error("missing first-input timing");
      }
      demoInputCheck = { interaction, before, after:`);
}

function startNode(file, args, timeoutMs) {
  const controller = new AbortController();
  const child = spawn(process.execPath, [file, ...args], { signal: controller.signal });
  const logs = { stdout: "", stderr: "" };
  let error = null;
  child.on("error", (failure) => { error = failure.message; });
  for (const stream of ["stdout", "stderr"]) {
    child[stream].setEncoding("utf8");
    child[stream].on("data", (chunk) => { logs[stream] += chunk; });
  }
  const timer = setTimeout(() => controller.abort(), timeoutMs);
  const finished = new Promise((done) => child.once("close", (code, signal) => {
    clearTimeout(timer);
    done({ ...logs, code, signal, error });
  }));
  return { child, finished, stop: () => controller.abort() };
}

function summarize(values) {
  const sorted = values.filter(Number.isFinite).sort((a, b) => a - b);
  if (sorted.length === 0) return null;
  const firstMiddle = sorted[Math.floor((sorted.length - 1) / 2)];
  const lastMiddle = sorted[Math.floor(sorted.length / 2)];
  return { count: sorted.length, minimumMs: sorted[0], medianMs: (firstMiddle + lastMiddle) / 2,
    maximumMs: sorted.at(-1) };
}

function summary(receipts) {
  const successful = receipts.filter((receipt) => receipt.passed);
  const metrics = {
    inputReady: (sample) => sample.pageTrace.readiness.inputReadyAtMs,
    geometryReady: (sample) => sample.pageTrace.readiness.geometryReadyAtMs,
    previewReady: (sample) => sample.pageTrace.readiness.previewReadyAtMs,
    programResponseBody: (sample) => sample.phases.modules[2].responseBody.durationMs,
    programCompile: (sample) => sample.phases.modules[2].compile.durationMs,
    programInstantiate: (sample) => sample.phases.modules[2].instantiate.durationMs,
    programInitialization: (sample) => sample.phases.phaseAfterProgramInstantiation.racketProgramInitializationMs,
    firstKeyToExport: (sample) => sample.demoInputCheck.interaction.firstKeyToExportMs,
    firstTypedKeyToExport: (sample) => sample.demoInputCheck.interaction.firstTypedKeyToExportMs,
    finalTypedKeyToExport: (sample) => sample.demoInputCheck.interaction.finalTypedKeyToExportMs,
  };
  return { passed: successful.length, failed: receipts.length - successful.length,
    metrics: Object.fromEntries(Object.entries(metrics).map(([name, get]) =>
      [name, summarize(successful.map((receipt) => get(receipt.sample)))])) };
}

const baseline = await readArtifact("baseline", options.baseline);
const candidate = await readArtifact("candidate", options.candidate);
if (baseline.manifestSha256 !== options["baseline-manifest-sha256"]) {
  throw new Error(`baseline manifest SHA-256 mismatch: ${baseline.manifestSha256}`);
}
if (baseline.manifest.provenance.sourceFingerprint !== candidate.manifest.provenance.sourceFingerprint) {
  throw new Error("baseline and candidate editor inputs differ");
}
if (baseline.manifest.provenance.toolchain.racketExecutableSha1
    !== candidate.manifest.provenance.toolchain.racketExecutableSha1) {
  throw new Error("baseline and candidate used different Racket executables");
}
const { verifyWebRacketArtifactManifest } = await import(pathToFileURL(
  resolve(editorTools, "verify-webracket-artifact-manifest.mjs")).href);
await verifyWebRacketArtifactManifest({ site: candidate.site, sourceRoot: editorSource });

const artifacts = [baseline, candidate];
const stageRoot = resolve(out, "served");
if (!options["dry-run"]) {
  await mkdir(dirname(out), { recursive: true });
  await mkdir(out);
}
const receipt = {
  schema: "webracket-editor-bootstrap-comparison-v1",
  node: process.version, browser, playwright, lanes, samples, port,
  artifacts: {}, runs: [],
};
for (const artifact of artifacts) {
  const { label, site, manifest, manifestSha256 } = artifact;
  receipt.artifacts[label] = {
    site, manifestSha256, sourceFingerprint: manifest.provenance.sourceFingerprint,
    compilerRevision: manifest.provenance.webracket.revision,
    compilerInputs: manifest.provenance.runtimeFingerprint,
    racketVersion: manifest.provenance.toolchain.racketVersion,
    wasm: await stageArtifact(artifact, stageRoot),
  };
}

const originalTracer = await readFile(tracerSource, "utf8");
const derivedTracer = withInteractionTiming(originalTracer);
const tracer = resolve(out, "trace-with-first-input.mjs");
receipt.toolSha256 = {
  tracer: hash("sha256", originalTracer), derivedTracer: hash("sha256", derivedTracer),
  server: hash("sha256", await readFile(serverSource)),
  memoryGuard: hash("sha256", await readFile(memoryGuard)),
};

if (options["dry-run"]) {
  console.log(JSON.stringify({ ...receipt, status: "dry-run" }, null, 2));
  process.exit(0);
}
await writeFile(tracer, derivedTracer);

const origin = `http://127.0.0.1:${port}/local/math-editor-a1`;
const server = startNode(serverSource, ["--port", String(port), "--artifact-root", stageRoot], 1_800_000);
let activeTrace = null;
let interrupted = false;
function stop() {
  interrupted = true;
  activeTrace?.stop();
  server.stop();
}
process.once("SIGINT", stop);
process.once("SIGTERM", stop);

try {
  const startup = AbortSignal.timeout(180_000);
  let ready = false;
  while (!ready) {
    const event = await Promise.race([
      once(server.child.stdout, "data", { signal: startup }).then(([chunk]) => chunk),
      server.finished.then(({ stderr }) => { throw new Error(`Brotli server stopped: ${stderr}`); }),
    ]);
    ready = event.includes("loopback server listening");
  }
  // Prime the concrete requests observed for the demo's x+1 startup. The
  // HTML includes JavaScript string expressions that are not static URLs.
  const startupAssets = ["index.html", "direct-host.css", "field-menu.css", "field-presentation.css",
    "latex-demo.css", "virtual-keyboard.css", "fonts/latin-modern-math.woff2", "vendor/mathjax/tex-chtml.js",
    "vendor/mathjax/font/chtml/woff2/mjx-ncm-zero.woff2", "vendor/mathjax/font/chtml/woff2/mjx-ncm-n.woff2"];
  receipt.brotliPreflight = startupAssets;
  for (const [label, artifact] of Object.entries(receipt.artifacts)) {
    for (const wasm of artifact.wasm) {
      const url = `${origin}/${label}/${wasm.path}`;
      const identity = await fetch(url, { method: "HEAD", headers: { "Accept-Encoding": "identity" }, signal: startup });
      const brotli = await fetch(url, { method: "HEAD", headers: { "Accept-Encoding": "br" }, signal: startup });
      if (!identity.ok || identity.headers.get("etag") !== `"sha256-${wasm.sha256}"`
          || !brotli.ok || brotli.headers.get("content-encoding") !== "br") {
        throw new Error(`${label}: unexpected loopback response for ${wasm.path}`);
      }
      wasm.brotliBytes = Number(brotli.headers.get("content-length"));
      wasm.brotliETag = brotli.headers.get("etag");
    }
    for (const asset of startupAssets) {
      const response = await fetch(`${origin}/${label}/${asset}`,
        { method: "HEAD", headers: { "Accept-Encoding": "br" }, signal: startup });
      if (!response.ok || response.headers.get("content-encoding") !== "br") {
        throw new Error(`${label}: expected Brotli response for ${asset}`);
      }
    }
  }

  for (const lane of lanes) {
    const profile = lane === "profile";
    for (let ordinal = 1; ordinal <= (profile ? 1 : samples) && !interrupted; ordinal += 1) {
      const order = ordinal % 2 === 1 ? ["baseline", "candidate"] : ["candidate", "baseline"];
      for (const label of order) {
        if (interrupted) break;
        const runOut = resolve(out, lane, `${ordinal}-${label}`);
        const args = ["--page-url", `${origin}/${label}/index.html`, "--playwright-module", playwright,
          "--playwright-managed-executable", browser, "--out", runOut, "--samples", "1",
          "--timeout-ms", "30000", "--browser-memory-limit-mib", "4096",
          "--wait-for-demo-preview", "--verify-demo-input"];
        if (lane === "warm") args.push("--cache-mode", "warm");
        if (lane === "network") args.push("--network", "20mbps-100ms");
        if (profile) args.push("--profile");
        activeTrace = startNode(tracer, args, 120_000);
        const result = await activeTrace.finished;
        activeTrace = null;
        const observation = await readdir(runOut).then(([path]) =>
          resolve(runOut, path, "observation.json"), () => null);
        const parsed = observation === null ? null : await readFile(observation, "utf8")
          .then(JSON.parse, () => null);
        const sample = parsed?.samples[0];
        const passed = result.code === 0 && sample?.passed === true
          && sample.browserMemoryGuard.peak !== null && sample.browserMemoryGuard.observationError === null;
        receipt.runs.push({ lane, ordinal, label, passed, observation, sample, ...result });
        console.log(`${lane} ${ordinal} ${label}: ${passed ? "observed" : "failed"}`);
      }
    }
  }
} catch (error) {
  receipt.failure = error.stack;
} finally {
  server.stop();
  receipt.server = await server.finished;
  receipt.summary = Object.fromEntries(lanes.filter((lane) => lane !== "profile").map((lane) => [lane,
    Object.fromEntries(artifacts.map(({ label }) => [label,
      summary(receipt.runs.filter((run) => run.lane === lane && run.label === label))]))]));
  const expectedRuns = lanes.reduce((total, lane) => total + 2 * (lane === "profile" ? 1 : samples), 0);
  const passed = !receipt.failure && receipt.runs.length === expectedRuns && receipt.runs.every((run) => run.passed);
  receipt.status = passed ? "observed" : "failed";
  await writeFile(resolve(out, "comparison.json"), `${JSON.stringify(receipt, null, 2)}\n`);
  if (receipt.failure) console.error(receipt.failure);
  if (!passed) process.exitCode = 1;
}
