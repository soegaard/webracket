// Harness regressions: actual HTTP deadlines, child lifecycle, and the two
// dropdown fixtures running against a deterministic DOM/clock substitute.
import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import fs from "node:fs/promises";
import http from "node:http";
import path from "node:path";
import { fileURLToPath } from "node:url";
import vm from "node:vm";
import test from "node:test";
import { checkPortAvailable, timeoutMilliseconds, waitForServer } from "../lib/web-easy/smoke/smoke-server.mjs";

const root = fileURLToPath(new URL("../", import.meta.url));
const smoke = path.join(root, "lib/web-easy/smoke");

// server : TestContext, request-handler -> Promise<string>
//   Serve an ephemeral loopback fixture and close every connection on teardown.
async function server(t, handler) {
  const instance = http.createServer(handler);
  instance.listen(0, "127.0.0.1");
  await once(instance, "listening");
  t.after(() => { instance.closeAllConnections(); instance.close(); });
  return `http://127.0.0.1:${instance.address().port}`;
}

test("server wait retries unavailable responses and accepts a ready page", async t => {
  let requests = 0;
  const url = await server(t, (_req, res) => {
    res.writeHead(++requests < 3 ? 503 : 200);
    res.end("fixture");
  });
  await waitForServer(url, process.pid, 2000);
  assert.equal(requests, 3);
});

test("a stalled HTTP body cannot extend the overall deadline", async t => {
  const url = await server(t, (_req, res) => { res.writeHead(200); res.write("never finished"); });
  const start = performance.now();
  await assert.rejects(waitForServer(url, process.pid, 250), /Timed out/);
  assert.ok(performance.now() - start < 1500);
});

test("a successful HTTP response cannot hide a dead launched server", async t => {
  const url = await server(t, (_req, res) => res.end("unrelated server"));
  const child = spawn(process.execPath, ["-e", "process.exit(0)"]);
  await once(child, "exit");
  await assert.rejects(waitForServer(url, child.pid, 2000), /exited before readiness/);
});

test("server exit interrupts a pending HTTP request", async t => {
  const url = await server(t, () => {});
  const child = spawn(process.execPath, ["-e", "setTimeout(() => process.exit(0), 150)"]);
  t.after(() => child.kill());
  const start = performance.now();
  await assert.rejects(waitForServer(url, child.pid, 5000), /exited before readiness/);
  assert.ok(performance.now() - start < 1500);
});

test("preflight rejects an occupied port and leaves its server intact", async t => {
  const url = await server(t, (_req, res) => res.end("existing"));
  await assert.rejects(checkPortAvailable(url), /EADDRINUSE/);
  assert.equal(await (await fetch(url)).text(), "existing");
});

test("server timeout validates invalid values and supports fractional seconds", () => {
  for (const value of ["", "oops", "0", "-1", "Infinity", "2147484"]) {
    assert.throws(() => timeoutMilliseconds(value), /must be positive/);
  }
  assert.equal(timeoutMilliseconds(), 120000);
  assert.equal(timeoutMilliseconds("0.25"), 250);
});

// launchFixture : TestContext, string -> Promise<object>
//   Run the shared shell lifecycle with a controlled static-web substitute.
async function launchFixture(t, behavior) {
  const dir = await fs.mkdtemp(path.join(root, "local/smoke-server-test-"));
  t.after(() => fs.rm(dir, { recursive: true, force: true }));
  const probe = http.createServer();
  probe.listen(0, "127.0.0.1");
  await once(probe, "listening");
  const port = probe.address().port;
  await new Promise(resolve => probe.close(resolve));
  const program = behavior === "exit" ? "process.exit(7);" : `
    require('node:fs').writeFileSync(process.env.PID_FILE, String(process.pid));
    require('node:http').createServer((_req, res) => res.end('ready')).listen(Number(process.env.PORT), '127.0.0.1');`;
  await fs.writeFile(path.join(dir, "server.cjs"), program);
  await fs.writeFile(path.join(dir, "raco"), '#!/bin/sh\nexec "$TEST_NODE" "$TEST_SERVER"\n', { mode: 0o755 });
  const child = spawn("sh", ["-ec", '. "$SCRIPT_DIR/smoke-server.sh"; start_smoke_server index.html "$TEST_LOG"; echo ready'], {
    env: { ...process.env, SCRIPT_DIR: smoke, PORT: String(port), BASE_URL: `http://127.0.0.1:${port}`,
      PATH: dir + path.delimiter + process.env.PATH, TEST_NODE: process.execPath,
      TEST_SERVER: path.join(dir, "server.cjs"), TEST_LOG: path.join(dir, "server.log"),
      PID_FILE: path.join(dir, "pid"), SMOKE_SERVER_START_TIMEOUT_SEC: "2" },
  });
  let out = "", err = "";
  child.stdout.on("data", data => { out += data; });
  child.stderr.on("data", data => { err += data; });
  const [code] = await once(child, "close");
  return { code, out, err, dir };
}

test("shell lifecycle stops and reaps its server after success", async t => {
  const result = await launchFixture(t, "ready");
  assert.equal(result.code, 0, result.err);
  assert.equal(result.out.trim(), "ready");
  const pid = Number(await fs.readFile(path.join(result.dir, "pid"), "utf8"));
  assert.throws(() => process.kill(pid, 0), { code: "ESRCH" });
});

test("shell lifecycle reports server failure instead of running the browser", async t => {
  const result = await launchFixture(t, "exit");
  assert.notEqual(result.code, 0);
  assert.equal(result.out, "");
  assert.match(result.err, /exited before readiness/);
  assert.match(result.err, /Smoke server log:/);
});

// dropdown : string, object -> Promise<{status:string, elapsed:number}>
//   Execute the real fixture with delayed load/DOM events and a fake clock.
async function dropdown(filename, { loadAt, readyAt, opens = true }) {
  const html = await fs.readFile(path.join(smoke, filename), "utf8");
  const script = html.match(/<script>([\s\S]*?)<\/script>/)[1];
  const timers = new Map();
  let now = 0, nextId = 0;
  const status = { textContent: "running" };
  const schedule = (fn, delay) => { const id = ++nextId; timers.set(id, { fn, at: now + delay }); return id; };
  const item = { textContent: "", getAttribute: () => "menu-item", dispatchEvent: event => {
    item.textContent = event.key === "c" ? "Close" : "Deploy";
  } };
  let expanded = false;
  const label = { getAttribute: () => String(expanded), dispatchEvent: () => {
    expanded = opens;
    doc.activeElement = item;
  } };
  const doc = { activeElement: null, querySelector: () => now >= readyAt ? label : null };
  const frame = { contentDocument: doc, addEventListener: (_event, fn) => {
    if (Number.isFinite(loadAt)) schedule(fn, loadAt);
  } };
  const context = vm.createContext({ performance: { now: () => now }, setTimeout: schedule,
    clearTimeout: id => timers.delete(id), console: { error() {} },
    KeyboardEvent: class { constructor(_type, props) { Object.assign(this, props); } },
    document: { getElementById: id => id === "status" ? status : frame } });
  vm.runInContext(script, context);
  for (let steps = 0; steps < 2000; steps++) {
    // Let continuations in both VM and host promise queues settle.
    await new Promise(resolve => setImmediate(resolve));
    if (/^(PASS|FAIL)/.test(status.textContent)) return { status: status.textContent, elapsed: now };
    const pending = [...timers].sort((a, b) => a[1].at - b[1].at)[0];
    assert.ok(pending, "fixture stopped without reporting a result");
    timers.delete(pending[0]);
    now = pending[1].at;
    pending[1].fn();
  }
  throw new Error("fixture did not finish");
}

for (const filename of ["test-browser-dropdown-keyboard-deep.html", "test-browser-parity-dropdown-keyboard-deep.html"]) {
  test(`${filename}: delayed startup still checks keyboard behavior`, async () => {
    const result = await dropdown(filename, { loadAt: 7000, readyAt: 10000 });
    assert.match(result.status, /^PASS/);
    assert.equal(result.elapsed, 10000);
  });
  test(`${filename}: iframe timeout reports before the parent deadline`, async () => {
    const result = await dropdown(filename, { loadAt: Infinity, readyAt: Infinity });
    assert.match(result.status, /^FAIL\nTimed out loading iframe/);
    assert.equal(result.elapsed, 12000);
  });
  test(`${filename}: load and DOM readiness share one deadline`, async () => {
    const result = await dropdown(filename, { loadAt: 10000, readyAt: Infinity });
    assert.match(result.status, /^FAIL\nTimed out waiting for dropdown trigger/);
    assert.equal(result.elapsed, 12000);
  });
  test(`${filename}: interaction timeout remains bounded`, async () => {
    const result = await dropdown(filename, { loadAt: 100, readyAt: 100, opens: false });
    assert.match(result.status, /^FAIL\nTimed out waiting for ArrowDown opens/);
    assert.equal(result.elapsed, 1600);
  });
}
