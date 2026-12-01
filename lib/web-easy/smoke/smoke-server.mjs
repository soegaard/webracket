// Readiness checks shared by the shell smoke runners. These are harness
// deadlines, independent of application startup measurements.
import http from "node:http";
import net from "node:net";
import { pathToFileURL } from "node:url";
import { setTimeout as sleep } from "node:timers/promises";

// timeoutMilliseconds : string|number -> number
//   Validate the optional server deadline (120 seconds by default).
export function timeoutMilliseconds(seconds = 120) {
  const ms = Number(seconds) * 1000;
  if (!Number.isFinite(ms) || ms <= 0 || ms > 2147483647) {
    throw new Error("SMOKE_SERVER_START_TIMEOUT_SEC must be positive and finite (at most 2147483 seconds)");
  }
  return ms;
}

// checkPortAvailable : string -> Promise<void>
//   Reject an occupied port before starting a server, including a stale runner.
export async function checkPortAvailable(baseURL) {
  const url = new URL(baseURL);
  if (url.protocol !== "http:") throw new Error("Smoke server requires an http: URL");
  await new Promise((resolve, reject) => {
    const socket = net.createServer();
    socket.once("error", error => reject(new Error(`Cannot start smoke server at ${url.origin}: ${error.message}`)));
    socket.listen(Number(url.port || 80), url.hostname, () => socket.close(resolve));
  });
}

// assertServerAlive : number -> void
//   Fail if the child launched by the runner exited, even if HTTP responds.
function assertServerAlive(pid) {
  try { process.kill(pid, 0); }
  catch (error) {
    if (error.code !== "ESRCH") throw error;
    throw new Error(`Smoke server process ${pid} exited before readiness`);
  }
}

// probe : string, number, number -> Promise<boolean>
//   Bound a complete HTTP response and monitor the launched child while waiting.
function probe(url, pid, timeoutMs) {
  return new Promise((resolve, reject) => {
    let request;
    let timer;
    let monitor;
    let finished = false;
    const finish = (ready, error) => {
      if (finished) return;
      finished = true;
      clearTimeout(timer);
      clearInterval(monitor);
      request?.destroy();
      if (error) reject(error);
      else resolve(ready);
    };
    request = http.get(url, response => {
      response.on("error", () => finish(false));
      response.on("end", () => finish(response.statusCode >= 200 && response.statusCode < 300));
      response.resume();
    });
    request.on("error", () => finish(false));
    timer = setTimeout(() => finish(false), timeoutMs);
    monitor = setInterval(() => {
      try { assertServerAlive(pid); }
      catch (error) { finish(false, error); }
    }, 25);
  });
}

// waitForServer : string, number, number -> Promise<void>
//   Poll within one monotonic deadline; a slow request cannot extend the wait.
export async function waitForServer(url, pid, timeoutMs) {
  if (!Number.isInteger(pid) || pid <= 0) throw new Error("Invalid smoke server process id");
  if (!Number.isFinite(timeoutMs) || timeoutMs <= 0) throw new Error("Invalid smoke server deadline");
  const deadline = performance.now() + timeoutMs;
  while (performance.now() < deadline) {
    assertServerAlive(pid);
    const ready = await probe(url, pid, Math.min(1000, deadline - performance.now()));
    assertServerAlive(pid);
    if (ready && performance.now() < deadline) return;
    await sleep(Math.max(0, Math.min(100, deadline - performance.now())));
  }
  throw new Error(`Timed out waiting for smoke server at ${url} after ${timeoutMs / 1000} seconds`);
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  try {
    const [mode, url, seconds, pid] = process.argv.slice(2);
    const timeoutMs = timeoutMilliseconds(seconds);
    if (mode === "check-port") await checkPortAvailable(url);
    else if (mode === "wait") await waitForServer(url, Number(pid), timeoutMs);
    else throw new Error("Expected check-port or wait");
  } catch (error) {
    console.error(error.message);
    process.exitCode = 1;
  }
}
