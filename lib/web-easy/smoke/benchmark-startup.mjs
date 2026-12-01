#!/usr/bin/env node

import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import fs from 'node:fs/promises';
import http from 'node:http';
import {createRequire} from 'node:module';
import os from 'node:os';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {smokeChromiumLaunchOptions} from './playwright-launch-options.mjs';
import {findCachedPlaywrightHeadlessShell} from '../../../tools/find-playwright-headless-shell.mjs';
import {compareBaseline, summarize} from './startup-metrics.mjs';

const directory = path.dirname(fileURLToPath(import.meta.url));
const repo = path.resolve(directory, '../../..');
const [manifestPath, outputPath, baselinePath, regressionPct] = process.argv.slice(2);
const viewport = {width: 1280, height: 720};
const timeoutMs = Number(process.env.STARTUP_TIMEOUT_MS || 30000);
const report = {passed: false, samples: {cold: [], warmup: [], warm: []}};

// digest : Uint8Array | string -> string
//   Identify inputs and measurement code without retaining generated binaries.
function digest(value) {
  return createHash('sha256').update(value).digest('hex');
}

// localFile : string -> Promise<string>
//   Keep benchmark inputs and receipts inside local/.
async function localFile(filename) {
  const resolved = path.resolve(filename);
  const parent = await fs.realpath(path.dirname(resolved));
  const local = path.join(repo, 'local');
  assert.ok(parent === local || parent.startsWith(local + path.sep), 'expected a path under local/');
  const target = await fs.realpath(resolved).catch(error => {
    if (error.code === 'ENOENT') return path.join(parent, path.basename(resolved));
    throw error;
  });
  assert.ok(target.startsWith(local + path.sep), 'expected a file under local/');
  return target;
}

// observeStartup : -> void
//   Record DOM readiness followed by a frame with an opportunity to paint.
function observeStartup() {
  let observed = false;
  const observer = new MutationObserver(check);
  function check() {
    if (observed) return;
    const root = document.querySelector('#startup-sample');
    const button = document.querySelector('#startup-increment');
    const input = document.querySelector('#startup-name');
    if (!root || !button || !input ||
        document.querySelector('#startup-count')?.textContent !== '0' ||
        document.querySelector('#startup-greeting')?.textContent !== 'Alice' ||
        input.value !== 'Alice' || root.getBoundingClientRect().width <= 0) return;
    observed = true;
    observer.disconnect();
    window.__webEasyStartup = {domReadyMs: performance.now()};
    requestAnimationFrame(() => requestAnimationFrame(() => {
      window.__webEasyStartup.readyAfterPaintMs = performance.now();
    }));
  }
  observer.observe(document, {subtree: true, childList: true, attributes: true, characterData: true});
  check();
}

// measure : Page, string, string[] -> Promise<object>
//   Time one navigation, then verify both reactive controls outside that interval.
async function measure(page, url, expectedWasmFiles) {
  const errors = [];
  const onError = error => errors.push(String(error));
  const onConsole = message => { if (message.type() === 'error') errors.push(message.text()); };
  const onFailure = request => errors.push(`${request.url()}: ${request.failure()?.errorText}`);
  page.on('pageerror', onError);
  page.on('console', onConsole);
  page.on('requestfailed', onFailure);
  try {
    await page.goto(url, {waitUntil: 'domcontentloaded', timeout: timeoutMs});
    await page.waitForFunction(() => window.__webEasyStartup?.readyAfterPaintMs > 0,
      null, {timeout: timeoutMs});
    const sample = await page.evaluate(() => ({...window.__webEasyStartup,
      wasm: performance.getEntriesByType('resource').filter(entry => entry.name.endsWith('.wasm'))
        .map(entry => ({file: new URL(entry.name).pathname.split('/').at(-1),
          durationMs: entry.duration, transferBytes: entry.transferSize,
          decodedBytes: entry.decodedBodySize}))}));
    assert.deepEqual(sample.wasm.map(resource => resource.file).sort(), expectedWasmFiles,
      'every Wasm artifact must load exactly once');
    assert.equal(await page.locator('#startup-sample > legend').textContent(), 'Startup sample');
    assert.equal(await page.locator('#startup-count').textContent(), '0');
    await page.locator('#startup-increment').click();
    await page.waitForFunction(() => document.querySelector('#startup-count')?.textContent === '1',
      null, {timeout: timeoutMs});
    await page.locator('#startup-name').fill('Ada');
    await page.waitForFunction(() => document.querySelector('#startup-greeting')?.textContent === 'Ada',
      null, {timeout: timeoutMs});
    sample.actual = {legend: await page.locator('#startup-sample > legend').textContent(),
      count: await page.locator('#startup-count').textContent(),
      input: await page.locator('#startup-name').inputValue(),
      greeting: await page.locator('#startup-greeting').textContent()};
    assert.deepEqual(sample.actual, {legend: 'Startup sample', count: '1', input: 'Ada', greeting: 'Ada'});
    assert.deepEqual(errors, [], 'startup or interaction produced browser errors');
    return sample;
  } finally {
    page.off('pageerror', onError);
    page.off('console', onConsole);
    page.off('requestfailed', onFailure);
  }
}

let server;
let browser;
try {
  assert.ok(Number.isFinite(timeoutMs) && timeoutMs > 0, 'invalid startup timeout');
  const manifest = JSON.parse(await fs.readFile(await localFile(manifestPath), 'utf8'));
  assert.equal(manifest.kind, 'web-easy-startup');
  assert.ok(Number.isInteger(manifest.samples) && manifest.samples >= 3);
  assert.ok(Number.isInteger(manifest.warmupLoads) && manifest.warmupLoads >= 1);
  const html = await fs.realpath(await localFile(manifest.host));
  assert.ok(html.startsWith(path.join(repo, 'local') + path.sep));
  const root = path.dirname(html);
  const files = [path.basename(html), ...(await fs.readdir(root)).filter(name => name.endsWith('.wasm'))].sort();
  const artifacts = await Promise.all(files.map(async file => {
    const bytes = await fs.readFile(path.join(root, file));
    return {file, bytes: bytes.length, sha256: digest(bytes)};
  }));
  const wasmFiles = artifacts.filter(artifact => artifact.file.endsWith('.wasm')).map(artifact => artifact.file);
  assert.ok(wasmFiles.length > 0, 'no compiled Wasm artifacts');
  report.artifacts = artifacts;
  report.build = manifest.build;
  const launch = smokeChromiumLaunchOptions();
  if (!launch.channel && !launch.executablePath) {
    launch.executablePath = findCachedPlaywrightHeadlessShell() || undefined;
  }
  const requireLocal = createRequire(path.join(repo, '.local-tools', '_resolver.js'));
  const playwright = requireLocal('playwright');
  const method = Buffer.concat([await fs.readFile(fileURLToPath(import.meta.url)),
    await fs.readFile(path.join(directory, 'startup-metrics.mjs'))]);
  report.conditions = {schema: 1, methodSha256: digest(method), fixtureSha256: manifest.fixtureSha256,
    buildMode: manifest.build.mode, browser: null, viewport,
    samples: manifest.samples, warmupLoads: manifest.warmupLoads,
    machine: {id: digest(os.hostname()), platform: os.platform(), release: os.release(),
      arch: os.arch(), cpu: os.cpus()[0]?.model, logicalCpus: os.cpus().length, memoryBytes: os.totalmem()},
    node: process.version, playwright: requireLocal('playwright/package.json').version,
    metric: 'navigation to DOM readiness plus two animation frames; not LCP or input latency',
    cold: 'fresh browser process and temporary profile per sample; OS/server caches uncontrolled',
    warm: 'one fresh browser process/profile, explicit warmup navigations, then measured navigations',
    http: 'loopback HTTP with Last-Modified revalidation; identical URLs throughout the batch'};
  report.browserExecutable = launch.executablePath || playwright.chromium.executablePath();
  const serverErrors = [];
  server = http.createServer(async (req, res) => {
    try {
      const url = new URL(req.url, 'http://localhost');
      if (url.pathname === '/favicon.ico') { res.writeHead(204); res.end(); return; }
      const filename = path.resolve(root, '.' + decodeURIComponent(url.pathname));
      assert.ok(files.includes(path.relative(root, filename)), 'unexpected benchmark resource');
      const modified = (await fs.stat(filename)).mtime.toUTCString();
      const headers = {'Last-Modified': modified, 'Cache-Control': 'no-cache',
        'Content-Type': filename.endsWith('.wasm') ? 'application/wasm' : 'text/html; charset=utf-8'};
      if (req.headers['if-modified-since'] === modified) { res.writeHead(304, headers); res.end(); return; }
      const data = await fs.readFile(filename);
      res.writeHead(200, {...headers, 'Content-Length': data.length}); res.end(data);
    } catch (error) {
      serverErrors.push(String(error)); res.writeHead(500); res.end(String(error));
    }
  });
  await new Promise((resolve, reject) => {
    server.once('error', reject); server.listen(0, '127.0.0.1', resolve);
  });
  const url = `http://127.0.0.1:${server.address().port}/${path.basename(html)}`;

  // openPage : -> Promise<Page>
  //   Use the same browser build and viewport for every cold or warm process.
  async function openPage() {
    browser = await playwright.chromium.launch(launch);
    if (report.conditions.browser === null) report.conditions.browser = browser.version();
    assert.equal(browser.version(), report.conditions.browser, 'browser changed during benchmark');
    const page = await browser.newPage({viewport});
    page.setDefaultTimeout(timeoutMs);
    await page.addInitScript(observeStartup);
    return page;
  }
  for (let index = 0; index < manifest.samples; index++) {
    const page = await openPage();
    report.samples.cold.push(await measure(page, url, wasmFiles));
    await browser.close(); browser = undefined;
  }
  const page = await openPage();
  for (let index = 0; index < manifest.warmupLoads; index++) {
    report.samples.warmup.push(await measure(page, url, wasmFiles));
  }
  for (let index = 0; index < manifest.samples; index++) {
    report.samples.warm.push(await measure(page, url, wasmFiles));
  }
  await browser.close(); browser = undefined;
  assert.deepEqual(serverErrors, []);
  for (const artifact of artifacts) {
    assert.equal(digest(await fs.readFile(path.join(root, artifact.file))), artifact.sha256,
      'benchmark artifact changed during measurement');
  }
  report.statistics = Object.fromEntries(['cold', 'warm'].map(mode =>
    [mode, summarize(report.samples[mode].map(sample => sample.readyAfterPaintMs))]));
  report.passed = true;
  if (baselinePath) {
    assert.ok(regressionPct !== undefined && regressionPct !== '', 'specify a regression percentage');
    report.comparison = compareBaseline(report,
      JSON.parse(await fs.readFile(await localFile(baselinePath), 'utf8')), Number(regressionPct));
    report.passed = report.comparison.passed;
  }
} catch (error) {
  report.passed = false;
  report.error = error.stack || String(error);
} finally {
  if (browser) await browser.close();
  if (server?.listening) await new Promise(resolve => server.close(resolve));
  await fs.writeFile(await localFile(outputPath), JSON.stringify(report, null, 2) + '\n');
  console.log(JSON.stringify(report, null, 2));
  if (!report.passed) process.exitCode = 1;
}
