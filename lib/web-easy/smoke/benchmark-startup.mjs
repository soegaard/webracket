#!/usr/bin/env node

import assert from 'node:assert/strict';
import {createHash, X509Certificate} from 'node:crypto';
import fs from 'node:fs/promises';
import http from 'node:http';
import {createRequire} from 'node:module';
import os from 'node:os';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {smokeChromiumLaunchOptions} from './playwright-launch-options.mjs';
import {findCachedPlaywrightHeadlessShell} from '../../../tools/find-playwright-headless-shell.mjs';
import {compareBaseline, summarize} from './startup-metrics.mjs';
import {NETWORKS, deliveryOptions, encodedArtifact, responseHeaders, phaseSummary, phaseStatistics} from './startup-delivery.mjs';
import {observeStartup, checkControls} from './startup-probe.mjs';
import {startDeploymentServer} from '../../../tools/racket-deployment-server.mjs';
import {checkStartupProfile, startupProfileSummary, moduleProfileStatistics} from './startup-profile-summary.mjs';

const directory = path.dirname(fileURLToPath(import.meta.url));
const repo = path.resolve(directory, '../../..');
const [manifestPath, outputPath, baselinePath, regressionPct] = process.argv.slice(2);
const viewport = {width: 1280, height: 720};
const timeoutMs = Number(process.env.STARTUP_TIMEOUT_MS || 30000);
const report = {passed: false, samples: {cold: [], warmup: [], warm: []}};
const requests = [];
let options;
const sessions = new WeakMap();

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

// measure : Page, string, string[] -> Promise<object>
//   Time one navigation, then verify both reactive controls outside that interval.
async function measure(page, url, expectedWasmFiles, traceLabel = null) {
  const errors = [];
  const requestStart = requests.length;
  const onError = error => errors.push(String(error));
  const onConsole = message => { if (message.type() === 'error') errors.push(message.text()); };
  const onFailure = request => errors.push(`${request.url()}: ${request.failure()?.errorText}`);
  page.on('pageerror', onError);
  page.on('console', onConsole);
  page.on('requestfailed', onFailure);
  try {
    const cdp = sessions.get(page);
    if (traceLabel) await cdp.send('Tracing.start', {
      categories: 'devtools.timeline,v8,v8.wasm,blink.user_timing,disabled-by-default-v8.wasm,disabled-by-default-v8.gc',
      transferMode: 'ReturnAsStream'});
    await page.goto(url, {waitUntil: 'domcontentloaded', timeout: timeoutMs});
    await page.waitForFunction(() => window.__webEasyStartup?.readyAfterPaintMs > 0,
      null, {timeout: timeoutMs});
    const sample = await page.evaluate(() => {
      const entries = [...performance.getEntriesByType('navigation'), ...performance.getEntriesByType('resource')];
      const resources = entries.filter(entry => !entry.name.endsWith('favicon.ico')).map(entry => ({
        file: new URL(entry.name).pathname.split('/').at(-1), startTime: entry.startTime,
        requestStart: entry.requestStart, responseStart: entry.responseStart, responseEnd: entry.responseEnd,
        durationMs: entry.duration, transferBytes: entry.transferSize,
        encodedBytes: entry.encodedBodySize, decodedBytes: entry.decodedBodySize}));
      return {...window.__webEasyStartup, startupProfile: window.__webracketStartupProfile?.snapshot() ?? null,
        resources, wasm: resources.filter(entry => entry.file.endsWith('.wasm'))};
    });
    assert.deepEqual(sample.wasm.map(resource => resource.file).sort(), expectedWasmFiles,
      'every Wasm artifact must load exactly once');
    for (const resource of sample.resources) {
      const artifact = report.artifacts.find(artifact => artifact.file === resource.file);
      assert.ok(artifact, 'unexpected startup resource');
      assert.equal(resource.decodedBytes, artifact.bytes, 'decoded resource size differs from build');
      assert.equal(resource.encodedBytes, artifact.encodedBytes, 'browser did not receive expected content encoding');
    }
    if (options.phaseTiming) {
      for (const kind of ['compile', 'instantiate']) assert.deepEqual(
        sample.wasmEvents.filter(event => event.kind === kind).map(event => event.file).sort(),
        expectedWasmFiles, 'all native Wasm operations must be attributed');
      sample.phases = phaseSummary(sample);
    }
    if (options.startupProfile) {
      checkStartupProfile(sample.startupProfile, report.profileModules);
      sample.startupPhases = startupProfileSummary(sample);
    } else assert.equal(sample.startupProfile, null, 'profiling must be disabled by default');
    if (traceLabel) {
      const completed = new Promise(resolve => cdp.once('Tracing.tracingComplete', resolve));
      await cdp.send('Tracing.end');
      const {stream} = await completed;
      const chunks = [];
      try {
        while (true) {
          const part = await cdp.send('IO.read', {handle: stream});
          chunks.push(Buffer.from(part.data, part.base64Encoded ? 'base64' : 'utf8'));
          if (part.eof) break;
        }
      } finally { await cdp.send('IO.close', {handle: stream}); }
      const file = path.join(path.dirname(outputPath), `startup-trace-${traceLabel}.json`);
      await fs.writeFile(file, Buffer.concat(chunks));
      sample.trace = file;
    }
    sample.actual = await checkControls(page, options.fixture, timeoutMs);
    sample.httpRequests = requests.slice(requestStart);
    assert.deepEqual(errors, [], 'startup or interaction produced browser errors');
    return sample;
  } finally {
    page.off('pageerror', onError);
    page.off('console', onConsole);
    page.off('requestfailed', onFailure);
  }
}

let server;
let racketServer;
let browser;
let profileDirectory;

// closeBrowser : -> Promise<void>
//   Close the persistent context before deleting only its temporary profile.
async function closeBrowser() {
  if (browser) { await browser.close(); browser = undefined; }
  if (profileDirectory) {
    await fs.rm(profileDirectory, {recursive: true, force: true});
    profileDirectory = undefined;
  }
}

try {
  assert.ok(Number.isFinite(timeoutMs) && timeoutMs > 0, 'invalid startup timeout');
  const manifest = JSON.parse(await fs.readFile(await localFile(manifestPath), 'utf8'));
  assert.equal(manifest.kind, 'web-easy-startup');
  options = deliveryOptions(manifest);
  assert.ok(Number.isInteger(manifest.samples) && manifest.samples >= 3);
  assert.ok(Number.isInteger(manifest.warmupLoads) && manifest.warmupLoads >= 1);
  const html = await fs.realpath(await localFile(manifest.host));
  assert.ok(html.startsWith(path.join(repo, 'local') + path.sep));
  const root = path.dirname(html);
  const source = await fs.readFile(html, 'utf8');
  const specs = source.match(/const separateModuleSpecs = ([^;]+);/);
  report.profileModules = specs ? JSON.parse(specs[1]).map(spec => spec.id) : [];
  const deployment = manifest.deployment && JSON.parse(await fs.readFile(
    path.join(manifest.deployment.directory, 'deployment.json'), 'utf8'));
  const files = deployment ? deployment.files.map(file => file.url).sort()
    : [path.basename(html), ...(await fs.readdir(root)).filter(name => name.endsWith('.wasm'))].sort();
  const encoded = new Map();
  const artifacts = await Promise.all(files.map(async file => {
    const bytes = await fs.readFile(path.join(root, file));
    const sha256 = digest(bytes);
    const deployed = deployment?.files.find(entry => entry.url === file);
    const variant = deployed?.[options.compression];
    const body = variant ? await fs.readFile(path.join(manifest.deployment.directory, variant.object))
      : await encodedArtifact(root, bytes, sha256, options.compression);
    if (variant) {
      assert.equal(digest(body), variant.sha256);
      assert.equal(sha256, deployed.identity.sha256);
    }
    encoded.set(file, body);
    return {file, bytes: bytes.length, encodedBytes: body.length, sha256};
  }));
  const buildKey = digest(JSON.stringify(artifacts.map(({file, sha256}) => [file, sha256])));
  const urlPrefix = !deployment && options.cache === 'immutable-wasm' ? `/${buildKey}/` : '/';
  const wasmFiles = artifacts.filter(artifact => artifact.file.endsWith('.wasm')).map(artifact => artifact.file);
  assert.ok(wasmFiles.length > 0, 'no compiled Wasm artifacts');
  report.artifacts = artifacts;
  report.build = manifest.build;
  report.preparation = manifest.preparation;
  const launch = smokeChromiumLaunchOptions();
  if (!launch.channel && !launch.executablePath) {
    launch.executablePath = findCachedPlaywrightHeadlessShell() || undefined;
  }
  if (manifest.deployment?.certificate) {
    // Trust only this test certificate's public key, including speculative
    // connections that precede Playwright's per-context certificate override.
    const certificate = new X509Certificate(await fs.readFile(manifest.deployment.certificate));
    const spki = certificate.publicKey.export({format: 'der', type: 'spki'});
    const pin = createHash('sha256').update(spki).digest('base64');
    launch.args = [...(launch.args || []), `--ignore-certificate-errors-spki-list=${pin}`];
  }
  const requireLocal = createRequire(path.join(repo, '.local-tools', '_resolver.js'));
  const playwright = requireLocal('playwright');
  const method = Buffer.concat([await fs.readFile(fileURLToPath(import.meta.url)),
    ...await Promise.all(['startup-metrics.mjs', 'startup-delivery.mjs', 'startup-probe.mjs', 'startup-profile-summary.mjs']
      .map(file => fs.readFile(path.join(directory, file)))),
    await fs.readFile(path.join(repo, 'tools/racket-deployment-server.mjs')),
    ...(deployment ? await Promise.all(['serve.rkt', 'common.rkt'].map(file =>
      fs.readFile(path.join(repo, 'pkgs/webracket-lib/deployment', file)))) : [])]);
  report.conditions = {schema: 4, delivery: options, network: NETWORKS[options.network], methodSha256: digest(method), fixtureSha256: manifest.fixtureSha256,
    buildMode: manifest.build.mode, browser: null, viewport,
    samples: manifest.samples, warmupLoads: manifest.warmupLoads,
    machine: {id: digest(os.hostname()), platform: os.platform(), release: os.release(),
      arch: os.arch(), cpu: os.cpus()[0]?.model, logicalCpus: os.cpus().length, memoryBytes: os.totalmem()},
    node: process.version, playwright: requireLocal('playwright/package.json').version,
    metric: 'navigation to DOM readiness plus two animation frames; not LCP or input latency',
    cold: 'fresh browser process and on-disk temporary persistent context per sample; OS/server caches uncontrolled',
    warm: 'one persistent browser context/profile, explicit warmups, then measured navigations; cache hits observed, not assumed',
    http: deployment ? 'Racket web-server; verified deployment; immutable only for content-addressed Wasm; stable HTML revalidation'
      : 'Node loopback HTTP; precompressed bodies; explicit emulated network; stable URLs per build',
    transport: manifest.deployment?.certificate ? 'HTTPS with a temporary test certificate accepted by the harness' : 'HTTP',
    phaseMethod: options.phaseTiming ? 'native compile/instantiate Promise waits; final instantiation to UI includes bridge setup, application initialization, DOM creation, and possible lazy compilation' : 'disabled',
    startupProfileMethod: options.startupProfile ? 'synchronous loader/fixture spans with inclusive and self wall time; observer overhead separate; may include lazy native compilation' : 'disabled',
    cpu: 'CDP slowdown is an experimental desktop condition, not a calibrated mobile device'};
  report.browserExecutable = launch.executablePath || playwright.chromium.executablePath();
  const serverErrors = [];
  if (deployment) {
    racketServer = await startDeploymentServer({...manifest.deployment,
      identityOnly: options.compression === 'identity'}, requests);
  } else {
    server = http.createServer(async (req, res) => {
      try {
        const url = new URL(req.url, 'http://localhost');
        if (url.pathname === '/favicon.ico') { res.writeHead(204); res.end(); return; }
        assert.ok(url.pathname.startsWith(urlPrefix), 'unexpected benchmark URL prefix');
        const file = decodeURIComponent(url.pathname.slice(urlPrefix.length));
        assert.ok(files.includes(file), 'unexpected benchmark resource');
        if (options.compression === 'br') assert.ok(/(?:^|[, ])br(?:[,; ]|$)/.test(req.headers['accept-encoding'] || ''),
          'browser does not accept Brotli');
        const artifact = artifacts.find(artifact => artifact.file === file);
        const etag = `"${artifact.sha256}-${options.compression}"`;
        const headers = responseHeaders(options, file, etag);
        if (req.headers['if-none-match'] === etag) {
          requests.push({file, status: 304, bodyBytes: 0});
          res.writeHead(304, headers); res.end(); return;
        }
        const data = encoded.get(file);
        requests.push({file, status: 200, bodyBytes: data.length});
        res.writeHead(200, {...headers, 'Content-Length': data.length}); res.end(data);
      } catch (error) {
        serverErrors.push(String(error)); res.writeHead(500); res.end(String(error));
      }
    });
    await new Promise((resolve, reject) => {
      server.once('error', reject); server.listen(0, '127.0.0.1', resolve);
    });
  }
  const target = new URL(racketServer?.url || `http://127.0.0.1:${server.address().port}${urlPrefix}${path.basename(html)}`);
  if (options.startupProfile) target.searchParams.set('webracket-profile-startup', '1');
  const url = target.href;

  // openPage : -> Promise<Page>
  //   Use the same browser build and viewport for every cold or warm process.
  async function openPage() {
    profileDirectory = await fs.mkdtemp(path.join(path.dirname(outputPath), 'startup-profile-'));
    browser = await playwright.chromium.launchPersistentContext(profileDirectory, {...launch, viewport,
      ignoreHTTPSErrors: Boolean(manifest.deployment?.certificate)});
    const page = browser.pages()[0] || await browser.newPage();
    page.setDefaultTimeout(timeoutMs);
    const cdp = await page.context().newCDPSession(page);
    sessions.set(page, cdp);
    const {product} = await cdp.send('Browser.getVersion');
    if (report.conditions.browser === null) report.conditions.browser = product;
    assert.equal(product, report.conditions.browser, 'browser changed during benchmark');
    await cdp.send('Network.enable');
    await cdp.send('Network.emulateNetworkConditionsByRule', {offline: false,
      matchedNetworkConditions: [{urlPattern: '', ...NETWORKS[options.network]}]});
    await cdp.send('Emulation.setCPUThrottlingRate', {rate: options.cpuSlowdown});
    await page.addInitScript(observeStartup, options);
    return page;
  }
  for (let index = 0; index < manifest.samples; index++) {
    const page = await openPage();
    const sample = await measure(page, url, wasmFiles, options.trace && index === 0 ? 'cold' : null);
    assert.equal(sample.httpRequests.filter(request => request.status === 200).length, artifacts.length,
      'fresh browser must request every artifact');
    report.samples.cold.push(sample);
    await closeBrowser();
  }
  const page = await openPage();
  for (let index = 0; index < manifest.warmupLoads; index++) {
    report.samples.warmup.push(await measure(page, url, wasmFiles));
  }
  for (let index = 0; index < manifest.samples; index++) {
    const sample = await measure(page, url, wasmFiles, options.trace && index === 0 ? 'warm' : null);
    // Cache directives permit storage; eviction and size limits can still cause
    // a valid warm load to fetch bytes. Preserve that observation in the result.
    sample.cache = {wasmFromCache: sample.wasm.filter(resource => resource.transferBytes === 0).map(resource => resource.file),
      wasmBodyBytes: sample.httpRequests.filter(request => request.file.endsWith('.wasm'))
        .reduce((sum, request) => sum + request.bodyBytes, 0)};
    report.samples.warm.push(sample);
  }
  await closeBrowser();
  racketServer?.check();
  assert.deepEqual(serverErrors, []);
  for (const artifact of artifacts) {
    assert.equal(digest(await fs.readFile(path.join(root, artifact.file))), artifact.sha256,
      'benchmark artifact changed during measurement');
  }
  report.statistics = Object.fromEntries(['cold', 'warm'].map(mode =>
    [mode, summarize(report.samples[mode].map(sample => sample.readyAfterPaintMs))]));
  if (options.phaseTiming) report.phaseStatistics = Object.fromEntries(['cold', 'warm'].map(mode =>
    [mode, Object.fromEntries(Object.keys(report.samples[mode][0].phases).map(key =>
      [key, phaseStatistics(report.samples[mode].map(sample => sample.phases[key]))]))]));
  if (options.startupProfile) {
    report.startupPhaseStatistics = Object.fromEntries(['cold', 'warm'].map(mode =>
      [mode, Object.fromEntries(Object.keys(report.samples[mode][0].startupPhases).map(key =>
        [key, phaseStatistics(report.samples[mode].map(sample => sample.startupPhases[key]))]))]));
    report.moduleStatistics = Object.fromEntries(['cold', 'warm'].map(mode =>
      [mode, moduleProfileStatistics(report.samples[mode])]));
  }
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
  await closeBrowser();
  if (server?.listening) await new Promise(resolve => server.close(resolve));
  await racketServer?.stop();
  await fs.writeFile(await localFile(outputPath), JSON.stringify(report, null, 2) + '\n');
  console.log(JSON.stringify(report, null, 2));
  if (!report.passed) process.exitCode = 1;
}
