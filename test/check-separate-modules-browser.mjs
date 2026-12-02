#!/usr/bin/env node

import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import http from 'node:http';
import path from 'node:path';
import {createRequire} from 'node:module';
import {fileURLToPath} from 'node:url';
import {findCachedPlaywrightHeadlessShell} from '../tools/find-playwright-headless-shell.mjs';
import {checkWebDriverPage, captureConsoleScript} from './webdriver-browser.mjs';

// Serve only the supplied regression directory and inspect actual browser output.
const html = path.resolve(process.argv[2]);
const root = path.dirname(html);
const expected = JSON.parse(process.argv[3] ??
  '["counter-init","main-init","2","200","main-edited-ok","#<void>"]');
const expectedWasmCount = Number(process.argv[4] ?? 4);
const actions = JSON.parse(process.argv[5] ?? '[]');
const engine = process.argv[6] ?? 'chromium';
const diagnostic = JSON.parse(process.argv[7] ?? '{}');
const require = createRequire(import.meta.url);
const repo = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
let playwright;
try { playwright = require('playwright'); }
catch { playwright = createRequire(path.join(repo, '.local-tools', '_resolver.js'))('playwright'); }
const failures = [];
const messages = [];
const wasmRequests = [];
const observations = [];

// performAction : Page, object -> Promise<object>
//   Exercise a mounted application and record the actual DOM assertion values.
async function performAction(page, action) {
  const {selector, expected, action: kind} = action;
  const locator = page.locator(selector);
  let actual;
  switch (kind) {
    case 'count': actual = await locator.count(); break;
    case 'text':
    case 'value':
      await page.waitForFunction(({selector, expected, kind}) => {
        const element = document.querySelector(selector);
        return element && (kind === 'text' ? element.textContent : element.value) === expected;
      }, {selector, expected, kind}, {timeout: 10000});
      actual = kind === 'text' ? await locator.textContent() : await locator.inputValue();
      break;
    case 'attribute':
      await page.waitForFunction(({selector, name, expected}) =>
        document.querySelector(selector)?.getAttribute(name) === expected,
        {selector, name: action.name, expected}, {timeout: 10000});
      actual = await locator.getAttribute(action.name);
      break;
    case 'fill': await locator.fill(expected); actual = await locator.inputValue(); break;
    case 'press': await locator.press(expected); return {...action, completed: true};
    case 'type': await locator.pressSequentially(expected); return {...action, completed: true};
    default: throw new Error('Unknown browser action: ' + kind);
  }
  assert.deepEqual(actual, expected, kind + ': ' + selector);
  return {...action, actual};
}
const server = http.createServer(async (req, res) => {
  try {
    const url = new URL(req.url, `http://${req.headers.host}`);
    const file = path.resolve(root, '.' + decodeURIComponent(url.pathname));
    if (!file.startsWith(root + path.sep)) throw new Error('outside regression directory');
    let data = await fs.readFile(file);
    if (engine !== 'chromium' && file === html) {
      data = Buffer.from(data.toString().replace(/<head[^>]*>/i, match => match + captureConsoleScript));
    }
    const mime = {'.wasm': 'application/wasm', '.css': 'text/css; charset=utf-8',
      '.js': 'text/javascript; charset=utf-8', '.mjs': 'text/javascript; charset=utf-8',
      '.json': 'application/json', '.svg': 'image/svg+xml', '.woff2': 'font/woff2'}[path.extname(file)] || 'text/html; charset=utf-8';
    res.writeHead(200, {'Content-Type': mime});
    res.end(data);
    if (engine !== 'chromium' && file.endsWith('.wasm')) wasmRequests.push({url: url.href, status: 200});
  } catch (error) {
    res.writeHead(404); res.end(String(error));
  }
});
await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
let browser;
try {
  if (engine !== 'chromium') {
    const result = await checkWebDriverPage(engine,
      `http://127.0.0.1:${server.address().port}/${path.basename(html)}`, expected, actions);
    assert.equal(wasmRequests.length, expectedWasmCount, 'all reachable artifacts must load exactly once');
    console.log(JSON.stringify({...result, wasmRequests}, null, 2));
  } else {
    browser = await playwright.chromium.launch({headless: true,
      executablePath: process.env.SMOKE_CHROME_EXECUTABLE || findCachedPlaywrightHeadlessShell() || undefined});
    const page = await browser.newPage();
    let cdp;
    if (diagnostic.startupProfile) {
      await page.addInitScript(() => { globalThis.__WEBRACKET_PROFILE_STARTUP__ = true; });
      if (diagnostic.tracePath) {
        cdp = await page.context().newCDPSession(page);
        await cdp.send('Tracing.start', {
          categories: 'devtools.timeline,v8,v8.wasm,blink.user_timing,disabled-by-default-v8.wasm',
          transferMode: 'ReturnAsStream'});
      }
    }
    let finish;
    const completed = new Promise(resolve => { finish = resolve; });
    page.on('console', msg => {
      if (msg.type() === 'error') failures.push(msg.text());
      else messages.push(msg.text());
      // displayln is buffered into the final result; js-log emits separate messages.
      if (msg.text() === expected.at(-1) || msg.type() === 'error') finish();
    });
    page.on('pageerror', error => { failures.push(String(error)); finish(); });
    page.on('requestfailed', req => failures.push(req.url() + ': ' + req.failure()?.errorText));
    page.on('response', res => {
      if (res.url().endsWith('.wasm')) wasmRequests.push({url: res.url(), status: res.status()});
    });
    await page.goto(`http://127.0.0.1:${server.address().port}/${path.basename(html)}`);
    let timeout;
    try {
      await Promise.race([completed, new Promise((_, reject) => {
        timeout = setTimeout(() => reject(new Error('Browser result timed out: ' +
          JSON.stringify({messages, failures, wasmRequests}))), 30000);
      })]);
    } finally { clearTimeout(timeout); }
    assert.deepEqual(failures, []);
    assert.deepEqual(messages, ['WebRacket browser runtime starting', ...expected]);
    for (const action of actions) observations.push(await performAction(page, action));
    assert.deepEqual(failures, [], 'no browser errors during interaction');
    assert.deepEqual(messages, ['WebRacket browser runtime starting', ...expected]);
    assert.equal(wasmRequests.length, expectedWasmCount, 'all reachable artifacts must load exactly once');
    assert.ok(wasmRequests.every(request => request.status === 200));
    let startupProfile;
    if (diagnostic.startupProfile) {
      startupProfile = await page.evaluate(() => globalThis.__webracketStartupProfile?.snapshot());
      assert.equal(startupProfile?.outcome, 'ok');
      assert.deepEqual(startupProfile.diagnostics, []);
      assert.ok(startupProfile.spans.every(span => span.status === 'ok' && span.end !== null));
      if (cdp) {
        const complete = new Promise(resolve => cdp.once('Tracing.tracingComplete', resolve));
        await cdp.send('Tracing.end');
        const {stream} = await complete;
        const chunks = [];
        try {
          while (true) {
            const part = await cdp.send('IO.read', {handle: stream});
            chunks.push(Buffer.from(part.data, part.base64Encoded ? 'base64' : 'utf8'));
            if (part.eof) break;
          }
        } finally { await cdp.send('IO.close', {handle: stream}); }
        await fs.writeFile(diagnostic.tracePath, Buffer.concat(chunks));
      }
    }
    console.log(JSON.stringify({passed: true, browser: browser.version(), messages, wasmRequests,
      actions: observations, startupProfile, trace: diagnostic.tracePath ?? undefined}, null, 2));
  }
} catch (error) {
  console.error(JSON.stringify({passed: false, messages, failures, actions: observations,
    ...error.observation, wasmRequests}, null, 2));
  throw error;
} finally {
  if (browser) await browser.close();
  await new Promise(resolve => server.close(resolve));
}
