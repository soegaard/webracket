import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import fs from 'node:fs/promises';
import http from 'node:http';
import path from 'node:path';
import {test} from 'node:test';
import {fileURLToPath} from 'node:url';
import {findCachedPlaywrightHeadlessShell} from '../../../tools/find-playwright-headless-shell.mjs';

const directory = path.dirname(fileURLToPath(import.meta.url));
const repo = path.resolve(directory, '../../..');

// runCase : string -> Promise<object>
//   Exercise the actual browser runner against deterministic dashboard receipts.
async function runCase(mode) {
  const temporary = await fs.mkdtemp(path.join(repo, 'local', 'contract-timing-policy-'));
  const requests = [];
  const server = http.createServer((req, res) => {
    if (req.url === '/favicon.ico') { res.writeHead(204); res.end(); return; }
    requests.push(req.url);
    const status = mode === 'functional-failure' ? 'FAIL' : 'PASS';
    res.setHeader('Content-Type', 'text/html');
    res.end(`<div id="summary">${status}\n1/1 contract tests passed</div>
      <table id="results"><tbody><tr><td>slow-example.html</td><td>${status}</td>
      <td>${status}: retained functional assertion</td><td>100000</td></tr></tbody></table>
      ${mode === 'browser-error' ? '<script>console.error("retained browser-error guard")</script>' : ''}`);
  });
  try {
    await fs.writeFile(path.join(temporary, 'baseline.tsv'), 'page\tduration_ms\nslow-example.html\t1\n');
    await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
    const env = {...process.env,
      SMOKE_NODE_MODULES: path.join(repo, '.local-tools/node_modules'),
      SMOKE_BASE_URL: `http://127.0.0.1:${server.address().port}`,
      SMOKE_TIMING_BASELINE: path.join(temporary, 'baseline.tsv'),
      SMOKE_TIMING_OUT: path.join(temporary, 'timings.tsv'),
      SMOKE_TIMEOUT_MS: '10000', SMOKE_TIMING_RETRY_ON_REGRESSION: '1',
      SMOKE_BROWSER_EXECUTABLE_PATH: process.env.SMOKE_BROWSER_EXECUTABLE_PATH || findCachedPlaywrightHeadlessShell() || ''};
    const result = await new Promise((resolve, reject) => {
      const child = spawn(process.execPath, [path.join(directory, 'check-contract-headless.mjs')], {env});
      let stdout = '', stderr = '';
      child.stdout.on('data', data => { stdout += data; });
      child.stderr.on('data', data => { stderr += data; });
      child.on('error', reject);
      child.on('close', code => resolve({code, stdout, stderr}));
    });
    return {...result, requests, timings: await fs.readFile(path.join(temporary, 'timings.tsv'), 'utf8').catch(() => '')};
  } finally {
    await new Promise(resolve => server.close(resolve));
    await fs.rm(temporary, {recursive: true, force: true});
  }
}

test('an extreme timing overrun remains visible without retrying or failing contracts', async () => {
  const result = await runCase('slow-pass');
  assert.equal(result.code, 0, result.stdout + result.stderr);
  assert.match(result.stdout, /Informational timing warnings/);
  assert.match(result.stdout, /2\/2 contract tests passed/);
  assert.match(result.timings, /slow-example.html\t100000/);
  assert.deepEqual(result.requests, ['/test-browser-contract-dashboard-core.html',
    '/test-browser-contract-dashboard-parity.html']);
});

test('functional failures remain fatal even when timings are informational', async () => {
  const result = await runCase('functional-failure');
  assert.equal(result.code, 1, result.stdout + result.stderr);
  assert.match(result.stdout, /Failed pages/);
  assert.match(result.stdout, /retained functional assertion/);
});

test('browser errors remain fatal even when dashboard text says PASS', async () => {
  const result = await runCase('browser-error');
  assert.equal(result.code, 1, result.stdout + result.stderr);
  assert.match(result.stderr, /retained browser-error guard/);
});
