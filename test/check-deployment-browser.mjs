import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {checkWebDriverPage} from './webdriver-browser.mjs';
import {startDeploymentServer} from '../tools/racket-deployment-server.mjs';
import {checkStartupProfile} from '../lib/web-easy/smoke/startup-profile-summary.mjs';

const [manifestPath, engine] = process.argv.slice(2);
const manifest = JSON.parse(await fs.readFile(manifestPath, 'utf8'));
assert.equal(manifest.delivery.fixture, 'tiny');
assert.equal(manifest.deployment.captureConsole, true);
const index = JSON.parse(await fs.readFile(path.join(manifest.deployment.directory, 'deployment.json'), 'utf8'));
const requests = [];
const server = await startDeploymentServer({...manifest.deployment,
  identityOnly: manifest.delivery.compression === 'identity'}, requests);
try {
  const actions = [
    {action: 'text', selector: '#startup-count', expected: '0'},
    {action: 'press', selector: '#startup-increment', expected: 'Enter'},
    {action: 'text', selector: '#startup-count', expected: '1'},
    {action: 'fill', selector: '#startup-name', expected: 'Ada'},
    {action: 'text', selector: '#startup-greeting', expected: 'Ada'},
  ];
  const url = new URL(server.url);
  if (manifest.delivery.startupProfile) url.searchParams.set('webracket-profile-startup', '1');
  const result = await checkWebDriverPage(engine, url.href, ['#<void>'], actions,
    {acceptInsecureCerts: Boolean(manifest.deployment.certificate)});
  if (manifest.delivery.startupProfile) {
    const html = await fs.readFile(manifest.host, 'utf8');
    const modules = JSON.parse(html.match(/const separateModuleSpecs = ([^;]+);/)[1]).map(spec => spec.id);
    checkStartupProfile(result.startupProfile, modules);
    assert.deepEqual(result.startupProfile.spans.filter(span => span.kind === 'render').map(span => span.name),
      ['view-construction', 'tree-construction', 'mount']);
  } else assert.equal(result.startupProfile, null);
  const wasmRequests = requests.filter(request => request.file.endsWith('.wasm'));
  assert.deepEqual(wasmRequests.map(request => request.file).sort(),
    index.files.filter(file => file.url.endsWith('.wasm')).map(file => file.url).sort());
  for (const request of wasmRequests) {
    assert.equal(request.status, 200);
    assert.equal(request.encoding, manifest.delivery.compression,
      `unexpected representation; Accept-Encoding: ${request.acceptEncoding}`);
    const entry = index.files.find(file => file.url === request.file);
    assert.equal(request.bodyBytes, entry[request.encoding].bytes);
  }
  server.check();
  console.log(JSON.stringify({...result, wasmRequests}, null, 2));
} finally { await server.stop(); }
