import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import fs from 'node:fs/promises';
import path from 'node:path';
import {test} from 'node:test';
import {fileURLToPath} from 'node:url';

const directory = path.dirname(fileURLToPath(import.meta.url));
const repo = path.resolve(directory, '../../..');

test('a quickly rendered page with broken event handling cannot pass the startup benchmark', async () => {
  const temporary = await fs.mkdtemp(path.join(repo, 'local', 'startup-broken-control-'));
  try {
    // Load a real minimal Wasm module, then render the expected UI without a
    // counter handler. Readiness alone must never count as a successful sample.
    await fs.writeFile(path.join(temporary, 'empty.wasm'), Buffer.from([0, 97, 115, 109, 1, 0, 0, 0]));
    await fs.writeFile(path.join(temporary, 'broken.html'), `<!doctype html><body><script type="module">
      await WebAssembly.instantiate(await (await fetch('empty.wasm')).arrayBuffer());
      document.body.insertAdjacentHTML('beforeend', '<fieldset id="startup-sample"><legend>Startup sample</legend>' +
        '<span id="startup-count">0</span><button id="startup-increment">Increment</button>' +
        '<input id="startup-name" value="Alice"><span id="startup-greeting">Alice</span></fieldset>');
      </script></body>`);
    const manifest = path.join(temporary, 'manifest.json');
    const output = path.join(temporary, 'result.json');
    await fs.writeFile(manifest, JSON.stringify({kind: 'web-easy-startup',
      host: path.join(temporary, 'broken.html'), samples: 3, warmupLoads: 1,
      fixtureSha256: 'intentional-broken-control', build: {mode: 'runner-regression'}}));
    const result = await new Promise((resolve, reject) => {
      const child = spawn(process.execPath, [path.join(directory, 'benchmark-startup.mjs'), manifest, output],
        {env: {...process.env, STARTUP_TIMEOUT_MS: '1000'}});
      let stdout = '', stderr = '';
      child.stdout.on('data', data => { stdout += data; });
      child.stderr.on('data', data => { stderr += data; });
      child.on('error', reject);
      child.on('close', code => resolve({code, stdout, stderr}));
    });
    assert.equal(result.code, 1, result.stdout + result.stderr);
    const report = JSON.parse(await fs.readFile(output, 'utf8'));
    assert.equal(report.passed, false);
    assert.match(report.error, /waitForFunction: Timeout/);
    assert.deepEqual(report.samples.cold, []);
  } finally {
    await fs.rm(temporary, {recursive: true, force: true});
  }
});

for (const method of ['compile', 'compileStreaming']) {
test(`compressed loads, cached reloads, and ${method} phase attribution are verified in the browser`, async () => {
  const temporary = await fs.mkdtemp(path.join(repo, 'local', 'startup-delivery-browser-'));
  try {
    // A real module with a compressible custom section makes wire-size and
    // decoded-size checks distinct without involving application compilation.
    const padding = Buffer.alloc(65536, 65);
    await fs.writeFile(path.join(temporary, 'sample.wasm'), Buffer.concat([
      Buffer.from([0, 97, 115, 109, 1, 0, 0, 0, 0, 129, 128, 4, 0]), padding]));
    await fs.writeFile(path.join(temporary, 'sample.html'), `<!doctype html><body><script type="module">
      const module = await WebAssembly.${method}(${method === 'compile' ? "await (await fetch('sample.wasm')).arrayBuffer()" : "fetch('sample.wasm')"});
      const instance = await WebAssembly.instantiate(module);
      if (!(instance instanceof WebAssembly.Instance)) throw Error('native instance identity lost');
      document.body.insertAdjacentHTML('beforeend', '<fieldset id="startup-sample"><legend>Startup sample</legend>' +
        '<span id="startup-count">0</span><button id="startup-increment">Increment</button>' +
        '<input id="startup-name" value="Alice"><span id="startup-greeting">Alice</span></fieldset>');
      document.getElementById('startup-increment').onclick = () => document.getElementById('startup-count').textContent = '1';
      document.getElementById('startup-name').oninput = event => document.getElementById('startup-greeting').textContent = event.target.value;
      </script></body>`);
    const manifest = path.join(temporary, 'manifest.json');
    const output = path.join(temporary, 'result.json');
    await fs.writeFile(manifest, JSON.stringify({kind: 'web-easy-startup',
      host: path.join(temporary, 'sample.html'), samples: 3, warmupLoads: 1,
      fixtureSha256: 'compressed-browser-control', build: {mode: 'runner-regression'},
      delivery: {compression: 'br', cache: 'immutable-wasm', phaseTiming: true}}));
    const result = await new Promise((resolve, reject) => {
      const child = spawn(process.execPath, [path.join(directory, 'benchmark-startup.mjs'), manifest, output],
        {env: {...process.env, STARTUP_TIMEOUT_MS: '5000'}});
      let stdout = '', stderr = '';
      child.stdout.on('data', data => { stdout += data; });
      child.stderr.on('data', data => { stderr += data; });
      child.on('error', reject);
      child.on('close', code => resolve({code, stdout, stderr}));
    });
    assert.equal(result.code, 0, result.stdout + result.stderr);
    const report = JSON.parse(await fs.readFile(output, 'utf8'));
    assert.equal(report.passed, true);
    assert.equal(report.samples.cold.length, 3);
    assert.equal(report.samples.warm.length, 3);
    const wasm = report.artifacts.find(artifact => artifact.file === 'sample.wasm');
    assert.ok(wasm.encodedBytes < wasm.bytes / 10);
    for (const sample of [...report.samples.cold, ...report.samples.warm]) {
      assert.deepEqual(sample.wasmEvents.map(event => [event.kind, event.file]),
        [['compile', 'sample.wasm'], ['instantiate', 'sample.wasm']]);
      assert.equal(sample.wasmEvents[0].method, method);
      assert.equal(sample.actual.count, '1');
      assert.equal(sample.actual.greeting, 'Ada');
      assert.ok(sample.phases.afterInstantiationToDOMMs >= 0);
    }
    for (const sample of report.samples.warm) {
      assert.equal(sample.wasm[0].transferBytes, 0);
      assert.deepEqual(sample.httpRequests, [{file: 'sample.html', status: 304, bodyBytes: 0}]);
    }
  } finally { await fs.rm(temporary, {recursive: true, force: true}); }
});
}
