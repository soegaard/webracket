import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import fs from 'node:fs/promises';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {test} from 'node:test';
import {brotliDecompressSync} from 'node:zlib';
import {NETWORKS, deliveryOptions, encodedArtifact, responseHeaders, unionDuration, phaseSummary, phaseStatistics} from './startup-delivery.mjs';

test('omitted delivery options retain the tiny local benchmark', () => {
  assert.deepEqual(deliveryOptions({}), {fixture: 'tiny', network: 'loopback', compression: 'identity',
    cache: 'revalidate', cpuSlowdown: 1, phaseTiming: false, startupProfile: false, trace: false});
});

test('invalid measurement conditions are rejected', () => {
  for (const delivery of [{fixture: 'missing'}, {network: 'unknown'}, {compression: 'gzip'},
    {cache: 'forever'}, {cpuSlowdown: 0}, {cpuSlowdown: Infinity}, {cpuSlowdown: NaN}, {phaseTiming: 1},
    {startupProfile: 1}, {trace: true}, {trace: 'yes'}]) {
    assert.throws(() => deliveryOptions({delivery}));
  }
});

test('network profiles express throughput in bytes and latency in milliseconds', () => {
  assert.deepEqual(NETWORKS.broadband, {latency: 40, downloadThroughput: 2500000, uploadThroughput: 625000});
  assert.deepEqual(NETWORKS.constrained, {latency: 150, downloadThroughput: 500000, uploadThroughput: 125000});
});

test('Brotli bytes round-trip, reuse their cache, and reject corruption', async () => {
  const root = fileURLToPath(new URL('../../../local/', import.meta.url));
  await fs.mkdir(root, {recursive: true});
  const dir = await fs.mkdtemp(path.join(root, 'startup-delivery-test-'));
  try {
    const data = Buffer.from('retained benchmark bytes\n'.repeat(10000));
    const hash = createHash('sha256').update(data).digest('hex');
    assert.equal(await encodedArtifact(dir, data, hash, 'identity'), data);
    const encoded = await encodedArtifact(dir, data, hash, 'br');
    assert.deepEqual(brotliDecompressSync(encoded), data);
    assert.ok(encoded.length < data.length / 10);
    const cache = path.join(dir, '.startup-br', `${hash}.q11.br`);
    const before = (await fs.stat(cache)).mtimeMs;
    assert.deepEqual(await encodedArtifact(dir, data, hash, 'br'), encoded);
    assert.equal((await fs.stat(cache)).mtimeMs, before);
    await fs.writeFile(cache, 'corrupted');
    await assert.rejects(encodedArtifact(dir, data, hash, 'br'));
  } finally { await fs.rm(dir, {recursive: true, force: true}); }
});

test('immutable caching applies to versioned Wasm while documents revalidate', () => {
  const options = deliveryOptions({delivery: {compression: 'br', cache: 'immutable-wasm'}});
  const wasm = responseHeaders(options, 'app.wasm', 'digest');
  assert.equal(wasm['Cache-Control'], 'public, max-age=31536000, immutable');
  assert.equal(wasm['Content-Encoding'], 'br');
  assert.equal(wasm['Content-Type'], 'application/wasm');
  assert.equal(wasm.Vary, 'Accept-Encoding');
  assert.equal(responseHeaders(options, 'app.html', 'digest')['Cache-Control'], 'no-cache');
  assert.equal(responseHeaders(deliveryOptions({}), 'app.wasm', 'digest')['Content-Encoding'], undefined);
});

test('overlapping requests count once instead of overstating elapsed work', () => {
  assert.equal(unionDuration([{start: 20, end: 70}, {start: 10, end: 50}, {start: 80, end: 100}]), 80);
  assert.equal(unionDuration([]), 0);
  for (const interval of [{start: -1, end: 2}, {start: 3, end: 2}, {start: 0, end: Infinity}]) {
    assert.throws(() => unionDuration([interval]), /invalid timing/);
  }
});

test('phase accounting distinguishes explicit compilation from subsequent startup', () => {
  const wasm = [{startTime: 20, responseEnd: 50}];
  const sample = {domReadyMs: 100, readyAfterPaintMs: 116,
    resources: [{startTime: 0, responseEnd: 10}, ...wasm], wasm,
    wasmEvents: [{kind: 'compile', start: 60, end: 80}, {kind: 'instantiate', start: 80, end: 85}]};
  assert.deepEqual(phaseSummary(sample), {resourceWaitMs: 40, explicitCompileMs: 20, instantiateMs: 5,
    afterInstantiationToDOMMs: 15, remainingLoaderMs: 20, paintOpportunityMs: 16, wasmResponseEndMs: 50});
  assert.throws(() => phaseSummary({...sample, wasmEvents: []}), /missing Wasm/);
  assert.throws(() => phaseSummary({...sample, domReadyMs: 70}), /UI preceded/);
});

test('phase medians handle zero durations and even sample counts', () => {
  assert.deepEqual(phaseStatistics([0, 0, 1, 3]), {medianMs: 0.5, minMs: 0, maxMs: 3});
  for (const values of [[], [-1], [NaN]]) assert.throws(() => phaseStatistics(values), /invalid phase/);
});
