import assert from 'node:assert/strict';
import {brotliCompressSync, brotliDecompressSync, constants} from 'node:zlib';
import fs from 'node:fs/promises';
import path from 'node:path';

// NETWORKS : object
//   Explicit experimental conditions, not estimates of particular real devices.
export const NETWORKS = {
  loopback: {latency: 0, downloadThroughput: -1, uploadThroughput: -1},
  broadband: {latency: 40, downloadThroughput: 20000000 / 8, uploadThroughput: 5000000 / 8},
  constrained: {latency: 150, downloadThroughput: 4000000 / 8, uploadThroughput: 1000000 / 8},
};

// deliveryOptions : object -> object
//   Validate a manifest; omitted options retain the original local benchmark.
export function deliveryOptions(manifest) {
  const options = {fixture: 'tiny', network: 'loopback', compression: 'identity',
    cache: 'revalidate', cpuSlowdown: 1, phaseTiming: false, startupProfile: false, trace: false, ...manifest.delivery};
  assert.ok(['tiny', 'workspace'].includes(options.fixture), 'unknown startup fixture');
  assert.ok(Object.hasOwn(NETWORKS, options.network), 'unknown startup network');
  assert.ok(['identity', 'br'].includes(options.compression), 'unknown startup compression');
  assert.ok(['revalidate', 'immutable-wasm'].includes(options.cache), 'unknown startup cache policy');
  assert.ok(Number.isFinite(options.cpuSlowdown) && options.cpuSlowdown >= 1, 'invalid CPU slowdown');
  assert.equal(typeof options.phaseTiming, 'boolean', 'invalid phase timing option');
  assert.equal(typeof options.startupProfile, 'boolean', 'invalid startup profiling option');
  assert.equal(typeof options.trace, 'boolean', 'invalid browser trace option');
  assert.ok(!options.trace || options.startupProfile, 'browser traces require startup profiling');
  return options;
}

// encodedArtifact : string, Uint8Array, string, string -> Promise<Buffer>
//   Precompress outside the measured interval and validate reusable local bytes.
export async function encodedArtifact(root, data, hash, compression) {
  if (compression === 'identity') return data;
  const directory = path.join(root, '.startup-br');
  await fs.mkdir(directory, {recursive: true});
  const cached = path.join(directory, `${hash}.q11.br`);
  let encoded;
  try { encoded = await fs.readFile(cached); }
  catch (error) {
    if (error.code !== 'ENOENT') throw error;
    encoded = brotliCompressSync(data, {params: {[constants.BROTLI_PARAM_QUALITY]: 11}});
    await fs.writeFile(cached, encoded);
  }
  assert.deepEqual(brotliDecompressSync(encoded), data, 'invalid precompressed benchmark artifact');
  return encoded;
}

// responseHeaders : object, string, string -> object
//   Cache versioned Wasm URLs indefinitely while revalidating the document.
export function responseHeaders(options, file, etag) {
  return {'ETag': etag, 'Vary': 'Accept-Encoding',
    'Cache-Control': options.cache === 'immutable-wasm' && file.endsWith('.wasm')
      ? 'public, max-age=31536000, immutable' : 'no-cache',
    'Content-Type': file.endsWith('.wasm') ? 'application/wasm' : 'text/html; charset=utf-8',
    ...(options.compression === 'br' ? {'Content-Encoding': 'br'} : {})};
}

// unionDuration : {start:number,end:number}[] -> number
//   Count overlapping intervals once, retaining the actual navigation timeline.
export function unionDuration(intervals) {
  let end = 0, total = 0;
  for (const interval of [...intervals].sort((a, b) => a.start - b.start)) {
    assert.ok(Number.isFinite(interval.start) && interval.start >= 0 &&
      Number.isFinite(interval.end) && interval.end >= interval.start, 'invalid timing interval');
    total += Math.max(0, interval.end - Math.max(end, interval.start));
    end = Math.max(end, interval.end);
  }
  return total;
}

// phaseSummary : object -> object
//   Report API waits separately from startup after the final instantiation.
export function phaseSummary(sample) {
  const events = sample.wasmEvents;
  const compile = events.filter(event => event.kind === 'compile');
  const instantiate = events.filter(event => event.kind === 'instantiate');
  assert.ok(compile.length && instantiate.length, 'missing Wasm phase observations');
  const finalInstantiation = Math.max(...instantiate.map(event => event.end));
  assert.ok(finalInstantiation <= sample.domReadyMs, 'UI preceded final Wasm instantiation');
  const network = sample.resources.map(resource => ({start: resource.startTime, end: resource.responseEnd}));
  const initialization = {start: finalInstantiation, end: sample.domReadyMs};
  return {
    resourceWaitMs: unionDuration(network),
    explicitCompileMs: unionDuration(compile),
    instantiateMs: unionDuration(instantiate),
    afterInstantiationToDOMMs: initialization.end - initialization.start,
    remainingLoaderMs: Math.max(0, sample.domReadyMs - unionDuration([...network, ...events, initialization])),
    paintOpportunityMs: sample.readyAfterPaintMs - sample.domReadyMs,
    // Resource waits can overlap other work. These columns are not additive.
    wasmResponseEndMs: Math.max(...sample.wasm.map(resource => resource.responseEnd)),
  };
}

// phaseStatistics : number[] -> object
//   Summarize phase durations, which can legitimately round down to zero.
export function phaseStatistics(values) {
  assert.ok(values.length > 0 && values.every(value => Number.isFinite(value) && value >= 0), 'invalid phase durations');
  const sorted = [...values].sort((a, b) => a - b);
  const middle = Math.floor(sorted.length / 2);
  return {medianMs: sorted.length % 2 ? sorted[middle] : (sorted[middle - 1] + sorted[middle]) / 2,
    minMs: sorted[0], maxMs: sorted.at(-1)};
}
