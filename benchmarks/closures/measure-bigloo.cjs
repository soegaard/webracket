// The Bigloo launcher loads the shared runtime followed by the client.
// Its date import has millisecond resolution. Timestamp each call at the
// host boundary, preserving the value the Scheme clock would have returned.
const {performance} = require('node:perf_hooks');
const {readFileSync} = require('node:fs');
const {compile, instantiate} = WebAssembly;
const modules = [], counters = [], stamps = [], counts = [];
const probe = process.env.BENCH_BIGLOO_PROBE === '1';

WebAssembly.compile = async (bytes, ...args) => {
  const size = bytes.byteLength;
  if (probe) bytes = readFileSync(modules.length ? 'client.probe.wasm' : 'runtime.probe.wasm');
  const start = performance.now();
  const result = await compile(bytes, ...args);
  modules.push({size, ms: performance.now() - start});
  return result;
};
WebAssembly.instantiate = async (module, imports, ...args) => {
  const dates = imports.__js_date;
  if (!modules.length) throw Error('Expected compiled Bigloo modules');
  if (dates?.current_milliseconds && WebAssembly.Module.imports(module).some(
      item => item.module === '__js_date' && item.name === 'current_milliseconds')) {
    const clock = dates.current_milliseconds;
    imports = {...imports, __js_date: {...dates, current_milliseconds() {
      stamps.push(performance.now());
      if (probe) counts.push(counters.reduce((sum, counter) => sum + Number(counter.value), 0));
      return clock();
    }}};
  }
  const instance = await instantiate(module, imports, ...args);
  if (probe) {
    const counter = instance.exports['bench:objects'];
    if (!counter) throw Error('Missing Bigloo allocation probe');
    counters.push(counter);
  }
  return instance;
};
process.on('exit', () => {
  console.error('BENCH ' + JSON.stringify({modules, stamps, counts}));
});
