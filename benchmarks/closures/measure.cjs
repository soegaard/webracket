// Preload in a fresh Node process. Keep the emitted JS and timed Wasm intact.
const {performance} = require('node:perf_hooks');
const {compile, instantiate} = WebAssembly;
const compileMs = [], samples = [], counters = [];
let start;

// snapshot : () -> object
//   Read only the counters added to the separate profiling build.
function snapshot() {
  return Object.fromEntries(counters.map(([name, global]) => [name, Number(global.value)]));
}

// clock : () -> number
//   Pair the clock imports around each batch, excluding reporting and setup.
function clock() {
  const now = performance.now();
  if (start) {
    const counts = snapshot();
    for (const key of Object.keys(counts)) counts[key] -= start.counts[key];
    samples.push({ms: now - start.ms, counts});
    start = undefined;
  } else {
    start = {counts: snapshot(), ms: performance.now()};
  }
  return now;
}

WebAssembly.compile = async (...args) => {
  if (process.env.BENCH_PROBE) {
    const modules = process.env.BENCH_PROVIDER ? ['runtime', 'provider', 'program'] : ['runtime', 'program'];
    const name = modules[compileMs.length];
    args[0] = require("node:fs").readFileSync(name + ".probe.wasm");
  }
  const before = performance.now();
  const module = await compile(...args);
  compileMs.push(performance.now() - before);
  return module;
};

WebAssembly.instantiate = async (module, imports) => {
  if (imports.primitives?.current_inexact_milliseconds) {
    imports.primitives.current_inexact_milliseconds = clock;
  }
  const instance = await instantiate(module, imports);
  for (const [name, value] of Object.entries(instance.exports)) {
    if (name.startsWith('bench:')) counters.push([name.slice(6), value]);
  }
  return instance;
};

// A 36-batch allocation report can exceed the pipe capacity. Keep the
// event loop alive until Node finishes writing the entire JSON record.
process.once('beforeExit', () => {
  console.error('BENCH ' + JSON.stringify({compileMs, samples}));
});
