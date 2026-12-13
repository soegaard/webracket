// Run Hoot's generated Scheme module with the same five pairs of clock calls.
const path = require('node:path');
const {performance} = require('node:perf_hooks');
const [root, program, helpers] = process.argv.slice(2);
const {Scheme, repr} = require(path.join(root, 'reflect-js', 'reflect.js'));
const samples = [], modules = [], counters = [];
let start;

// snapshot : () -> object
//   Read only explicit profiler exports, including those in the support modules.
function snapshot() {
  return Object.fromEntries(counters.map(([k, v]) => [k, Number(v.value)]));
}

// tick : () -> number
//   Measure batches independently of instantiation, input setup and output.
function tick() {
  const now = performance.now();
  if (start) {
    const counts = snapshot();
    for (const key in counts) counts[key] -= start.counts[key];
    samples.push({ms: now - start.ms, counts});
    start = undefined;
  } else {
    start = {counts: snapshot(), ms: now};
  }
  return now;
}

const instantiate = WebAssembly.instantiate;
WebAssembly.instantiate = async (input, imports, options) => {
  if (input instanceof WebAssembly.Module) return instantiate(input, imports);
  const t = performance.now();
  const module = await WebAssembly.compile(input, options);
  modules.push({bytes: input.byteLength, ms: performance.now() - t});
  const instance = await instantiate(module, imports);
  for (const [k, v] of Object.entries(instance.exports)) {
    if (k.startsWith('bench:')) counters.push([k.slice(6), v]);
  }
  return {module, instance};
};

Scheme.load_main(program, {
  reflect_wasm_dir: helpers,
  user_imports: {bench: {tick}}
}).then(values => {
  if (values.length !== 1 || samples.length !== 5 || start) throw Error('Unexpected batch boundaries');
  console.log(repr(values[0]));
  console.error('BENCH ' + JSON.stringify({samples, modules}));
}).catch(e => { console.error(e); process.exitCode = 1; });
