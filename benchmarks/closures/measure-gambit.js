// Emscripten --pre-js. Keep module compilation, instantiation and program startup
// outside the 36 measured intervals.
var Module = {};
const benchStamps = [];
Module['benchProbe'] = process.argv.includes('--bench-probe');
Module['benchMark'] = () => { benchStamps.push(performance.now()); };
Module['instantiateWasm'] = (imports, ready) => {
  const wasm = require('fs').readFileSync(__filename.replace(/\.js$/, '.wasm'));
  const start = performance.now();
  const compiled = new WebAssembly.Module(wasm);
  const elapsed = performance.now() - start;
  const instance = new WebAssembly.Instance(compiled, imports);
  ready(instance, compiled);
  if (!Module['benchProbe']) process.on('exit', () => {
    require('fs').writeSync(2, 'BENCH ' + JSON.stringify({ms: elapsed, stamps: benchStamps}) + '\n');
  });
  return instance.exports;
};
