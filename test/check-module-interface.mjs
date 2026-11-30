import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import {test} from 'node:test';

const directory = process.argv[2];
const source = fs.readFileSync(new URL('../pkgs/webracket-lib/compiler/runtime-js/module-interface.js', import.meta.url), 'utf8');
const check = new Function(source + '\nreturn checkModuleInterface;')();
const numeric = fs.readFileSync(path.join(directory, 'numeric.wasm'));
const gc = fs.readFileSync(path.join(directory, 'gc.wasm'));
const marker = 'webracket:module-abi:1:test';
const header = [0, 97, 115, 109, 1, 0, 0, 0];

// leb : number -> number[]
//   Encode lengths for independent byte-level boundary fixtures.
function leb(n) {
  const result = [];
  do { const part = n % 128; n = Math.floor(n / 128); result.push(part | (n ? 128 : 0)); } while (n);
  return result;
}
const name = text => { const bytes = [...new TextEncoder().encode(text)]; return [...leb(bytes.length), ...bytes]; };
const section = (id, bytes) => [id, ...leb(bytes.length), ...bytes];
const exportSection = (text, kind = 3) => section(7, [1, ...name(text), kind, 0]);
const binary = (...sections) => new Uint8Array([...header, ...sections.flat()]);

for (const [label, bytes] of [['numeric', numeric], ['GC', gc]]) {
  test(label + ' module validates, checks and instantiates when reflection throws', async () => {
    const module = await WebAssembly.compile(bytes);
    const original = WebAssembly.Module.exports;
    WebAssembly.Module.exports = () => { throw new TypeError('reflection unavailable'); };
    try { check(bytes, 'test', label); await WebAssembly.instantiate(module); }
    finally { WebAssembly.Module.exports = original; }
  });
}
for (const [label, view] of [
  ['ArrayBuffer', new Uint8Array(gc).buffer],
  ['offset Uint8Array', new Uint8Array([0, ...gc, 0]).subarray(1, gc.length + 1)],
  ['offset Node Buffer', Buffer.concat([Buffer.of(0), gc, Buffer.of(0)]).subarray(1, gc.length + 1)],
  ['offset DataView', new DataView(new Uint8Array([0, ...gc, 0]).buffer, 1, gc.length)]]) {
  test(label + ' respects the supplied byte range', () => check(view, 'test', label));
}
for (const [label, bytes] of [
  ['missing export section', binary()],
  ['wrong interface', numeric],
  ['function with marker name', binary(exportSection(marker, 0))],
  ['marker in a custom section', binary(section(0, name(marker)))],
  ['marker in a different export name', binary(exportSection('prefix-' + marker))]]) {
  test(label + ' is incompatible', () => assert.throws(() => check(bytes, label === 'wrong interface' ? 'wrong' : 'test', 'fixture'),
    /Incompatible WebRacket module interface: fixture/));
}
test('long UTF-8 names and multiple sections are skipped by encoded byte length', () => {
  const other = 'λ'.repeat(100);
  check(binary(section(0, name(other)), section(7, [2, ...name(other), 0, 0, ...name(marker), 3, 0])), 'test', 'fixture');
});
test('valid padded unsigned LEB128 is accepted', () => {
  const body = [0x81, 0x80, 0x80, 0x80, 0, ...name(marker), 3, 0];
  check(binary(section(7, body)), 'test', 'fixture');
});
for (const [label, bytes] of [
  ['header', [0, 97]], ['magic', [1, ...header.slice(1)]], ['version', [...header.slice(0, 4), 2, 0, 0, 0]],
  ['section length', [...header, 7, 0x80]], ['section body', [...header, 7, 127]],
  ['overflowing length', [...header, 7, 0xff, 0xff, 0xff, 0xff, 0x10]],
  ['unterminated length', [...header, 7, 0x80, 0x80, 0x80, 0x80, 0x80]],
  ['export count', [...header, 7, 0]],
  ['export name', [...header, ...section(7, [1, 40, 65])]],
  ['export kind', [...header, ...section(7, [1, ...name(marker)])]],
  ['unknown kind', [...header, ...exportSection(marker, 5)]],
  ['export index', [...header, ...section(7, [1, ...name(marker), 3, 0x80])]],
  ['trailing export data', [...header, ...section(7, [0, 0])]],
  ['name crossing into next section', [...header, ...section(7, [1, 20]), ...section(0, name(marker))]]]) {
  test('malformed ' + label + ' is rejected', () => assert.throws(() => check(new Uint8Array(bytes), 'test', 'fixture'),
    /Invalid WebRacket module export section: fixture/));
}
test('no interface requirement preserves ordinary-mode behavior', () => check(null, null, 'ordinary'));
test('wrong interface is rejected before a native Wasm start function can execute', async () => {
  // (import "host" "started" (func)) (start 0) plus the numeric fixture's globals/exports.
  const withStart = binary(section(1, [1, 0x60, 0, 0]),
    section(2, [1, ...name('host'), ...name('started'), 0, 0]),
    ...(() => {
      const sections = []; let offset = 8;
      while (offset < numeric.length) {
        const begin = offset++; let n = 0, shift = 0, part;
        do { part = numeric[offset++]; n += (part & 127) * 2 ** shift; shift += 7; } while (part & 128);
        sections.push([...numeric.subarray(begin, offset + n)]); offset += n;
      }
      return sections;
    })(), section(8, [0]));
  const module = await WebAssembly.compile(withStart);
  let started = 0;
  await assert.rejects(async () => {
    check(withStart, 'obsolete', 'fixture');
    await WebAssembly.instantiate(module, {host: {started: () => { ++started; }}});
  }, /Incompatible WebRacket module interface/);
  assert.equal(started, 0);
  check(withStart, 'test', 'fixture');
  await WebAssembly.instantiate(module, {host: {started: () => { ++started; }}});
  assert.equal(started, 1);
});
