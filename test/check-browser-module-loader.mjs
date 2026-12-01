import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';

const source = await readFile(new URL('../pkgs/webracket-lib/compiler/runtime-js/module-loader.js', import.meta.url), 'utf8');
const create = new Function(source + '\nreturn createBrowserModuleLoader;')();
const baseURL = 'https://loader.test/app/';
const tick = () => new Promise(resolve => setImmediate(resolve));
const bytes = id => new Uint8Array([0, 97, 115, 109, id]).buffer;
const specs = n => Array.from({length: n}, (_, id) => ({id: String(id), out: `${id}.wasm`, interface: `abi-${id}`}));

// deferred : -> object
//   Control asynchronous completions without wall-clock timing assertions.
function deferred() {
  let resolve, reject;
  const promise = new Promise((yes, no) => { resolve = yes; reject = no; });
  return {promise, resolve, reject};
}

for (const limit of [1, 4, 8]) {
  test(`preparation holds at most ${limit} slots through body, compile, and check`, async () => {
    const headers = [], bodies = [], compilations = [], checked = [];
    let active = 0, peak = 0;
    const loader = create(specs(12), limit, {
      baseURL,
      fetch: async url => {
        const id = Number(new URL(url).pathname.match(/(\d+)\.wasm$/)[1]);
        ++active; peak = Math.max(peak, active);
        assert.ok(active <= limit);
        headers[id] = deferred(); bodies[id] = deferred();
        await headers[id].promise;
        return {ok: true, arrayBuffer: () => bodies[id].promise};
      },
      compile: async body => {
        const id = new Uint8Array(body)[4];
        compilations[id] = deferred();
        return compilations[id].promise;
      },
      check: (body, abi, id) => {
        assert.equal(abi, `abi-${id}`);
        assert.equal(new Uint8Array(body)[4], Number(id));
        checked.push(id); --active;
      },
    });
    assert.equal(headers.length, limit);
    for (let id = 0; id < 12; ++id) {
      headers[id].resolve(); await tick();
      assert.equal(checked.length, id);
      assert.equal(headers.length, Math.min(12, id + limit));
      bodies[id].resolve(bytes(id)); await tick();
      assert.equal(headers.length, Math.min(12, id + limit));
      const compiled = {id};
      compilations[id].resolve(compiled);
      assert.equal(await loader.get(String(id)), compiled);
      await tick();
    }
    assert.equal(peak, limit); assert.equal(active, 0); assert.equal(checked.length, 12);
  });
}

test('out-of-order completion fills slots while consumers retain their own order', async () => {
  const gates = [], fetched = [], consumed = [];
  const loader = create(specs(4), 2, {
    baseURL,
    fetch: async url => {
      const id = Number(new URL(url).pathname.match(/(\d+)\.wasm$/)[1]);
      fetched.push(id);
      return {ok: true, arrayBuffer: async () => bytes(id)};
    },
    compile: body => { const id = new Uint8Array(body)[4]; gates[id] = deferred(); return gates[id].promise; },
    check: () => {},
  });
  const consumer = (async () => { for (let id = 0; id < 4; ++id) consumed.push(await loader.get(String(id))); })();
  await tick(); gates[1].resolve(1); await tick();
  assert.deepEqual(fetched, [0, 1, 2]); assert.deepEqual(consumed, []);
  gates[2].resolve(2); await tick(); gates[3].resolve(3); await tick();
  assert.deepEqual(consumed, []);
  gates[0].resolve(0); await consumer;
  assert.deepEqual(consumed, [0, 1, 2, 3]);
});

test('normalized shared URLs fetch and compile once, validating every alias', async () => {
  let fetches = 0, compiles = 0;
  const checked = [], module = {};
  const loader = create([{id: 'a', out: 'same.wasm', interface: 'a'}, {id: 'b', out: './same.wasm', interface: 'b'}], 8, {
    baseURL,
    fetch: async () => { ++fetches; return {ok: true, arrayBuffer: async () => bytes(0)}; },
    compile: async () => { ++compiles; return module; },
    check: (_, abi, id) => checked.push([abi, id]),
  });
  assert.equal(await loader.get('a'), module); assert.equal(await loader.get('b'), module);
  assert.equal(fetches, 1); assert.equal(compiles, 1); assert.deepEqual(checked, [['a', 'a'], ['b', 'b']]);
  await assert.rejects(loader.get('missing'), /Unknown browser module/);
});

for (const kind of ['network', 'http', 'magic', 'compile', 'interface']) {
  test(`${kind} failure rejects consumers, aborts fetching, and stops queued work`, async () => {
    let fetches = 0, signal;
    const loader = create(specs(4), 1, {
      baseURL,
      fetch: async (_, options) => {
        ++fetches; signal = options.signal;
        if (kind === 'network') throw new Error('network broken');
        return {ok: kind !== 'http', status: 404, statusText: 'Not Found',
          arrayBuffer: async () => kind === 'magic' ? new ArrayBuffer(2) : bytes(0)};
      },
      compile: async () => { if (kind === 'compile') throw new Error('compile broken'); return {}; },
      check: () => { if (kind === 'interface') throw new Error('interface broken'); },
    });
    const results = await Promise.allSettled(specs(4).map(s => loader.get(s.id)));
    assert.ok(results.every(r => r.status === 'rejected'));
    const error = results[0].reason;
    assert.match(error.message, /Failed preparing WebRacket module 0 .*https:\/\/loader.test\/app\/0.wasm/);
    assert.ok(results.every(r => r.reason === error));
    assert.equal(signal.aborted, true); assert.equal(fetches, 1);
  });
}

test('a later failure is observed before the ordered consumer reaches it', async () => {
  const first = deferred(); let fetches = 0;
  const loader = create(specs(4), 2, {
    baseURL,
    fetch: async () => ({ok: true, arrayBuffer: async () => bytes(fetches++)}),
    compile: body => new Uint8Array(body)[4] === 0 ? first.promise : Promise.reject(new Error('later failure')),
    check: () => assert.fail('no failed-batch interface check'),
  });
  await assert.rejects(loader.get('0'), /later failure/);
  await assert.rejects(loader.get('3'), /later failure/);
  first.reject(new Error('outstanding compilation failure'));
  await tick(); await tick();
  assert.equal(fetches, 2);
});

test('invalid limits and duplicate ids fail before fetching', () => {
  const options = {baseURL, fetch: () => assert.fail('unexpected fetch')};
  for (const limit of [0, -1, 1.5, Infinity, NaN, Number.MAX_SAFE_INTEGER + 1, '4'])
    assert.throws(() => create(specs(2), limit, options), /positive safe integer/);
  assert.throws(() => create([specs(1)[0], specs(1)[0]], 4, options), /Duplicate browser module id/);
});
