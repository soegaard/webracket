import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';

const source = await readFile(new URL('../pkgs/webracket-lib/compiler/runtime-js/startup-profile.js', import.meta.url), 'utf8');
const {create, start} = new Function(source + '\nreturn {create: createStartupProfile, start: startWebRacketStartupProfile};')();

test('default startup allocates no profile or timing entries', () => {
  const host = {location: {search: ''}, performance: {now() { throw new Error('clock used'); }}};
  assert.equal(start(host), null);
  assert.equal(host.__webracketStartupProfile, undefined);
  for (const search of ['?webracket-profile-startup=0', '?webracket-profile-startup=false']) {
    host.location.search = search; assert.equal(start(host), null);
  }
});

test('both explicit opt-ins work without a compiler or source files', () => {
  for (const options of [{__WEBRACKET_PROFILE_STARTUP__: true},
    {location: {search: '?webracket-profile-startup=1'}}]) {
    const host = {...options, performance: {now: () => 1, measure() {}}};
    assert.equal(start(host), host.__webracketStartupProfile);
    assert.equal(host.__webracketStartupProfile.snapshot().version, 1);
  }
});

test('nested rendering is subtracted once from inclusive entry time', () => {
  let time = 0;
  const measures = [];
  const profile = create({now: () => time, measure: (...args) => measures.push(args)});
  const parent = profile.begin('entry', 'program');
  time = 2; const child = profile.begin('render', 'tree');
  time = 7; profile.end(child);
  time = 10; profile.end(parent); profile.finish();
  const {spans} = profile.snapshot();
  assert.equal(spans[0].durationMs, 10); assert.equal(spans[0].selfMs, 5);
  assert.equal(spans[1].parent, 0); assert.equal(spans[1].selfMs, 5);
  assert.equal(measures.length, 2);
});

test('initializers remain ordered and run exactly once, preserving return identity', () => {
  const profile = create({now: () => 0}), order = [], value = {};
  for (const name of ['shared', 'left', 'right']) {
    assert.equal(profile.run('initialize', name, () => { order.push(name); return value; }), value);
  }
  assert.deepEqual(order, ['shared', 'left', 'right']);
  assert.deepEqual(profile.snapshot().spans.map(span => span.name), order);
});

test('a thrown value remains identical and the failing span closes', () => {
  const profile = create({now: () => 0}), error = {};
  assert.throws(() => profile.run('initialize', 'bad', () => { throw error; }), value => value === error);
  profile.finish('error');
  assert.equal(profile.snapshot().outcome, 'error');
  assert.equal(profile.snapshot().spans[0].status, 'error');
});

test('unfinished children are reported and closed before their parent', () => {
  const profile = create({now: () => 1});
  profile.run('entry', 'main', () => profile.begin('render', 'unfinished'));
  assert.equal(profile.snapshot().spans[1].status, 'incomplete');
  assert.notEqual(profile.snapshot().spans[0].end, null);
});

test('User Timing failures cannot change application behavior', () => {
  const profile = create({now: () => 0, measure() { throw new Error('unsupported measure'); }});
  assert.equal(profile.run('entry', 'main', () => 42), 42);
  assert.deepEqual(profile.snapshot().diagnostics, ['Error: unsupported measure']);
});

test('finished profiles ignore interactions and snapshots cannot mutate stored data', () => {
  const profile = create({now: () => 2});
  profile.mark('program-instantiated'); profile.run('entry', 'main', () => {}); profile.finish();
  const snapshot = profile.snapshot();
  snapshot.spans[0].name = 'changed'; snapshot.marks[0].name = 'changed';
  profile.run('render', 'interaction', () => {}); profile.mark('late'); profile.finish('error');
  assert.equal(profile.snapshot().spans.length, 1);
  assert.equal(profile.snapshot().spans[0].name, 'main');
  assert.equal(profile.snapshot().marks[0].name, 'program-instantiated');
  assert.equal(profile.snapshot().outcome, 'ok');
});
