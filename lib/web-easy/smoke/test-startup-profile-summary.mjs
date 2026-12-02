import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';
import {checkStartupProfile, startupProfileSummary, moduleProfileStatistics} from './startup-profile-summary.mjs';

const source = await readFile(new URL('../../../pkgs/webracket-lib/compiler/runtime-js/startup-profile.js', import.meta.url), 'utf8');
const create = new Function(source + '\nreturn createStartupProfile;')();

// sample : -> object
//   Model early core setup and rendering nested in entry on a deterministic clock.
function sample() {
  let time = 0;
  const profile = create({now: () => time});
  profile.run('initialize', 'core', () => { time = 2; });
  time = 10; profile.mark('program-instantiated');
  profile.run('bridge', 'callbacks', () => { time = 11; });
  profile.run('initialize', 'module/shared', () => { time = 13; });
  profile.run('entry', 'program', () => {
    time = 14;
    for (const name of ['view-construction', 'tree-construction', 'mount']) {
      profile.run('render', name, () => { time += 2; });
    }
    time = 22;
  });
  profile.finish();
  return {startupProfile: profile.snapshot(), domReadyMs: 25, readyAfterPaintMs: 40, observerMs: 1};
}

test('startup accounting partitions nested rendering without including earlier core setup', () => {
  assert.deepEqual(startupProfileSummary(sample()), {earlyInitializationMs: 2,
    afterInstantiationToDOMMs: 15, bridgeMs: 1, moduleInitializationMs: 2,
    entrySelfMs: 3, applicationSelfMs: 0, viewConstructionMs: 2,
    treeConstructionMs: 2, mountMs: 2, unattributedAfterInstantiationMs: 3,
    readinessObserverMs: 1, paintOpportunityMs: 15});
});

test('missing, duplicate, reordered, unfinished or incorrectly nested spans fail validation', () => {
  assert.throws(() => checkStartupProfile(null));
  const good = sample().startupProfile;
  assert.throws(() => checkStartupProfile(good, ['module/missing']));
  for (const change of [p => { p.spans[0].status = 'error'; },
    p => { p.spans[3].selfMs += 1; }, p => { p.spans[4].parent = 5; },
    p => { p.spans[4].end = null; }, p => { p.marks = []; }]) {
    const copy = structuredClone(good); change(copy);
    assert.throws(() => checkStartupProfile(copy));
  }
});

test('module table retains both inclusive and self statistics', () => {
  const rows = moduleProfileStatistics([sample(), sample()]);
  assert.deepEqual(rows.map(row => row.name), ['core', 'module/shared']);
  assert.equal(rows[1].elapsed.medianMs, 2);
  assert.equal(rows[1].self.medianMs, 2);
});
