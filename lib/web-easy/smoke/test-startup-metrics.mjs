import assert from 'node:assert/strict';
import {test} from 'node:test';
import {compareBaseline, summarize} from './startup-metrics.mjs';

const conditions = {samples: 3, browser: 'fixed-browser', machine: 'fixed-machine', warmupLoads: 2};

// result : number[], number[] -> object
//   Construct recorded observations for exercising the performance gate.
function result(cold, warm) {
  return {passed: true, conditions, samples: Object.fromEntries([['cold', cold], ['warm', warm]]
    .map(([mode, values]) => [mode, values.map(readyAfterPaintMs => ({readyAfterPaintMs}))]))};
}

test('slow observations remain visible while the median resists a single outlier', () => {
  assert.deepEqual(summarize([102, 900, 98, 100, 101]),
    {count: 5, medianMs: 101, minMs: 98, maxMs: 900});
  assert.equal(summarize([40, 10, 30, 20]).medianMs, 25);
});

test('both cold and warm medians enforce the explicit budget', () => {
  const baseline = result([100, 110, 120], [20, 30, 40]);
  assert.equal(compareBaseline(result([110, 130, 140], [25, 30, 40]), baseline, 25).passed, true);
  const cold = compareBaseline(result([200, 210, 220], [20, 30, 40]), baseline, 25);
  assert.deepEqual(cold.comparisons.map(item => item.passed), [false, true]);
  const warm = compareBaseline(result([100, 110, 120], [50, 60, 70]), baseline, 25);
  assert.deepEqual(warm.comparisons.map(item => item.passed), [true, false]);
});

test('new compiler artifacts can be compared without trusting stored statistics', () => {
  const baseline = {...result([100, 110, 120], [20, 30, 40]), artifacts: ['old.wasm'],
    statistics: {cold: {medianMs: 1}, warm: {medianMs: 1}}};
  const changed = {...result([100, 110, 120], [20, 30, 40]), artifacts: ['new.wasm']};
  assert.equal(compareBaseline(changed, baseline, 0).passed, true);
});

test('browser, hardware, fixture, and warmup changes cannot reuse a baseline', () => {
  const baseline = result([100, 110, 120], [20, 30, 40]);
  for (const [field, value] of [['browser', 'other'], ['machine', 'other'],
    ['fixtureSha256', 'other'], ['warmupLoads', 3]]) {
    const changed = {...baseline, conditions: {...conditions, [field]: value}};
    assert.throws(() => compareBaseline(changed, baseline, 25), /conditions differ/);
  }
});

test('partial, failed, and nonfinite measurements cannot become baselines', () => {
  const baseline = result([100, 110, 120], [20, 30, 40]);
  assert.throws(() => compareBaseline(baseline, {...baseline, passed: false}, 25), /successful/);
  assert.throws(() => compareBaseline(baseline, result([100, 110], [20, 30, 40]), 25), /three/);
  assert.throws(() => compareBaseline(baseline, result([100, NaN, 120], [20, 30, 40]), 25), /invalid/);
  for (const pct of [-1, NaN, Infinity]) {
    assert.throws(() => compareBaseline(baseline, baseline, pct), /percentage/);
  }
});
