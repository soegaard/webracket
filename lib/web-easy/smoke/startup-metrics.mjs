import assert from 'node:assert/strict';

// summarize : number[] -> object
//   Summarize all samples without discarding slow observations.
export function summarize(values) {
  assert.ok(values.length >= 3, 'at least three startup samples are required');
  assert.ok(values.every(value => Number.isFinite(value) && value > 0), 'invalid startup duration');
  const sorted = [...values].sort((a, b) => a - b);
  const middle = Math.floor(sorted.length / 2);
  return {count: values.length, medianMs: sorted.length % 2 ? sorted[middle] :
    (sorted[middle - 1] + sorted[middle]) / 2, minMs: sorted[0], maxMs: sorted.at(-1)};
}

// compareBaseline : object, object, number -> object
//   Gate cold and warm medians only when the measurement conditions match.
export function compareBaseline(current, baseline, regressionPct) {
  assert.equal(baseline.passed, true, 'baseline must contain a successful benchmark');
  assert.ok(Number.isFinite(regressionPct) && regressionPct >= 0, 'invalid regression percentage');
  assert.deepEqual(current.conditions, baseline.conditions,
    'startup baseline conditions differ; record a new baseline for this environment');
  const comparisons = ['cold', 'warm'].map(mode => {
    const previous = summarize(baseline.samples[mode].map(sample => sample.readyAfterPaintMs));
    const measured = summarize(current.samples[mode].map(sample => sample.readyAfterPaintMs));
    assert.equal(previous.count, current.conditions.samples, 'incomplete baseline');
    assert.equal(measured.count, current.conditions.samples, 'incomplete measurement');
    const limitMs = previous.medianMs * (1 + regressionPct / 100);
    return {mode, baselineMedianMs: previous.medianMs, medianMs: measured.medianMs,
      limitMs, passed: measured.medianMs <= limitMs};
  });
  return {passed: comparisons.every(comparison => comparison.passed), regressionPct, comparisons};
}
