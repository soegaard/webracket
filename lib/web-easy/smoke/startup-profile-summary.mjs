import assert from 'node:assert/strict';
import {unionDuration, phaseStatistics} from './startup-delivery.mjs';

// checkStartupProfile : object, string[]? -> object
//   Validate nesting, exact initializer coverage, and successful completion.
export function checkStartupProfile(profile, modules) {
  assert.equal(profile?.version, 1, 'missing startup profile');
  assert.equal(profile.outcome, 'ok');
  assert.ok(Number.isFinite(profile.finished));
  assert.deepEqual(profile.diagnostics, []);
  const spans = profile.spans;
  for (const [id, span] of spans.entries()) {
    assert.equal(span.id, id); assert.equal(span.status, 'ok');
    assert.ok([span.start, span.end, span.durationMs, span.selfMs].every(Number.isFinite));
    assert.ok(span.start >= profile.started && span.end >= span.start && span.end <= profile.finished);
    assert.ok(Math.abs(span.durationMs - (span.end - span.start)) < 0.00001);
    const children = spans.filter(child => child.parent === id);
    assert.ok(Math.abs(span.selfMs - (span.durationMs - unionDuration(children))) < 0.00001,
      'nested span time was counted more than once');
    if (span.parent !== null) {
      assert.ok(span.parent < id && span.parent >= 0);
      const parent = spans[span.parent];
      assert.ok(parent.start <= span.start && parent.end >= span.end);
    }
  }
  const initializers = spans.filter(span => span.kind === 'initialize' && span.name.startsWith('module/'));
  assert.equal(new Set(initializers.map(span => span.name)).size, initializers.length);
  if (modules) assert.deepEqual(initializers.map(span => span.name), modules);
  assert.equal(spans.filter(span => span.kind === 'entry').length, 1);
  assert.equal(profile.marks.filter(mark => mark.name === 'program-instantiated').length, 1);
  return profile;
}

// startupProfileSummary : object -> object
//   Partition synchronous work after instantiation; early core setup stays separate.
export function startupProfileSummary(sample) {
  const profile = checkStartupProfile(sample.startupProfile);
  const boundary = profile.marks.find(mark => mark.name === 'program-instantiated').time;
  assert.ok(boundary <= sample.domReadyMs);
  const after = profile.spans.filter(span => span.start >= boundary);
  const sum = (kind, name) => after.filter(span => span.kind === kind && (!name || span.name === name))
    .reduce((total, span) => total + span.selfMs, 0);
  for (const name of ['view-construction', 'tree-construction', 'mount']) {
    assert.equal(after.filter(span => span.kind === 'render' && span.name === name).length, 1,
      `expected exactly one initial ${name}`);
  }
  return {
    earlyInitializationMs: profile.spans.filter(span => span.end <= boundary)
      .reduce((total, span) => total + span.selfMs, 0),
    afterInstantiationToDOMMs: sample.domReadyMs - boundary,
    bridgeMs: sum('bridge'), moduleInitializationMs: sum('initialize'),
    entrySelfMs: sum('entry'), applicationSelfMs: sum('application'),
    viewConstructionMs: sum('render', 'view-construction'),
    treeConstructionMs: sum('render', 'tree-construction'), mountMs: sum('render', 'mount'),
    unattributedAfterInstantiationMs: Math.max(0, sample.domReadyMs - boundary - unionDuration(after)),
    readinessObserverMs: sample.observerMs,
    paintOpportunityMs: sample.readyAfterPaintMs - sample.domReadyMs,
  };
}

// moduleProfileStatistics : object[] -> object[]
//   Rank module initialization by inclusive elapsed time while retaining self time.
export function moduleProfileStatistics(samples) {
  const names = samples[0].startupProfile.spans.filter(span => span.kind === 'initialize').map(span => span.name);
  return names.map(name => {
    const spans = samples.map(sample => sample.startupProfile.spans.find(span => span.kind === 'initialize' && span.name === name));
    return {name, elapsed: phaseStatistics(spans.map(span => span.durationMs)),
      self: phaseStatistics(spans.map(span => span.selfMs))};
  }).sort((a, b) => b.elapsed.medianMs - a.elapsed.medianMs);
}
