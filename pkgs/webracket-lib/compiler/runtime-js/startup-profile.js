// createStartupProfile : object -> object
//   Record nested synchronous startup spans without retaining application values.
function createStartupProfile({now, measure = () => {}}) {
  const spans = [], stack = [], marks = [], diagnostics = [];
  const started = now();
  let finished = null, outcome = 'running';

  // begin : string, string -> object | null
  //   Open a synchronous span; completed startup ignores later interactions.
  function begin(kind, name) {
    if (finished !== null) return null;
    const span = {id: spans.length, parent: stack.at(-1)?.id ?? null,
      kind, name, start: now(), end: null, childrenMs: 0, status: 'running'};
    spans.push(span); stack.push(span);
    return span;
  }

  // end : object?, string? -> void
  //   Close a span and its unfinished children; default is the innermost successful span.
  function end(span = stack.at(-1), status = 'ok') {
    if (!span || span.end !== null) return;
    if (!stack.includes(span)) return;
    while (stack.at(-1) !== span) end(stack.at(-1), 'incomplete');
    span.end = now(); span.status = status;
    span.durationMs = span.end - span.start;
    span.selfMs = Math.max(0, span.durationMs - span.childrenMs);
    stack.pop();
    if (stack.length) stack.at(-1).childrenMs += span.durationMs;
    try {
      measure(`webracket:${span.kind}:${span.name}`, {start: span.start, end: span.end,
        detail: {id: span.id, parent: span.parent, status}});
    } catch (error) {
      // Unsupported User Timing must not replace an application result or exception.
      if (!diagnostics.length) diagnostics.push(String(error));
    }
  }

  // run : string, string, function -> any
  //   Preserve a synchronous call's result and exact thrown value.
  function run(kind, name, thunk) {
    const span = begin(kind, name);
    try { const result = thunk(); end(span); return result; }
    catch (error) { end(span, 'error'); throw error; }
  }

  // mark : string -> void
  //   Locate loader boundaries on the same clock as the recorded spans.
  function mark(name) {
    if (finished === null) marks.push({name, time: now()});
  }

  // finish : string? -> void
  //   Stop collecting after startup; default outcome is successful.
  function finish(status = 'ok') {
    if (finished !== null) return;
    while (stack.length) end(stack.at(-1), status === 'ok' ? 'incomplete' : status);
    finished = now(); outcome = status;
  }

  // snapshot : -> object
  //   Return independent JSON data, including any unfinished spans on failure.
  function snapshot() {
    return {version: 1, started, finished, outcome,
      spans: spans.map(({childrenMs, ...span}) => ({...span})),
      marks: marks.map(mark => ({...mark})), diagnostics: [...diagnostics]};
  }
  return {begin, end, run, mark, finish, snapshot};
}

// startWebRacketStartupProfile : object -> object | null
//   Enable profiling explicitly before loading, or with ?webracket-profile-startup=1.
function startWebRacketStartupProfile(host) {
  const enabled = host.__WEBRACKET_PROFILE_STARTUP__ === true ||
    new URLSearchParams(host.location?.search || '').get('webracket-profile-startup') === '1';
  if (!enabled) return null;
  const profile = createStartupProfile({now: () => host.performance.now(),
    measure: (name, options) => host.performance.measure(name, options)});
  host.__webracketStartupProfile = profile;
  return profile;
}
