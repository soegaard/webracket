// createBrowserModuleLoader : object[], number, object -> {get: function}
//   Prepare bounded batches while callers retain control of instantiation order.
function createBrowserModuleLoader(specs, concurrency, {
  compile, check, fetch: fetchResource = globalThis.fetch,
  baseURL = globalThis.document?.baseURI,
}) {
  if (!Number.isSafeInteger(concurrency) || concurrency < 1) {
    throw new Error('Browser load concurrency must be a positive safe integer.');
  }
  const byId = new Map(), byURL = new Map(), jobs = [];
  const controller = new AbortController();
  let active = 0, next = 0, failure = null;
  for (const spec of specs) {
    if (byId.has(spec.id)) throw new Error('Duplicate browser module id: ' + spec.id);
    const url = new URL(spec.out, baseURL).href;
    let job = byURL.get(url);
    if (!job) {
      job = {url, specs: []};
      job.ready = new Promise((resolve, reject) => { job.resolve = resolve; job.reject = reject; });
      // A later job can fail before the ordered consumer reaches it.
      job.ready.catch(() => {});
      byURL.set(url, job);
      jobs.push(job);
    }
    job.specs.push(spec);
    byId.set(spec.id, job);
  }

  // fail : Error -> void
  //   Reject waiting consumers promptly and observe every outstanding operation.
  function fail(error) {
    if (failure) return;
    failure = error;
    controller.abort();
    for (const job of jobs) job.reject(error);
  }

  // prepare : object -> Promise<void>
  //   Hold one slot through body reading, native compilation, and interface checks.
  async function prepare(job) {
    try {
      const response = await fetchResource(job.url, {signal: controller.signal});
      if (!response.ok) throw new Error('HTTP ' + response.status + ' ' + response.statusText);
      const bytes = await response.arrayBuffer();
      const header = new Uint8Array(bytes, 0, Math.min(4, bytes.byteLength));
      if (header.length !== 4 || header[0] !== 0 || header[1] !== 97 || header[2] !== 115 || header[3] !== 109) {
        throw new Error('Response is not WebAssembly (missing magic 00 61 73 6d).');
      }
      if (failure) return;
      const module = await compile(bytes);
      if (failure) return;
      for (const spec of job.specs) check(bytes, spec.interface, spec.id);
      job.resolve(module);
      // Only the compiled module survives; the raw body is not cached here.
    } catch (cause) {
      fail(new Error('Failed preparing WebRacket module ' + job.specs.map(spec => spec.id).join(', ') +
        ' (' + job.url + '): ' + String(cause?.message ?? cause), {cause}));
    } finally {
      --active;
      pump();
    }
  }

  // pump : -> void
  //   Fill available slots without waiting for earlier jobs to finish first.
  function pump() {
    while (!failure && active < concurrency && next < jobs.length) {
      ++active;
      void prepare(jobs[next++]);
    }
  }
  pump();
  return {
    // get : string -> Promise<WebAssembly.Module>
    //   Share preparation by URL without sharing or creating module instances.
    async get(id) {
      if (failure) throw failure;
      const job = byId.get(id);
      if (!job) throw new Error('Unknown browser module: ' + id);
      const module = await job.ready;
      if (failure) throw failure;
      return module;
    },
  };
}
