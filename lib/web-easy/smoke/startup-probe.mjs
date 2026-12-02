import assert from 'node:assert/strict';

// observeStartup : object -> void
//   Run before application scripts, preserving native Wasm instances and exports.
export function observeStartup({fixture = 'tiny', phaseTiming = false, startupProfile = false} = {}) {
  const state = window.__webEasyStartup = {wasmEvents: [], observerMs: 0, observerChecks: 0};
  if (phaseTiming) {
    const buffers = new WeakMap(), modules = new WeakMap();
    const arrayBuffer = Response.prototype.arrayBuffer;
    Response.prototype.arrayBuffer = function (...args) {
      const url = this.url;
      return Reflect.apply(arrayBuffer, this, args).then(buffer => {
        buffers.set(buffer, new URL(url).pathname.split('/').at(-1));
        return buffer;
      });
    };
    for (const method of ['compile', 'compileStreaming', 'instantiate']) {
      const kind = method === 'instantiate' ? 'instantiate' : 'compile';
      const original = WebAssembly[method];
      if (typeof original !== 'function') continue;
      WebAssembly[method] = function (...args) {
        const start = performance.now();
        const response = method === 'compileStreaming' ? Promise.resolve(args[0]) : null;
        return Promise.all([Reflect.apply(original, this, args), response]).then(([result, streamed]) => {
          const file = streamed ? new URL(streamed.url).pathname.split('/').at(-1)
            : (kind === 'compile' ? buffers : modules).get(args[0]) || null;
          state.wasmEvents.push({kind, method, file, start, end: performance.now()});
          if (kind === 'compile') modules.set(result, file);
          return result;
        });
      };
    }
  }
  let observed = false;
  const observer = new MutationObserver(check);
  function check() {
    if (!startupProfile) return checkDOM();
    const start = performance.now();
    try { return checkDOM(); }
    finally { state.observerMs += performance.now() - start; state.observerChecks++; }
  }
  function checkDOM() {
    if (observed) return;
    if (fixture === 'workspace') {
      const root = document.querySelector('#startup-workspace');
      const text = root?.textContent || '';
      if (!root || root.getBoundingClientRect().width <= 0 ||
          root.querySelectorAll('button[role="tab"]').length !== 3 ||
          root.querySelectorAll('input').length < 2 || !root.querySelector('table') ||
          !text.includes('name:Alice') || !text.includes('email:alice@example.com') ||
          !text.includes('theme:system') || !text.includes('status:ready')) return;
    } else {
      const root = document.querySelector('#startup-sample');
      const input = document.querySelector('#startup-name');
      if (!root || !document.querySelector('#startup-increment') || !input ||
          document.querySelector('#startup-count')?.textContent !== '0' ||
          document.querySelector('#startup-greeting')?.textContent !== 'Alice' ||
          input.value !== 'Alice' || root.getBoundingClientRect().width <= 0) return;
    }
    observed = true;
    observer.disconnect();
    state.domReadyMs = performance.now();
    requestAnimationFrame(() => requestAnimationFrame(() => {
      state.readyAfterPaintMs = performance.now();
    }));
  }
  observer.observe(document, {subtree: true, childList: true, attributes: true, characterData: true});
  check();
}

// checkControls : Page, string, number -> Promise<object>
//   Exercise real controls after recording startup, including restoring a preset.
export async function checkControls(page, fixture, timeoutMs) {
  if (fixture === 'tiny') {
    assert.equal(await page.locator('#startup-sample > legend').textContent(), 'Startup sample');
    assert.equal(await page.locator('#startup-count').textContent(), '0');
    await page.locator('#startup-increment').click();
    await page.waitForFunction(() => document.querySelector('#startup-count')?.textContent === '1',
      null, {timeout: timeoutMs});
    await page.locator('#startup-name').fill('Ada');
    await page.waitForFunction(() => document.querySelector('#startup-greeting')?.textContent === 'Ada',
      null, {timeout: timeoutMs});
    const actual = {legend: await page.locator('#startup-sample > legend').textContent(),
      count: await page.locator('#startup-count').textContent(),
      input: await page.locator('#startup-name').inputValue(),
      greeting: await page.locator('#startup-greeting').textContent()};
    assert.deepEqual(actual, {legend: 'Startup sample', count: '1', input: 'Ada', greeting: 'Ada'});
    return actual;
  }
  const waitText = text => page.waitForFunction(value => document.querySelector('#startup-workspace')
    ?.textContent.includes(value), text, {timeout: timeoutMs});
  const action = async name => {
    await page.locator('[data-we-widget="menu-label"]').filter({hasText: 'Actions'}).click();
    await page.locator('[data-we-widget="menu-item"]').filter({hasText: name}).click();
  };
  assert.equal(await page.getByRole('tab').count(), 3);
  await page.locator('#startup-workspace input').nth(0).fill('Ada');
  await waitText('name:Ada');
  await page.getByRole('tab', {name: 'security', exact: true}).click();
  await page.getByRole('checkbox').check();
  await waitText('two-factor:on');
  await page.getByRole('tab', {name: 'notifications', exact: true}).click();
  await page.locator('select').selectOption('dark');
  await waitText('theme:dark');
  await action('Save preset');
  await waitText('status:saved');
  await page.getByRole('tab', {name: 'account', exact: true}).click();
  await page.locator('#startup-workspace input').nth(0).fill('Grace');
  await waitText('name:Grace');
  await action('Load preset');
  await waitText('status:loaded');
  await waitText('name:Ada');
  assert.equal(await page.locator('#startup-workspace input').nth(0).inputValue(), 'Ada');
  await action('Reset workspace');
  await waitText('status:reset');
  for (const text of ['name:Alice', 'email:alice@example.com', 'two-factor:off', 'theme:system']) await waitText(text);
  assert.equal(await page.locator('#startup-workspace input').nth(0).inputValue(), 'Alice');
  assert.equal(await page.getByRole('tab', {name: 'account', exact: true}).getAttribute('aria-selected'), 'true');
  return {tabs: 3, nameEdited: true, securityUpdated: true, themeUpdated: true, presetRestored: true, reset: true};
}
