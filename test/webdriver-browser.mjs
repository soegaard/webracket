import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import net from 'node:net';
import {setTimeout as delay} from 'node:timers/promises';

// Capture console/error events before any application code, in the HTTP response only.
export const captureConsoleScript = `<script>
globalThis.__webracketBrowserCheck = {messages: [], failures: [], inputEvents: []};
for (const name of ['log', 'info', 'warn', 'error']) {
  const original = console[name].bind(console);
  console[name] = (...args) => {
    __webracketBrowserCheck[name === 'error' ? 'failures' : 'messages'].push(args.map(String).join(' '));
    original(...args);
  };
}
addEventListener('error', event => __webracketBrowserCheck.failures.push(String(event.error || event.message)));
addEventListener('unhandledrejection', event => __webracketBrowserCheck.failures.push(String(event.reason)));
for (const name of ['keydown', 'keyup', 'beforeinput', 'input']) {
  addEventListener(name, event => {
    const events = __webracketBrowserCheck.inputEvents;
    if (events.length === 200) events.shift();
    events.push({type: event.type, key: event.key, code: event.code,
      meta: event.metaKey, control: event.ctrlKey, shift: event.shiftKey,
      inputType: event.inputType, data: event.data, prevented: event.defaultPrevented,
      trusted: event.isTrusted, target: event.target.tagName});
  }, true);
}
</script>`;

// checkWebDriverPage : string, string, string[], object[], object? -> Promise<object>
//   Check exact output and DOM actions in an installed browser; always close its session.
//   Certificate checking stays enabled unless a test explicitly opts out.
export async function checkWebDriverPage(engine, url, expected, actions, {acceptInsecureCerts = false} = {}) {
  const listener = net.createServer();
  await new Promise(resolve => listener.listen(0, '127.0.0.1', resolve));
  const port = listener.address().port;
  await new Promise(resolve => listener.close(resolve));
  const executable = engine === 'safari' ? '/usr/bin/safaridriver' : (process.env.GECKODRIVER || '/opt/homebrew/bin/geckodriver');
  const child = spawn(executable, ['--port', String(port)], {stdio: ['ignore', 'pipe', 'pipe']});
  let transcript = '', spawnError, session, capabilities, state;
  const observations = [];
  child.stdout.on('data', data => { transcript += data; });
  child.stderr.on('data', data => { transcript += data; });
  child.on('error', error => { spawnError = error; });

  // request : string, string, object? -> Promise<any>
  //   Send a bounded W3C WebDriver command and retain the driver's actual error.
  async function request(route, method = 'GET', body) {
    const response = await fetch(`http://127.0.0.1:${port}${route}`, {
      method, headers: {'Content-Type': 'application/json'},
      body: body === undefined ? undefined : JSON.stringify(body), signal: AbortSignal.timeout(30000)});
    const result = await response.json();
    if (!response.ok || result.value?.error) throw new Error(JSON.stringify(result.value));
    return result.value;
  }
  const execute = (script, args = []) => request(`/session/${session}/execute/sync`, 'POST', {script, args});
  try {
    const deadline = Date.now() + 15000;
    while (true) {
      if (spawnError) throw spawnError;
      if (child.exitCode !== null) throw new Error('WebDriver exited: ' + transcript);
      try { await request('/status'); break; }
      catch (error) { if (Date.now() >= deadline) throw error; await delay(100); }
    }
    const started = await request('/session', 'POST', {capabilities: {alwaysMatch: {
      browserName: engine === 'safari' ? 'Safari' : 'firefox',
      acceptInsecureCerts,
      ...(engine === 'firefox' ? {'moz:firefoxOptions': {binary: process.env.FIREFOX_EXECUTABLE || '/Applications/Firefox.app/Contents/MacOS/firefox', args: ['-headless']}} : {})}}});
    session = started.sessionId;
    capabilities = started.capabilities;
    await request(`/session/${session}/url`, 'POST', {url});
    const expectedMessages = ['WebRacket browser runtime starting', ...expected];
    const finish = Date.now() + 30000;
    while (true) {
      state = await execute('return globalThis.__webracketBrowserCheck;');
      if (state?.failures.length || state?.messages.at(-1) === expected.at(-1)) break;
      if (Date.now() >= finish) throw new Error('Browser result timed out: ' + JSON.stringify(state));
      await delay(100);
    }
    assert.deepEqual(state.failures, []);
    assert.deepEqual(state.messages, expectedMessages);
    for (const action of actions) {
      const {selector, expected, action: kind} = action;
      if (kind === 'fill' || kind === 'press' || kind === 'type') {
        const element = await request(`/session/${session}/element`, 'POST', {using: 'css selector', value: selector});
        const id = element['element-6066-11e4-a52e-4f735466cecf'];
        if (kind === 'fill') await request(`/session/${session}/element/${id}/clear`, 'POST', {});
        const keys = {Enter: '\uE007', Escape: '\uE00C', Tab: '\uE004', Backspace: '\uE003',
          Meta: '\uE03D', Control: '\uE009', Shift: '\uE008', Alt: '\uE00A', Space: ' '};
        assert.equal(await execute('arguments[0].focus(); return document.activeElement === arguments[0];', [element]), true);
        const values = kind === 'press' ? expected.split('+').map(part => keys[part] ?? part) : [...expected];
        const events = kind === 'press'
          ? [...values.map(value => ({type: 'keyDown', value})), ...values.toReversed().map(value => ({type: 'keyUp', value}))]
          : values.flatMap(value => [{type: 'keyDown', value}, {type: 'keyUp', value}]);
        // Native keyboard actions target focus, including an editor's visually hidden textarea.
        // Element Send Keys can instead attempt a pointer click and reject that valid input route.
        try {
          await request(`/session/${session}/actions`, 'POST', {actions: [{type: 'key', id: 'keyboard', actions: events}]});
        } finally { await request(`/session/${session}/actions`, 'DELETE'); }
        if (kind !== 'fill') { observations.push({...action, completed: true}); continue; }
      }
      const timeout = Date.now() + 10000;
      let actual;
      do {
        actual = await execute(`const [s, kind, name] = arguments;
          if (kind === 'count') return document.querySelectorAll(s).length;
          const element = document.querySelector(s);
          if (!element) return null;
          return kind === 'text' ? element.textContent : kind === 'attribute' ? element.getAttribute(name) : element.value;`,
          [selector, kind, action.name ?? null]);
        if (actual === expected) break;
        await delay(100);
      } while (Date.now() < timeout);
      assert.deepEqual(actual, expected, kind + ': ' + selector);
      observations.push({...action, actual});
    }
    state = await execute('return globalThis.__webracketBrowserCheck;');
    assert.deepEqual(state.failures, []);
    assert.deepEqual(state.messages, expectedMessages);
    const startupProfile = await execute('return globalThis.__webracketStartupProfile?.snapshot() ?? null;');
    return {passed: true, engine, browser: capabilities.browserVersion, capabilities,
      messages: state.messages, failures: state.failures, actions: observations, startupProfile};
  } catch (error) {
    if (session) state = await execute('return globalThis.__webracketBrowserCheck;').catch(() => state);
    error.observation = {engine, browser: capabilities?.browserVersion, ...state, actions: observations};
    throw error;
  } finally {
    if (session) await request(`/session/${session}`, 'DELETE').catch(() => {});
    child.kill('SIGTERM');
  }
}
