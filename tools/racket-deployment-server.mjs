import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import fs from 'node:fs/promises';
import path from 'node:path';
import {fileURLToPath} from 'node:url';

const repo = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');

// startDeploymentServer : object, object[] -> Promise<object>
//   Run the actual Racket dispatcher and retain its wire-byte request receipts.
export async function startDeploymentServer(config, requests = []) {
  assert.ok(path.isAbsolute(config.racket), 'select an absolute Racket executable');
  const args = ['-y', path.join(repo, 'pkgs/webracket-lib/deployment/serve.rkt'),
    '--port', '0', '--log-requests'];
  if (config.identityOnly) args.push('--identity-only');
  if (config.certificate) args.push('--certificate', config.certificate, '--key', config.key);
  args.push(config.directory);
  const cache = path.join(repo, 'local/verify-separate/deployment-host-cache');
  await fs.mkdir(cache, {recursive: true});
  const child = spawn(config.racket, args, {stdio: ['ignore', 'pipe', 'pipe'],
    env: {...process.env, PLTCOMPILEDROOTS: cache + path.delimiter}});
  let errors = '', buffer = '', ready, fail;
  let stopped = false;
  const startup = new Promise((resolve, reject) => { ready = resolve; fail = reject; });
  const exited = new Promise(resolve => child.once('close', resolve));
  child.on('error', fail);
  child.stderr.on('data', chunk => { errors += chunk; });
  child.stdout.on('data', chunk => {
    buffer += chunk;
    while (buffer.includes('\n')) {
      const end = buffer.indexOf('\n');
      const line = buffer.slice(0, end); buffer = buffer.slice(end + 1);
      try {
        const record = JSON.parse(line);
        if (record.event === 'ready') ready(record);
        else if (record.event === 'request') requests.push(record);
        else throw new Error('unexpected server record: ' + line);
      } catch (error) { errors += String(error); fail(error); }
    }
  });
  child.once('close', code => fail(new Error(`Racket server exited (${code}): ${errors}`)));
  // stop : -> Promise<void>
  //   Shut down only the server started by this check, including failed startups.
  async function stop() {
    if (stopped) return;
    stopped = true;
    child.kill('SIGTERM');
    const timer = setTimeout(() => child.kill('SIGKILL'), 5000);
    try { await exited; } finally { clearTimeout(timer); }
  }
  const timer = setTimeout(() => fail(new Error('Racket server startup timed out: ' + errors)), 30000);
  try {
    const {port, entry, scheme} = await startup;
    return {url: `${scheme}://127.0.0.1:${port}/${encodeURIComponent(entry)}`, stop,
      check: () => {
        assert.equal(errors, '', 'Racket server stderr');
        assert.equal(child.exitCode, null); assert.equal(child.signalCode, null);
      }};
  } catch (error) { await stop(); throw error; }
  finally { clearTimeout(timer); }
}
