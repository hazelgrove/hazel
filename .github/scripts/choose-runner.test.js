// Offline tests for the script inline in ci.yml's `choose-runner` job, read out
// of the workflow so that what runs here is what CI runs. plan-checks.test.js
// requires this file, so Static checks runs it.
'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');

// The `script: |` block of the choose-runner job.
function chooseRunnerScript() {
  const yml = fs.readFileSync(path.join(__dirname, '../workflows/ci.yml'), 'utf8');
  const job = yml.split(/^  choose-runner:\r?$/m)[1];
  assert.ok(job, 'ci.yml has no choose-runner job');
  const lines = job.split(/\r?\n/);
  const start = lines.findIndex((l) => l.trim() === 'script: |');
  assert.ok(start >= 0, 'choose-runner has no script block');
  const indent = lines[start].indexOf('script') + 2;
  const body = [];
  for (const line of lines.slice(start + 1)) {
    if (line.trim() !== '' && line.search(/\S/) < indent) break;
    body.push(line.slice(indent));
  }
  return body.join('\n');
}

const AsyncFunction = (async () => {}).constructor;
const script = new AsyncFunction('core', 'context', 'process', 'fetch', chooseRunnerScript());

const BATCAT = ['self-hosted', 'Linux', 'ARM64', 'batcat'];
const FPLAB = ['self-hosted', 'Linux', 'X64', 'fplab'];
const HOSTED = ['ubuntu-24.04-arm'];

// Runners as the REST API lists them.
const runners = (count, labels, extra = {}) =>
  Array.from({ length: count }, (_, i) => ({
    name: `${labels.at(-1)}-${i}`,
    status: 'online',
    busy: false,
    labels: labels.map((name) => ({ name })),
    ...extra,
  }));

// Runs the script against `pages` of runners and returns the chosen labels.
async function choose({
  pages = [[]],
  runStatic = true,
  runFast = true,
  token = 'token',
  status = 200,
  error,
} = {}) {
  const outputs = {};
  const warnings = [];
  const requests = [];
  const total = pages.flat().length;
  const fetch = async (url, { signal }) => {
    requests.push({ url, signal });
    signal?.throwIfAborted();
    if (error) throw error;
    return {
      ok: status === 200,
      status,
      json: async () => ({ total_count: total, runners: pages[requests.length - 1] }),
    };
  };
  const core = {
    info: () => {},
    warning: (m) => warnings.push(m),
    setOutput: (k, v) => {
      outputs[k] = v;
    },
  };
  const env = {
    RUN_STATIC: String(runStatic),
    RUN_FAST: String(runFast),
    RUNNER_CHECK_TOKEN: token,
  };
  await script(core, { repo: { owner: 'o', repo: 'r' } }, { env }, fetch);
  return { runsOn: JSON.parse(outputs['runs-on']), warnings, requests };
}

const cases = [
  ['batcat is preferred when both pools qualify', [...runners(2, FPLAB), ...runners(2, BATCAT)], BATCAT],
  ['fplab when batcat is absent', runners(2, FPLAB), FPLAB],
  ['fplab when batcat is one short', [...runners(1, BATCAT), ...runners(2, FPLAB)], FPLAB],
  ['fplab when batcat is busy', [...runners(2, BATCAT, { busy: true }), ...runners(2, FPLAB)], FPLAB],
  [
    'fplab when batcat is offline',
    [...runners(2, BATCAT, { status: 'offline' }), ...runners(2, FPLAB)],
    FPLAB,
  ],
  ['hosted when no runner is registered', [], HOSTED],
  ['hosted when busy is unknown', runners(2, BATCAT, { busy: undefined }), HOSTED],
  ['hosted when the API gives no answer', runners(2, BATCAT), HOSTED, { noAnswer: true }],
  ['idle runners are not pooled across tiers', [...runners(1, BATCAT), ...runners(1, FPLAB)], HOSTED],
  [
    'hosted when both pools are busy or offline',
    [...runners(2, BATCAT, { busy: true }), ...runners(2, FPLAB, { status: 'offline' })],
    HOSTED,
  ],
  [
    'a runner missing a pool label does not count',
    runners(2, ['self-hosted', 'Linux', 'fplab']),
    HOSTED,
  ],
  [
    'labels match case-insensitively',
    runners(2, ['Self-Hosted', 'linux', 'x64', 'FPLab']),
    FPLAB,
  ],
];

for (const [name, listed, expected, { noAnswer = false } = {}] of cases) {
  test(`choose-runner: ${name}`, async (t) => {
    // Expire immediately. Without a signal the fake fetch returns free runners.
    if (noAnswer) t.mock.method(AbortSignal, 'timeout', () => AbortSignal.abort());
    const result = await choose({ pages: [listed] });
    assert.deepEqual(result.runsOn, expected);
    if (noAnswer) assert.equal(result.warnings.length, 1);
  });
}

test('choose-runner: one planned check needs one idle runner', async () => {
  for (const planned of [{ runStatic: false }, { runFast: false }]) {
    const batcat = await choose({ pages: [runners(1, BATCAT)], ...planned });
    assert.deepEqual(batcat.runsOn, BATCAT);
    const fplab = await choose({ pages: [runners(1, FPLAB)], ...planned });
    assert.deepEqual(fplab.runsOn, FPLAB);
  }
});

test('choose-runner: no planned check means no query', async () => {
  const r = await choose({ pages: [runners(2, BATCAT)], runStatic: false, runFast: false });
  assert.deepEqual(r.runsOn, HOSTED);
  assert.equal(r.requests.length, 0);
});

test('choose-runner: no token means no query', async () => {
  const r = await choose({ pages: [runners(2, BATCAT)], token: '' });
  assert.deepEqual(r.runsOn, HOSTED);
  assert.equal(r.requests.length, 0);
});

test('choose-runner: an HTTP error or a failed request falls back and warns', async () => {
  for (const failure of [{ status: 403 }, { error: new Error('network down') }]) {
    const r = await choose({ pages: [runners(2, BATCAT)], ...failure });
    assert.deepEqual(r.runsOn, HOSTED);
    assert.equal(r.warnings.length, 1);
  }
});

test('choose-runner: all pages share one five-second deadline', async (t) => {
  const timeout = t.mock.method(AbortSignal, 'timeout');
  const first = [...runners(99, ['self-hosted', 'other']), ...runners(1, FPLAB)];
  const r = await choose({ pages: [first, runners(1, FPLAB)] });
  assert.deepEqual(r.runsOn, FPLAB);
  assert.equal(r.requests.length, 2);
  assert.match(r.requests[1].url, /[?&]page=2$/);
  assert.deepEqual(timeout.mock.calls.map((call) => call.arguments), [[5000]]);
  for (const { signal } of r.requests) assert.equal(signal, timeout.mock.calls[0].result);
});
