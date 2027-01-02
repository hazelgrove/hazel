// Offline tests for the script inline in ci.yml's `Choose runner` step, read out
// of the workflow so that what runs here is what CI runs. plan-checks.test.js
// requires this file, so Static checks runs it.
'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');

const workflow = (file) => fs.readFileSync(path.join(__dirname, '../workflows', file), 'utf8');

function workflowJob(file, name) {
  const yml = workflow(file);
  const job = yml.split(new RegExp(`^  ${name}:\\r?$`, 'm'))[1];
  assert.ok(job, `${file} has no ${name} job`);
  return job.split(/^  \S/m)[0];
}

// Evaluate the workflow expressions whose operators are shared with JS.
// Actions folds case for string functions and allows hyphens in output names.
function workflowValue(text, key, github, plan, vars) {
  const match = text.match(new RegExp(`^ +${key}: (?:>-\\s+)?\\$\\{\\{([\\s\\S]*?)\\}\\}`, 'm'));
  assert.ok(match, `missing expression for ${key}`);
  const expression = match[1].replace(/\.outputs\.([\w-]+)/g, ".outputs['$1']");
  const evaluate = new Function('github', 'needs', 'vars', 'startsWith', 'contains',
    'always', 'cancelled', 'format', `return (${expression})`);
  return evaluate(github, { plan }, vars,
    (text, start) => text.toLowerCase().startsWith(start.toLowerCase()),
    (text, part) => text.toLowerCase().includes(part.toLowerCase()),
    () => true, () => false, (pattern, id) => pattern.replace('{0}', id));
}

module.exports = { workflow, workflowJob, workflowValue };

// The `Choose runner` step of ci.yml's plan job.
function chooseRunnerStep() {
  const step = workflowJob('ci.yml', 'plan').split(/^      - /m)
    .find((text) => text.startsWith('name: Choose runner'));
  assert.ok(step, 'ci.yml has no Choose runner step');
  return step;
}

// Its `script: |` block.
function chooseRunnerScript() {
  const lines = chooseRunnerStep().split(/\r?\n/);
  const start = lines.findIndex((l) => l.trim() === 'script: |');
  assert.ok(start >= 0, 'Choose runner has no script block');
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

test('only a first push can query or use a self-hosted pool', () => {
  // These two expressions use operators shared with JS. Supply the original
  // labels even on retry, as when only the failed check is re-run.
  const condition = chooseRunnerStep().match(/^        if: \$\{\{(.*?)\}\}/m);
  const choice = workflowJob('checks.yml', 'Static').match(
    /^    runs-on: &(\S+) >-\s+\$\{\{([^}]+)\}\}/m
  );
  assert.ok(condition);
  assert.ok(choice);
  assert.equal(workflowJob('checks.yml', 'Fast').match(/^    runs-on: \*(\S+)/m)?.[1], choice[1]);
  const query = new Function('github', 'cancelled', `return (${condition[1]})`);
  const select = new Function('github', 'fromJSON', 'labels',
    `return (${choice[2].replace('inputs.runs-on', 'labels')})`);
  for (const [event_name, run_attempt, eligible] of [
    ['push', '1', true],
    ['push', '2', false],
    ['merge_group', '1', false],
    ['pull_request', '1', false],
  ]) {
    const github = { event_name, run_attempt };
    assert.equal(query(github, () => false), eligible);
    const result = select(github, JSON.parse, JSON.stringify(BATCAT));
    assert.deepEqual([result].flat(), eligible ? BATCAT : HOSTED);
  }
});

test('a landing uses our runners only when it is marked as ours and they are free', () => {
  // Give the planner a different pool so we notice if it runs on a landing.
  const runsOn = (branch, { free = true, planned = JSON.stringify(BATCAT) } = {}) => {
    const github = { event_name: 'push', ref: `refs/heads/${branch}` };
    const vars = { LANDING_RUNNER: free ? JSON.stringify(FPLAB) : '' };
    const shouldPlan = workflowValue(workflowJob('ci.yml', 'plan'), 'if', github);
    const plan = { outputs: { 'runs-on': shouldPlan ? planned : '' } };
    return JSON.parse(workflowValue(workflowJob('ci.yml', 'checks'), 'runs-on', github, plan, vars));
  };
  assert.deepEqual(runsOn('mm/queue/own-4120-ff18b28b'), FPLAB);
  assert.deepEqual(runsOn('mm/queue/OWN-4120-ff18b28b'), FPLAB);
  assert.deepEqual(runsOn('mm/queue/own-4120-ff18b28b', { free: false }), HOSTED);
  // Code of a fork may be in it, or nobody has said that there is none.
  assert.deepEqual(runsOn('mm/queue/4120-ff18b28b'), HOSTED);
  for (const branch of ['dev', 'feature', 'try/mm/queue/own-1-a']) {
    assert.deepEqual(runsOn(branch, { planned: '' }), HOSTED);
    assert.deepEqual(runsOn(branch), BATCAT);
  }
});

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
