// Offline tests for choose-runner.js and for the workflow expressions that say
// who may use our runners. plan-checks.test.js requires this file, so Static
// checks runs it.
'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const { execFileSync } = require('node:child_process');
const { run, packagesHash, PACKAGE_FILES } = require('./choose-runner.js');

const workflow = (file) => fs.readFileSync(path.join(__dirname, '../workflows', file), 'utf8');

function workflowJob(file, name) {
  const yml = workflow(file);
  const job = yml.split(new RegExp(`^  ${name}:\\r?$`, 'm'))[1];
  assert.ok(job, `${file} has no ${name} job`);
  return job.split(/^  \S/m)[0];
}

// Evaluate the workflow expressions whose operators are shared with JS.
// Actions folds case for string functions and allows hyphens in output/input names.
function workflowValue(text, key, github, plan, vars, inputs, isCancelled = false) {
  const match = text.match(new RegExp(`^ +${key}: (?:>-\\s+)?\\$\\{\\{([\\s\\S]*?)\\}\\}`, 'm'));
  assert.ok(match, `missing expression for ${key}`);
  const expression = match[1]
    .replace(/\.outputs\.([\w-]+)/g, ".outputs['$1']")
    .replace(/\binputs\.([\w-]+)/g, "inputs['$1']");
  const evaluate = new Function('github', 'needs', 'vars', 'inputs', 'startsWith', 'contains',
    'always', 'cancelled', 'format', `return (${expression})`);
  return evaluate(github, { plan }, vars, inputs,
    (text, start) => text.toLowerCase().startsWith(start.toLowerCase()),
    (text, part) => text.toLowerCase().includes(part.toLowerCase()),
    () => true, () => isCancelled, (pattern, id) => pattern.replace('{0}', id));
}

module.exports = { workflow, workflowJob, workflowValue };

// The `Choose runner` step of a workflow's plan job.
function chooseRunnerStep(file) {
  const step = workflowJob(file, 'plan').split(/^      - /m)
    .find((text) => text.startsWith('name: Choose runner'));
  assert.ok(step, `${file} has no Choose runner step`);
  return step;
}

const IPHITO = ['iphito-push', `hazel-tc-${packagesHash()}`];
const IPHITO_FULL = ['iphito-full', `hazel-tc-${packagesHash()}`];
const BATCAT = ['self-hosted', 'Linux', 'ARM64', 'batcat'];
const FPLAB = ['self-hosted', 'Linux', 'X64', 'fplab'];
const HOSTED = ['ubuntu-24.04-arm'];

test('only a first push can query or use a self-hosted pool', () => {
  // These two expressions use operators shared with JS. Supply the original
  // labels even on retry, as when only the failed check is re-run.
  const condition = chooseRunnerStep('ci.yml').match(/^        if: \$\{\{(.*?)\}\}/m);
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

test('full tests use our runners only on a first run started for code of ours', () => {
  const step = chooseRunnerStep('pre-land-full-tests.yml');
  const checks = workflowJob('pre-land-full-tests.yml', 'checks');
  const full = workflowJob('checks.yml', 'FullPart');
  const select = new Function(
    'github',
    'inputs',
    'fromJSON',
    `return (${full.match(/^    runs-on: >-\s+\$\{\{([^}]+)\}\}/m)[1].replace('inputs.full-runs-on', "inputs['full-runs-on']")})`
  );
  // Check the workflow's query guard and its fallback output wiring.
  for (const [run_attempt, branch, eligible] of [
    ['1', 'feature', true],
    ['1', 'mm/queue/own-4120-ff18b28b', true],
    ['2', 'feature', false],
    ['1', 'mm/queue/4120-ff18b28b', false],
    ['1', 'dev', false],
  ]) {
    const github = { event_name: 'workflow_dispatch', run_attempt, ref: `refs/heads/${branch}` };
    const asks = workflowValue(step, 'if', github);
    assert.equal(asks, eligible);
    const plan = { outputs: { 'runs-on': asks ? JSON.stringify(IPHITO_FULL) : '' } };
    const passed = workflowValue(checks, 'full-runs-on', github, plan);
    assert.deepEqual(JSON.parse(passed), eligible ? IPHITO_FULL : HOSTED);
  }
  // Check FullPart's own guard with the original self-hosted labels still
  // supplied, as when only a failed part is re-run.
  for (const [event_name, run_attempt, branch, eligible] of [
    ['workflow_dispatch', '1', 'feature', true],
    ['workflow_dispatch', '1', 'dev', false],
    ['workflow_dispatch', '2', 'feature', false],
    ['push', '1', 'feature', false],
    ['merge_group', '1', 'feature', false],
    ['pull_request', '1', 'feature', false],
  ]) {
    const github = { event_name, run_attempt, ref: `refs/heads/${branch}` };
    const inputs = { 'full-runs-on': JSON.stringify(IPHITO_FULL) };
    assert.deepEqual([select(github, inputs, JSON.parse)].flat(), eligible ? IPHITO_FULL : HOSTED);
  }
});

test('the hash of the packages is the one that the runners are labelled with', () => {
  // The command that the program on iphito runs.
  const expected = execFileSync('bash', ['-c',
    `git ls-tree -r HEAD -- "$@" | awk '{print $3" "$4}' | LC_ALL=C sort | (sha256sum 2>/dev/null || shasum -a 256) | cut -c1-12`,
    'bash', ...PACKAGE_FILES], { cwd: path.join(__dirname, '../..'), encoding: 'utf8' }).trim();
  assert.match(expected, /^[0-9a-f]{12}$/);
  assert.equal(packagesHash(), expected);
});

test('PACKAGE_FILES matches the files hashed by setup-hazel-toolchain', () => {
  const action = fs.readFileSync(
    path.join(__dirname, '../actions/setup-hazel-toolchain/action.yml'),
    'utf8'
  );
  const match = action.match(/hashFiles\(([^)]+)\)/);
  assert.ok(match, 'setup-hazel-toolchain has no hashFiles(...)');
  const files = [...match[1].matchAll(/'([^']+)'/g)].map((m) => m[1].replace(/\/\*\*$/, ''));
  assert.deepEqual(PACKAGE_FILES, files);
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

// Runs the choice against `pages` of runners and returns the chosen labels.
async function choose({
  pages = [[]],
  kind = 'push',
  needed = 2,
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
  await run({ core, context: { repo: { owner: 'o', repo: 'r' } }, kind, needed, token, fetch });
  return { runsOn: JSON.parse(outputs['runs-on']), warnings, requests };
}

const cases = [
  [
    'iphito is preferred when all pools qualify',
    [...runners(2, FPLAB), ...runners(2, BATCAT), ...runners(2, IPHITO)],
    IPHITO,
  ],
  ['batcat when iphito is one short', [...runners(1, IPHITO), ...runners(2, BATCAT)], BATCAT],
  [
    'hosted when iphito has other packages installed',
    runners(2, ['iphito-push', 'hazel-tc-000000000000']),
    HOSTED,
  ],
  ['a push leaves the runners of full tests alone', runners(4, IPHITO_FULL), HOSTED],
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
  for (const pool of [IPHITO, BATCAT, FPLAB]) {
    const r = await choose({ pages: [runners(1, pool)], needed: 1 });
    assert.deepEqual(r.runsOn, pool);
  }
});

test('choose-runner: full tests take four runners of their own pool or none', async () => {
  const full = { kind: 'full', needed: 4 };
  const four = await choose({ pages: [runners(4, IPHITO_FULL)], ...full });
  assert.deepEqual(four.runsOn, IPHITO_FULL);
  for (const listed of [runners(3, IPHITO_FULL), runners(4, IPHITO), runners(4, BATCAT)]) {
    const r = await choose({ pages: [listed], ...full });
    assert.deepEqual(r.runsOn, HOSTED);
  }
});

test('choose-runner: no planned check means no query', async () => {
  const r = await choose({ pages: [runners(2, BATCAT)], needed: 0 });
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
