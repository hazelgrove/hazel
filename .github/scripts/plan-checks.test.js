// Offline tests for plan-checks.js; run by Static checks with
//   node --test .github/scripts/plan-checks.test.js
'use strict';

const test = require('node:test');
const { matchesGlob } = require('node:path');
const assert = require('node:assert/strict');
const { latestVerdicts, planChecks, run, runCoverage, WORKING_BRANCHES, dispatchPreview } = require('./plan-checks.js');
// Required here so that the one file Static checks names runs these too.
const { workflow, workflowJob, workflowValue } = require('./choose-runner.test.js');
require('./report-extended.test.js');
require('./cancel-superseded.test.js');

const STATIC = 'checks / Static checks';
const FAST = 'checks / Fast checks';
const FULL = 'checks / Full tests';
const BROWSER = 'checks / Browser tests';
const COVERAGE = 'checks / Coverage';

let nextId = 1;
// A check run as listForRef returns it. `at` is minutes past a fixed epoch.
const cr = (name, conclusion, at, extra = {}) => ({
  id: extra.id ?? nextId++,
  name,
  status: conclusion === null ? 'in_progress' : 'completed',
  conclusion,
  completed_at: conclusion === null ? null : new Date(Date.UTC(2026, 0, 1, 0, at)).toISOString(),
  app: { slug: 'github-actions' },
  ...extra,
});

const ALL = {
  'run-static': 'true',
  'run-fast': 'true',
  'run-full': 'true',
  'run-browser': 'true',
  'run-coverage': 'false',
};
const BRANCH_ALL = {
  'run-static': 'true',
  'run-fast': 'true',
  'run-full': 'false',
  'run-browser': 'false',
  'run-coverage': 'false',
};
const NONE = {
  'run-static': 'false',
  'run-fast': 'false',
  'run-full': 'false',
  'run-browser': 'false',
  'run-coverage': 'false',
};

const cases = [
  {
    name: 'no prior runs: branch push runs Static and Fast',
    input: { wantFull: false, attempt: 1, checkRuns: [] },
    want: BRANCH_ALL,
  },
  {
    name: 'no prior runs: merge queue / dev also runs Full and Browser',
    input: { wantFull: true, attempt: 1, checkRuns: [] },
    want: ALL,
  },
  {
    name: 'prior passes are reused',
    input: {
      wantFull: true,
      attempt: 1,
      checkRuns: [
        cr(STATIC, 'success', 1),
        cr(FAST, 'success', 2),
        cr(FULL, 'success', 3),
        cr(BROWSER, 'success', 4),
      ],
    },
    want: NONE,
  },
  {
    name: 'Full passed before landing but Browser failed: dev still runs Browser',
    input: {
      wantFull: true,
      attempt: 1,
      checkRuns: [
        cr(STATIC, 'success', 1),
        cr(FAST, 'success', 2),
        cr(FULL, 'success', 3),
        cr(BROWSER, 'failure', 4),
      ],
    },
    want: { ...NONE, 'run-browser': 'true' },
  },
  {
    name: 'Full passed before landing but Browser was skipped, cancelled, or absent: dev runs Browser',
    input: {
      wantFull: true,
      attempt: 1,
      checkRuns: [
        cr(STATIC, 'success', 1),
        cr(FAST, 'success', 2),
        cr(FULL, 'success', 3),
        cr(BROWSER, 'skipped', 4),
      ],
    },
    want: { ...NONE, 'run-browser': 'true' },
  },
  {
    name: 'Browser passed before landing but Full failed: dev runs only Full',
    input: {
      wantFull: true,
      attempt: 1,
      checkRuns: [
        cr(STATIC, 'success', 1),
        cr(FAST, 'success', 2),
        cr(FULL, 'failure', 3),
        cr(BROWSER, 'success', 4),
      ],
    },
    want: { ...NONE, 'run-full': 'true' },
  },
  {
    name: 'partial success: only the passed check is reused',
    input: {
      wantFull: true,
      attempt: 1,
      checkRuns: [cr(STATIC, 'success', 1), cr(FAST, 'failure', 2)],
    },
    want: { ...ALL, 'run-static': 'false' },
  },
  {
    name: 'older pass + newer failure re-runs',
    input: {
      wantFull: false,
      attempt: 1,
      checkRuns: [cr(FAST, 'success', 1), cr(FAST, 'failure', 5), cr(STATIC, 'success', 1)],
    },
    want: { ...BRANCH_ALL, 'run-static': 'false' },
  },
  {
    name: 'older pass + newer failure re-runs regardless of list order',
    input: {
      wantFull: false,
      attempt: 1,
      checkRuns: [cr(FAST, 'failure', 5), cr(FAST, 'success', 1)],
    },
    want: BRANCH_ALL,
  },
  {
    name: 'older failure + newer pass is reused',
    input: {
      wantFull: false,
      attempt: 1,
      checkRuns: [cr(FAST, 'success', 9), cr(FAST, 'failure', 1)],
    },
    want: { ...BRANCH_ALL, 'run-fast': 'false' },
  },
  {
    name: 'same completed_at: the larger id is the later run',
    input: {
      wantFull: false,
      attempt: 1,
      checkRuns: [
        cr(STATIC, 'failure', 3, { id: 200 }),
        cr(STATIC, 'success', 3, { id: 100 }),
        cr(FAST, 'success', 3, { id: 400 }),
        cr(FAST, 'failure', 3, { id: 300 }),
      ],
    },
    want: { ...BRANCH_ALL, 'run-fast': 'false' },
  },
  {
    name: 'newer cancelled / timed-out run masks an older pass',
    input: {
      wantFull: true,
      attempt: 1,
      checkRuns: [
        cr(STATIC, 'success', 1),
        cr(STATIC, 'cancelled', 2),
        cr(FULL, 'success', 1),
        cr(FULL, 'timed_out', 2),
      ],
    },
    want: ALL,
  },
  {
    name: 'in-progress run is ignored, not waited on (no prior pass: run)',
    input: {
      wantFull: true,
      attempt: 1,
      checkRuns: [cr(FULL, null, 0), cr(STATIC, null, 0), cr(FAST, null, 0)],
    },
    want: ALL,
  },
  {
    name: 'in-progress run is ignored: an earlier completed pass still counts',
    input: {
      wantFull: false,
      attempt: 1,
      checkRuns: [cr(STATIC, 'success', 1), cr(STATIC, null, 0), cr(FAST, 'success', 1)],
    },
    want: NONE,
  },
  {
    name: 'queued run is ignored',
    input: {
      wantFull: false,
      attempt: 1,
      checkRuns: [{ ...cr(FAST, null, 0), status: 'queued' }],
    },
    want: BRANCH_ALL,
  },
  {
    name: 'skipped run neither passes nor hides an earlier pass',
    input: {
      wantFull: true,
      attempt: 1,
      checkRuns: [
        cr(STATIC, 'success', 1),
        cr(STATIC, 'skipped', 5),
        cr(FULL, 'skipped', 5),
      ],
    },
    want: { ...ALL, 'run-static': 'false' },
  },
  {
    name: 'neutral is not a pass',
    input: { wantFull: false, attempt: 1, checkRuns: [cr(FAST, 'neutral', 1)] },
    want: BRANCH_ALL,
  },
  {
    name: 'passes from other apps or other check names do not count',
    input: {
      wantFull: false,
      attempt: 1,
      checkRuns: [
        cr(STATIC, 'success', 1, { app: { slug: 'some-other-app' } }),
        cr('Static checks', 'success', 1),
        cr('fork / Fast checks', 'success', 1),
      ],
    },
    want: BRANCH_ALL,
  },
  {
    name: 'Full and Browser are not wanted on a branch even with no pass',
    input: { wantFull: false, attempt: 1, checkRuns: [cr(FULL, 'failure', 1), cr(BROWSER, 'failure', 1)] },
    want: BRANCH_ALL,
  },
  {
    name: 'API error (checkRuns null) runs every wanted check',
    input: { wantFull: true, attempt: 1, checkRuns: null },
    want: ALL,
  },
  {
    name: 'explicit re-run (attempt 2) runs everything despite passes',
    input: {
      wantFull: true,
      attempt: 2,
      checkRuns: [
        cr(STATIC, 'success', 1),
        cr(FAST, 'success', 1),
        cr(FULL, 'success', 1),
        cr(BROWSER, 'success', 1),
      ],
    },
    want: ALL,
  },
  {
    name: 'Coverage, where wanted, runs without a pass',
    input: { wantFull: false, wantCoverage: true, attempt: 1, checkRuns: [cr(FAST, 'success', 1)] },
    want: { ...BRANCH_ALL, 'run-fast': 'false', 'run-coverage': 'true' },
  },
  {
    name: 'a Coverage pass is reused',
    input: { wantFull: false, wantCoverage: true, attempt: 1, checkRuns: [cr(COVERAGE, 'success', 1)] },
    want: BRANCH_ALL,
  },
  {
    name: 'explicit re-run (attempt 3) on a branch still leaves Full off',
    input: { wantFull: false, attempt: 3, checkRuns: [cr(STATIC, 'success', 1)] },
    want: BRANCH_ALL,
  },
];

for (const { name, input, want } of cases) {
  test(name, () => {
    assert.deepEqual(planChecks(input).outputs, want);
  });
}

test('latestVerdicts: in-progress and queued runs never become the verdict', () => {
  const pass = cr(STATIC, 'success', 1);
  // Even with a completed_at stamped later (a re-requested run can carry one).
  const rerunning = { ...cr(STATIC, 'failure', 9), status: 'in_progress', conclusion: null };
  const queued = { ...cr(FAST, null, 0), status: 'queued' };
  const latest = latestVerdicts([pass, rerunning, queued]);
  assert.equal(latest.get(STATIC), pass);
  assert.equal(latest.has(FAST), false);
});

// run(): the github-script wrapper, with fake github/core objects.
function fakes({ runs, error }) {
  const calls = [];
  const outputs = {};
  const warnings = [];
  const github = {
    rest: { checks: { listForRef: Symbol('listForRef') } },
    paginate: async (fn, params) => {
      calls.push({ fn, params });
      if (error) throw error;
      return runs;
    },
  };
  const core = {
    info: () => {},
    warning: (m) => warnings.push(m),
    setOutput: (k, v) => {
      outputs[k] = v;
    },
  };
  const context = { repo: { owner: 'o', repo: 'r' }, sha: 'abc123' };
  return { github, core, context, calls, outputs, warnings };
}

test('run(): lists all check runs for the commit and sets outputs', async () => {
  const f = fakes({ runs: [cr(STATIC, 'success', 1)] });
  await run({ ...f, env: { WANT_FULL: 'true', GITHUB_RUN_ATTEMPT: '1' } });
  assert.equal(f.calls.length, 1);
  assert.equal(f.calls[0].fn, f.github.rest.checks.listForRef);
  assert.deepEqual(f.calls[0].params, {
    owner: 'o',
    repo: 'r',
    ref: 'abc123',
    filter: 'all',
    per_page: 100,
  });
  assert.deepEqual(f.outputs, { ...ALL, 'run-static': 'false' });
});

test('run(): API error warns and runs every wanted check', async () => {
  const err = Object.assign(new Error('rate limited'), { status: 403 });
  const f = fakes({ error: err });
  await run({ ...f, env: { WANT_FULL: 'false', GITHUB_RUN_ATTEMPT: '1' } });
  assert.equal(f.warnings.length, 1);
  assert.match(f.warnings[0], /403 rate limited/);
  assert.deepEqual(f.outputs, BRANCH_ALL);
});

test('run(): re-run attempt does not query the API', async () => {
  const f = fakes({ runs: [cr(STATIC, 'success', 1), cr(FAST, 'success', 1)] });
  await run({ ...f, env: { WANT_FULL: 'false', GITHUB_RUN_ATTEMPT: '2' } });
  assert.equal(f.calls.length, 0);
  assert.deepEqual(f.outputs, BRANCH_ALL);
});

// A PR opened after its last push gets Coverage from "Re-run all jobs".
test('run(): a re-run still looks up the PR for Coverage', async () => {
  const f = fakes({ runs: [] });
  f.github.rest.pulls = { list: async () => ({ data: [{}] }) };
  const context = { ...f.context, eventName: 'push', ref: 'refs/heads/a/b' };
  await run({ ...f, context, env: { GITHUB_RUN_ATTEMPT: '2' } });
  assert.equal(f.outputs['run-coverage'], 'true');
});

for (const { name, eventName, ref, pulls, error, want, asked } of [
  { name: 'dev push', eventName: 'push', ref: 'refs/heads/dev', want: 'true', asked: 0 },
  { name: 'branch with a PR into dev', eventName: 'push', ref: 'refs/heads/a/b', pulls: [{}], want: 'true', asked: 1 },
  { name: 'branch without one', eventName: 'push', ref: 'refs/heads/a/b', pulls: [], want: 'false', asked: 1 },
  { name: 'PR lookup fails', eventName: 'push', ref: 'refs/heads/a/b', error: new Error('no'), want: 'true', asked: 1 },
  { name: 'merge queue', eventName: 'merge_group', ref: 'refs/heads/gh-readonly-queue/dev/pr-1', want: 'false', asked: 0 },
]) {
  test(`run(): Coverage on ${name}: ${want}`, async () => {
    const f = fakes({ runs: [] });
    const queries = [];
    f.github.rest.pulls = {
      list: async (params) => {
        queries.push(params);
        if (error) throw error;
        return { data: pulls };
      },
    };
    await run({ ...f, context: { ...f.context, eventName, ref }, env: {} });
    assert.equal(f.outputs['run-coverage'], want);
    assert.equal(queries.length, asked);
    if (asked) {
      assert.deepEqual(queries[0], {
        owner: 'o',
        repo: 'r',
        head: 'o:a/b',
        base: 'dev',
        state: 'open',
        per_page: 1,
      });
    }
  });
}

// The separate planner entry point used by coverage-pr.yml.
async function onPullRequest({
  action = 'opened',
  changes,
  base = 'dev',
  head = 'o/r',
  ref = 'topic',
  attempt = '1',
  checkRuns = [],
  contentError,
  listError,
} = {}) {
  const f = fakes({});
  f.github.rest.repos = {
    getContent: async () => {
      if (contentError) throw contentError;
    },
  };
  f.github.paginate = async (fn, params) => {
    f.calls.push({ fn, params });
    if (listError) throw listError;
    return checkRuns;
  };
  const context = {
    ...f.context,
    eventName: 'pull_request',
    payload: {
      action,
      changes,
      pull_request: { base: { ref: base }, head: { ref, sha: 'head1', repo: { full_name: head } } },
    },
  };
  const env = { GITHUB_RUN_ATTEMPT: attempt };
  await runCoverage({ ...f, context, env });
  assert.deepEqual(Object.keys(f.outputs), ['run-coverage']);
  return { ...f, wanted: f.outputs['run-coverage'] };
}

for (const { name, input, want } of [
  { name: 'opened', input: {}, want: 'true' },
  { name: 'reopened', input: { action: 'reopened' }, want: 'true' },
  { name: 'working branch covered by CI', input: { ref: 'finish/a' }, want: 'false' },
  { name: 'base changed to dev', input: { action: 'edited', changes: { base: {} } }, want: 'false' },
  { name: 'base other than dev', input: { base: 'feature' }, want: 'false' },
  { name: 'fork', input: { head: 'someone/r' }, want: 'false' },
  { name: 'head without coverage.yml', input: { contentError: Object.assign(new Error('nf'), { status: 404 }) }, want: 'false' },
  { name: 'coverage.yml lookup fails', input: { contentError: new Error('no') }, want: 'true' },
  { name: 'Coverage passed', input: { checkRuns: [cr(COVERAGE, 'success', 1)] }, want: 'false' },
  { name: 'Coverage failed', input: { checkRuns: [cr(COVERAGE, 'failure', 1)] }, want: 'false' },
  { name: 'Coverage running', input: { checkRuns: [cr(COVERAGE, null, 0)] }, want: 'false' },
  {
    name: 'Coverage only skipped or cancelled',
    input: { checkRuns: [cr(COVERAGE, 'skipped', 1), cr(COVERAGE, 'cancelled', 2)] },
    want: 'true',
  },
  { name: 'only the required checks ran', input: { checkRuns: [cr(FAST, 'success', 1), cr('checks', 'skipped', 1)] }, want: 'true' },
  { name: 'runs cannot be listed', input: { listError: new Error('no') }, want: 'true' },
  { name: 're-run', input: { attempt: '2', checkRuns: [cr(COVERAGE, 'success', 1)] }, want: 'true' },
]) {
  test(`runCoverage(): ${name}: ${want}`, async () => {
    assert.equal((await onPullRequest(input)).wanted, want);
  });
}

test('runCoverage(): an event it ignores asks GitHub nothing', async () => {
  const f = await onPullRequest({ action: 'edited' });
  assert.equal(f.calls.length, 0);
});

test('CI and preview take the same PR events and restrict planning and dispatch to this repository', () => {
  for (const file of ['ci.yml', 'working-branch.yml']) {
    const yml = workflow(file);
    assert.match(yml, /^  pull_request:\s+types: \[opened, synchronize, reopened\]$/m);
    assert.match(yml, /github\.event\.pull_request\.head\.repo\.full_name == github\.repository/);
    assert.doesNotMatch(yml, /pull_request_target/);
  }
  assert.match(workflow('coverage-pr.yml'), /^    types: \[opened, reopened\]\s+branches: \[dev\]$/m);
  assert.match(workflowJob('coverage-pr.yml', 'plan'), /\.runCoverage\(/);
  assert.match(workflowJob('working-branch.yml', 'dispatch'), /\.dispatchPreview\(/);
  assert.doesNotMatch(workflow('working-branch.yml'), /secrets/);
  assert.match(workflow('deploy.yml'), /^  workflow_dispatch: *$/m);
});

test('CI passes the PR head to both checks and Coverage', () => {
  assert.match(workflowJob('ci.yml', 'plan'), /working: \$\{\{ steps\.plan\.outputs\.working \}\}/);
  for (const job of ['checks', 'coverage']) {
    assert.match(workflowJob('ci.yml', job), /ref: \$\{\{ github\.event\.pull_request\.head\.sha \}\}/);
  }
  for (const job of ['Static', 'Fast']) {
    assert.match(workflowJob('checks.yml', job), /checkout@\S+\s+with:\s+ref: \$\{\{ inputs\.ref \}\}/);
  }
});

// Every branch ignored on push except the merge queue must get both workflows on a PR.
function ignoredPushPatterns(file) {
  const block = workflow(file).split(/^    branches-ignore:\s*$/m)[1].split(/^ {0,4}\S/m)[0];
  return block.split('\n').map((line) => line.trim())
    .filter((line) => line && !line.startsWith('#'))
    .map((line) => JSON.parse(line.replace(/^- /, '')));
}

for (const file of ['ci.yml', 'deploy.yml']) {
  test(`${file} ignores exactly the queue and working branches`, () => {
    assert.deepEqual(ignoredPushPatterns(file), ['gh-readonly-queue/**', ...WORKING_BRANCHES]);
  });
}

// The guard must skip the call itself. GitHub then reports only "checks";
// skipping inside checks.yml would pass both required names on an untested head.
const ciJob = (name) => workflowJob('ci.yml', name);
function callsChecks(event_name, outputs, result = 'success') {
  const job = workflowJob('ci.yml', 'checks');
  assert.match(job, /uses: \.\/\.github\/workflows\/checks.yml/);
  return workflowValue(job, 'if', { event_name }, { result, outputs });
}

const local = { full_name: 'o/r', fork: false };
function prFixture(ref, { repo = local, current, runs = [], base = 'dev', error } = {}) {
  const f = fakes({ runs, error });
  const pr = { number: 12, head: { ref, repo, sha: 'head1' }, base: { ref: base } };
  f.context.eventName = 'pull_request';
  f.context.ref = 'refs/pull/12/merge';
  f.context.payload = { pull_request: pr };
  const dispatches = [];
  f.github.rest.actions = { createWorkflowDispatch: async (params) => dispatches.push(params) };
  f.github.rest.pulls = {
    get: async (params) => {
      assert.deepEqual(params, { owner: 'o', repo: 'r', pull_number: 12 });
      return { data: { state: 'open', ...pr, ...current } };
    },
  };
  return { ...f, dispatches };
}

async function workingPR(ref, options) {
  const f = prFixture(ref, options);
  await run({ ...f, env: {} });
  await dispatchPreview(f);
  return { ...f, checks: callsChecks('pull_request', f.outputs) };
}

for (const ref of ['finish/a/b', 'topic/a.partial-1', 'mm/suggested/a/b', 'tyvars', 'small-merge-2']) {
  test(`checks the PR head and dispatches only its preview for ${ref}`, async () => {
    const f = await workingPR(ref);
    const github = prEvent(f.context.payload.pull_request);
    assert.ok(workflowValue(workflowJob('ci.yml', 'plan'), 'if', github));
    assert.ok(workflowValue(workflowJob('working-branch.yml', 'dispatch'), 'if', github));
    assert.equal(f.checks, true);
    assert.equal(f.calls[0].params.ref, 'head1');
    assert.deepEqual(f.outputs, { ...BRANCH_ALL, 'run-coverage': 'true', working: 'true' });
    assert.deepEqual(f.dispatches, [{ owner: 'o', repo: 'r', workflow_id: 'deploy.yml', ref }]);
  });
}

test('working PR outside dev reuses only real passes on its head and omits Coverage', async () => {
  const f = await workingPR('finish/a', {
    base: 'feature', runs: [cr(STATIC, 'success', 1), cr(FAST, 'skipped', 2)],
  });
  assert.deepEqual(f.outputs, { ...BRANCH_ALL, 'run-static': 'false', working: 'true' });
});

test('working PR still runs both checks if listing verdicts fails', async () => {
  const f = await workingPR('finish/a', { error: new Error('rate limited') });
  assert.deepEqual(f.outputs, { ...BRANCH_ALL, 'run-coverage': 'true', working: 'true' });
});

test('without a plan only pushes and the queue can call checks.yml', () => {
  // A status function overrides the implicit success() after a skipped job.
  assert.match(ciJob('checks'), /!cancelled\(\)/);
  for (const result of ['skipped', 'failure']) {
    assert.equal(callsChecks('pull_request', {}, result), false);
    assert.equal(callsChecks('pull_request', { working: 'true' }, result), false);
    assert.equal(callsChecks('push', {}, result), true);
    assert.equal(callsChecks('merge_group', {}, result), true);
  }
});

async function ignored(ref, options) {
  const f = await workingPR(ref, options);
  assert.equal(f.checks, false, ref);
  assert.deepEqual(f.calls, []);
  assert.deepEqual(f.dispatches, []);
  assert.deepEqual(f.outputs, {});
}

test('ordinary branches, queue branches, forks and deleted heads get no such call or preview', async () => {
  for (const ref of ['try/a', 'dev', 'mm/queue/own-1', 'finish', 'Finish/a', 'x.partial-a/b', 'xpartial-y',
    'mm/suggested', 'tyvars/a', 'small-merge-a/b', 'gh-readonly-queue/dev/a.partial-1']) {
    await ignored(ref);
  }
  await ignored('finish/a', { repo: { full_name: 'fork/r' } });
  await ignored('finish/a', { repo: null });
});

test('a delayed PR event cannot check or deploy a closed or superseded head', async () => {
  for (const current of [
    { state: 'closed' },
    { head: { ref: 'finish/a', sha: 'head1', repo: null } },
    { head: { ref: 'finish/a', sha: 'head2', repo: local } },
    { head: { ref: 'finish/b', sha: 'head1', repo: local } },
  ]) {
    await ignored('finish/a', { current });
  }
});

// Exercise the caller as well as the planner. A skipped plan supplies no
// outputs, which is exactly what the landing queue relies on.
function ciJobs(github, planned, outputs) {
  const plan = planned ? { result: 'success', outputs } : { result: 'skipped', outputs: {} };
  const value = (job, key = 'if') => workflowValue(ciJob(job), key, github, plan);
  const jobs = planned ? ['plan'] : [];
  if (value('checks')) {
    for (const check of ['static', 'fast', 'full', 'browser']) {
      if (value('checks', `run-${check}`)) jobs.push(check);
    }
  }
  if (value('coverage')) jobs.push('coverage');
  if (value('cancel-superseded')) jobs.push('cancel');
  return jobs;
}

for (const [branch, want] of [
  ['topic', ['plan', 'static', 'fast', 'cancel', 'preview']],
  ['finish/x', []],
  ['dev', ['plan', 'static', 'fast', 'full', 'browser', 'coverage', 'preview']],
  ['mm/queue/x', ['static', 'fast', 'preview']],
  ['mm/queue/own-x', ['static', 'fast', 'preview']],
  ['merge_group', ['plan', 'static', 'fast', 'full', 'browser']],
]) {
  test(`event: ${branch === 'merge_group' ? branch : 'push to ' + branch}`, async () => {
    const group = branch === 'merge_group';
    const pushed = (file) => !group && !ignoredPushPatterns(file)
      .some((pattern) => matchesGlob(branch, pattern));
    const jobs = [];
    if (group ? /^  merge_group:$/m.test(workflow('ci.yml')) : pushed('ci.yml')) {
      const ref = 'refs/heads/' + (group ? 'gh-readonly-queue/dev/pr-1' : branch);
      const github = { event_name: group ? 'merge_group' : 'push', ref, run_attempt: 1 };
      const planned = workflowValue(ciJob('plan'), 'if', github);
      const f = fakes({ runs: [] });
      if (planned) {
        f.github.rest.pulls = { list: async () => ({ data: [] }) };
        const context = { ...f.context, eventName: github.event_name, ref };
        const env = { WANT_FULL: String(workflowValue(ciJob('plan'), 'WANT_FULL', github)) };
        await run({ ...f, context, env });
      }
      jobs.push(...ciJobs(github, planned, f.outputs));
    }
    if (pushed('deploy.yml')) jobs.push('preview');
    assert.deepEqual(jobs, want);
  });
}

function prEvent(pr) {
  return {
    event_name: 'pull_request', ref: 'refs/pull/12/merge', head_ref: pr.head.ref,
    event: { pull_request: pr }, repository: 'o/r', run_attempt: 1,
  };
}

function takesAction(file, action) {
  const types = workflow(file).match(/^  pull_request:\n(?:    #.*\n)*    types: \[([^\]]+)\]/m);
  assert.ok(types, file);
  return types[1].split(', ').includes(action);
}

// A base change and a title/body change are both "edited" on GitHub.
const workingJobs = ['plan', 'static', 'fast', 'coverage', 'cancel', 'preview'];
for (const [source, ref, repo, open, sync] of [
  ['working', 'finish/x', local, workingJobs, workingJobs],
  ['ordinary', 'topic', local, ['coverage'], []],
  ['fork', 'finish/x', { full_name: 'other/r', fork: true }, ['fork checks'], ['fork checks']],
]) {
  for (const [label, want] of [
    ['opened', open], ['synchronize', sync], ['reopened', open], ['edited', []], ['retargeted', []],
  ]) {
    test(`event: ${source} PR ${label}`, async () => {
      const action = label === 'retargeted' ? 'edited' : label;
      const takes = (file) => takesAction(file, action);
      const f = prFixture(ref, { repo });
      f.context.payload.action = action;
      const github = prEvent(f.context.payload.pull_request);
      const jobs = [];
      if (takes('ci.yml')) {
        const planned = workflowValue(ciJob('plan'), 'if', github);
        const env = { WANT_FULL: String(workflowValue(ciJob('plan'), 'WANT_FULL', github)) };
        if (planned) await run({ ...f, env });
        jobs.push(...ciJobs(github, planned, f.outputs));
      }
      if (takes('coverage-pr.yml') && workflowValue(workflowJob('coverage-pr.yml', 'plan'), 'if', github)) {
        const gap = await onPullRequest({ action, ref, head: repo.full_name });
        if (workflowValue(workflowJob('coverage-pr.yml', 'coverage'), 'if', github, gap)) jobs.push('coverage');
      }
      if (takes('working-branch.yml') && workflowValue(workflowJob('working-branch.yml', 'dispatch'), 'if', github)) {
        await dispatchPreview(f);
        if (f.dispatches.length) jobs.push('preview');
      }
      if (takes('fork-ci.yml') && workflowValue(workflowJob('fork-ci.yml', 'checks'), 'if', github)) {
        jobs.push('fork checks');
      }
      assert.deepEqual(jobs, want);
    });
  }
}

test('only accepted first attempts share checks and coverage groups for a PR', () => {
  const github = prEvent({ number: 12, head: { ref: 'finish/x' } });
  const group = (text, run_id, run_attempt = 1) =>
    workflowValue(text, 'group', { ...github, run_id, run_attempt });
  assert.notEqual(group(workflow('ci.yml'), 1), group(workflow('ci.yml'), 2));
  assert.notEqual(group(ciJob('checks'), 1), group(ciJob('coverage'), 1));
  for (const name of ['checks', 'coverage']) {
    const job = ciJob(name);
    assert.match(job, /^    needs: plan$/m);
    assert.match(job, /^      cancel-in-progress: true$/m);
    assert.equal(group(job, 1), group(job, 2));
    assert.notEqual(group(job, 1), group(job, 2, 2));
    assert.notEqual(group(job, 1), workflowValue(job, 'group', prEvent({ number: 13, head: { ref: 'finish/x' } })));
  }
  assert.match(ciJob('cancel-superseded'), /^    needs: plan$/m);
  const rejected = { result: 'success', outputs: {} };
  for (const job of ['checks', 'coverage', 'cancel-superseded']) {
    assert.equal(workflowValue(ciJob(job), 'if', github, rejected), false);
  }
  const accepted = { result: 'success', outputs: { working: 'true' } };
  assert.equal(workflowValue(ciJob('cancel-superseded'), 'if', { ...github, run_attempt: 2 }, accepted), false);
});

test('dev keeps the current run and only the newest pending landing', () => {
  const ci = workflow('ci.yml');
  const push = { event_name: 'push', ref: 'refs/heads/dev', run_id: 1 };
  assert.equal(workflowValue(ci, 'group', push), workflowValue(ci, 'group', { ...push, run_id: 2 }));
  assert.equal(workflowValue(ci, 'cancel-in-progress', push), false);
});

test('Browser tests in checks.yml run only when requested, fail red everywhere, and build once', () => {
  const browser = workflowJob('checks.yml', 'Browser');
  const full = workflowJob('checks.yml', 'Full');
  assert.match(browser, /^    name: Browser tests$/m);
  assert.match(browser, /^    runs-on: ubuntu-latest$/m);
  // Failures must be red everywhere: no continue-on-error anywhere in the job.
  assert.doesNotMatch(browser, /\bcontinue-on-error\b/);
  // Browser runs beside Full, never blocking or waiting on it.
  assert.doesNotMatch(browser, /^    needs:/m);
  assert.doesNotMatch(full, /\bBrowser\b/);

  for (const [runBrowser, cancelled, expected] of [
    [true, false, true],
    [false, false, false],
    [true, true, false],
  ]) {
    assert.equal(
      workflowValue(browser, 'if', {}, {}, {}, { 'run-browser': runBrowser }, cancelled),
      expected
    );
  }

  // Build release once, then invoke node test/run_browser.js directly (not make test-browser).
  const steps = browser.split(/^      - /m);
  const buildStep = steps.find((s) => s.startsWith('name: Build release'));
  const runStep = steps.find((s) => s.startsWith('name: Run browser tests'));
  assert.ok(buildStep, 'Browser job has a Build release step');
  assert.ok(runStep, 'Browser job has a Run browser tests step');
  assert.match(buildStep, /dune build src --profile release/);
  assert.match(runStep, /^\s*run: node test\/run_browser\.js$/m);
  assert.doesNotMatch(runStep, /make test-browser|dune|DUNE_CACHE/);
});

test('ci.yml wires run-browser independently of run-full and checks refs/heads/dev on plan failure', () => {
  assert.match(ciJob('plan'), /run-browser: \$\{\{ steps\.plan\.outputs\.run-browser \}\}/);
  const checks = ciJob('checks');

  // Plan succeeded: run-full and run-browser are controlled independently.
  const devPush = { event_name: 'push', ref: 'refs/heads/dev' };
  const fullOnlyPassed = { result: 'success', outputs: { 'run-full': 'false', 'run-browser': 'true' } };
  assert.equal(workflowValue(checks, 'run-full', devPush, fullOnlyPassed), false);
  assert.equal(workflowValue(checks, 'run-browser', devPush, fullOnlyPassed), true);
  const bothPassed = { result: 'success', outputs: { 'run-full': 'false', 'run-browser': 'false' } };
  assert.equal(workflowValue(checks, 'run-browser', devPush, bothPassed), false);

  // Plan failed: fall back to running Browser on merge_group and refs/heads/dev only
  // (never on a tag named dev or an ordinary branch).
  const failedPlan = { result: 'failure', outputs: {} };
  for (const [github, expected] of [
    [{ event_name: 'merge_group', ref: 'refs/heads/gh-readonly-queue/dev/pr-1' }, true],
    [{ event_name: 'push', ref: 'refs/heads/dev' }, true],
    [{ event_name: 'push', ref: 'refs/tags/dev' }, false],
    [{ event_name: 'push', ref: 'refs/heads/topic' }, false],
  ]) {
    assert.equal(workflowValue(checks, 'run-browser', github, failedPlan), expected);
  }
});

test('pre-land-full-tests.yml runs Full and Browser tests; fork-ci.yml disables both', () => {
  const preLand = workflowJob('pre-land-full-tests.yml', 'checks');
  assert.match(preLand, /^      run-static: false$/m);
  assert.match(preLand, /^      run-fast: false$/m);
  assert.match(preLand, /^      run-full: true$/m);
  assert.match(preLand, /^      run-browser: true$/m);

  const fork = workflowJob('fork-ci.yml', 'checks');
  assert.match(fork, /^      run-full: false$/m);
  assert.match(fork, /^      run-browser: false$/m);
});
