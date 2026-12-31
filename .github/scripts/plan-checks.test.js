// Offline tests for plan-checks.js; run by Static checks with
//   node --test .github/scripts/plan-checks.test.js
'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const { latestVerdicts, planChecks, run, WORKING_BRANCHES, dispatchWorkingBranch } = require('./plan-checks.js');
// Required here so that the one file Static checks names runs these too.
require('./choose-runner.test.js');
require('./report-extended.test.js');
require('./cancel-superseded.test.js');

const STATIC = 'checks / Static checks';
const FAST = 'checks / Fast checks';
const FULL = 'checks / Full tests';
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

const ALL = { 'run-static': 'true', 'run-fast': 'true', 'run-full': 'true', 'run-coverage': 'false' };
const BRANCH_ALL = { 'run-static': 'true', 'run-fast': 'true', 'run-full': 'false', 'run-coverage': 'false' };
const NONE = { 'run-static': 'false', 'run-fast': 'false', 'run-full': 'false', 'run-coverage': 'false' };

const cases = [
  {
    name: 'no prior runs: branch push runs Static and Fast',
    input: { wantFull: false, attempt: 1, checkRuns: [] },
    want: BRANCH_ALL,
  },
  {
    name: 'no prior runs: merge queue / dev also runs Full',
    input: { wantFull: true, attempt: 1, checkRuns: [] },
    want: ALL,
  },
  {
    name: 'prior passes are reused',
    input: {
      wantFull: true,
      attempt: 1,
      checkRuns: [cr(STATIC, 'success', 1), cr(FAST, 'success', 2), cr(FULL, 'success', 3)],
    },
    want: NONE,
  },
  {
    name: 'partial success: only the passed check is reused',
    input: {
      wantFull: true,
      attempt: 1,
      checkRuns: [cr(STATIC, 'success', 1), cr(FAST, 'failure', 2)],
    },
    want: { 'run-static': 'false', 'run-fast': 'true', 'run-full': 'true', 'run-coverage': 'false' },
  },
  {
    name: 'older pass + newer failure re-runs',
    input: {
      wantFull: false,
      attempt: 1,
      checkRuns: [cr(FAST, 'success', 1), cr(FAST, 'failure', 5), cr(STATIC, 'success', 1)],
    },
    want: { 'run-static': 'false', 'run-fast': 'true', 'run-full': 'false', 'run-coverage': 'false' },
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
    want: { 'run-static': 'true', 'run-fast': 'false', 'run-full': 'false', 'run-coverage': 'false' },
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
    want: { 'run-static': 'true', 'run-fast': 'false', 'run-full': 'false', 'run-coverage': 'false' },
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
    want: { 'run-static': 'false', 'run-fast': 'true', 'run-full': 'true', 'run-coverage': 'false' },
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
    name: 'Full is not wanted on a branch even with no pass',
    input: { wantFull: false, attempt: 1, checkRuns: [cr(FULL, 'failure', 1)] },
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
      checkRuns: [cr(STATIC, 'success', 1), cr(FAST, 'success', 1), cr(FULL, 'success', 1)],
    },
    want: ALL,
  },
  {
    name: 'Coverage, where wanted, runs without a pass',
    input: { wantFull: false, wantCoverage: true, attempt: 1, checkRuns: [cr(FAST, 'success', 1)] },
    want: { 'run-static': 'true', 'run-fast': 'false', 'run-full': 'false', 'run-coverage': 'true' },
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
  assert.deepEqual(f.outputs, { 'run-static': 'false', 'run-fast': 'true', 'run-full': 'true', 'run-coverage': 'false' });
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
  { name: 'dispatched PR into dev', eventName: 'workflow_dispatch', ref: 'refs/heads/finish/a', pulls: [{}], want: 'true', asked: 1 },
  { name: 'dispatch without a PR into dev', eventName: 'workflow_dispatch', ref: 'refs/heads/finish/a', pulls: [], want: 'false', asked: 1 },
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
        head: `o:${ref.slice('refs/heads/'.length)}`,
        base: 'dev',
        state: 'open',
        per_page: 1,
      });
    }
  });
}

// run() on a pull_request event, which coverage-pr.yml asks about.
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
  await run({ ...f, context, env });
  assert.deepEqual(Object.keys(f.outputs), ['run-coverage']);
  return { ...f, wanted: f.outputs['run-coverage'] };
}

for (const { name, input, want } of [
  { name: 'opened', input: {}, want: 'true' },
  { name: 'reopened', input: { action: 'reopened' }, want: 'true' },
  { name: 'working branch covered by CI', input: { ref: 'finish/a' }, want: 'false' },
  { name: 'working branch retargeted to dev', input: { ref: 'finish/a', action: 'edited', changes: { base: {} } }, want: 'true' },
  { name: 'base changed to dev', input: { action: 'edited', changes: { base: {} } }, want: 'true' },
  { name: 'title or text edited', input: { action: 'edited', changes: { title: {} } }, want: 'false' },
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
  test(`run(): pull request, ${name}: ${want}`, async () => {
    assert.equal((await onPullRequest(input)).wanted, want);
  });
}

test('run(): pull request, an event it ignores asks GitHub nothing', async () => {
  const f = await onPullRequest({ action: 'edited', changes: { body: {} } });
  assert.equal(f.calls.length, 0);
});

const workflow = (file) => fs.readFileSync(path.join(__dirname, '../workflows', file), 'utf8');

test('only same-repository PR events can start the dispatch job', () => {
  const yml = workflow('working-branch.yml');
  assert.match(yml, /^  pull_request:\s+types: \[opened, synchronize, reopened\]$/m);
  assert.match(yml, /^    if: \$\{\{ github\.event\.pull_request\.head\.repo\.full_name == github\.repository \}\}$/m);
  assert.doesNotMatch(yml, /secrets|pull_request_target/);
});

// Every branch ignored on push except the merge queue must get both workflows on a PR.
for (const file of ['ci.yml', 'deploy.yml']) {
  test(`${file} accepts dispatch and ignores exactly the queue and working branches`, () => {
    const yml = workflow(file);
    assert.match(yml, /^  workflow_dispatch: *$/m);
    const block = yml.split(/^    branches-ignore:\s*$/m)[1].split(/^  \S/m)[0];
    const patterns = block.split('\n').map((line) => line.trim())
      .filter((line) => line && !line.startsWith('#'))
      .map((line) => JSON.parse(line.replace(/^- /, '')));
    assert.deepEqual(patterns, ['gh-readonly-queue/**', ...WORKING_BRANCHES]);
  });
}

async function dispatch(ref, repo, calls, failCI = false, current = {}) {
  const context = {
    repo: { owner: 'o', repo: 'r' },
    ref: 'refs/pull/12/merge',
    payload: { pull_request: { number: 12, head: { ref, repo, sha: 'head1' } } },
  };
  const actions = {
    createWorkflowDispatch: async (params) => {
      calls.push(params);
      if (failCI && params.workflow_id === 'ci.yml') throw new Error('CI unavailable');
    },
  };
  const pulls = {
    get: async (params) => {
      assert.deepEqual(params, { owner: 'o', repo: 'r', pull_number: 12 });
      return { data: { state: 'open', ...context.payload.pull_request, ...current } };
    },
  };
  await dispatchWorkingBranch({ context, github: { rest: { actions, pulls } } });
}

const local = { full_name: 'o/r' };
for (const ref of ['finish/a/b', 'topic/a.partial-1', 'mm/suggested/a/b', 'tyvars', 'small-merge-2']) {
  test(`dispatches CI and preview for the PR head ${ref}`, async () => {
    const calls = [];
    await dispatch(ref, local, calls);
    assert.deepEqual(calls, [
      { owner: 'o', repo: 'r', workflow_id: 'ci.yml', ref },
      { owner: 'o', repo: 'r', workflow_id: 'deploy.yml', ref },
    ]);
  });
}

test('no dispatch for ordinary branches, queue branches, forks or deleted heads', async () => {
  const calls = [];
  for (const ref of ['try/a', 'finish', 'Finish/a', 'x.partial-a/b', 'xpartial-y',
    'mm/suggested', 'tyvars/a', 'small-merge-a/b', 'gh-readonly-queue/dev/a.partial-1']) {
    await dispatch(ref, local, calls);
  }
  await dispatch('finish/a', { full_name: 'fork/r' }, calls);
  await dispatch('finish/a', null, calls);
  assert.deepEqual(calls, []);
});

test('a rejected CI dispatch fails the job but still tries the preview', async () => {
  const calls = [];
  await assert.rejects(dispatch('finish/a', local, calls, true), /CI unavailable/);
  assert.equal(calls[1].workflow_id, 'deploy.yml');
});

test('a delayed PR event cannot dispatch a closed or superseded head', async () => {
  const calls = [];
  for (const current of [
    { state: 'closed' },
    { head: { ref: 'finish/a', sha: 'head2' } },
    { head: { ref: 'finish/b', sha: 'head1' } },
  ]) {
    await dispatch('finish/a', local, calls, false, current);
  }
  assert.deepEqual(calls, []);
});
