// Offline tests for report-extended.js. plan-checks.test.js requires this file,
// so Static checks runs it.
'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { run } = require('./report-extended.js');

const JOB = 'Extended property tests, seed ';
const STEP = 'Run the suite in long mode';

const escape = (s) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
const counterexample = (input, steps = 3) =>
  `test \`p\`\nfailed on ≥ ${steps} cases:\n${input} (after ${steps} shrink steps)`;
// A report of a passing test and of `failures`, details by test name.
const report = (failures) =>
  '<testsuites><testsuite errors="1" failures="0"><testcase name="fine" classname="G"/>' +
  Object.entries(failures).map(([name, detail]) =>
    `<testcase name="${name}" classname="G"><error message="test crashed">` +
    `${escape(detail)}</error></testcase>`).join('') +
  '</testsuite></testsuites>';

// Runs the script on `seeds`: by seed, how its suite step ended (null if its job
// died) and its report, if there is one. `refuse` names the calls GitHub denies.
async function reportOn(seeds, { open = [], refuse = [], pr = false } = {}) {
  const results = fs.mkdtempSync(path.join(os.tmpdir(), 'report-extended-'));
  for (const [seed, { xml }] of Object.entries(seeds)) {
    if (xml === undefined) continue;
    const dir = path.join(results, `extended-tests-junit-${seed}`);
    fs.mkdirSync(dir);
    fs.writeFileSync(path.join(dir, 'junit_tests.xml'), xml);
  }
  const seen = { created: [], comments: [], notices: [], warnings: [], summary: '' };
  const call = (name, answer) => async (params) => {
    if (refuse.includes(name)) throw Object.assign(new Error('refused'), { status: 403 });
    return { data: answer(params) };
  };
  const github = {
    paginate: async (fn, params) => (await fn(params)).data,
    rest: {
      actions: {
        listJobsForWorkflowRunAttempt: call('jobs', (params) => {
          assert.deepEqual([params.run_id, params.attempt_number], [7, 2]);
          return {
            jobs: Object.entries(seeds).map(([seed, { outcome }]) => ({
              name: JOB + seed,
              conclusion: 'failure',
              steps: [{ name: STEP, conclusion: outcome }],
            })),
          };
        }),
      },
      issues: {
        listForRepo: call('list', () => [...open]),
        create: call('create', (issue) => {
          seen.created.push(issue);
          return { ...issue, number: 100 + seen.created.length };
        }),
        createComment: call('comment', (comment) => seen.comments.push(comment)),
      },
    },
  };
  const core = {
    notice: (m) => seen.notices.push(m),
    warning: (m) => seen.warnings.push(m),
    summary: {
      addRaw(text) {
        seen.summary += `${text}\n`;
        return this;
      },
      write: async () => {},
    },
  };
  const context = { repo: { owner: 'o', repo: 'r' }, serverUrl: 'https://github.test', runId: 7 };
  const runs = Object.keys(seeds).map((seed) => ({ seed, repro: `replay ${seed}` }));
  const env = { RUNS: JSON.stringify(runs), FACTOR: '25', GITHUB_RUN_ATTEMPT: '2' };
  if (pr) {
    env.PR_SEED = '1';
    env.DEV_SHA = 'abc123';
    if (seeds[1].xml !== undefined) {
      fs.writeFileSync(path.join(results, 'old-laws.xml'), seeds[1].xml);
    }
  }
  await run({ github, context, core, env, results });
  return seen;
}

const pass = { outcome: 'success', xml: report({}) };
const fail = (failures) => ({ outcome: 'failure', xml: report(failures) });
const count = (text, part) => text.split(part).length - 1;

test('the workflow has the job and step names that the script looks up', () => {
  const yml = fs.readFileSync(path.join(__dirname, '../workflows/extended-tests.yml'), 'utf8');
  assert.ok(yml.includes(`name: ${JOB}\${{ matrix.run.seed }}\n`));
  assert.ok(yml.includes(`- name: ${STEP}\n`));
});

test('files nothing if every seed passed, even one whose artifact is lost', async () => {
  const seen = await reportOn({ 1: pass, 2: { outcome: 'success' } });
  assert.deepEqual([seen.created, seen.comments, seen.warnings], [[], [], []]);
  assert.match(seen.notices[0], /Every seed passed/);
});

test('two seeds with the same counterexample show it once', async () => {
  const seen = await reportOn({
    1: fail({ p: counterexample('x < 1', 3) }),
    2: fail({ p: counterexample('x < 1', 5) }),
    3: pass,
  });
  assert.equal(seen.created.length, 1);
  const { title, body, labels } = seen.created[0];
  assert.equal(title, 'Extended Tests: `p` fails');
  assert.deepEqual(labels, ['testing']);
  assert.equal(count(body, 'x < 1'), 1);
  assert.match(body, /With seeds `1`, `2`, this test failed/);
  assert.match(body, /replay 1\nreplay 2\n/);
});

test('two seeds with different counterexamples show both, each with its seed', async () => {
  const long = 'y'.repeat(3000);
  const seen = await reportOn({
    1: fail({ p: counterexample('x < 1') }),
    2: fail({ p: counterexample(long) }),
  });
  assert.equal(seen.created.length, 1);
  const { body } = seen.created[0];
  assert.match(body, /With seed `1`, this test failed[^`]*````[^]*x < 1[^]*With seed `2`, this test/);
  assert.match(body, /y{1900}[^]*\[truncated\]/);
  assert.ok(count(body, 'y') < 2050);
});

test('failed seeds without details go to the run issue, passed ones do not', async () => {
  const seen = await reportOn({
    1: { outcome: null },
    2: { outcome: 'failure' },
    3: { outcome: 'skipped' },
    4: { outcome: 'success' },
  });
  assert.equal(seen.created.length, 1);
  const { body } = seen.created[0];
  assert.match(body, /Seed `1` has no outcome: the job died/);
  assert.match(body, /Seed `2` failed, but its details were lost/);
  assert.match(body, /Seed `3` never ran the suite/);
  assert.doesNotMatch(body, /Seed `4`|replay 4/);
});

test('a property with an open issue gets a comment, not another issue', async () => {
  const body = '<!-- extended-tests-property: G :: p -->\nold';
  const failing = { 1: fail({ p: counterexample('x') }) };
  const seen = await reportOn(failing, { open: [{ number: 5, body }] });
  assert.equal(seen.created.length, 0);
  assert.deepEqual(seen.comments.map((c) => c.issue_number), [5]);
  // A pull request with the marker does not count.
  const pull = await reportOn(failing, { open: [{ number: 5, body, pull_request: {} }] });
  assert.equal(pull.created.length, 1);
});

test('new failures past the cap are listed in the run issue, within the limit', async () => {
  const failures = (n) => Object.fromEntries(
    Array.from({ length: n }, (_, i) => [`p${i}`, counterexample('x')]));
  const seen = await reportOn({ 1: fail(failures(12)) });
  assert.equal(seen.created.length, 11);
  const { body } = seen.created[10];
  assert.match(body, /These 2 failing tests/);
  assert.match(body, /- `G :: p10`: seed `1`\n- `G :: p11`: seed `1`$/);

  const many = (await reportOn({ 1: fail(failures(4000)) })).created[10].body;
  assert.ok(many.length > 60000 && many.length < 65536);
  assert.match(many, /replay 1\n[^]*: seed `1`\n\n\[truncated: [^\n]*$/);
});

test('if GitHub refuses the issues, the summary has everything', async () => {
  const seeds = { 1: fail({ p: counterexample('x < 1') }), 2: { outcome: null } };
  const refused = await reportOn(seeds, { refuse: ['list'] });
  assert.match(refused.warnings[0], /403 refused/);
  assert.match(refused.summary, /Not filed[^]*x < 1[^]*Seed `2` has no outcome/);

  // Refused halfway: only what was not filed.
  const open = [{ number: 5, body: '<!-- extended-tests-property: G :: p -->' }];
  const half = await reportOn(seeds, { open, refuse: ['create'] });
  assert.match(half.summary, /- #5: `G :: p`[^]*Not filed[^]*Seed `2` has no outcome/);
  assert.doesNotMatch(half.summary, /x < 1/);
});

test('if GitHub refuses the jobs, the reports still count', async () => {
  const seen = await reportOn(
    { 1: fail({ p: counterexample('x') }), 2: { outcome: 'failure' } }, { refuse: ['jobs'] });
  assert.match(seen.warnings[0], /Could not list the run's jobs \(403/);
  assert.equal(seen.created.length, 2);
  assert.match(seen.created[1].body, /Seed `2` has no outcome/);
});

test('two entries for the same test in one seed keep both details and list the seed once', async () => {
  const entry = (detail) =>
    '<testcase name="every shard leaves a complete report" classname="run_node.sh">' +
    `<failure message="missing">${escape(detail)}</failure></testcase>`;
  const xml =
    '<testsuites><testsuite errors="0" failures="3">' +
    entry('shard 0/2 left no complete report (exit code 1)') +
    entry('shard 1/2 left no complete report (exit code 137)') +
    entry('shard 0/2 left no complete report (exit code 1)') +
    '</testsuite></testsuites>';
  const seen = await reportOn({ 1: { outcome: 'failure', xml } });
  assert.equal(seen.created.length, 1);
  const { body } = seen.created[0];
  assert.match(body, /failed with seed `1`\n/);
  assert.equal(count(body, 'replay 1'), 1);
  assert.equal(count(body, 'shard 0/2 left no complete report'), 1);
  assert.equal(count(body, 'shard 1/2 left no complete report'), 1);
  assert.doesNotMatch(body, /seeds `1`, `1`/);
});

test('a PR opens the nightly issue once and never comments on it', async () => {
  const seeds = { 1: fail({ p: counterexample('x') }) };
  const { created, warnings } = await reportOn(seeds, { pr: true, refuse: ['jobs'] });
  assert.deepEqual(warnings, []);
  assert.equal(created.length, 1);
  assert.match(created[0].body, /merge base with dev `abc123`/);
  assert.match(created[0].body, /QCHECK_SEED=1 HAZEL_TEST_LAWS=all .\/run_tests/);
  const open = [{ number: 42, ...created[0] }];
  const next = await reportOn(seeds, { open, pr: true });
  assert.deepEqual(next.created, []);
  assert.deepEqual(next.comments, []);
  const nightly = await reportOn(seeds, { open });
  assert.equal(nightly.comments[0].issue_number, 42);
});

test('a PR report without confirmed failures fails instead of filing a run issue', async () => {
  for (const seed of [{ outcome: 'failure' }, pass]) {
    await assert.rejects(
      reportOn({ 1: seed }, { pr: true }),
      /No confirmed dev failures in the PR report/,
    );
  }
});

test('failing parts of a split law share one issue and deduplicate counterexamples', async () => {
  const partFail = (k, input, steps = 3) =>
    `test \`p, more (${k}/48)\`\nfailed on ≥ 1 cases:\n${input} (after ${steps} shrink steps)`;
  const seen = await reportOn({
    1: fail({
      'p, more (1/48)': partFail(1, 'x < 1', 2),
      'p, more (17/48)': partFail(17, 'x < 1', 5),
      'p, more (48/48)': partFail(48, 'y < 2', 1),
    }),
    2: fail({
      'p, more (9/48)': partFail(9, 'x < 1', 4),
    }),
  });
  assert.equal(seen.created.length, 1);
  const { title, body } = seen.created[0];
  assert.equal(title, 'Extended Tests: `p, more` fails');
  assert.ok(body.includes('<!-- extended-tests-property: G :: p, more -->'));
  assert.equal(count(body, 'x < 1'), 1);
  assert.equal(count(body, 'y < 2'), 1);
  assert.match(body, /With seeds `1`, `2`, this test failed/);

  // Matches an open issue filed before the law was split.
  const open = [{ number: 9, body: '<!-- extended-tests-property: G :: p, more -->\nold' }];
  const commented = await reportOn(
    { 1: fail({ 'p, more (12/48)': partFail(12, 'x < 1') }) },
    { open });
  assert.equal(commented.created.length, 0);
  assert.deepEqual(commented.comments.map((c) => c.issue_number), [9]);
});
