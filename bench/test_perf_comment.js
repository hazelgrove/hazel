// Tests for bench/perf_comment.js against a mocked GitHub. Node's standard
// library only:
//
//   node --test bench/test_perf_comment.js
//
// Run by the performance report's workflow before it measures anything.

const test = require('node:test');
const assert = require('node:assert');
const fs = require('fs');
const os = require('os');
const path = require('path');
const pc = require('./perf_comment.js');

const BOT = { login: 'github-actions[bot]' };

// A PR whose head is `head`, with comments; records what the script did.
function mockGitHub({ head = 'a'.repeat(40), liveHead = head, comments = [] } = {}) {
  let nextId = 100;
  const calls = [];
  const github = {
    paginate: async (_fn, _params) => comments.slice(),
    rest: {
      pulls: { get: async () => ({ data: { head: { sha: liveHead } } }) },
      issues: {
        listComments: () => {},
        createComment: async ({ body }) => {
          const c = { id: nextId++, user: BOT, body, html_url: 'url' };
          comments.push(c);
          calls.push('create');
          return { data: c };
        },
        updateComment: async ({ comment_id, body }) => {
          comments.find(c => c.id === comment_id).body = body;
          calls.push('update');
        },
        deleteComment: async ({ comment_id }) => {
          comments.splice(comments.findIndex(c => c.id === comment_id), 1);
          calls.push('delete');
        },
      },
    },
  };
  const context = {
    repo: { owner: 'o', repo: 'r' }, serverUrl: 'https://github.com', runId: 1,
    payload: { pull_request: { number: 7, head: { sha: head } } },
  };
  const core = { info: () => {} };
  return { github, context, core, comments, calls };
}

function reportDir(significant, comment = 'the report') {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'perf-comment-'));
  fs.writeFileSync(path.join(dir, 'significant'), `${significant}\n`);
  fs.writeFileSync(path.join(dir, 'comment.md'), comment);
  return dir;
}

test('decide covers every transition', () => {
  const shown = pc.reportBody('r', 'abc', 'u');
  const resolved = pc.resolvedBody(shown, 'abc', 'u');
  const stale = pc.staleBody(shown);
  assert.strictEqual(pc.decide(true, null), 'create');
  assert.strictEqual(pc.decide(false, null), 'nothing');
  assert.strictEqual(pc.decide(true, shown), 'update');
  assert.strictEqual(pc.decide(false, shown), 'resolve');
  assert.strictEqual(pc.decide(true, resolved), 'recreate');
  // already resolved: not edited again just to move its sha
  assert.strictEqual(pc.decide(false, resolved), 'nothing');
  assert.strictEqual(pc.decide(true, stale), 'update');
  assert.strictEqual(pc.decide(false, stale), 'resolve');
});

test('decideDraft marks only a comment that shows a change', () => {
  const shown = pc.reportBody('r', 'abc', 'u');
  assert.strictEqual(pc.decideDraft(null), 'nothing');
  assert.strictEqual(pc.decideDraft(shown), 'mark-stale');
  assert.strictEqual(pc.decideDraft(pc.resolvedBody(shown, 'abc', 'u')), 'nothing');
  assert.strictEqual(pc.decideDraft(pc.staleBody(shown)), 'nothing');
});

test('a significant change, then a quiet push, then another quiet push', async () => {
  const gh = mockGitHub();
  assert.strictEqual(await pc.run({ ...gh, reportDir: reportDir(true, 'slower') }), 'create');
  assert.match(gh.comments[0].body, /slower/);
  assert.strictEqual(await pc.run({ ...gh, reportDir: reportDir(false) }), 'resolve');
  assert.match(gh.comments[0].body, /Resolved/);
  assert.match(gh.comments[0].body, /slower/); // kept, collapsed
  assert.strictEqual(await pc.run({ ...gh, reportDir: reportDir(false) }), 'nothing');
  assert.deepStrictEqual(gh.calls, ['create', 'update']);
});

test('significant again after resolved: a new comment, which notifies', async () => {
  const resolved = pc.resolvedBody(pc.reportBody('old', 'abc', 'u'), 'abc', 'u');
  const gh = mockGitHub({ comments: [{ id: 1, user: BOT, body: resolved, html_url: 'u' }] });
  assert.strictEqual(await pc.run({ ...gh, reportDir: reportDir(true, 'new') }), 'recreate');
  assert.deepStrictEqual(gh.calls, ['delete', 'create']);
  assert.strictEqual(gh.comments.length, 1);
  assert.match(gh.comments[0].body, /new/);
});

test('a run whose commit is no longer the head does nothing', async () => {
  const gh = mockGitHub({ liveHead: 'b'.repeat(40) });
  assert.strictEqual(await pc.run({ ...gh, reportDir: reportDir(true) }), 'superseded');
  assert.deepStrictEqual(gh.calls, []);
});

test("other users' comments with the marker are ignored", async () => {
  const gh = mockGitHub({
    comments: [{ id: 1, user: { login: 'someone' }, body: pc.MARKER, html_url: 'u' }],
  });
  assert.strictEqual(await pc.run({ ...gh, reportDir: reportDir(true) }), 'create');
});

test('draft: marked out of date, then a report on ready replaces the note', async () => {
  const gh = mockGitHub();
  await pc.run({ ...gh, reportDir: reportDir(true, 'slower') });
  assert.strictEqual(await pc.onDraft(gh), 'mark-stale');
  assert.match(gh.comments[0].body, /draft again/);
  assert.match(gh.comments[0].body, /slower/);
  assert.strictEqual(await pc.onDraft(gh), 'nothing');
  assert.strictEqual(await pc.run({ ...gh, reportDir: reportDir(true, 'still') }), 'update');
  assert.doesNotMatch(gh.comments[0].body, /draft again/);
});

test('draft with no comment, or a resolved one: nothing', async () => {
  assert.strictEqual(await pc.onDraft(mockGitHub()), 'nothing');
  const resolved = pc.resolvedBody(pc.reportBody('old', 'abc', 'u'), 'abc', 'u');
  const gh = mockGitHub({ comments: [{ id: 1, user: BOT, body: resolved, html_url: 'u' }] });
  assert.strictEqual(await pc.onDraft(gh), 'nothing');
});

test('stage work alone creates a sticky report', async () => {
  const gh = mockGitHub();
  const report = '### Stage work (V8 block counts)\nlet500/move/statics +50%';
  const dir = reportDir(true, report);
  try {
    await pc.run({ ...gh, reportDir: dir });
    assert.deepStrictEqual(gh.calls, ['create']);
    assert.ok(gh.comments[0].body.includes(report));
    assert.match(gh.comments[0].body, /Only counts are compared here, never times\./);
  } finally {
    fs.rmSync(dir, { recursive: true });
  }
});

test('an incomplete report keeps the alert, and never resolves it', async () => {
  const gh = mockGitHub();
  await pc.run({ ...gh, reportDir: reportDir(true, 'slower') });
  await pc.onDraft(gh);
  for (let push = 0; push < 2; push++) {
    const missing = push === 0 ? 'stage work' : 'evaluator work, incremental re-evaluation';
    const action = await pc.run({
      ...gh, reportDir: reportDir(`incomplete: ${missing}`, 'partial'),
    });
    assert.strictEqual(action, 'mark-incomplete');
  }
  const body = gh.comments[0].body;
  assert.match(body, /Not compared as of aaaaaaa: evaluator work, incremental re-evaluation\./);
  assert.doesNotMatch(body, /stage work/);
  assert.match(body, /slower/);
  assert.doesNotMatch(body, /partial|draft again/);
  assert.ok(!body.includes(pc.RESOLVED));
  assert.strictEqual(body.split(pc.INCOMPLETE).length, 2);
  assert.strictEqual(await pc.run({ ...gh, reportDir: reportDir(false) }), 'resolve');
});

test('an incomplete report with no alert does nothing', async () => {
  const resolved = pc.resolvedBody(pc.reportBody('old', 'abc', 'u'), 'abc', 'u');
  for (const comments of [[], [{ id: 1, user: BOT, body: resolved, html_url: 'u' }]]) {
    const gh = mockGitHub({ comments });
    assert.strictEqual(await pc.run({ ...gh, reportDir: reportDir('incomplete: incremental re-evaluation') }), 'nothing');
    assert.deepStrictEqual(gh.calls, []);
  }
});

test('only a report that says it found nothing resolves an alert', async () => {
  const gh = mockGitHub();
  await pc.run({ ...gh, reportDir: reportDir(true, 'slower') });
  for (const verdict of ['incomplete', '', 'nonsense']) {
    const action = await pc.run({ ...gh, reportDir: reportDir(verdict) });
    assert.strictEqual(action, 'mark-incomplete');
  }
});

test('nothing measured: posted, saying so above the heading, never resolving', async () => {
  const headline = '**⚠️ Nothing was measured.** `bench/perf_work.re` did not build.';
  const gh = mockGitHub();
  const dir = reportDir('unmeasured', `${headline}\n\nHead \`a\` against its merge base.`);
  assert.strictEqual(await pc.run({ ...gh, reportDir: dir }), 'create');
  const lines = gh.comments[0].body.split('\n');
  assert.strictEqual(lines[0], pc.MARKER);
  assert.strictEqual(lines[1], headline);
  assert.strictEqual(gh.comments[0].body.split('Nothing was measured').length, 2);
  assert.doesNotMatch(gh.comments[0].body, /No significant change/);
  assert.strictEqual(await pc.run({ ...gh, reportDir: dir }), 'update');
  assert.strictEqual(await pc.run({ ...gh, reportDir: reportDir(false) }), 'resolve');
  assert.strictEqual(await pc.run({ ...gh, reportDir: dir }), 'recreate');
});

test('a later note goes above the headline of nothing measured', async () => {
  const headline = '**⚠️ Nothing was measured.** `bench/perf_work.re` did not build.';
  const gh = mockGitHub();
  await pc.run({ ...gh, reportDir: reportDir('unmeasured', `${headline}\n\nrest`) });
  for (const missing of ['incremental re-evaluation', 'stage work']) {
    const dir = reportDir(`incomplete: ${missing}`);
    assert.strictEqual(await pc.run({ ...gh, reportDir: dir }), 'mark-incomplete');
    const { body } = gh.comments[0];
    assert.ok(body.indexOf(`Not compared as of`) < body.indexOf(headline), body);
    assert.ok(body.indexOf(pc.INCOMPLETE) < body.indexOf(headline), body);
    assert.strictEqual(body.split(headline).length, 2);
  }
});

test('a run started by hand reports on the pull request it was given', async () => {
  const gh = mockGitHub();
  const pr = { number: 9, head: { sha: 'a'.repeat(40) } };
  let listed;
  gh.github.paginate = async (_fn, params) => { listed = params.issue_number; return []; };
  gh.context.payload = { inputs: { pr: '9' } };
  assert.strictEqual(await pc.run({ ...gh, pr, reportDir: reportDir(true) }), 'create');
  assert.strictEqual(listed, 9);
});

test('a failed job resolves nothing', async () => {
  const gh = mockGitHub();
  await pc.run({ ...gh, reportDir: reportDir(true, 'slower') });
  const before = gh.comments[0].body;
  assert.strictEqual(
    await pc.run({ ...gh, reportDir: reportDir(false), failed: true }), 'nothing');
  assert.strictEqual(gh.comments[0].body, before);
});

test('nothing measured keeps earlier findings, under a note', async () => {
  const gh = mockGitHub();
  await pc.run({ ...gh, reportDir: reportDir(true, 'slower') });
  for (const target of ['perf_work', 'perf_incr']) {
    const dir = reportDir('unmeasured', `**⚠️ Nothing was measured.** ` +
      `\`bench/${target}.re\` did not build. Advisory only: never blocks.`);
    assert.strictEqual(
      await pc.run({ ...gh, reportDir: dir, failed: true }), 'mark-unmeasured');
  }
  const { body } = gh.comments[0];
  assert.match(body, /Nothing was measured as of aaaaaaa\.\*\* `bench\/perf_incr\.re` did not build\./);
  assert.doesNotMatch(body, /perf_work|Advisory only/);
  assert.ok(body.indexOf('Nothing was measured') < body.indexOf('slower'), body);
  assert.strictEqual(await pc.run({ ...gh, reportDir: reportDir(false) }), 'resolve');
});

test('nothing measured twice with no findings: the newer headline', async () => {
  const gh = mockGitHub();
  const dir = why => reportDir('unmeasured', `**⚠️ Nothing was measured.** ${why}`);
  await pc.run({ ...gh, reportDir: dir('first') });
  assert.strictEqual(await pc.run({ ...gh, reportDir: dir('second') }), 'update');
  assert.doesNotMatch(gh.comments[0].body, /first/);
});

test('nothing measured keeps the crashes an unmeasured report found', async () => {
  const gh = mockGitHub();
  const crashed = reportDir('unmeasured', '**⚠️ Nothing was measured.** ' +
    "Significant change: the head's work counter crashed where the base's ran. " +
    'Advisory only: never blocks.');
  assert.strictEqual(await pc.run({ ...gh, reportDir: crashed, failed: true }), 'create');
  const unbuilt = reportDir('unmeasured', '**⚠️ Nothing was measured.** ' +
    '`bench/perf_work.re` did not build. Advisory only: never blocks.');
  assert.strictEqual(
    await pc.run({ ...gh, reportDir: unbuilt, failed: true }), 'mark-unmeasured');
  assert.match(gh.comments[0].body, /work counter crashed/);
  assert.match(gh.comments[0].body, /did not build/);
});
