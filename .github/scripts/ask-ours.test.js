// Offline tests for ask-ours.js; run by Static checks via plan-checks.test.js
// or standalone with: node --test .github/scripts/ask-ours.test.js
'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const {
  APPEAR_TIMEOUT_MS,
  RUN_LIMIT_MS,
  decide,
  junitUrlOf,
  failedTests,
  tailLines,
  run,
} = require('./ask-ours.js');

const T0 = Date.UTC(2026, 0, 1, 0, 0, 0);
const sec = (n) => T0 + n * 1000;
const min = (n) => T0 + n * 60 * 1000;

let nextId = 1;
const st = (state, description, atMs, extra = {}) => ({
  id: extra.id ?? nextId++,
  context: extra.context ?? 'hazel-ci / static',
  state,
  description,
  target_url: extra.target_url ?? 'https://ci.example.org/runs/abc/static.txt',
  created_at: new Date(atMs).toISOString(),
  creator: 'creator' in extra ? extra.creator : { login: 'cyrus-' },
  ...extra,
});

const base = (overrides = {}) => ({
  kind: 'static',
  statuses: [],
  now: sec(0),
  startedAt: T0,
  attempt: 1,
  eventName: 'push',
  ref: 'refs/heads/feature',
  isFork: false,
  trustedCreators: 'cyrus-',
  ...overrides,
});

const decisionCases = [
  {
    name: 'no status yet, within 60 s: wait',
    input: base({ now: sec(59) }),
    want: 'wait',
  },
  {
    name: 'no status at 60 s: run-here',
    input: base({ now: sec(60) }),
    want: 'run-here',
  },
  {
    name: 'pending running (static), within 8 min: wait',
    input: base({
      now: min(7) + 59 * 1000,
      statuses: [st('pending', 'running on iphito', T0)],
    }),
    want: 'wait',
  },
  {
    name: 'pending running (static), at 8 min after status appeared: run-here',
    input: base({
      now: min(8),
      statuses: [st('pending', 'running on iphito', T0)],
    }),
    want: 'run-here',
  },
  {
    name: 'pending running (static), limit counts from status appearance, not job start',
    input: base({
      startedAt: T0,
      now: sec(30) + RUN_LIMIT_MS.static - 1000,
      statuses: [st('pending', 'running on iphito', sec(30))],
    }),
    want: 'wait',
  },
  {
    name: 'pending running (quick), within 12 min: wait',
    input: base({
      kind: 'quick',
      now: min(11) + 59 * 1000,
      statuses: [st('pending', 'running on purkinje', T0, { context: 'hazel-ci / quick' })],
    }),
    want: 'wait',
  },
  {
    name: 'pending running (quick), at 12 min: run-here',
    input: base({
      kind: 'quick',
      now: min(12),
      statuses: [st('pending', 'running on purkinje', T0, { context: 'hazel-ci / quick' })],
    }),
    want: 'run-here',
  },
  {
    name: 'stale pending running from before job began: run-here immediately',
    input: base({
      startedAt: min(20),
      now: min(20),
      statuses: [st('pending', 'running on iphito', T0)],
    }),
    want: 'run-here',
  },
  {
    name: 'success from trusted creator: take-pass',
    input: base({
      statuses: [st('success', 'passed on iphito in 42 s', sec(5))],
    }),
    want: 'take-pass',
  },
  {
    name: 'failure from trusted creator: take-fail',
    input: base({
      statuses: [st('failure', 'failed on iphito', sec(5))],
    }),
    want: 'take-fail',
  },
  {
    name: 'error from trusted creator: run-here immediately',
    input: base({
      now: sec(5),
      statuses: [st('error', 'worker crashed', sec(2))],
    }),
    want: 'run-here',
  },
  {
    name: 'pending "no room": run-here immediately',
    input: base({
      now: sec(5),
      statuses: [st('pending', 'no room on iphito or purkinje', sec(2))],
    }),
    want: 'run-here',
  },
  {
    name: 'pending with unrecognized description: wait up to 60 s, then run-here',
    input: base({
      now: sec(30),
      statuses: [st('pending', 'queued', sec(2))],
    }),
    want: 'wait',
  },
  {
    name: 'pending with unrecognized description past 60 s: run-here',
    input: base({
      now: sec(60),
      statuses: [st('pending', 'queued', sec(2))],
    }),
    want: 'run-here',
  },
  {
    name: 'untrusted creator success is ignored (waits, then falls back)',
    input: base({
      now: sec(10),
      statuses: [st('success', 'spoofed pass', sec(5), { creator: { login: 'someone-else' } })],
    }),
    want: 'wait',
  },
  {
    name: 'untrusted creator cannot mask a trusted failure',
    input: base({
      now: sec(20),
      statuses: [
        st('failure', 'real failure', sec(5)),
        st('success', 'spoofed pass', sec(10), { creator: { login: 'someone-else' } }),
      ],
    }),
    want: 'take-fail',
  },
  {
    name: 'null creator is ignored',
    input: base({
      now: sec(60),
      statuses: [st('success', 'ghost', sec(5), { creator: null })],
    }),
    want: 'run-here',
  },
  {
    name: 'trusted creator list matches case-insensitively and supports multiple entries',
    input: base({
      trustedCreators: 'hazel-bot, Cyrus-',
      statuses: [st('success', 'passed', sec(5), { creator: { login: 'cyrus-' } })],
    }),
    want: 'take-pass',
  },
  {
    name: 'other context (quick vs static) is ignored',
    input: base({
      kind: 'static',
      now: sec(60),
      statuses: [st('success', 'quick passed', sec(5), { context: 'hazel-ci / quick' })],
    }),
    want: 'run-here',
  },
  {
    name: 'latest trusted status wins regardless of list order',
    input: base({
      statuses: [
        st('pending', 'running on iphito', sec(2)),
        st('success', 'passed', sec(20)),
        st('failure', 'older failure', sec(1)),
      ],
    }),
    want: 'take-pass',
  },
  {
    name: 'same timestamp: larger id is later',
    input: base({
      statuses: [
        st('failure', 'later', sec(5), { id: 200 }),
        st('success', 'earlier', sec(5), { id: 100 }),
      ],
    }),
    want: 'take-fail',
  },
  {
    name: 're-run (attempt 2) always runs on GitHub despite trusted pass',
    input: base({
      attempt: 2,
      statuses: [st('success', 'passed', sec(5))],
    }),
    want: 'run-here',
  },
  {
    name: 'fork PR (isFork) always runs on GitHub',
    input: base({
      isFork: true,
      statuses: [st('success', 'passed', sec(5))],
    }),
    want: 'run-here',
  },
  {
    name: 'pull_request event (fork-ci.yml) always runs on GitHub',
    input: base({
      eventName: 'pull_request',
      statuses: [st('success', 'passed', sec(5))],
    }),
    want: 'run-here',
  },
  {
    name: 'merge queue always runs on GitHub',
    input: base({
      eventName: 'merge_group',
      ref: 'refs/heads/gh-readonly-queue/dev/pr-1',
      statuses: [st('success', 'passed', sec(5))],
    }),
    want: 'run-here',
  },
  {
    name: 'push to dev always runs on GitHub',
    input: base({
      eventName: 'push',
      ref: 'refs/heads/dev',
      statuses: [st('success', 'passed', sec(5))],
    }),
    want: 'run-here',
  },
  {
    name: 'API error (statuses null) falls back to GitHub',
    input: base({ statuses: null }),
    want: 'run-here',
  },
  {
    name: 'empty trusted creators falls back to GitHub immediately',
    input: base({ trustedCreators: '', now: sec(0) }),
    want: 'run-here',
  },
];

for (const { name, input, want } of decisionCases) {
  test(`ask-ours decide: ${name}`, () => {
    assert.equal(decide(input).decision, want);
  });
}

test('ask-ours junitUrlOf: derives .xml beside plain-text log URL', () => {
  assert.equal(junitUrlOf('https://ci.example.org/runs/abc/quick.txt'), 'https://ci.example.org/runs/abc/quick.xml');
  assert.equal(junitUrlOf('https://ci.example.org/runs/abc/quick.log'), 'https://ci.example.org/runs/abc/quick.xml');
  assert.equal(junitUrlOf('https://ci.example.org/runs/abc/quick'), 'https://ci.example.org/runs/abc/quick.xml');
  assert.equal(junitUrlOf('https://ci.example.org/runs/abc/quick.txt?v=1'), 'https://ci.example.org/runs/abc/quick.xml?v=1');
  assert.equal(junitUrlOf('https://ci.example.org/runs/abc/quick.xml'), 'https://ci.example.org/runs/abc/quick.xml');
  assert.equal(junitUrlOf('file:///etc/passwd'), null);
  assert.equal(junitUrlOf(''), null);
});

test('ask-ours failedTests: extracts failures and errors, ignoring self-closing passes', () => {
  const xml =
    '<testsuites><testsuite name="haz3ltest" tests="3" failures="1" errors="1">' +
    '<testcase classname="Statics" name="passing"/>' +
    '<testcase classname="Eval" name="div &amp; mod"><error message="test failed">Alcotest: 1 &lt;&gt; 2</error></testcase>' +
    '<testcase classname="Parse" name="parens"><failure message="boom"></failure></testcase>' +
    '</testsuite></testsuites>';
  assert.deepEqual(failedTests(xml), [
    { classname: 'Eval', name: 'div & mod', detail: 'Alcotest: 1 <> 2' },
    { classname: 'Parse', name: 'parens', detail: 'boom' },
  ]);
});

test('ask-ours tailLines: returns the end of a long log', () => {
  const lines = Array.from({ length: 150 }, (_, i) => `line ${i + 1}`).join('\n') + '\n';
  const t = tailLines(lines, 5);
  assert.equal(t.total, 150);
  assert.equal(t.shown, 5);
  assert.equal(t.truncated, true);
  assert.equal(t.body, 'line 146\nline 147\nline 148\nline 149\nline 150');
});

// Harness for testing the polling loop and I/O in run().
function makeHarness({
  pages = [[]],
  apiError,
  http = {},
  kind = 'static',
  attempt = '1',
  eventName = 'push',
  ref = 'refs/heads/try/ci-ours',
  isFork = false,
  trustedCreators = 'cyrus-',
  pollIntervalMs = 10_000,
} = {}) {
  let clock = T0;
  let pollCount = 0;
  const slept = [];
  const infos = [];
  const warnings = [];
  const failures = [];
  const outputs = {};
  const fetched = [];
  const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), 'ask-ours-'));
  const summaryFile = path.join(tmpDir, 'summary.md');
  const junitOut = path.join(tmpDir, 'junit_tests_quick.xml');

  const github = {
    rest: { repos: { listCommitStatusesForRef: Symbol('listCommitStatusesForRef') } },
    paginate: async () => {
      if (apiError) throw apiError;
      const idx = Math.min(pollCount, pages.length - 1);
      pollCount += 1;
      return pages[idx];
    },
  };
  const core = {
    info: (m) => infos.push(m),
    warning: (m) => warnings.push(m),
    setFailed: (m) => failures.push(m),
    setOutput: (k, v) => { outputs[k] = v; },
  };
  const context = {
    repo: { owner: 'hazelgrove', repo: 'hazel' },
    sha: 'deadbeef',
    eventName,
    ref,
    payload: isFork ? { pull_request: { head: { repo: { fork: true } } } } : {},
  };
  const env = {
    KIND: kind,
    GITHUB_RUN_ATTEMPT: attempt,
    TRUSTED_CREATORS: trustedCreators,
    GITHUB_STEP_SUMMARY: summaryFile,
  };
  const fetch = async (url, opts) => {
    fetched.push({ url, opts });
    const entry = http[url];
    if (entry instanceof Error) throw entry;
    if (entry === undefined) return { ok: false, status: 404, text: async () => '' };
    return { ok: true, status: 200, text: async () => entry };
  };
  const sleep = async (ms) => {
    slept.push(ms);
    clock += ms;
  };
  const cleanup = () => fs.rmSync(tmpDir, { recursive: true, force: true });
  return {
    run: () => run({ github, context, core, env, fetch, now: () => clock, sleep, pollIntervalMs, junitOut }),
    get pollCount() { return pollCount; },
    slept, infos, warnings, failures, outputs, fetched, summaryFile, junitOut, cleanup,
  };
}

test('ask-ours run: waits while running then takes pass', async () => {
  const h = makeHarness({
    pages: [
      [],
      [st('pending', 'running on iphito', sec(10))],
      [st('pending', 'running on iphito', sec(10)), st('success', 'passed in 25 s', sec(25))],
    ],
  });
  try {
    const res = await h.run();
    assert.equal(res.decision, 'take-pass');
    assert.equal(h.outputs.decision, 'take-pass');
    assert.equal(h.pollCount, 3);
    assert.deepEqual(h.slept, [10_000, 10_000]);
    assert.equal(h.failures.length, 0);
    assert.equal(h.fetched.length, 0);
    assert.match(fs.readFileSync(h.summaryFile, 'utf8'), /Passed on our CI/);
  } finally {
    h.cleanup();
  }
});

test('ask-ours run: falls back after 60 s with no status', async () => {
  const h = makeHarness({ pages: [[]] });
  try {
    const res = await h.run();
    assert.equal(res.decision, 'run-here');
    assert.equal(h.outputs.decision, 'run-here');
    assert.equal(h.slept.reduce((a, b) => a + b, 0), APPEAR_TIMEOUT_MS);
    assert.equal(h.failures.length, 0);
  } finally {
    h.cleanup();
  }
});

test('ask-ours run: take-fail prints log tail, writes JUnit XML, lists failed tests, and sends no token', async () => {
  const logUrl = 'https://ci.example.org/runs/abc/quick.txt';
  const xmlUrl = 'https://ci.example.org/runs/abc/quick.xml';
  const xml =
    '<testsuite name="haz3ltest" tests="2" failures="1">' +
    '<testcase classname="A" name="ok"/>' +
    '<testcase classname="B" name="broken"><failure message="bad">expected 1 got 2</failure></testcase>' +
    '</testsuite>';
  const h = makeHarness({
    kind: 'quick',
    pages: [[st('failure', '1 test failed', sec(5), { context: 'hazel-ci / quick', target_url: logUrl })]],
    http: {
      [logUrl]: 'early line\nFAIL B :: broken\nfinal error line\n',
      [xmlUrl]: xml,
    },
  });
  try {
    const res = await h.run();
    assert.equal(res.decision, 'take-fail');
    assert.equal(h.outputs.decision, 'take-fail');
    assert.equal(h.failures.length, 1);
    assert.equal(fs.readFileSync(h.junitOut, 'utf8'), xml);
    assert.equal(h.fetched.length, 2);
    for (const f of h.fetched) {
      assert.equal(f.opts?.headers, undefined, 'no headers (and no token) sent off GitHub');
    }
    const logged = h.infos.join('\n');
    assert.match(logged, /final error line/);
    assert.match(logged, /FAIL B :: broken/);
    assert.match(logged, /expected 1 got 2/);
    assert.match(fs.readFileSync(h.summaryFile, 'utf8'), /Failed on our CI/);
  } finally {
    h.cleanup();
  }
});

test('ask-ours run: take-fail still fails cleanly when log and JUnit are unreachable', async () => {
  const h = makeHarness({
    kind: 'quick',
    pages: [[st('failure', 'build failed', sec(5), { context: 'hazel-ci / quick' })]],
    http: {},
  });
  try {
    const res = await h.run();
    assert.equal(res.decision, 'take-fail');
    assert.equal(h.outputs.decision, 'take-fail');
    assert.equal(h.failures.length, 1);
    assert.equal(fs.existsSync(h.junitOut), false);
  } finally {
    h.cleanup();
  }
});

test('ask-ours run: re-run, dev, merge queue and forks do not query GitHub statuses', async () => {
  for (const opts of [
    { attempt: '2' },
    { ref: 'refs/heads/dev' },
    { eventName: 'merge_group' },
    { eventName: 'pull_request', isFork: true },
  ]) {
    const h = makeHarness(opts);
    try {
      const res = await h.run();
      assert.equal(res.decision, 'run-here');
      assert.equal(h.pollCount, 0);
      assert.equal(h.slept.length, 0);
    } finally {
      h.cleanup();
    }
  }
});

test('ask-ours run: GitHub API error warns and falls back to run-here', async () => {
  const h = makeHarness({ apiError: Object.assign(new Error('boom'), { status: 502 }) });
  try {
    const res = await h.run();
    assert.equal(res.decision, 'run-here');
    assert.equal(h.outputs.decision, 'run-here');
    assert.equal(h.warnings.length, 1);
    assert.equal(h.failures.length, 0);
  } finally {
    h.cleanup();
  }
});

test('checks.yml keeps required job names, minimal permissions, and fail-closed guards', () => {
  const yml = fs.readFileSync(path.join(__dirname, '../workflows/checks.yml'), 'utf8');
  assert.match(yml, /^\s+name:\s+Static checks\s*$/m);
  assert.match(yml, /^\s+name:\s+Fast checks\s*$/m);
  assert.match(yml, /^\s+OUR_CI_CREATORS:\s+\S+/m);
  assert.match(yml, /^\s+statuses:\s+read\s*$/m);
  assert.doesNotMatch(yml, /:\s+write\b/);
  assert.match(yml, /steps\.ours\.outputs\.decision != 'take-pass'/);
  assert.match(yml, /always\(\) && steps\.ours\.outputs\.decision != 'take-pass'/);
});
