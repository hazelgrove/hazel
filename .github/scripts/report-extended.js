// Files what a red nightly run found as issues, for the Report job of
// extended-tests.yml, whose comments say what goes where and why. Tested by
// report-extended.test.js.
'use strict';

const fs = require('fs');

// On reading the report with a regex rather than a parser: tyxml
// escapes <, >, " and & in attribute values and element bodies
// alike, so no '<' can occur inside a test name or a failure
// message, and a non-greedy match for a closing tag always finds
// the real one. A parser would mean an npm install in a workflow
// that has no dependencies today, and would throw on the truncated
// report a killed run leaves behind, where this just finds fewer
// cases. Two facts about the file's shape, both from that printer:
// it prints with indent off, so the report is one enormous line and
// nothing line-oriented is any use on it; but tab, LF and CR are
// left unescaped, so a multi-line alcotest diff keeps its real
// newlines inside a <failure> body. Hence [\s\S] below, never '.'.
//
// One pass over the entities rather than chained replaces, which
// would decode the &lt; in a literal &amp;lt; into a '<'.
const decode = (s) =>
  s.replace(/&(lt|gt|quot|apos|amp|#\d+|#x[0-9a-fA-F]+);/g, (_, e) => {
    switch (e) {
      case 'lt': return '<';
      case 'gt': return '>';
      case 'quot': return '"';
      case 'apos': return "'";
      case 'amp': return '&';
      default:
        return String.fromCodePoint(
          e[1] === 'x' ? parseInt(e.slice(2), 16) : parseInt(e.slice(1), 10));
    }
  });

// Cannot terminate early: a literal '"' inside an attribute value
// would have been escaped to &quot;.
const attr = (tag, key) => {
  const m = tag.match(new RegExp(`\\b${key}="([^"]*)"`));
  return m ? decode(m[1]) : '';
};

// What went wrong, read from the body: junit's tag says almost
// nothing here. junit_alcotest writes `failure` only for OCaml's
// Failure and `error` for every other exception, and neither
// library this suite uses raises Failure: Alcotest's check and
// fail raise Check_error (printed "Alcotest assertion failure"),
// and QCheck reports a property failure by raising Test_fail or
// Test_error. Each library's printer words its outcome
// distinctly, so the body is what tells them apart; anything
// else is a crash outside any test's own check. \s rather than
// ' ' because Format may break the line between the words.
const kindOf = (tag, detail) => {
  if (tag === 'failure' || /\bAlcotest assertion failure\b/.test(detail)) return 'check';
  if (/\bfailed\s+on\s+\u2265\s*\d+\s+cases/.test(detail)) return 'counterexample';
  if (/\braised\s+exception\b[\s\S]*\bon\b/.test(detail)) return 'exception';
  return 'crash';
};
// QuickAndSlow.law splits a slow property into numbered parts "name (k/n)".
// Strip the part suffix so all parts of one law share a single issue.
const withoutPart = (name) => name.replace(/ \(\d+\/\d+\)$/, '');
// Two seeds (or two parts of a split law) can shrink to the same
// counterexample in a different number of steps, which qcheck prints
// along with the part name.
const essence = (detail) =>
  detail
    .replace(/\b(test `[^`]*?) \(\d+\/\d+\)`/, '$1`')
    .replace(/\s+\(after\s+\d+\s+shrink\s+steps\)/g, '')
    .replace(/\bfailed\s+on\s+\u2265\s*\d+\s+cases/, '');
const kinds = {
  check: { verb: 'fails', says: 'failed a check (details below)' },
  counterexample: { verb: 'fails', says: 'failed (shrunk counterexample below)' },
  exception: { verb: 'raises', says: 'raised an exception on a generated input (below)' },
  crash: {
    verb: 'crashes',
    says: 'crashed with an exception outside the property itself, often the harness',
  },
};

// Entry point for actions/github-script. `results` is where the artifacts are.
async function run({ github, context, core, env = process.env, results = 'results' }) {
  const { owner, repo } = context.repo;
  const runUrl = `${context.serverUrl}/${owner}/${repo}/actions/runs/${context.runId}`;
  const read = (path) => (fs.existsSync(path) ? fs.readFileSync(path, 'utf8') : null);

  // A PR supplies only confirmed failures on dev. It has no long-mode
  // suite step, and must never comment on an already tracked property.
  const pr = Boolean(env.PR_SEED);
  // How each nightly seed's suite step ended.
  const jobs = pr ? [] : await github.rest.actions
    .listJobsForWorkflowRunAttempt({
      owner,
      repo,
      run_id: context.runId,
      attempt_number: Number(env.GITHUB_RUN_ATTEMPT),
      per_page: 100,
    })
    .then(
      ({ data }) => data.jobs,
      (e) => {
        core.warning(`Could not list the run's jobs (${e.status || '?'} ${e.message}).`);
        return [];
      });
  const outcomeOf = (seed) =>
    jobs
      .find((job) => job.name === `Extended property tests, seed ${seed}`)
      ?.steps?.find((step) => step.name === 'Run the suite in long mode')
      ?.conclusion;

  // Each failing test once, with the seeds it failed on and what they
  // found, and the seeds that failed without naming one.
  const runs = pr
    ? [{ seed: env.PR_SEED, repro: `QCHECK_SEED=${env.PR_SEED} HAZEL_TEST_LAWS=all ./run_tests` }]
    : JSON.parse(env.RUNS);
  const red = [];
  const failing = new Map();
  const unnamed = [];
  for (const run of runs) {
    const outcome = outcomeOf(run.seed);
    if (outcome === 'success') continue;
    red.push(run);
    const xml = pr ? read(`${results}/old-laws.xml`)
      : read(`${results}/extended-tests-junit-${run.seed}/junit_tests.xml`);
    let named = false;
    // The self-closing alternative is not optional tidiness: a passing
    // case may print as <testcase .../>, and a pattern that only knew
    // the long form would run past it to the next case's </testcase>
    // and file that case's counterexample under this case's name.
    for (const m of (xml || '').matchAll(
      /<testcase\b([^>]*?)(?:\/>|>([\s\S]*?)<\/testcase>)/g)) {
      const result = (m[2] || '').match(/<(failure|error)\b[^>]*>([\s\S]*)<\/\1>/);
      if (!result) continue;
      named = true;
      // The `message` attribute is a constant ("test failed" or
      // "test crashed") and says nothing. The element body is where
      // the shrunk counterexample actually is.
      const detail = decode(result[2]).trim();
      const group = attr(m[1], 'classname');
      const name = withoutPart(attr(m[1], 'name'));
      const key = `${group} :: ${name}`;
      if (!failing.has(key)) failing.set(key, { group, name, runs: [], found: [] });
      const c = failing.get(key);
      if (!c.runs.includes(run)) c.runs.push(run);
      const same = c.found.find((f) => essence(f.detail) === essence(detail));
      if (same) {
        if (!same.runs.includes(run)) same.runs.push(run);
      } else {
        c.found.push({ kind: kindOf(result[1], detail), detail, runs: [run] });
      }
    }
    if (named) continue;
    if (pr) throw new Error('No confirmed dev failures in the PR report.');
    const suite = (xml || '').match(/<testsuite\b[^>]*>/);
    // failures + errors together: junit's `errors` holds QCheck
    // counterexamples as well as crashes (see kindOf).
    const counted = suite
      ? Number(attr(suite[0], 'failures')) + Number(attr(suite[0], 'errors'))
      : 0;
    // Each of these is likely enough in a multi-hour run.
    const why = !outcome
      ? 'has no outcome: the job died, or GitHub did not say how it ended'
      : outcome === 'skipped'
        ? 'never ran the suite: an earlier step failed'
        : xml === null
          ? 'failed, but its details were lost: it wrote no report (a failed' +
            ' build, a crash or the step timeout), or the upload or download failed'
          : counted > 0
            ? `has a report that stops partway, counting ${counted} failing`
            : 'exited non-zero with no failing test in its report';
    unnamed.push({ run, why });
  }
  if (red.length === 0) {
    core.notice('Every seed passed; the job failed outside the suite.');
    return;
  }

  const runLine = pr
    ? `[Run ${context.runId}](${runUrl}) on the merge base with dev \`${env.DEV_SHA}\``
    : `**[Run ${context.runId}](${runUrl})** -- ` +
      `${new Date().toISOString().slice(0, 10)} -- factor \`${env.FACTOR}\``;
  const seedsOf = (list) =>
    `${list.length === 1 ? 'seed' : 'seeds'} ${list.map((r) => `\`${r.seed}\``).join(', ')}`;
  const reproOf = (list) => ['```sh', ...list.map((r) => r.repro), '```'].join('\n');
  const artifact = `\n[JUnit reports, among the run's artifacts](${runUrl})`;

  // Four backticks: an alcotest diff can contain a fenced block of
  // its own.
  const detailBlock = ({ detail }) => {
    if (!detail) return 'The report has no detail for this case.';
    const cut = detail.length > 2000 ? '\n[truncated]' : '';
    return '````\n' + detail.slice(0, 2000) + cut + '\n````';
  };

  // GitHub refuses a longer body. Only the list of the tests past the
  // cap below can get there, so it comes last in its entry.
  const MAX_BODY = 65536;
  const fit = (body) =>
    body.length <= MAX_BODY
      ? body
      : body.slice(0, MAX_BODY - 100).replace(/\n[^\n]*$/, '') +
        "\n\n[truncated: the rest is in the run's reports]";

  // Issues are keyed by HTML comments, which survive title edits.
  // The older `extended-tests-tracker` issue, one for all failures,
  // has neither key and gets nothing new.
  const RUN_MARKER = '<!-- extended-tests-run -->';
  const propertyMarker = (c) =>
    `<!-- extended-tests-property: ${c.group} :: ${c.name} -->`;

  // New issues opened per run. Comments on already-open issues are
  // not capped: they notify only that issue's participants. Cases
  // past the cap are listed in the run issue rather than dropped,
  // so a property late in the report still reaches someone.
  const CAP = 10;

  // Everything this run means to post, composed before any API call,
  // so that if filing fails the same entries go to the summary.
  const where = pr ? 'on the merge base with dev' : 'in the nightly Extended Tests';
  const posts = [];
  for (const c of failing.values()) {
    posts.push({
      label: `\`${c.group} :: ${c.name}\``,
      marker: propertyMarker(c),
      runs: c.runs,
      title: `Extended Tests: \`${c.name}\` ${kinds[c.found[0].kind].verb}`,
      intro:
        `\`${c.group} :: ${c.name}\` failed ${where}; later nightly` +
        ' failures are added as comments. See "When a property test fails" in' +
        ' CONTRIBUTING.md, and close this once the property is fixed.',
      entry: [
        `${runLine} -- failed with ${seedsOf(c.runs)}`, '',
        ...c.found.flatMap((f) => [
          `With ${seedsOf(f.runs)}, this test ${kinds[f.kind].says}:`, '',
          detailBlock(f), '',
        ]),
        reproOf(c.runs), artifact,
      ].join('\n'),
    });
  }
  if (unnamed.length > 0) {
    posts.push({ label: 'seeds that failed without naming a test', run: true,
      entry: [
        runLine, '',
        ...unnamed.flatMap((u) => [`Seed \`${u.run.seed}\` ${u.why}.`, '']),
        reproOf(unnamed.map((u) => u.run)), artifact,
      ].join('\n') });
  }

  // What was filed, kept even if a later call fails, so that the
  // summary can say which issues this run did reach.
  const filed = [];
  const reached = new Set();
  const record = (p, n, note = '') => {
    filed.push(`#${n}: ${p.label}${note}`);
    reached.add(p);
  };
  let created = 0;
  try {
    // Paginated on purpose: a single page would quietly stop finding
    // an issue once the repo had more than a hundred open `testing`
    // issues, and the symptom would be duplicates every night rather
    // than anything that looks like an error. The issues endpoint
    // returns pull requests too, and a pull request can carry the
    // same label, so those are dropped rather than commented on.
    const open = (await github.paginate(github.rest.issues.listForRepo, {
      owner,
      repo,
      state: 'open',
      labels: 'testing',
      per_page: 100,
    })).filter((issue) => !issue.pull_request);
    const findOpen = (marker) =>
      open.find((issue) => (issue.body || '').includes(marker));

    const comment = async (issue, body) => {
      await github.rest.issues.createComment({
        owner, repo, issue_number: issue.number, body: fit(body),
      });
      return issue.number;
    };
    const create = async (marker, title, intro, entry) => {
      const { data: issue } = await github.rest.issues.create({
        owner,
        repo,
        title,
        // The label the lookup above keys on; change both together.
        labels: ['testing'],
        body: fit([marker, intro, '', '---', '', entry].join('\n')),
      });
      open.push(issue);
      created += 1;
      return issue.number;
    };
    const runTitle = 'Extended Tests: failures not filed under a property';
    const runIntro =
      `Nightly [Extended Tests](${context.serverUrl}/${owner}/${repo}` +
      '/actions/workflows/extended-tests.yml) failures that have no property issue of' +
      ' their own: a failed seed with no report that names a test, or failing tests past the' +
      ` cap of ${CAP} new issues per run. Each such run arrives as a comment here.` +
      ' Close this once nothing new is arriving.';
    const toRunIssue = async (entry) => {
      const existing = findOpen(RUN_MARKER);
      return existing
        ? comment(existing, entry)
        : create(RUN_MARKER, runTitle, runIntro, entry);
    };

    const overflow = [];
    for (const p of posts) {
      if (p.run) {
        record(p, await toRunIssue(p.entry));
        continue;
      }
      const existing = findOpen(p.marker);
      if (existing && pr) record(p, existing.number, ' (already tracked)');
      else if (existing) record(p, await comment(existing, p.entry));
      else if (created < CAP) record(p, await create(p.marker, p.title, p.intro, p.entry));
      else overflow.push(p);
    }
    if (overflow.length > 0) {
      const these = overflow.length === 1
        ? 'This failing test has'
        : `These ${overflow.length} failing tests have`;
      const n = await toRunIssue([
        runLine, '',
        reproOf([...new Set(overflow.flatMap((p) => p.runs))]), artifact, '',
        `${these} no open issue and came after this` +
          ` run's cap of ${CAP} new issues, so ${overflow.length === 1 ? 'it is' : 'they are'} listed here instead:`,
        '',
        ...overflow.map((p) => `- ${p.label}: ${seedsOf(p.runs)}`),
      ].join('\n'));
      for (const p of overflow) record(p, n, ' (over the cap)');
    }
    core.notice(`Filed under ${filed.join(', ')}`);
  } catch (e) {
    // Issues disabled on the repo answers 410, a restricted token or
    // an archived repo 403, and a fork running this schedule would
    // file against itself. None of those is worth a second red step
    // on a job already red for a real reason, so the failures go to
    // the summary instead and this step stays green.
    core.warning(
      `Could not file the failures as issues (${e.status || '?'} ${e.message}).` +
      ' The failing tests are written out in this job summary.');
  }

  // Markdown throughout, through addRaw: addList would emit an HTML
  // <ul>, inside which GitHub renders no backticks, and which
  // swallows a fence that follows it without a blank line.
  const summary = core.summary.addRaw(
    ['### Extended Tests failures', '', runLine, ''].join('\n'), true);
  if (filed.length > 0) {
    summary.addRaw(['Filed as issues:', '', ...filed.map((f) => `- ${f}`), ''].join('\n'), true);
  }
  // Anything filing did not reach, because GitHub refused partway or
  // from the start: the summary is its only record, so every entry
  // goes in full, counterexamples and explanations included.
  const missed = posts.filter((p) => !reached.has(p));
  if (missed.length > 0) {
    summary.addRaw('Not filed (GitHub refused):', true);
    for (const p of missed) {
      summary.addRaw([`#### ${p.label}`, '', p.entry, ''].join('\n'), true);
    }
  } else {
    summary.addRaw(reproOf(red), true);
  }
  await summary.write();
}

module.exports = { run };
