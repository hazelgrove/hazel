// Decides when working-branch.yml starts CI and Deploy, which checks CI runs,
// and whether coverage-pr.yml runs Coverage. Each check runs once per commit:
// a pass as the latest verdict on this commit is reused (reported as skipped).
//
// The rules, each covered by plan-checks.test.js:
//
// - Only the latest completed GitHub Actions run of each check name counts,
//   ordered by completed_at with the run id breaking ties. An older pass never
//   masks a newer failure, cancellation or time-out.
// - Runs that are still queued or in progress are ignored: a pass is reused
//   only once it has completed. The planner never waits on another run (for
//   instance a merge-queue run of the same commit); the check simply runs here
//   too.
// - Skipped runs carry no verdict -- they are what this planner (or a caller
//   that turned the check off) leaves behind -- so they neither count as a pass
//   nor hide an earlier one.
// - A re-run (run attempt 2 or later) runs every wanted check: the point of
//   "Re-run all jobs" is to try again, e.g. after a network failure.
// - If the check runs cannot be listed, every wanted check runs.
//
// `Full tests` is wanted only when `wantFull` is set (the merge queue and dev),
// and `Coverage` only when `wantCoverage` is: CI on dev, or on a branch with
// an open pull request into dev (assumed if that cannot be looked up).
//
// A pull request can be opened after its last push, which then ran without
// Coverage. So coverage-pr.yml asks here when one is opened or reopened, or its
// base becomes dev. Working branches get CI on open and reopen, so only need
// coverage-pr.yml on a change of base. Coverage runs unless the commit
// has a Coverage run already. Opened within seconds of the push, it may get two:
// the push's run then finds the pull request too, and one more costs less than
// waiting for it. Not for forks, whose checks are fork-ci.yml's.
//
// Outputs are the strings 'true'/'false': checks.yml's run-* inputs, and whether
// to call coverage.yml.

'use strict';

// Static checks compare these with both push filters. Only * (within one
// component) and ** (across slashes) are used as wildcards.
const WORKING_BRANCHES = ['finish/**', '**.partial-*', 'mm/suggested/**', 'tyvars*', 'small-merge-*'];

function isWorkingBranch(ref) {
  if (!ref || ref.startsWith('gh-readonly-queue/')) return false;
  return WORKING_BRANCHES.some((pattern) => {
    const re = pattern.replaceAll('.', '\\.').replace(/\*\*?/g, (s) => s === '**' ? '.*' : '[^/]*');
    return new RegExp(`^${re}$`).test(ref);
  });
}

// Use the branch name, not the PR merge ref: both workflows must run on
// the branch tip, and Deploy publishes under that name. Try both even if
// one dispatch fails, then let github-script report the failure.
async function dispatchWorkingBranch({ github, context }) {
  const { head, number } = context.payload.pull_request;
  const { owner, repo } = context.repo;
  if (head.repo?.full_name !== `${owner}/${repo}` || !isWorkingBranch(head.ref)) return;
  // A queued or retried event may now point at a reused branch name.
  // A newer head gets its own synchronize event.
  const { data: pr } = await github.rest.pulls.get({ owner, repo, pull_number: number });
  if (pr.state !== 'open' || pr.head.ref !== head.ref || pr.head.sha !== head.sha) return;
  const results = await Promise.allSettled(['ci.yml', 'deploy.yml'].map((workflow_id) =>
    github.rest.actions.createWorkflowDispatch({ owner, repo, workflow_id, ref: head.ref })
  ));
  for (const result of results) {
    if (result.status === 'rejected') throw result.reason;
  }
}

const COVERAGE = 'checks / Coverage';

const CHECKS = [
  { output: 'run-static', name: 'checks / Static checks' },
  { output: 'run-fast', name: 'checks / Fast checks' },
  { output: 'run-full', name: 'checks / Full tests' },
  { output: 'run-coverage', name: COVERAGE },
];

const completedAt = (run) => {
  const t = Date.parse(run.completed_at);
  return Number.isNaN(t) ? -Infinity : t;
};

// Is `a` later than `b`? completed_at first, then the larger id.
const isLater = (a, b) => {
  const ta = completedAt(a);
  const tb = completedAt(b);
  if (ta !== tb) return ta > tb;
  return (a.id ?? 0) > (b.id ?? 0);
};

// The latest completed, non-skipped GitHub Actions run of each check name.
function latestVerdicts(checkRuns) {
  const latest = new Map();
  for (const run of checkRuns) {
    if (run.app?.slug !== 'github-actions') continue;
    if (run.status !== 'completed') continue;
    if (run.conclusion === 'skipped') continue;
    const prev = latest.get(run.name);
    if (prev === undefined || isLater(run, prev)) latest.set(run.name, run);
  }
  return latest;
}

// Pure decision. `checkRuns` is the commit's check runs, or null if they could
// not be listed. Returns { outputs, log } where log is human-readable lines.
function planChecks({ wantFull, wantCoverage, attempt, checkRuns }) {
  const unwanted = { 'run-full': !wantFull, 'run-coverage': !wantCoverage };
  const wanted = CHECKS.filter((c) => !unwanted[c.output]);
  const outputs = Object.fromEntries(CHECKS.map((c) => [c.output, 'false']));
  const log = [];
  let latest = new Map();
  if (attempt > 1) {
    log.push(`Attempt ${attempt}: running every wanted check again.`);
  } else if (checkRuns === null) {
    log.push('Check runs unavailable: running every wanted check.');
  } else {
    latest = latestVerdicts(checkRuns);
  }
  for (const { output, name } of wanted) {
    const verdict = latest.get(name);
    const reuse = verdict !== undefined && verdict.conclusion === 'success';
    outputs[output] = String(!reuse);
    log.push(
      reuse
        ? `${name}: passed on this commit (run ${verdict.id}), skipped`
        : verdict !== undefined
          ? `${name}: latest completed run ${verdict.id} was ${verdict.conclusion}, run`
          : `${name}: run`
    );
  }
  for (const { output, name } of CHECKS) {
    if (!wanted.some((c) => c.output === output)) log.push(`${name}: not wanted here, skipped`);
  }
  return { outputs, log };
}

// Is CI running on dev, or on a branch with an open pull request into dev?
async function wantsCoverage({ github, context, core }) {
  if (!['push', 'workflow_dispatch'].includes(context.eventName)) return false;
  if (!context.ref.startsWith('refs/heads/')) return false;
  const branch = context.ref.slice('refs/heads/'.length);
  if (branch === 'dev') return true;
  try {
    const { data } = await github.rest.pulls.list({
      ...context.repo,
      head: `${context.repo.owner}:${branch}`,
      base: 'dev',
      state: 'open',
      per_page: 1,
    });
    return data.length > 0;
  } catch (err) {
    core.warning(
      `Could not list pull requests from ${branch} (${err.status || '?'} ${err.message}); running Coverage.`
    );
    return true;
  }
}

// Should the pull request event at hand run Coverage?
async function prWantsCoverage({ github, context, core, attempt }) {
  const { action, changes, pull_request: pr } = context.payload;
  const cameIntoDev =
    action === 'opened' || action === 'reopened' || (action === 'edited' && Boolean(changes?.base));
  const { owner, repo } = context.repo;
  if (!cameIntoDev || pr.base.ref !== 'dev' || pr.head.repo?.full_name !== `${owner}/${repo}`) {
    return false;
  }
  // Opening or reopening dispatches CI for a working branch. Retargeting
  // does not, so coverage-pr.yml still needs to handle that case.
  if (action !== 'edited' && isWorkingBranch(pr.head.ref)) return false;
  const sha = pr.head.sha;
  // A branch from before coverage.yml cannot run it, and its pushes measure
  // coverage in Fast checks.
  try {
    await github.rest.repos.getContent({
      ...context.repo,
      path: '.github/workflows/coverage.yml',
      ref: sha,
    });
  } catch (err) {
    if (err.status === 404) {
      core.info(`${sha} has no coverage.yml: not running Coverage.`);
      return false;
    }
    core.warning(`Could not look for coverage.yml at ${sha} (${err.status || '?'} ${err.message}).`);
  }
  if (attempt > 1) return true;
  try {
    const checkRuns = await github.paginate(github.rest.checks.listForRef, {
      ...context.repo,
      ref: sha,
      filter: 'all',
      per_page: 100,
    });
    // Running, passed or failed; a skipped or cancelled one left no report.
    const existing = checkRuns.find(
      (r) =>
        r.app?.slug === 'github-actions' &&
        r.name === COVERAGE &&
        !['skipped', 'cancelled'].includes(r.conclusion)
    );
    if (existing) core.info(`${COVERAGE}: run ${existing.id} covers ${sha}, skipped`);
    return !existing;
  } catch (err) {
    core.warning(
      `Could not look for a Coverage run of ${sha} (${err.status || '?'} ${err.message}); running Coverage.`
    );
    return true;
  }
}

// Entry point for actions/github-script:
//   await require('./.github/scripts/plan-checks.js').run({ github, context, core })
async function run({ github, context, core, env = process.env }) {
  const attempt = Number(env.GITHUB_RUN_ATTEMPT || '1');
  if (context.eventName === 'pull_request') {
    const wanted = await prWantsCoverage({ github, context, core, attempt });
    const outputs = { 'run-coverage': String(wanted) };
    core.setOutput('run-coverage', outputs['run-coverage']);
    return outputs;
  }
  const wantFull = env.WANT_FULL === 'true';
  const wantCoverage = await wantsCoverage({ github, context, core });
  let checkRuns = null;
  if (attempt <= 1) {
    try {
      checkRuns = await github.paginate(github.rest.checks.listForRef, {
        ...context.repo,
        ref: context.sha,
        filter: 'all',
        per_page: 100,
      });
    } catch (err) {
      core.warning(
        `Could not list check runs for ${context.sha} (${err.status || '?'} ${err.message}); running every wanted check.`
      );
    }
  }
  const { outputs, log } = planChecks({ wantFull, wantCoverage, attempt, checkRuns });
  for (const line of log) core.info(line);
  for (const [k, v] of Object.entries(outputs)) core.setOutput(k, v);
  return outputs;
}

module.exports = { CHECKS, latestVerdicts, planChecks, run, WORKING_BRANCHES, dispatchWorkingBranch };
