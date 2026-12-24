// Decides which of checks.yml's jobs ci.yml's `Plan checks` job runs on a
// commit. Each check runs once per commit: one whose latest verdict on this
// commit is a pass is reused (reported as skipped) rather than run again.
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
// and `Coverage` only when `wantCoverage` is: a push to dev, or to a branch with
// an open pull request into dev (assumed if that cannot be looked up).
// Outputs are the strings 'true'/'false' for checks.yml's run-* inputs.

'use strict';

const CHECKS = [
  { output: 'run-static', name: 'checks / Static checks' },
  { output: 'run-fast', name: 'checks / Fast checks' },
  { output: 'run-full', name: 'checks / Full tests' },
  { output: 'run-coverage', name: 'checks / Coverage' },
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

// Is this a push to dev, or to a branch with an open pull request into dev?
async function wantsCoverage({ github, context, core }) {
  if (context.eventName !== 'push' || !context.ref.startsWith('refs/heads/')) return false;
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

// Entry point for actions/github-script:
//   await require('./.github/scripts/plan-checks.js').run({ github, context, core })
async function run({ github, context, core, env = process.env }) {
  const wantFull = env.WANT_FULL === 'true';
  const attempt = Number(env.GITHUB_RUN_ATTEMPT || '1');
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

module.exports = { CHECKS, latestVerdicts, planChecks, run };
