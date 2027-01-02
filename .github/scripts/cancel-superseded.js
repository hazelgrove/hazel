// A push to a PR branch makes a pre-land run of an older commit pointless.
// Cancel it, including its queued parts, but never a run of the commit that
// was just pushed: Mergemageddon dispatches that one within seconds of the
// push, before or after this script. cancel-superseded.test.js covers the rule.
'use strict';

const WORKFLOW = 'pre-land-full-tests.yml';
const DONE = 'completed';

// `runs` as listWorkflowRuns returns them. A run begun after the push may
// belong to a newer commit, if this job had to wait for a machine.
const superseded = ({ runs, pushed, pushedAt }) =>
  runs.filter((run) =>
    run.status !== DONE &&
    run.head_sha !== pushed &&
    new Date(run.created_at) < new Date(pushedAt));

async function run({ github, context, core }) {
  const { owner, repo } = context.repo;
  const own = await github.rest.actions.getWorkflowRun({ owner, repo, run_id: context.runId });
  const head = context.payload?.pull_request?.head;
  const branch = head ? head.ref : context.ref.replace('refs/heads/', '');
  // The newest 100 are plenty: there are a few for each branch.
  const { data } = await github.rest.actions.listWorkflowRuns({
    owner, repo, workflow_id: WORKFLOW, branch, per_page: 100,
  });
  const old = superseded({
    runs: data.workflow_runs, pushed: head ? head.sha : context.sha, pushedAt: own.data.created_at,
  });
  for (const { id, head_sha } of old) {
    try {
      await github.rest.actions.cancelWorkflowRun({ owner, repo, run_id: id });
      core.info(`Cancelled run ${id} of ${head_sha}`);
    } catch (error) {
      // It can have ended in the meantime.
      core.warning(`Run ${id} of ${head_sha} was not cancelled: ${error.message}`);
    }
  }
}

module.exports = { superseded, run };
