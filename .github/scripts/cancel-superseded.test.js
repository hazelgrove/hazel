// Offline tests for cancel-superseded.js. plan-checks.test.js requires this
// file, so Static checks runs it.
'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const { run, superseded } = require('./cancel-superseded.js');

const at = (second) => new Date(Date.UTC(2026, 0, 1, 0, 0, second)).toISOString();
const preLand = (id, head_sha, status, second) => ({ id, head_sha, status, created_at: at(second) });

test('a push cancels the runs of older commits and no other', () => {
  const runs = [
    preLand(1, 'old', 'in_progress', 1),
    preLand(2, 'old', 'queued', 2),
    preLand(3, 'old', 'completed', 3),
    // Dispatched for the pushed commit, some seconds before and after the push.
    preLand(4, 'pushed', 'queued', 9),
    preLand(5, 'pushed', 'in_progress', 11),
    // The branch has moved on while this job waited.
    preLand(6, 'newer', 'in_progress', 30),
  ];
  const ids = superseded({ runs, pushed: 'pushed', pushedAt: at(10) }).map((r) => r.id);
  assert.deepEqual(ids, [1, 2]);
});

test('a run that has just ended does not fail the job', () =>
  checkCancellation({ ref: 'refs/heads/a/b', sha: 'pushed' }));

test('a working PR spares the branch head even though the run uses a merge ref', () =>
  checkCancellation({
    ref: 'refs/pull/12/merge', sha: 'merge',
    payload: { pull_request: { head: { ref: 'a/b', sha: 'pushed' } } },
  }));

async function checkCancellation(event) {
  const cancelled = [];
  const warnings = [];
  await run({
    context: { repo: { owner: 'o', repo: 'r' }, runId: 7, ...event },
    core: { info: () => {}, warning: (w) => warnings.push(w) },
    github: { rest: { actions: {
      getWorkflowRun: async () => ({ data: { created_at: at(10) } }),
      listWorkflowRuns: async ({ branch }) => {
        assert.equal(branch, 'a/b');
        return { data: { workflow_runs: [
          preLand(1, 'old', 'in_progress', 1),
          preLand(2, 'old', 'queued', 2),
          // Spared only if run() passes on the pushed commit and the push's time.
          preLand(3, 'pushed', 'queued', 9),
          preLand(4, 'newer', 'queued', 30),
        ] } };
      },
      cancelWorkflowRun: async ({ run_id }) => {
        if (run_id === 1) throw new Error('Cannot cancel a workflow run that is completed.');
        cancelled.push(run_id);
      },
    } } },
  });
  assert.deepEqual(cancelled, [2]);
  assert.equal(warnings.length, 1);
}
