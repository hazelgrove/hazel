// The performance report's sticky PR comment, run by actions/github-script in
// .github/workflows/perf-report.yml. What the comment is for, and when it
// appears: docs/performance.md. Tested by bench/test_perf_comment.js.
//
// One comment, found by its marker. After a report:
//   significant, no comment yet             -> post one
//   significant, comment shows a change     -> replace its report in place
//   significant, comment says resolved      -> delete it and post a new one:
//                                              an edit notifies no one
//   not significant, comment shows a change -> mark it resolved, old report
//                                              collapsed
//   not significant, comment says resolved  -> nothing (it says so already)
//   not significant, no comment             -> nothing
// A report where something was not measured because the run failed, or where
// nothing was compared ("unmeasured"), is posted like a significant one, with
// its first line, which says so, above the heading.
// An "incomplete" report (nothing significant, but something was not compared)
// never resolves: a comment showing a change keeps its report and gets a note
// that names what was not compared; otherwise nothing.
// On conversion to a draft (no report runs for drafts), a comment showing a
// change is marked out of date until the PR is ready again and a new report
// replaces or resolves it.
// A run for a commit that is no longer the PR's head (a re-run of an old
// run) does nothing, so it cannot overwrite newer results.

const fs = require('fs');
const path = require('path');

const MARKER = '<!-- hazel-perf-report -->';
const RESOLVED = '<!-- hazel-perf-report:resolved -->';
const STALE = '<!-- hazel-perf-report:stale -->';
const INCOMPLETE = '<!-- hazel-perf-report:incomplete -->';
const START = '<!-- report-start -->';
const END = '<!-- report-end -->';
const HEADING = '## Performance report';

// What to do after a report, from its finding and the sticky comment's body
// (null if there is none).
function decide(significant, existingBody, incomplete = false) {
  if (existingBody == null) return significant ? 'create' : 'nothing';
  const resolved = existingBody.includes(RESOLVED);
  if (significant) return resolved ? 'recreate' : 'update';
  if (resolved) return 'nothing';
  return incomplete ? 'mark-incomplete' : 'resolve';
}

// What to do when the PR is converted to a draft.
function decideDraft(existingBody) {
  if (existingBody == null) return 'nothing';
  if (existingBody.includes(RESOLVED) || existingBody.includes(STALE)) return 'nothing';
  return 'mark-stale';
}

function reportBody(report, sha, run) {
  const [first, ...rest] = report.split('\n');
  const unmeasured = first.includes('Nothing was measured');
  return [
    MARKER,
    ...(unmeasured ? [first, ''] : []),
    HEADING,
    '',
    START,
    unmeasured ? rest.join('\n') : report,
    END,
    '',
    `<sub>As of ${sha}. Full tables in the [job summary](${run}). ` +
      'Editor work counts calls independently of wall time. ' +
      'This comment is updated on each push, and marked resolved once ' +
      'everything was compared and nothing changed significantly.</sub>',
  ].join('\n');
}

function resolvedBody(prev, sha, run) {
  const i = prev.indexOf(START), j = prev.indexOf(END);
  const old = i >= 0 && j > i ? prev.slice(i, j + END.length) : '';
  return [
    MARKER,
    RESOLVED,
    HEADING,
    '',
    `✅ **Resolved** as of ${sha}: everything was compared, and nothing ` +
      `changed significantly ([job summary](${run})).`,
    '',
    '<details><summary>Previous report</summary>',
    '',
    old,
    '',
    '</details>',
  ].join('\n');
}

// prev with a note (a marker line and one line of text) under its heading.
function withNote(prev, marker, text) {
  const note = [marker, text, ''].join('\n');
  const k = prev.indexOf(HEADING + '\n');
  if (k < 0) return [MARKER, note, prev.replace(MARKER, '')].join('\n');
  const at = k + HEADING.length + 1;
  // A headline above the heading belongs to the old report: under the note.
  const above = prev.slice(0, k).replace(MARKER, '').trim();
  const head = above ? [MARKER, HEADING, ''].join('\n') : prev.slice(0, at);
  return head + '\n' + note + (above ? `\n${above}\n` : '') + prev.slice(at);
}

function staleBody(prev) {
  return withNote(prev, STALE,
    '⏸️ **This pull request is a draft again, so the report below may be ' +
      'out of date.** A new one runs when it is marked ready for review.');
}

// The old report stays; earlier notes are replaced. missing: what was not
// compared.
function incompleteBody(prev, sha, run, missing) {
  const clean = prev.replace(
    /\n?<!-- hazel-perf-report:(?:stale|incomplete) -->\n[^\n]*\n/g, '');
  return withNote(clean, INCOMPLETE,
    `⚠️ **Not compared as of ${sha}: ${missing}. So this comment is not marked ` +
      `resolved.** The report below is from an earlier push; the ` +
      `[job summary](${run}) has the current results.`);
}

async function stickyComment({ github, context }, number) {
  const { owner, repo } = context.repo;
  const comments = await github.paginate(github.rest.issues.listComments, {
    owner, repo, issue_number: number, per_page: 100,
  });
  return comments.filter(
    c => c.user.login === 'github-actions[bot]' && c.body.includes(MARKER)).pop();
}

// After a report: reportDir holds its `significant` (perf_report.py's
// `verdict`) and `comment.md`. pr is the pull request measured, as { number,
// head: { sha } }: the event's, unless the run was started by hand.
async function run({
  github, context, core, reportDir, pr = context.payload.pull_request,
}) {
  const verdict = fs.readFileSync(path.join(reportDir, 'significant'), 'utf8').trim();
  // Whether there is something to post, and not merely to resolve.
  const post = verdict === 'true' || verdict === 'unmeasured';
  const missing = verdict.replace(/^incomplete: /, '');
  const { owner, repo } = context.repo;
  const sha = pr.head.sha.slice(0, 7);
  const runUrl = `${context.serverUrl}/${owner}/${repo}/actions/runs/${context.runId}`;

  const { data: live } = await github.rest.pulls.get({
    owner, repo, pull_number: pr.number,
  });
  if (live.head.sha !== pr.head.sha) {
    core.info(`This run is for ${sha}, but the PR's head is now ` +
      `${live.head.sha.slice(0, 7)}: leaving the comment to its run.`);
    return 'superseded';
  }

  const existing = await stickyComment({ github, context }, pr.number);
  const action = decide(post, existing ? existing.body : null,
    !post && verdict !== 'false');
  core.info(`Verdict: ${verdict}; comment: ` +
    `${existing ? existing.html_url : 'none'}; action: ${action}`);

  switch (action) {
    case 'nothing':
      return action;
    case 'mark-incomplete':
      await github.rest.issues.updateComment({
        owner, repo, comment_id: existing.id,
        body: incompleteBody(existing.body, sha, runUrl, missing),
      });
      core.info(`Kept comment ${existing.html_url}: not compared: ${missing}`);
      return action;
    case 'resolve':
      await github.rest.issues.updateComment({
        owner, repo, comment_id: existing.id,
        body: resolvedBody(existing.body, sha, runUrl),
      });
      core.info(`Marked comment ${existing.html_url} resolved`);
      return action;
    case 'update':
      await github.rest.issues.updateComment({
        owner, repo, comment_id: existing.id,
        body: reportBody(fs.readFileSync(path.join(reportDir, 'comment.md'), 'utf8'),
          sha, runUrl),
      });
      core.info(`Updated comment ${existing.html_url}`);
      return action;
    case 'recreate':
      // Deleted first: if posting then failed, the next run would post
      // afresh, rather than find two comments.
      await github.rest.issues.deleteComment({ owner, repo, comment_id: existing.id });
      core.info(`Deleted the resolved comment ${existing.html_url}`);
    // falls through
    case 'create': {
      const { data } = await github.rest.issues.createComment({
        owner, repo, issue_number: pr.number,
        body: reportBody(fs.readFileSync(path.join(reportDir, 'comment.md'), 'utf8'),
          sha, runUrl),
      });
      core.info(`Posted comment ${data.html_url}`);
      return action;
    }
    default:
      throw new Error(`perf_comment: unknown action ${action}`);
  }
}

// On conversion to a draft.
async function onDraft({ github, context, core }) {
  const existing = await stickyComment(
    { github, context }, context.payload.pull_request.number);
  const action = decideDraft(existing ? existing.body : null);
  core.info(`Comment: ${existing ? existing.html_url : 'none'}; action: ${action}`);
  switch (action) {
    case 'nothing':
      return action;
    case 'mark-stale':
      await github.rest.issues.updateComment({
        owner: context.repo.owner, repo: context.repo.repo, comment_id: existing.id,
        body: staleBody(existing.body),
      });
      core.info(`Marked comment ${existing.html_url} out of date`);
      return action;
    default:
      throw new Error(`perf_comment: unknown action ${action}`);
  }
}

module.exports = {
  decide, decideDraft, reportBody, resolvedBody, staleBody, incompleteBody,
  run, onDraft,
  MARKER, RESOLVED, STALE, INCOMPLETE,
};
