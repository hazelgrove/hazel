// Asks whether our own CI machines already have an answer for `hazel-ci / static`
// or `hazel-ci / quick` on this commit, waiting while they work and falling back
// to GitHub otherwise. Called at the top of `Static checks` and `Fast checks` in
// .github/workflows/checks.yml; tested by ask-ours.test.js.
'use strict';

const fs = require('node:fs');
const path = require('node:path');

const APPEAR_TIMEOUT_MS = 60 * 1000;
const RUN_LIMIT_MS = { static: 8 * 60 * 1000, quick: 12 * 60 * 1000 };
const POLL_INTERVAL_MS = 10 * 1000;
const FETCH_TIMEOUT_MS = 15 * 1000;
const LOG_TAIL_LINES = 100;
const LOG_TAIL_MAX_CHARS = 32 * 1024;
const MAX_SHOWN_FAILURES = 20;
const JUNIT_OUT = '_build/default/test/junit_tests_quick.xml';

const parseCreators = (raw) =>
  new Set(
    (Array.isArray(raw) ? raw : String(raw || '').split(/[\s,]+/))
      .map((s) => String(s).trim().toLowerCase())
      .filter(Boolean)
  );

const statusTime = (s) => {
  const t = Date.parse(s.created_at || s.updated_at);
  return Number.isNaN(t) ? -Infinity : t;
};

// Latest commit status for `hazel-ci / <kind>` created by a trusted account.
// Ordered by created_at with id breaking ties, regardless of list order.
function latestTrustedStatus(statuses, kind, trusted) {
  const ctx = `hazel-ci / ${kind}`;
  let latest;
  for (const s of statuses) {
    if (s.context !== ctx) continue;
    const login = s.creator?.login;
    if (typeof login !== 'string' || !trusted.has(login.toLowerCase())) continue;
    const ta = statusTime(s);
    const tb = latest === undefined ? -Infinity : statusTime(latest);
    if (latest === undefined || ta > tb || (ta === tb && (s.id ?? 0) > (latest.id ?? 0))) {
      latest = s;
    }
  }
  return latest;
}

// Events that always run on GitHub without querying commit statuses.
function eventBypass({ attempt = 1, eventName = 'push', ref = '', isFork = false, trustedCreators = [] }) {
  if (attempt > 1) return { decision: 'run-here', reason: `attempt ${attempt} (re-run): running on GitHub` };
  if (isFork || eventName === 'pull_request') return { decision: 'run-here', reason: 'fork PR: running on GitHub' };
  // For now, the merge queue and pushes to dev always run on GitHub.
  if (eventName === 'merge_group' || ref === 'refs/heads/dev') return { decision: 'run-here', reason: `${eventName === 'merge_group' ? 'merge queue' : 'dev'}: running on GitHub` };
  if (parseCreators(trustedCreators).size === 0) return { decision: 'run-here', reason: 'no trusted creators configured' };
  return null;
}

// Pure decision from the commit statuses, the clock and the event to one of:
// 'wait', 'take-pass', 'take-fail', or 'run-here'.
function decide({ kind, statuses, now, startedAt, attempt = 1, eventName = 'push', ref = '', isFork = false, trustedCreators = [] }) {
  if (!(kind in RUN_LIMIT_MS)) throw new Error(`unknown check kind: ${kind}`);
  const bypass = eventBypass({ attempt, eventName, ref, isFork, trustedCreators });
  if (bypass) return bypass;
  if (statuses === null) return { decision: 'run-here', reason: 'commit statuses unavailable: running on GitHub' };

  const ctx = `hazel-ci / ${kind}`;
  const latest = latestTrustedStatus(statuses, kind, parseCreators(trustedCreators));
  if (!latest) {
    return now - startedAt < APPEAR_TIMEOUT_MS
      ? { decision: 'wait', reason: `waiting for ${ctx} status`, deadline: startedAt + APPEAR_TIMEOUT_MS }
      : { decision: 'run-here', reason: `no trusted ${ctx} status within 60 s` };
  }
  if (latest.state === 'success') return { decision: 'take-pass', status: latest, reason: `${ctx} passed` };
  if (latest.state === 'failure') return { decision: 'take-fail', status: latest, reason: `${ctx} failed` };
  if (latest.state === 'error') return { decision: 'run-here', status: latest, reason: `${ctx} reported error` };
  if (latest.state === 'pending') {
    const desc = String(latest.description || '').trim().toLowerCase();
    if (desc.startsWith('no room')) return { decision: 'run-here', status: latest, reason: `${ctx} reported no room` };
    if (desc.startsWith('running')) {
      const ts = statusTime(latest);
      const appearedAt = Number.isFinite(ts) ? ts : startedAt;
      const limit = RUN_LIMIT_MS[kind];
      return now - appearedAt < limit
        ? { decision: 'wait', status: latest, reason: `waiting for ${ctx}: ${latest.description}`, deadline: appearedAt + limit }
        : { decision: 'run-here', status: latest, reason: `${ctx} did not finish within ${limit / 60000} min` };
    }
    return now - startedAt < APPEAR_TIMEOUT_MS
      ? { decision: 'wait', status: latest, reason: `waiting for ${ctx}: ${latest.description || 'pending'}`, deadline: startedAt + APPEAR_TIMEOUT_MS }
      : { decision: 'run-here', status: latest, reason: `${ctx} still pending (${latest.description || 'no description'}) after 60 s` };
  }
  return { decision: 'run-here', status: latest, reason: `${ctx} had state ${latest.state}` };
}

// Address of the JUnit XML report sitting beside the plain-text log URL.
function junitUrlOf(targetUrl) {
  if (!targetUrl) return null;
  try {
    const u = new URL(targetUrl);
    if ((u.protocol !== 'https:' && u.protocol !== 'http:') || !u.pathname || u.pathname.endsWith('/')) return null;
    if (/\.xml$/i.test(u.pathname)) return u.toString();
    u.pathname = /\.(txt|log|out)$/i.test(u.pathname) ? u.pathname.replace(/\.(txt|log|out)$/i, '.xml') : `${u.pathname}.xml`;
    return u.toString();
  } catch {
    return null;
  }
}

const decodeXml = (s) =>
  s.replace(/&(lt|gt|quot|apos|amp|#\d+|#x[0-9a-fA-F]+);/g, (_, e) =>
    ({ lt: '<', gt: '>', quot: '"', apos: "'", amp: '&' })[e] ??
    String.fromCodePoint(e[1] === 'x' ? parseInt(e.slice(2), 16) : parseInt(e.slice(1), 10))
  );
const xmlAttr = (tag, key) => {
  const m = tag.match(new RegExp(`\\b${key}="([^"]*)"`));
  return m ? decodeXml(m[1]) : '';
};

function failedTests(xml) {
  const out = [];
  for (const m of (xml || '').matchAll(/<testcase\b([^>]*?)(?:\/>|>([\s\S]*?)<\/testcase>)/g)) {
    const res = (m[2] || '').match(/<(failure|error)\b([^>]*)>([\s\S]*?)<\/\1>/);
    if (!res) continue;
    out.push({ classname: xmlAttr(m[1], 'classname'), name: xmlAttr(m[1], 'name'), detail: decodeXml(res[3]).trim() || xmlAttr(res[2], 'message') });
  }
  return out;
}

function tailLines(text, maxLines = LOG_TAIL_LINES, maxChars = LOG_TAIL_MAX_CHARS) {
  const all = String(text).replace(/\r\n/g, '\n').split('\n');
  while (all.length > 0 && all[all.length - 1] === '') all.pop();
  const sliced = all.length > maxLines ? all.slice(-maxLines) : all;
  let body = sliced.join('\n');
  let truncated = all.length > maxLines;
  if (body.length > maxChars) {
    body = body.slice(-maxChars);
    truncated = true;
  }
  return { body, shown: sliced.length, total: all.length, truncated };
}

// Plain unauthenticated fetch: never send GITHUB_TOKEN off GitHub.
async function fetchText(fetchFn, url, core) {
  if (!url) return null;
  let u;
  try { u = new URL(url); } catch { return null; }
  if (u.protocol !== 'https:' && u.protocol !== 'http:') return null;
  try {
    const res = await fetchFn(u.toString(), { signal: AbortSignal.timeout(FETCH_TIMEOUT_MS) });
    return res.ok ? await res.text() : null;
  } catch (err) {
    core.warning(`Could not fetch ${u.toString()} (${err.message}).`);
    return null;
  }
}

async function run({
  github, context, core, env = process.env,
  fetch: fetchFn = globalThis.fetch, now = Date.now,
  sleep = (ms) => new Promise((r) => setTimeout(r, ms)),
  pollIntervalMs = POLL_INTERVAL_MS, junitOut = JUNIT_OUT,
}) {
  const kind = env.KIND;
  if (!(kind in RUN_LIMIT_MS)) throw new Error(`unknown check kind: ${kind}`);
  const opts = {
    attempt: Number(env.GITHUB_RUN_ATTEMPT || '1'),
    eventName: context.eventName || 'push',
    ref: context.ref || '',
    isFork: Boolean(context.payload?.pull_request?.head?.repo?.fork),
    trustedCreators: env.TRUSTED_CREATORS ?? env.OUR_CI_CREATORS ?? '',
  };
  const bypass = eventBypass(opts);
  if (bypass) {
    core.info(bypass.reason);
    core.setOutput('decision', bypass.decision);
    return bypass;
  }

  const startedAt = now();
  let lastLog = '';
  let res;
  while (true) {
    let statuses = null;
    try {
      statuses = await github.paginate(github.rest.repos.listCommitStatusesForRef, {
        ...context.repo, ref: context.sha, per_page: 100,
      });
    } catch (err) {
      core.warning(`Could not list commit statuses for ${context.sha} (${err.status || '?'} ${err.message}); running on GitHub.`);
    }
    const t = now();
    res = decide({ kind, statuses, now: t, startedAt, ...opts });
    if (res.decision !== 'wait') break;
    if (res.reason !== lastLog) { core.info(res.reason); lastLog = res.reason; }
    await sleep(Math.max(1, Math.min(pollIntervalMs, res.deadline - t)));
  }

  core.setOutput('decision', res.decision);
  if (res.decision === 'run-here') { core.info(res.reason); return res; }

  const s = res.status;
  const link = s.target_url ? ` ([log](${s.target_url}))` : '';
  const detail = s.description ? `: ${s.description}` : '';
  const summary = (line) => env.GITHUB_STEP_SUMMARY && fs.appendFileSync(env.GITHUB_STEP_SUMMARY, `${line}\n`);
  core.info(`${res.reason} (${s.creator.login}${detail})${s.target_url ? ` — ${s.target_url}` : ''}`);

  if (res.decision === 'take-pass') {
    summary(`Passed on our CI (\`hazel-ci / ${kind}\`${detail})${link}.`);
    return res;
  }

  const log = await fetchText(fetchFn, s.target_url, core);
  if (log !== null) {
    const tail = tailLines(log);
    core.info(tail.truncated ? `--- end of log (last ${tail.shown} of ${tail.total} lines) ---` : '--- log ---');
    core.info(tail.body);
  } else if (s.target_url) {
    core.warning(`Could not fetch log from ${s.target_url}.`);
  }

  if (kind === 'quick') {
    const xml = await fetchText(fetchFn, junitUrlOf(s.target_url), core);
    if (xml && /<testsuite\b/.test(xml)) {
      fs.mkdirSync(path.dirname(junitOut), { recursive: true });
      fs.writeFileSync(junitOut, xml);
      const failures = failedTests(xml);
      if (failures.length > 0) {
        core.info(`--- failed tests (${failures.length}) ---`);
        for (const f of failures.slice(0, MAX_SHOWN_FAILURES)) {
          core.info(`FAIL ${f.classname ? `${f.classname} :: ${f.name}` : f.name}`);
          if (f.detail) core.info(f.detail);
        }
        if (failures.length > MAX_SHOWN_FAILURES) core.info(`... and ${failures.length - MAX_SHOWN_FAILURES} more (see Quick Test Report).`);
      }
    }
  }

  summary(`Failed on our CI (\`hazel-ci / ${kind}\`${detail})${link}. Re-run failed jobs to run this check on GitHub.`);
  core.setFailed(`${res.reason}${detail}${s.target_url ? ` — ${s.target_url}` : ''}`);
  return res;
}

module.exports = {
  APPEAR_TIMEOUT_MS, RUN_LIMIT_MS, POLL_INTERVAL_MS,
  parseCreators, latestTrustedStatus, decide, junitUrlOf, failedTests, tailLines, run,
};
