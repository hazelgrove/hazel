// Chooses the machines of a run: the first of our own pools with enough online,
// idle runners for all its jobs, else GitHub's `ubuntu-24.04-arm`. Also GitHub's
// when RUNNER_CHECK_TOKEN is unset or the query fails. Called by ci.yml for
// Static and Fast checks (`push`) and by pre-land-full-tests.yml for the parts of
// Full tests (`full`). Those workflows decide who may ask: never a fork's code,
// never a re-run. Tested by choose-runner.test.js.
'use strict';

const { execFileSync } = require('node:child_process');
const { createHash } = require('node:crypto');

const HOSTED = ['ubuntu-24.04-arm'];

// What decides which opam packages a commit builds with, as in the cache key of
// setup-hazel-toolchain.
const PACKAGE_FILES = [
  'hazel.opam.locked',
  '.github/actions/setup-hazel-toolchain/action.yml',
  '.github/opam-repositories.yml',
  'scripts/fetch-opam-repositories.sh',
  'scripts/opam-repos.sh',
  'opam-overlay',
];

// The runners on iphito come with their packages installed and carry this hash
// of them as the label `hazel-tc-HASH`. A commit with other packages finds no
// such runner, rather than one that would first build them. The program that
// makes the runners computes the same hash: change both together. It reads git's
// tree, so a sparse checkout is enough.
function packagesHash() {
  const lines = execFileSync('git', ['ls-tree', '-r', 'HEAD', '--', ...PACKAGE_FILES], {
    cwd: `${__dirname}/../..`,
    encoding: 'utf8',
  })
    .trimEnd()
    .split('\n')
    .map((line) => {
      const [, , blob, file] = line.split(/\s+/);
      return `${blob} ${file}\n`;
    })
    .sort();
  return createHash('sha256').update(lines.join('')).digest('hex').slice(0, 12);
}

// In order of preference. Labels are matched case-insensitively.
const pools = {
  push: (packages) => [
    { name: 'iphito', labels: ['iphito-push', `hazel-tc-${packages}`] },
    { name: 'batcat', labels: ['self-hosted', 'Linux', 'ARM64', 'batcat'] },
    { name: 'fplab', labels: ['self-hosted', 'Linux', 'X64', 'fplab'] },
  ],
  full: (packages) => [{ name: 'iphito', labels: ['iphito-full', `hazel-tc-${packages}`] }],
};

async function listRunners({ owner, repo }, token, fetch) {
  // One deadline for the entire listing, including response bodies.
  const signal = AbortSignal.timeout(5000);
  const runners = [];
  for (let page = 1; ; page += 1) {
    const res = await fetch(
      `https://api.github.com/repos/${owner}/${repo}/actions/runners?per_page=100&page=${page}`,
      {
        signal,
        headers: {
          Authorization: `Bearer ${token}`,
          Accept: 'application/vnd.github+json',
          'X-GitHub-Api-Version': '2022-11-28',
        },
      }
    );
    if (!res.ok) throw new Error(`HTTP ${res.status}`);
    const data = await res.json();
    const batch = Array.isArray(data.runners) ? data.runners : [];
    runners.push(...batch);
    const total = typeof data.total_count === 'number' ? data.total_count : runners.length;
    if (batch.length < 100 || runners.length >= total) return runners;
  }
}

function hasLabels(runner, labels) {
  if (!Array.isArray(runner.labels)) return false;
  const present = new Set(runner.labels.map((l) => String(l.name || '').toLowerCase()));
  return labels.every((label) => present.has(label.toLowerCase()));
}

async function choose({ context, core, kind, needed, token, fetch }) {
  if (needed === 0) {
    core.info('No check will run; not querying runners.');
    return HOSTED;
  }
  if (!token) {
    core.info(`RUNNER_CHECK_TOKEN is not set; using ${HOSTED}.`);
    return HOSTED;
  }
  try {
    const candidates = pools[kind](packagesHash());
    const runners = await listRunners(context.repo, token, fetch);
    for (const { name, labels } of candidates) {
      const online = runners.filter((r) => r.status === 'online' && hasLabels(r, labels));
      const idle = online.filter((r) => r.busy === false);
      core.info(
        `${name} (${labels.join(', ')}): ${idle.length} idle of ${online.length} online, ${needed} needed.`
      );
      if (idle.length >= needed) return labels;
    }
    core.info(`No pool of ours qualifies; using ${HOSTED}.`);
  } catch (err) {
    core.warning(`Could not choose one of our runners (${err.message}); using ${HOSTED}.`);
  }
  return HOSTED;
}

// Sets the output `runs-on`, a JSON array of labels.
async function run({
  token = process.env.RUNNER_CHECK_TOKEN,
  fetch = globalThis.fetch,
  core,
  ...rest
}) {
  core.setOutput('runs-on', JSON.stringify(await choose({ core, token, fetch, ...rest })));
}

module.exports = { run, packagesHash, PACKAGE_FILES };
