// Tests run_node.sh and merge_junit.js on a stand-in for haz3ltest.bc.js, and
// SuiteRunner, which runs haz3ltest's suites, at the end:
//   dune build @test/test-run-node
// SuiteShard's own split is tested in Test_SuiteShard.re.
'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const { spawn, spawnSync } = require('node:child_process');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { merge, parse } = require('./merge_junit.js');

// Cases 0..22: 3 fails, 4 errors and 5 is skipped if FAIL is set. CRASH=i (or
// "all") exits shard i before it reports, KILLED=i has a signal do so, SKIP_ALL skips every case, and
// GITHUB_ACTIONS ends the output as Alcotest does there. HANG makes every shard
// report its process id on the "ready" FIFO and block on "go" (shard 0) or
// "hang" (the others) until signalled or released. Written the way the junit library prints.
const CASES = 23;
const STAND_IN = `
  const fs = require('fs');
  const env = process.env;
  const [i, n] = (env.HAZEL_TEST_SHARD || '0/1').split('/').map(Number);
  console.log('args', JSON.stringify(process.argv.slice(2)), 'shard', i, n);
  if (env.SHOW_STACK) {
    const soft = require('child_process').execFileSync('bash', ['-c', 'ulimit -Ss']).toString().trim();
    console.log('limit', soft, process.execArgv.find(a => a.startsWith('--stack-size=')));
  }
  if (env.CRASH === String(i) || env.CRASH === 'all') process.exit(7);
  if (env.KILLED === String(i)) {
    if (env.PARTIAL) {
      fs.writeFileSync(env.HAZEL_JUNIT_PATH || 'junit_tests.xml',
        '<testsuites><testsuite name="S">');
    }
    process.kill(process.pid, 'SIGKILL');
  }
  if (env.HANG) {
    const ready = fs.openSync('ready', 'w');
    fs.writeSync(ready, i + ' ' + process.pid + '\\n');
    fs.closeSync(ready);
    const gate = fs.openSync(i === 0 ? 'go' : 'hang', 'r');
    const why = Buffer.alloc(1);
    fs.readSync(gate, why, 0, 1, null);
    fs.closeSync(gate);
    if (String(why) === 'o') fs.writeFileSync('outlived' + i, '');
  }
  if (env.HAZEL_LAW_REPORT && env.MISS_LAWS !== String(i))
    fs.writeFileSync(env.HAZEL_LAW_REPORT, '[]');
  const skipAll = env.SKIP_ALL
    ? Object.fromEntries([...Array(23).keys()].map((c) => [c, '<skipped></skipped>']))
    : null;
  const bodies = skipAll || (env.FAIL ? {
    3: '<failure message="m" type="t">1 &lt; 2\\n$1 $&amp;</failure>',
    4: '<error message="m" type="t">boom</error>',
    5: '<skipped></skipped>',
  } : {});
  const mine = [...Array(${CASES}).keys()].filter((c) => c % n === i);
  const count = (c, tag) =>
    mine.includes(c) && (bodies[c] || '').startsWith(tag) ? 1 : 0;
  const skipped = mine.filter((c) => (bodies[c] || '').startsWith('<skipped'));
  for (const c of skipped) console.log('  \\u001b[33m[SKIP]\\u001b[0m  S  ' + c);
  const cases = mine.map((c) =>
    '<testcase name="c' + c + '" classname="S" time="0">' + (bodies[c] || '') +
    '</testcase>');
  fs.writeFileSync(env.HAZEL_JUNIT_PATH || 'junit_tests.xml',
    '<testsuites><testsuite package="S" id="0" name="S" timestamp="T"' +
    ' hostname="localhost" tests="' + mine.length + '" failures="' + count(3, '<failure') +
    '" errors="' + count(4, '<error') + '" skipped="' + skipped.length + '" time="0">' +
    '<properties></properties>' + cases.join('') + '</testsuite></testsuites>\\n');
  console.log(mine.length + ' tests run.');
  if (env.GITHUB_ACTIONS) console.log('::endgroup::');
  process.exit(count(3, '<failure') + count(4, '<error') ? 1 : 0);
`;

const RUN_NODE = path.join(__dirname, 'run_node.sh');

function run(env, args = [], { script = RUN_NODE, stale, timeout, command = ['bash', script] } = {}) {
  const cwd = fs.mkdtempSync(path.join(os.tmpdir(), 'run-node-test-'));
  if (stale) fs.writeFileSync(path.join(cwd, 'junit_tests.xml'), stale);
  fs.writeFileSync(path.join(cwd, 'stub.js'), '');
  fs.writeFileSync(path.join(cwd, 'tests.js'), STAND_IN);
  const inherited = { ...process.env };
  for (const name of Object.keys(inherited)) {
    if (/^(HAZEL_|DUNE_JOBS$|INSIDE_DUNE$|NODE_|SHOW_SKIPS$|GITHUB_ACTIONS$)/.test(name)) delete inherited[name];
  }
  const result = spawnSync(command[0], [...command.slice(1), ...args], {
    cwd,
    timeout,
    encoding: 'utf8',
    env: { ...inherited, IDB_STUB: './stub.js', TEST_JS: './tests.js', ...env },
  });
  const report = path.join(cwd, env.HAZEL_JUNIT_PATH || 'junit_tests.xml');
  return {
    ...result,
    cwd,
    xml: fs.existsSync(report) ? fs.readFileSync(report, 'utf8') : null,
  };
}

// What the only run under root left in its log directory.
function shardFiles(root) {
  const logs = path.join(root, '_build/haz3ltest-shards');
  const runs = fs.readdirSync(logs);
  assert.equal(runs.length, 1);
  return fs.readdirSync(path.join(logs, runs[0])).sort();
}

const testcases = (xml) =>
  xml.match(/<testcase\b[\s\S]*?<\/testcase>/g).sort();
// How many processes ran the suite. One is not announced, so the stand-in must
// show that it ran, or a script that gave up would count as one.
const processes = ({ status, stdout, stderr }) => {
  const match = stdout.match(/in (\d+) processes/);
  if (match) return Number(match[1]);
  assert.equal(status, 0, stderr);
  assert.match(stdout, /^args .* shard 0 1$/m);
  return 1;
};

for (const FAIL of ['', '1']) {
  for (const n of [2, 4, 30]) {
    test(`${n} shards report what one does${FAIL && ', with failures'}`, () => {
      const one = run({ FAIL, HAZEL_TEST_SHARDS: '1' });
      const many = run({ FAIL, HAZEL_TEST_SHARDS: String(n) });
      assert.equal(processes(many), n);
      assert.equal(one.status, FAIL ? 1 : 0);
      assert.equal(many.status, one.status);
      assert.deepEqual(testcases(many.xml), testcases(one.xml));
      assert.equal(testcases(many.xml).length, CASES);
      assert.deepEqual(parse(many.xml).counts, parse(one.xml).counts);
      assert.equal(many.xml.match(/<testsuite\b/g).length, 1);
    });
  }
}

test('only failing shards print their logs', () => {
  const { stdout } = run({ FAIL: '1', HAZEL_TEST_SHARDS: '8' });
  const logs = [...stdout.matchAll(/^args .* shard (\d+) 8$/gm)].map((m) => m[1]);
  assert.deepEqual(logs, ['3', '4']);
  assert.match(stdout, /23 tests: 2 failed, 1 skipped/);
  assert.match(stdout, /^FAILED S: c3\nFAILED S: c4$/m);
  assert.match(stdout, /2 of 8 shards failed: 3 4/);
});

test('a crashed shard fails the run and the others are still reported', () => {
  const { cwd, status, stderr, xml } = run({ CRASH: '1', HAZEL_TEST_SHARDS: '4' });
  assert.equal(status, 1);
  assert.match(stderr, /leaving out .*1\.xml/);
  assert.equal(testcases(xml).filter((c) => c.includes('classname="S"')).length, 17);
  assert.deepEqual(shardFiles(cwd), [
    '0.laws', '0.log', '0.xml', '1.log', '2.laws', '2.log', '2.xml', '3.laws', '3.log', '3.xml',
  ]);
});

// The entries for shards without a complete report. extended-tests.yml files an
// issue per classname and name, so these are the same whichever shard it was.
const missingEntries = (xml) => testcases(xml).filter((c) => c.startsWith(
  '<testcase name="every shard leaves a complete report" classname="run_node.sh"'));

test('the report has a failing entry for a shard that crashed', () => {
  for (const CRASH of ['1', '3']) {
    const { stdout, xml } = run({ CRASH, HAZEL_TEST_SHARDS: '4' });
    const tests = CRASH === '1' ? 17 : 18;
    const { counts } = parse(xml);
    assert.equal(counts.tests, tests + 1);
    assert.equal(counts.failures, 1);
    const entries = missingEntries(xml);
    assert.equal(entries.length, 1);
    const [, message, body] =
      entries[0].match(/<failure message="([^"]*)"[^>]*>([^<]*)<\/failure>/);
    for (const text of [message, body]) {
      assert.match(text, new RegExp(`shard ${CRASH}/4 .*exit code 7`));
    }
    assert.match(body, new RegExp(`haz3ltest-shards/\\w+/${CRASH}\\.log`));
    // The heading it gives for the log is the one run_node.sh prints.
    const [heading] = body.match(/===== .* =====/);
    assert.ok(stdout.includes(`\n${heading}\n`));
    assert.match(stdout, new RegExp(`^${tests} tests: 0 failed, 0 skipped$`, 'm'));
    assert.match(stdout, /^1 of 4 shards left no complete report/m);
  }
});

// Stands in for perf stat, which exits with 0 when a signal ends its command.
const PERF = `#!/usr/bin/env bash
while [ "$1" != -- ]; do
  [ "$1" != -o ] || echo '100,,instructions:u,1,100.00,,' >"$2"
  shift
done
shift
"$@"
code=$?
[ "$code" -lt 128 ] || exit 0
exit "$code"
`;

test('a shard that a signal ends under perf fails and prints its log', () => {
  const bin = fs.mkdtempSync(path.join(os.tmpdir(), 'run-node-test-'));
  fs.writeFileSync(path.join(bin, 'perf'), PERF, { mode: 0o755 });
  const { cwd, status, stdout, xml } = run({
    KILLED: '1',
    HAZEL_TEST_SHARDS: '2',
    HAZEL_TEST_COUNT_INSTRUCTIONS: '1',
    PATH: `${bin}:${process.env.PATH}`,
  });
  assert.equal(status, 1);
  assert.deepEqual(shardFiles(cwd), ['0.laws', '0.log', '0.perf', '0.xml', '1.log', '1.perf']);
  assert.match(stdout, /^===== shard 1\/2 =====\nargs .* shard 1 2$/m);
  assert.match(stdout, /^1 of 2 shards failed: 1$/m);
  assert.equal(missingEntries(xml).length, 1);
});

test('a shard that a signal ends under perf mid-report fails and prints its log', () => {
  const bin = fs.mkdtempSync(path.join(os.tmpdir(), 'run-node-test-'));
  fs.writeFileSync(path.join(bin, 'perf'), PERF, { mode: 0o755 });
  const { status, stdout, xml } = run({
    KILLED: '1',
    PARTIAL: '1',
    HAZEL_TEST_SHARDS: '2',
    HAZEL_TEST_COUNT_INSTRUCTIONS: '1',
    PATH: `${bin}:${process.env.PATH}`,
  });
  assert.equal(status, 1);
  assert.match(stdout, /^===== shard 1\/2 =====\nargs .* shard 1 2$/m);
  assert.match(stdout, /^1 of 2 shards failed: 1$/m);
  assert.equal(missingEntries(xml).length, 1);
});

test('if every shard crashes, the report has their entries', () => {
  const { status, stdout, xml } =
    run({ CRASH: 'all', HAZEL_TEST_SHARDS: '4' }, [], { stale: 'stale' });
  assert.equal(status, 1);
  assert.equal(parse(xml).counts.tests, 4);
  assert.equal(missingEntries(xml).length, 4);
  assert.match(stdout, /^0 tests: 0 failed, 0 skipped$/m);
  assert.match(stdout, /^4 of 4 shards left no complete report/m);
});

test('a crashed shard has its entry even if the others ran no test', () => {
  const { status, xml } =
    run({ CRASH: '1', SKIP_ALL: '1', HAZEL_TEST_SHARDS: '4' });
  assert.equal(status, 1);
  assert.equal(missingEntries(xml).length, 1);
});

test('a report that is cut short gets an entry', () => {
  // Where the entry names the log, the & must be escaped and the control
  // characters replaced.
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'run-node-test-&\x01\x1b'));
  const { xml } = run({ HAZEL_TEST_SHARDS: '1' });
  fs.writeFileSync(path.join(dir, '0.laws'), '[]');
  fs.writeFileSync(path.join(dir, '0.xml'), xml);
  fs.writeFileSync(path.join(dir, '1.xml'), xml.slice(0, -30));
  const out = path.join(dir, 'junit.xml');
  const { status } = spawnSync(process.execPath,
    [path.join(__dirname, 'merge_junit.js'), out, dir, '0', '0']);
  assert.equal(status, 1);
  const merged = fs.readFileSync(out, 'utf8');
  assert.equal(parse(merged).counts.tests, CASES + 1);
  const [entry] = missingEntries(merged);
  assert.match(entry, /run-node-test-&amp;\ufffd\ufffd\w/);
  // A shard that exits with 0 has its log kept, but not printed.
  assert.doesNotMatch(entry, /=====/);
});

test('the finished shards of a run that was stopped are merged', () => {
  const { cwd } = run({ FAIL: '1', HAZEL_TEST_SHARDS: '4' });
  const logs = path.join(cwd, '_build/haz3ltest-shards');
  const dir = path.join(logs, fs.readdirSync(logs)[0]);
  const out = path.join(cwd, 'stopped.xml');
  const merged = () => {
    spawnSync(process.execPath, [path.join(__dirname, 'merge_junit.js'), out, dir, '--stopped']);
    return fs.readFileSync(out, 'utf8');
  };
  assert.deepEqual(testcases(merged()).length, CASES);
  // Shard 3 has the failure of case 3, and shard 0 the error of case 4.
  for (const i of [1, 2]) fs.rmSync(path.join(dir, `${i}.xml`));
  const xml = merged();
  assert.match(xml, /name="c3"[^>]*><failure/);
  assert.match(xml, /name="c4"[^>]*><error/);
  const entries = missingEntries(xml);
  assert.equal(entries.length, 1);
  assert.match(entries[0], /2 of 4 shards had not finished[\s\S]*Not finished: 1, 2</);
  assert.equal(parse(xml).counts.tests, CASES - 6 - 6 + 1);
});

// Runs run_node.sh in the background of a script that waits on the "ready" FIFO
// until all three shards report their pids, runs ACTION on $pid (whose output
// is the pipe "out") and waits for run_node.sh to exit. Then it opens the gates
// that the shards wait at: one that run_node.sh has not stopped writes down that
// it outlived it. A stopped one cannot, as its signal comes before the gate. The
// inherited "done" FIFO ends when every shard has exited.
// Without set -m, bash would have the script ignore INT, as it does for what it
// starts in the background, and what is ignored from the start can't be trapped.
function interrupt(action) {
  const { cwd, stdout, error, status, stderr } = run({ HANG: '1', HAZEL_TEST_SHARDS: '3' }, [], {
    // On deadlock, spawnSync signals the driver. The runner and its shards
    // share a separate process group under job control.
    timeout: 60000,
    command: ['bash', '-c', `
      set -m
      mkfifo out ready go hang done
      exec 4<>ready
      exec 5<>go
      exec 6<>hang
      exec 9<>done
      exec 7>done
      exec 8<done
      exec 9>&-
      bash -x "$0" >out 2>trace 4<&- 5<&- 6<&- 8<&- &
      pid=$!
      trap 'kill -KILL -- "-$pid" 2>/dev/null; exit 1' TERM
      echo "waiting for shards to start" >phase
      exec 7>&-
      exec 3<out
      for _ in 0 1 2; do
        IFS=' ' read -r i shard_pid <&4
        printf '%s' "$shard_pid" >"pid$i"
      done
      echo "waiting for runner to exit" >phase
      ${action}
      wait "$pid"
      echo "exit $?"
      echo "waiting for shards to exit" >phase
      printf o >&5
      printf oo >&6
      IFS= read -r _ <&8 || true`, RUN_NODE],
  });
  const read = (file) => fs.readFileSync(path.join(cwd, file), 'utf8');
  if (error || status !== 0) {
    const phase = fs.existsSync(path.join(cwd, 'phase')) ? read('phase').trim() : 'setup';
    assert.fail(`${action}, ${phase}: ${error || stderr}`);
  }
  const pids = [0, 1, 2].map((i) => read(`pid${i}`));
  const [kill] = read('trace').match(/^\++ kill .*$/m) || [''];
  const signalled = [0, 1, 2].filter((i) => kill.split(' ').includes(pids[i]));
  const left = [0, 1, 2].filter((i) => fs.existsSync(path.join(cwd, `outlived${i}`)));
  return { stdout, signalled, left: left.length };
}

test('an interrupted run stops its shards', () => {
  const all = { signalled: [0, 1, 2], left: 0 };
  assert.deepEqual(interrupt('kill -INT "$pid"'), { stdout: 'exit 130\n', ...all });
  assert.deepEqual(interrupt('kill -TERM "$pid"'), { stdout: 'exit 143\n', ...all });
  assert.deepEqual(interrupt('kill -HUP "$pid"'), { stdout: 'exit 129\n', ...all });
  // It next writes when a shard ends, so shard 0 waits until the pipe is closed.
  // As that one has ended, its id may be another process's.
  assert.deepEqual(interrupt('exec 3<&-; printf x >&5'),
    { stdout: 'exit 141\n', signalled: [1, 2], left: 0 });
});

test('under dune, logs are kept outside the build context', () => {
  const root = fs.mkdtempSync(path.join(os.tmpdir(), 'run-node-test-'));
  const INSIDE_DUNE = path.join(root, '_build/default');
  assert.equal(run({ INSIDE_DUNE, HAZEL_TEST_SHARDS: '2' }).status, 0);
  assert.deepEqual(shardFiles(root), ['0.laws', '0.log', '0.xml', '1.laws', '1.log', '1.xml']);
});

// Dune reuses a rule's last success unless a dependency changed, and it takes
// an (env_var) to make a variable one.
test('dune reruns the suite when a setting that changes its result does', () => {
  const rules = fs.readFileSync(path.join(__dirname, 'dune'), 'utf8')
    .split(/^(?=\()/m)
    .filter((stanza) => stanza.includes('%{dep:run_node.sh}'));
  // runtest, test-quick and test-perf, whose one process has no shards.
  assert.equal(rules.length, 3);
  for (const rule of rules) {
    const suite = rule.includes('(alias test-perf)')
      ? [] : ['HAZEL_TEST_SHARD', 'HAZEL_TEST_LAWS', 'QCHECK_SEED', 'QCHECK_COUNT', 'QCHECK_LONG',
        'QCHECK_LONG_FACTOR', 'HAZEL_FRESH'];
    const names = [...suite, 'NODE_OPTIONS', 'ALCOTEST_QUICK_TESTS',
      'ALCOTEST_TAGS', 'ALCOTEST_BAIL', 'HAZEL_TEST_RERUN'];
    for (const name of names) {
      assert.ok(rule.includes(`(env_var ${name})`),
        `${rule}does not declare ${name}`);
    }
    assert.ok(rule.includes('%{bin:node}'), `${rule}does not depend on node`);
    // The number of shards changes no result, and as a dependency would keep
    // machines that differ in it from sharing one.
    assert.ok(!rule.includes('(env_var HAZEL_TEST_SHARDS)'), rule);
  }
});

// A /proc/meminfo with this much available.
function meminfo(gib) {
  const file = path.join(
    fs.mkdtempSync(path.join(os.tmpdir(), 'run-node-test-')), 'meminfo');
  fs.writeFileSync(file,
    `MemTotal: 99999999 kB\nMemAvailable: ${Math.round(gib * 1024 * 1024)} kB\n`);
  return file;
}

test('memory limits the default number of processes', () => {
  const count = (gib, env) =>
    processes(run({ HAZEL_TEST_MEMINFO: meminfo(gib), ...env }));
  assert.equal(count(14.5, { DUNE_JOBS: '16' }), 4);
  assert.equal(count(60, { DUNE_JOBS: '16' }), 16);
  assert.equal(count(2, { DUNE_JOBS: '16' }), 1);
  assert.equal(count(0, { DUNE_JOBS: '16' }), 1);
  assert.equal(count(2, {}), 1);
  assert.equal(count(2, { HAZEL_TEST_SHARDS: '3' }), 3);
});

// A PATH on which vm_stat prints this, and a meminfo that does not exist, as on
// macOS.
function macos(output) {
  const bin = fs.mkdtempSync(path.join(os.tmpdir(), 'run-node-test-'));
  fs.writeFileSync(path.join(bin, 'output'), output);
  fs.writeFileSync(path.join(bin, 'vm_stat'),
    '#!/bin/sh\ncat "$(dirname "$0")/output"\n', { mode: 0o755 });
  return {
    HAZEL_TEST_MEMINFO: path.join(bin, 'missing'),
    PATH: `${bin}${path.delimiter}${process.env.PATH}`,
  };
}

// Each argument is in GiB. The pages left out would allow 16 more shards each.
function vmStat({ free, inactive, speculative, pageSize = 16384 }) {
  const line = (name, gib) =>
    `${`${name}:`.padEnd(30)}${String(Math.round(gib * 2 ** 30 / pageSize)).padStart(18)}.\n`;
  return `Mach Virtual Memory Statistics: (page size of ${pageSize} bytes)\n` +
    line('Pages free', free) + line('Pages active', 48) +
    line('Pages inactive', inactive) + line('Pages speculative', speculative) +
    line('Pages throttled', 48) + line('Pages wired down', 48) +
    line('Pages purgeable', 48) + line('File-backed pages', 48) +
    line('Pages tag-storage free', 48);
}

test('on macOS, the memory available now is the limit', () => {
  const count = (output, env) =>
    processes(run({ DUNE_JOBS: '16', ...macos(output), ...env }));
  // 14.5 GiB needs all three: without any one of them, fewer shards fit.
  const some = { free: 4.5, inactive: 6, speculative: 4 };
  assert.equal(count(vmStat(some)), 4);
  assert.equal(count(vmStat({ ...some, pageSize: 4096 })), 4);
  assert.equal(count(vmStat({ ...some, free: 50 })), 16);
  assert.equal(count(vmStat({ free: 1, inactive: 1, speculative: 0 })), 1);
  assert.equal(count(vmStat(some), { DUNE_JOBS: '2' }), 2);
  assert.equal(count(vmStat(some), { HAZEL_TEST_SHARDS: '6' }), 6);
});

test('vm_stat output that cannot be read allows 4 processes', () => {
  const good = vmStat({ free: 50, inactive: 50, speculative: 0 });
  for (const output of [
    '', 'vm_stat: failed\n',
    good.replace('page size of', 'pages of'),
    good.replace('Pages inactive', 'Inactive'),
    good.replace(/(Pages free: +)\d+/, '$1many'),
  ]) {
    assert.equal(
      processes(run({ DUNE_JOBS: '16', ...macos(output) })), 4, output);
  }
});

test('the number of processes', () => {
  const HAZEL_TEST_MEMINFO = meminfo(60);
  const cores = Math.min(os.cpus().length, 16);
  assert.equal(processes(run({ HAZEL_TEST_SHARDS: '3', DUNE_JOBS: '2' })), 3);
  assert.equal(processes(run({ HAZEL_TEST_MEMINFO, DUNE_JOBS: '2' })), 2);
  assert.equal(processes(run({ HAZEL_TEST_MEMINFO, DUNE_JOBS: '1' })), 1);
  assert.ok(processes(run({ HAZEL_TEST_MEMINFO })) <= cores);
  assert.equal(
    processes(run({ HAZEL_TEST_MEMINFO, DUNE_JOBS: 'auto' })),
    processes(run({ HAZEL_TEST_MEMINFO })));
});

test('an invalid HAZEL_TEST_SHARDS is refused and leaves no earlier report', () => {
  for (const HAZEL_TEST_SHARDS of ['x', '0']) {
    const { status, xml } = run({ HAZEL_TEST_SHARDS }, [], { stale: 'stale' });
    assert.equal(status, 2);
    assert.equal(xml, null);
  }
});

test('quick runs are split, runs of named tests are not', () => {
  const HAZEL_TEST_SHARDS = '2';
  for (const flag of ['-q', '--quick-tests']) {
    assert.equal(processes(run({ HAZEL_TEST_SHARDS }, [flag])), 2);
  }
  // Alcotest rejects --quick and --quick-only, so it gets to say so once.
  for (const args of [
    ['test', 'A b', '3', '-q'], ['list'], ['-v'], ['--quick'], ['--quick-only'],
  ]) {
    const { stdout } = run({ HAZEL_TEST_SHARDS }, args);
    assert.ok(stdout.startsWith(`args ${JSON.stringify(args)} shard 0 1`));
  }
  const { stdout } = run({ HAZEL_TEST_SHARDS, HAZEL_TEST_SHARD: '1/5' });
  assert.ok(stdout.startsWith('args [] shard 1 5'));
});

test('a named group has room for skipped cases within the native stack', t => {
  const { status, stdout, stderr } = run({ SHOW_STACK: '1' }, ['test', 'A'], {
    command: ['bash', '-c', `
      ulimit -Ss 8192 && ulimit -Hs 32768 || exit 77
      exec bash "$@"
    `, 'limit', RUN_NODE],
  });
  if (status === 77) return t.skip('The host cannot offer a 32 MiB stack');
  assert.equal(status, 0, stderr);
  const [, soft, v8] = stdout.match(/limit (\d+) --stack-size=(\d+)/);
  assert.ok(8192 < Number(v8) && Number(v8) < Number(soft) && Number(soft) <= 32768, stdout);
});

test('runs that are not split ignore HAZEL_TEST_SHARDS', () => {
  const HAZEL_TEST_SHARDS = '0';
  assert.equal(processes(run({ HAZEL_TEST_SHARDS }, ['--help'])), 1);
  assert.equal(processes(run({ HAZEL_TEST_SHARDS }, ['test', 'A'])), 1);
  assert.equal(run({ HAZEL_TEST_SHARDS, HAZEL_TEST_SHARD: '1/5' }).status, 0);
});

test('HAZEL_JUNIT_PATH names the merged report', () => {
  const { cwd, xml } = run({ HAZEL_TEST_SHARDS: '2', HAZEL_JUNIT_PATH: 'r.xml' });
  assert.equal(testcases(xml).length, CASES);
  assert.ok(!fs.existsSync(path.join(cwd, 'junit_tests.xml')));
});

test('a report path beginning with a dash is not read as options', () => {
  const { status, xml } =
    run({ HAZEL_TEST_SHARDS: '2', HAZEL_JUNIT_PATH: '-r.xml' });
  assert.equal(status, 0);
  assert.equal(testcases(xml).length, CASES);
});

test('characters XML forbids are dropped', () => {
  const { xml } = run({ HAZEL_TEST_SHARDS: '1' });
  const body = (text) => xml.replace('</testcase>', `${text}</testcase>`);
  assert.equal(
    merge([parse(body('&#27;[1;31mred&#27;[0m &#0;&#11;&#31; &#9;&#10;&#13;&#127;'))]).xml,
    body('red \ufffd\ufffd\ufffd &#9;&#10;&#13;&#127;'));
});

test('reports cut short are rejected', () => {
  const { xml } = run({ HAZEL_TEST_SHARDS: '1' });
  assert.equal(merge([parse(xml)]).xml, xml);
  assert.throws(() => parse(''), /complete/);
  assert.throws(() => parse(xml.slice(0, -30)), /complete/);
  assert.throws(() => parse(xml.replace(/<testcase[^>]*><\/testcase>/, '')), /declared/);
});

test('a run in which no test ran fails and writes no report', () => {
  const { status, stdout, stderr, xml } =
    run({ SKIP_ALL: '1', HAZEL_TEST_SHARDS: '4' }, [], { stale: 'stale' });
  // Every shard passes, so the failure is the merger's.
  assert.equal(stdout.match(/^shard \d\/4: \d+ tests run\.$/gm).length, 4);
  assert.doesNotMatch(stdout, /FAILED|shards failed/);
  assert.equal(status, 1);
  assert.match(stderr, /no tests ran/);
  assert.equal(xml, null);
});

test('the merger removes an earlier report when no test ran', () => {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'run-node-test-'));
  const out = path.join(dir, 'junit.xml');
  fs.writeFileSync(out, 'stale');
  fs.writeFileSync(path.join(dir, '0.laws'), '[]');
  fs.writeFileSync(path.join(dir, '0.xml'),
    run({ SKIP_ALL: '1', HAZEL_TEST_SHARDS: '1' }).xml);
  const { status } = spawnSync(process.execPath,
    [path.join(__dirname, 'merge_junit.js'), out, dir, '0']);
  assert.equal(status, 1);
  assert.ok(!fs.existsSync(out));
});

test('the summary line is shown under GitHub Actions', () => {
  const { status, stdout } = run({ GITHUB_ACTIONS: 'true', HAZEL_TEST_SHARDS: '2' });
  assert.equal(status, 0);
  assert.match(stdout, /^shard 0\/2: 12 tests run\.$/m);
  assert.match(stdout, /^shard 1\/2: 11 tests run\.$/m);
});

// SuiteRunner, which runs haz3ltest's suites, in two programs that dune names:
// runner_standin.bc.js has three cases of its own and starts at once, and the
// real haz3ltest.bc.js takes seconds, so only one test starts it.
const { REAL_TEST_JS, RUNNER_STANDIN_JS, REAL_IDB_STUB } = process.env;
const built = (js) =>
  ({ skip: !(js && REAL_IDB_STUB) && 'run through dune for this' });
const real = built(REAL_TEST_JS);
const runner = built(RUNNER_STANDIN_JS);
// Uneven parts and rejected draws. The same law runs in one process, on
// fewer shards than parts, or with a part to itself.
function runLaw(shards, mode = '0', args = [], env = {}) {
  return run({
    TEST_JS: path.resolve(RUNNER_STANDIN_JS),
    IDB_STUB: path.resolve(REAL_IDB_STUB),
    STANDIN_LAW: mode,
    HAZEL_TEST_SHARDS: String(shards),
    QCHECK_SEED: '2468',
    QCHECK_LONG: '0',
    QCHECK_LONG_FACTOR: '1',
    HAZEL_FRESH: '',
    ...env,
  }, args);
}

// Copy the artifacts in reverse order, as four different machines would
// leave them. No worker may decide a minimum from its own cases.
function matrix(start, shards = 16) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'matrix-'));
  const out = path.join(dir, 'junit_tests.xml');
  const parts = [];
  for (let i = 3; i >= 0; --i) {
    const part = path.join(dir, 'part-' + i);
    const result = start(shards, ['--ci-part', i + '/4', part]);
    assert.equal(result.xml, null);
    assert.doesNotMatch(result.stdout, /^Law: /m);
    parts[i] = result.status;
    for (const file of fs.readdirSync(part)) {
      const dest = path.join(dir, file);
      assert.ok(!fs.existsSync(dest), 'duplicate shard file ' + file);
      fs.copyFileSync(path.join(part, file), dest);
    }
  }
  return {
    dir, parts,
    gather() {
      const result = spawnSync(process.execPath, [
        path.join(__dirname, 'merge_junit.js'), out, dir, '--ci', String(shards),
      ], { encoding: 'utf8' });
      return { ...result, xml: fs.existsSync(out) ? fs.readFileSync(out, 'utf8') : null };
    },
  };
}

test('four machines cover exactly the same cases as one, including failures', () => {
  for (const FAIL of ['', '1']) {
    const { parts, gather } = matrix((n, args) =>
      run({ FAIL, HAZEL_TEST_SHARDS: String(n) }, args));
    assert.deepEqual(parts, FAIL ? [1, 0, 0, 1] : [0, 0, 0, 0]);
    const many = gather();
    const one = run({ FAIL, HAZEL_TEST_SHARDS: '1' });
    assert.equal(many.status, one.status);
    assert.deepEqual(testcases(many.xml), testcases(one.xml));
    assert.deepEqual(parse(many.xml).counts, parse(one.xml).counts);
  }
});

test('gathering requires every machine, its exit codes and both reports', () => {
  const { dir, gather } = matrix((n, args) => run({ HAZEL_TEST_SHARDS: String(n) }, args));
  fs.writeFileSync(path.join(dir, '1.exit'), '7');
  const badExit = gather();
  assert.equal(badExit.status, 1); // a process failed after writing a green report
  assert.equal(parse(badExit.xml).counts.failures, 1);
  assert.match(badExit.stderr, /shard 1\/16 exited with code 7/);
  fs.writeFileSync(path.join(dir, '1.exit'), '0');
  for (const name of ['0.exit', '1.xml', '2.laws']) {
    const file = path.join(dir, name);
    fs.renameSync(file, file + '.aside');
    const { status, xml } = gather();
    assert.equal(status, 1);
    assert.equal(missingEntries(xml).length, 1);
    fs.renameSync(file + '.aside', file);
  }
  for (const file of fs.readdirSync(path.join(dir, 'part-3'))) {
    fs.renameSync(path.join(dir, file), path.join(dir, file + '.aside'));
  }
  const { status, xml } = gather();
  assert.equal(status, 1);
  assert.equal(missingEntries(xml).length, 4);
});

test('a matrix needs a valid index and an equal share on each worker', () => {
  for (const part of ['1', '0/0', '0/1', '4/4', '0/3', '-1/4', '1/8']) {
    const result = run({ HAZEL_TEST_SHARDS: '4' }, ['--ci-part', part, 'parts']);
    assert.equal(result.status, 2, part);
  }
});

test('a law meets or misses its minimum over all four machines together', runner, () => {
  for (const minimum of ['4', '5']) {
    const { parts, gather } = matrix((n, args) => runLaw(n, minimum, args), 4);
    assert.deepEqual(parts, [0, 0, 0, 0]);
    const { status, stdout, stderr, xml } = gather();
    const missed = minimum === '5';
    assert.equal(status, Number(missed), stdout + stderr);
    assert.deepEqual(stdout.match(/^Law: .+$/gm), ['Law: a law: 15 tried, 10 accepted, 7 even']);
    assert.equal(parse(xml).counts.failures, Number(missed));
    if (missed) assert.match(stderr, /run_tests test '\^Laws\$' 1-3/);
  }
});

test('valid files with missing or duplicate subtotals cannot hide a missed aim', runner, () => {
  const { dir, gather } = matrix((n, args) => runLaw(n, '5', args), 4);
  // Baseline is 7/15 even (1.laws: 2/4, 2.laws: 2/6, 3.laws: 3/5). Dropping
  // 2.laws leaves 5/9 and duplicating 3.laws gives 10/20, both meeting 5/10.
  for (const [name, mutate] of [['2.laws', () => []], ['3.laws', (entry) => [entry, entry]]]) {
    const file = path.join(dir, name);
    const saved = fs.readFileSync(file, 'utf8');
    fs.writeFileSync(file, JSON.stringify(mutate(JSON.parse(saved)[0])));
    const { status, xml, stderr } = gather();
    assert.equal(status, 1);
    assert.equal(parse(xml).counts.failures, 1);
    assert.match(stderr, /received totals for [24] of 3 parts/);
    assert.match(stderr, /run_tests test '\^Laws\$' 1-3/);
    fs.writeFileSync(file, saved);
  }
});

test('a shard without its law counts leaves an incomplete report', () => {
  const { status, stderr, xml } = run({ MISS_LAWS: '1', HAZEL_TEST_SHARDS: '2' });
  assert.equal(status, 1);
  assert.match(stderr, /1\.laws/);
  assert.equal(missingEntries(xml).length, 1);
});

test('a law counts attempts and hits once across all its parts', runner, () => {
  // At this seed one part has only 2 even in 6 tries. The full 7 of
  // 15 meets the minimum of 4 in 10.
  for (const [env, minimum, accepted] of [
    [{}, '4', 10],
    [{ QCHECK_LONG: '1', QCHECK_LONG_FACTOR: '3' }, '2', 30],
  ]) {
    const one = runLaw(1, minimum, [], env);
    assert.equal(one.status, 0, one.stdout);
    const lines = one.stdout.match(/^Law: .+$/gm);
    assert.equal(lines.length, 1);
    assert.ok(lines[0].includes(`, ${accepted} accepted, `));
    for (const shards of [2, 3]) {
      const { stdout, status, xml } = runLaw(shards, minimum, [], env);
      assert.equal(status, 0, stdout);
      assert.deepEqual(stdout.match(/^Law: .+$/gm), lines);
      assert.equal(parse(xml).counts.tests, 4);
    }
  }
});

test('two slow laws sharing a name and counter keep separate totals', runner, () => {
  for (const shards of [1, 2, 5]) {
    const { status, stdout, xml } = runLaw(shards, 'twice');
    assert.equal(status, 0, stdout);
    assert.equal(parse(xml).counts.tests, 7);
    assert.deepEqual(stdout.match(/^Law: .+$/gm).sort(), [
      'Law: another law: 11 tried, 11 hit',
      'Law: another law: 13 tried, 13 hit',
    ]);
  }
});

test('a missed minimum fails the whole law and names its range', runner, () => {
  for (const shards of [1, 2]) {
    const { status, stdout, stderr, xml } = runLaw(shards, '5');
    assert.equal(status, 1);
    assert.match(stdout + stderr, /7 of 15 even, expected at least 5 in 10/);
    assert.match(stdout + stderr, /run_tests test '\^Laws\$' 1-3/);
    const { failures, errors } = parse(xml).counts;
    assert.equal(failures + errors, 1);
    if (shards > 1) {
      assert.match(xml, /<testcase name="a law, more" classname="HazelTests\.Laws"[^>]*><failure\b/);
    }
  }
  const replay = runLaw(1, '5', ['test', '^Laws$', '1-3']);
  assert.equal(replay.status, 1);
  assert.match(replay.stdout, /7 of 15 even, expected at least 5 in 10/);
  assert.equal(runLaw(1, '5', ['test', '^Laws$', '3']).status, 0);
});

test('a split law checks its maximum across all parts, both in the PR run and on replay', runner, () => {
  for (const shards of [1, 2]) {
    const which = shards === 1 ? 'HazelTests.Laws :: a law, more' : 'all';
    const { status, stdout, stderr, xml } =
      runLaw(shards, 'at most 4', [], { HAZEL_TEST_LAWS: which });
    // Only the three slow parts. Shards add a separate failure for the missed aim.
    assert.equal(parse(xml).counts.tests, shards === 1 ? 3 : 4);
    assert.equal(status, 1);
    assert.match(stdout + stderr, /7 of 15 even, expected at most 4 in 10/);
    assert.equal(runLaw(shards, 'at most 5').status, 0);
  }
});

test('a failed part runs again alone at the original suite index', runner, () => {
  const failed = runLaw(1, 'break', [], { HAZEL_TEST_SHARD: '3/4' });
  assert.equal(failed.status, 1);
  assert.match(failed.stdout, /QCHECK_SEED='2468'.*run_tests test '\^Laws\$' 3/);
  const replay = runLaw(1, 'break', ['test', '^Laws$', '3']);
  assert.equal(replay.status, 1);
  const counterexample = result => result.xml.match(/cases: (\d+)/)[1];
  assert.equal(counterexample(failed), counterexample(replay));
  const anotherPart = runLaw(1, 'break', ['test', '^Laws$', '2']);
  assert.notEqual(counterexample(failed), counterexample(anotherPart));
  const anotherSeed = runLaw(1, 'break', ['test', '^Laws$', '3'], { QCHECK_SEED: '2469' });
  assert.notEqual(counterexample(failed), counterexample(anotherSeed));
});

test('a fixed law draws the same at every seed, unless it is asked to draw anew', runner, () => {
  const drawn = (env = {}, shards = 1) => {
    const { status, stdout } = runLaw(shards, 'fixed', [], env);
    assert.equal(status, 0, stdout);
    // How many it tried and their sum
    return stdout.match(/^Law: .+$/m)[0];
  };
  const fixed = drawn();
  assert.match(fixed, /: 10 tried, /);
  // Also where the quick case runs in another process than the first slow part
  assert.equal(drawn({}, 2), fixed);
  const elsewhere = { QCHECK_SEED: '2469' };
  assert.equal(drawn(elsewhere), fixed);
  assert.equal(drawn({ QCHECK_LONG: '1', QCHECK_LONG_FACTOR: '3' }), fixed);
  const fresh = drawn({ HAZEL_FRESH: '1' });
  assert.notEqual(fresh, fixed);
  assert.notEqual(drawn({ ...elsewhere, HAZEL_FRESH: '1' }), fresh);
});

function runProgram(js, args, env = {}) {
  // Four directories down, so no test finds the repository's files from here.
  const cwd = path.join(
    fs.mkdtempSync(path.join(os.tmpdir(), 'run-node-test-')), 'a/b/c/d');
  fs.mkdirSync(cwd, { recursive: true });
  const inherited = { ...process.env };
  // These would change which tests run.
  delete inherited.HAZEL_TEST_SHARD;
  delete inherited.HAZEL_TEST_LAWS;
  delete inherited.ALCOTEST_QUICK_TESTS;
  delete inherited.ALCOTEST_TAGS;
  const report = path.join(cwd, 'junit_tests.xml');
  const times = path.join(cwd, 'junit_tests.times');
  // Files, as in run_node.sh.
  const stdout = path.join(cwd, 'stdout');
  const stderr = path.join(cwd, 'stderr');
  const out = fs.openSync(stdout, 'w');
  const fd = fs.openSync(stderr, 'w');
  const { status, signal } = spawnSync(
    process.execPath,
    ['--stack-size=8192', '--require', path.resolve(REAL_IDB_STUB),
      path.resolve(js), ...args],
    {
      cwd,
      stdio: ['ignore', out, fd],
      env: { ...inherited, HAZEL_JUNIT_PATH: report, ...env },
    });
  fs.closeSync(out);
  fs.closeSync(fd);
  return {
    status,
    signal,
    stdout: fs.readFileSync(stdout, 'utf8'),
    stderr: fs.readFileSync(stderr, 'utf8').slice(-2000),
    xml: fs.existsSync(report) ? fs.readFileSync(report, 'utf8') : null,
    times: fs.existsSync(times) ? fs.readFileSync(times, 'utf8') : null,
  };
}

test('a long list waits for a slow reader of its pipe', built(REAL_IDB_STUB), async () => {
  // More than a pipe holds, after console.log as in haz3ltest.
  const script = `console.log("");
    const chunk = "x".repeat(4095) + "\\n";
    for (let i = 0; i < 125; i++) require("fs").writeSync(1, chunk);`;
  const child = spawn(
    process.execPath,
    ['--require', path.resolve(REAL_IDB_STUB), '-e', script],
    { stdio: ['ignore', 'pipe', 'pipe'] },
  );
  let bytes = 0;
  let stderr = '';
  let ended = false;
  child.stderr.on('data', (d) => { stderr += d; });
  child.stdout.on('end', () => { ended = true; });
  // Drain one small slice per turn so the OS pipe buffer fills before it empties.
  const drain = () => {
    const chunk = child.stdout.read(256);
    if (chunk) {
      bytes += chunk.length;
      setImmediate(drain);
    } else if (!ended) {
      child.stdout.once('readable', drain);
    }
  };
  child.stdout.once('readable', () => setImmediate(drain));
  // When a child exits, Node throws away what is left in a stream that has no
  // such listener just then.
  child.stdout.on('readable', () => {});
  const status = await new Promise((resolve, reject) => {
    child.on('error', reject);
    child.on('close', resolve);
  });
  assert.equal(status, 0, stderr);
  assert.equal(bytes, 125 * 4096 + 1);
});

// Alcotest's statuses: 124 for arguments or an environment it rejects, and 1 if
// a test fails or the filter matches none. haz3ltest exits with 2 if no test ran.
const REJECTED = 124;

function expectStatus(expected, args, env = {}, js = RUNNER_STANDIN_JS) {
  const result = runProgram(js, args, env);
  const { status, signal, stderr } = result;
  assert.equal(status, expected,
    `${JSON.stringify(env)} ${JSON.stringify(args)}: status ${status}, ` +
    `signal ${signal}, not status ${expected}; stderr:\n${stderr}`);
  return result;
}

// Far more shards than the suite has cases, so the last one holds none.
const shard = { HAZEL_TEST_SHARD: '999999/1000000' };

test('with more shards than tests, an empty one passes', runner, () => {
  const other = parse(run({ HAZEL_TEST_SHARDS: '1' }).xml);
  for (const args of [[], ['-q'], ['--quick-tests']]) {
    const { xml } = expectStatus(0, args, shard);
    const empty = parse(xml);
    assert.equal(empty.counts.tests, 0);
    assert.equal(merge([empty, other]).counts.tests, CASES);
  }
});

test('an empty shard fails if Alcotest rejects how it was run', runner, () => {
  expectStatus(REJECTED, ['-q', '-q'], shard);
  expectStatus(REJECTED, ['-q'], { ...shard, ALCOTEST_COLOR: 'bad' });
  expectStatus(1, ['test', 'x'], shard);
});

test('a malformed HAZEL_TEST_SHARD is refused', runner, () => {
  const { stderr, xml } =
    expectStatus(2, ['test', '^Passes$'], { HAZEL_TEST_SHARD: '2/2' });
  assert.match(stderr, /HAZEL_TEST_SHARD must be/);
  assert.equal(xml, null);
});

test('a whole run in which no test ran fails', runner, () => {
  const { stderr } = expectStatus(2, [], { ALCOTEST_TAGS: '-quick,-slow' });
  assert.match(stderr, /no tests ran/);
});

test('the default report with law selection keeps standalone laws and the full run of a pair', runner, () => {
  // An empty HAZEL_JUNIT_PATH means the default. Check the selection
  // in this same invocation to spare the quick suite another node startup.
  const { xml, times } =
    expectStatus(0, [], { HAZEL_JUNIT_PATH: '', HAZEL_TEST_LAWS: 'all', STANDIN_LAW: 'pair' });
  assert.equal(parse(xml).counts.tests, 2);
  assert.match(times, /^Passes\tquick\t[0-9.]+\nPair\tboth, more\t[0-9.]+\n$/);
});

test('law selection keeps wrapped runners, drops their quick counterparts, and refuses ambiguity', runner, () => {
  const { xml, times } =
    expectStatus(0, [], { HAZEL_TEST_LAWS: 'all', STANDIN_LAW: 'wrapped' });
  assert.equal(parse(xml).counts.tests, 6);
  assert.match(
    times,
    /^Wrapped\tstandalone\t[0-9.]+\nWrapped\tsplit, more \(1\/2\)\t[0-9.]+\nWrapped\tsplit, more \(2\/2\)\t[0-9.]+\nWrapped\tslow-only, more \(1\/2\)\t[0-9.]+\nWrapped\tslow-only, more \(2\/2\)\t[0-9.]+\nOther\tshared\t[0-9.]+\n$/,
  );
  const one = expectStatus(0, [], {
    HAZEL_TEST_LAWS: 'HazelTests.Wrapped :: split, more',
    STANDIN_LAW: 'wrapped',
  });
  assert.equal(parse(one.xml).counts.tests, 2);
  const ambiguous = expectStatus(2, [], {
    HAZEL_TEST_LAWS: 'all',
    STANDIN_LAW: 'wrapped-collision',
  });
  assert.match(ambiguous.stderr, /cannot resolve wrapped law "dup"/);
});

test('an empty HAZEL_LAW_REPORT counts as unset', runner, () => {
  const { stdout } = expectStatus(
    0, ['test', '^Laws$', '1-3'], { STANDIN_LAW: '0', HAZEL_LAW_REPORT: '' });
  assert.match(stdout, /^Law: a law: /m);
});

test('the report and the timings list each case in execution order', runner, () => {
  const { times, xml } = expectStatus(0, ['test', '^Passes$']);
  const names = Array.from(xml.matchAll(/<testcase name="([^"]+)"/g), (m) => m[1]);
  assert.deepEqual(names, ['quick', 'slow']);
  assert.match(times, /^Passes\tquick\t\d+\.\d{4}\nPasses\tslow\t\d+\.\d{4}\n$/);
  const failed = expectStatus(1, ['test', '^Fails$']);
  assert.match(failed.times, /^Fails\talways\t\d+\.\d{4}\n$/);
});

test('the Actions group includes the cases and their summary', runner, () => {
  const env = { CI: 'true', GITHUB_ACTIONS: 'true' };
  for (const [group, status] of [['Passes', 0], ['Fails', 1]]) {
    const { stdout } = expectStatus(status, ['test', '^' + group + '$'], env);
    assert.match(stdout, /^::group::.*\[(OK|FAIL)\].*tests? run\.\n::endgroup::$/ms);
  }
});

// merge_junit.js passes reports that count failures, so CI depends on this.
test('a failing test fails the runner', runner, () => {
  for (const env of [{}, { HAZEL_TEST_SHARD: '0/2' }]) {
    const { stdout, xml } = expectStatus(1, ['test', '^Fails$'], env);
    // If the runner does not exit after its report, Alcotest runs the suite
    // again and the status is that run's, which no report shows.
    assert.equal(stdout.match(/\btests? run\./g).length, 1, stdout);
    const { failures, errors } = parse(xml).counts;
    // A filter that matched no test would exit with 1 too.
    assert.ok(failures + errors > 0, 'no Fails test failed');
  }
});

// What the stand-in cannot show: that haz3ltest is run by SuiteRunner.
test('a failing test fails haz3ltest, run as a shard', real, () => {
  // BrowserCheck reads index.html, which is not to be found from here.
  const { stdout, xml } = expectStatus(
    1, ['test', '^BrowserCheck$'], { HAZEL_TEST_SHARD: '0/2' }, REAL_TEST_JS);
  assert.equal(stdout.match(/\btests? run\./g).length, 1, stdout);
  assert.match(stdout, /run_tests test '\^BrowserCheck\$'/);
  const { failures, errors } = parse(xml).counts;
  assert.ok(failures + errors > 0, 'no BrowserCheck test failed');
});

test('only well-formed requests for information pass', runner, () => {
  for (const args of [
    ['list'], ['list', '--'], ['tags', '--'], ['tags', '--color=never'],
    ['--help=plain'], ['test', '--help=plain'],
  ]) {
    expectStatus(0, args);
  }
  for (const args of [
    ['--bogus'], ['list', '--bogus'], ['list', 'extra'], ['tags', '--color=al'],
    ['list', '--', '--help'], ['lisst', '--help'],
  ]) {
    expectStatus(REJECTED, args);
  }
});

// run_tests, with a dune that builds nothing.
function runTests(env, args) {
  const bin = fs.mkdtempSync(path.join(os.tmpdir(), 'run-node-test-'));
  fs.writeFileSync(path.join(bin, 'dune'), '#!/bin/sh\n', { mode: 0o755 });
  return run(
    { PATH: `${bin}${path.delimiter}${process.env.PATH}`, ...env },
    args, { script: path.join(__dirname, '..', 'run_tests') });
}

test('run_tests shows the skips of passing shards only when asked', () => {
  const env = { FAIL: '', SKIP_ALL: '', HAZEL_TEST_SHARDS: '4' };
  const skips = ({ stdout }) => (stdout.match(/\[SKIP\]/g) || []).length;
  // Case 5 is skipped, in shard 1, which passes without 3 and 4 failing.
  const passing = { ...env, FAIL: '1', HAZEL_TEST_SHARDS: '8' };
  assert.equal(skips(runTests(passing, [])), 0);
  assert.equal(skips(runTests(passing, ['--show-skips'])), 1);
  assert.equal(skips(runTests({ ...passing, SHOW_SKIPS: '1' }, [])), 1);
  const shown = runTests(passing, ['--show-skips']);
  assert.equal(processes(shown), 8);
});
