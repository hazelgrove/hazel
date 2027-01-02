// Merges the JUnit reports of haz3ltest's shards into one that reads like an
// unsharded run's: a single <testsuite> with the summed counts, which is what
// the report steps in .github/workflows/ expect.
//
//   node merge_junit.js OUT DIR EXIT_CODE...
//   node merge_junit.js OUT DIR --ci SHARD_COUNT
//   node merge_junit.js OUT DIR --stopped
//
// Shard i ended with the i-th exit code and left DIR/i.log, DIR/i.xml and
// DIR/i.laws. If a report is missing or cut short, OUT gets a failing
// entry in its place, even if no other shard left one, and the exit code is 1.
// Prints the totals and the name of each failed test. If no shard crashed but
// no test ran, the exit code is 1 too and there is no OUT: one left by an
// earlier run is removed.
//
// --ci expects every shard of the matrix, including its exit code in DIR/i.exit.
// A missing machine must fail the check even if all surviving shards passed.
//
// --stopped is for a run that was killed before it could merge: the shards are
// those with a log in DIR, and one failing entry stands for all that had not
// finished.
'use strict';

const fs = require('fs');
const path = require('path');

// Regexes are enough: every report comes from the junit library's printer,
// which escapes <, >, " and & everywhere, so no tag can occur inside a value.
const REPORT =
  /^\s*<testsuites>\s*<testsuite\b([^>]*)>\s*<properties>\s*<\/properties>([\s\S]*)<\/testsuite>\s*<\/testsuites>\s*$/;
const COUNTS = ['tests', 'failures', 'errors', 'skipped', 'time'];

function countPattern(key) {
  return new RegExp(`(\\s${key}=")([^"]*)(")`);
}

// The printer writes the control characters in a failure message, mostly
// Alcotest's colors, as references that XML 1.0 forbids, such as &#27;.
function dropControls(xml) {
  return xml
    .replace(/&#27;\[[0-9;]*m/g, '')
    .replace(/&#(?:[0-8]|1[124-9]|2[0-9]|3[01]);/g, '\ufffd');
}

function parse(xml) {
  const match = xml.match(REPORT);
  if (!match) throw new Error('not a complete haz3ltest report');
  const [, attributes, cases] = match;
  const counts = {};
  for (const key of COUNTS) {
    const value = attributes.match(countPattern(key));
    counts[key] = value ? Number(value[2]) : NaN;
    if (!Number.isFinite(counts[key])) throw new Error(`no ${key} count`);
  }
  const found = (cases.match(/<testcase\b/g) || []).length;
  if (found !== counts.tests) {
    throw new Error(`${counts.tests} tests declared but ${found} present`);
  }
  return { attributes, counts, cases: dropControls(cases) };
}

// Each failed test of a report, as "SUITE: NAME".
function failedTests({ cases }) {
  const unescape = (text) => text.replace(/&lt;/g, '<').replace(/&gt;/g, '>')
    .replace(/&quot;/g, '"').replace(/&apos;|&#39;/g, "'").replace(/&amp;/g, '&');
  return cases.split(/(?=<testcase\b)/)
    .filter((test) => /<(failure|error)\b/.test(test))
    .map((test) => ['classname', 'name'].map((key) =>
      unescape((test.match(countPattern(key)) || [])[2] || '?')).join(': '));
}

// The other attributes (name, timestamp...) are the first report's.
function merge(reports) {
  const counts = {};
  let attributes = reports[0].attributes;
  for (const key of COUNTS) {
    counts[key] = reports.reduce((sum, report) => sum + report.counts[key], 0);
    attributes = attributes.replace(
      countPattern(key), (_, before, __, after) => before + counts[key] + after);
  }
  const cases = reports.map((report) => report.cases).join('');
  const xml =
    `<testsuites><testsuite${attributes}><properties></properties>` +
    `${cases}</testsuite></testsuites>\n`;
  return { counts, xml };
}

// The path of a log can hold control characters, which XML forbids.
function escape(text) {
  return text.replace(/&/g, '&amp;').replace(/</g, '&lt;')
    .replace(/>/g, '&gt;').replace(/"/g, '&quot;')
    .replace(/[\0-\x08\x0b\x0c\x0e-\x1f]/g, '\ufffd');
}

// SuiteRunner flushes a line on entry and an empty line on return.
function running(dir, i) {
  try {
    const lines = fs.readFileSync(path.join(dir, `${i}.laws.progress`), 'utf8').split('\n');
    return lines.at(-2) || 'between tests';
  } catch {
    return 'no test recorded';
  }
}

// A report whose one entry stands for a shard that left none. The nightly run
// (extended-tests.yml) files its issues by classname and name, so these must
// not say which shard it was. The issue quotes the element's text, and the
// checks' reports show its message, so both do.
function missingReport(shard, code, log, active) {
  const message =
    `shard ${shard} left no complete report (exit code ${code}), ` +
    'so the results of its tests are missing';
  // run_node.sh prints the logs of the shards that fail.
  const printed = code === '0' || code === 'missing'
    ? '' : `\nThe output of the run has it too, under "===== shard ${shard} =====".`;
  return failingEntry(message, `Running: ${active}\nIts log: ${log}${printed}`);
}

function stoppedReport(shards, count, dir) {
  const active = shards.map(i => `Shard ${i}: ${running(dir, i)}`);
  return failingEntry(
    `${shards.length} of ${count} shards had not finished when the run was ` +
      'stopped, so the results of their tests are missing',
    `Not finished: ${shards.join(', ')}\n${active.join('\n')}`);
}

function failingEntry(message, details, name = 'every shard leaves a complete report',
                      title = 'run_node.sh', type = 'missing tests') {
  return {
    attributes:
      ' package="HazelTests" id="0" name="HazelTests"' +
      ` timestamp="${new Date().toISOString().slice(0, 19)}"` +
      ' hostname="localhost" tests="1" failures="1" errors="0" skipped="0" time="0"',
    counts: { tests: 1, failures: 1, errors: 0, skipped: 0, time: 0 },
    cases:
      `<testcase name="${escape(name)}" classname="${escape(title)}" time="0">` +
      `<failure message="${escape(message)}" type="${type}">` +
      escape(`${message}.\n${details}`) +
      '</failure></testcase>',
  };
}

// QuickAndSlow writes one subtotal per law per shard. Its rerun command
// identifies the whole range, even when two suites use the same law name.
function reportLaws(parts, expectComplete) {
  const laws = new Map();
  for (const part of parts) {
    const sum = laws.get(part.rerun);
    if (!sum) {
      laws.set(part.rerun, part);
      continue;
    }
    sum.tried += part.tried;
    sum.ran += part.ran;
    sum.failed = sum.failed || part.failed;
    part.aims.forEach((aim, j) => { sum.aims[j].reached += aim.reached; });
  }
  const failures = [];
  const byName = (a, b) => a.name.localeCompare(b.name);
  for (const law of [...laws.values()].sort(byName)) {
    const { name, case_name, title, rerun, aims, tried, count } = law;
    console.log([`Law: ${name}: ${tried} tried`,
      ...aims.map(({ reached, what }) => `${reached} ${what}`)].join(', '));
    // A counterexample takes precedence. A filtered run can legitimately
    // have only part of a law. A complete CI matrix must account for it all.
    const incomplete = law.ran !== law.parts;
    if (law.failed || (incomplete && !expectComplete)) continue;
    const below = a => a.reached * count < a.minimum * tried;
    const above = a => a.maximum != null && a.reached * count > a.maximum * tried;
    const missed = aims.find(a => below(a) || above(a));
    if (!incomplete && !missed) continue;
    const message = incomplete
      ? `received totals for ${law.ran} of ${law.parts} parts`
      : `${missed.reached} of ${tried} ${missed.what}, expected at ` +
        `${below(missed) ? `least ${missed.minimum}` : `most ${missed.maximum}`} in ${count}`;
    console.error(`FAILED ${title}: ${case_name}: ${message}\n  ${rerun}`);
    failures.push(failingEntry(message, rerun, case_name, 'HazelTests.' + title,
      incomplete ? 'incomplete law' : 'missed aim'));
  }
  return failures;
}

function main([out, dir, ...codes]) {
  const ci = codes[0] === '--ci';
  if (ci) {
    if (codes.length !== 2 || !/^[1-9][0-9]*$/.test(codes[1])) {
      throw new Error('--ci needs the total number of shards');
    }
    codes = Array.from({ length: Number(codes[1]) }, (_, i) => {
      const file = path.join(dir, `${i}.exit`);
      return fs.existsSync(file) ? fs.readFileSync(file, 'utf8').trim() : 'missing';
    });
  }
  const stopped = !ci && codes[0] === '--stopped';
  if (stopped) {
    codes = fs.readdirSync(dir).filter((file) => /^\d+\.log$/.test(file));
  }
  fs.rmSync(out, { force: true });
  const reports = [];
  const parts = [];
  const missing = [];
  codes.forEach((code, i) => {
    const input = path.join(dir, `${i}.xml`);
    try {
      const report = parse(fs.readFileSync(input, 'utf8'));
      const laws = path.join(dir, `${i}.laws`);
      parts.push(...JSON.parse(fs.readFileSync(laws, 'utf8')));
      reports.push(report);
      // run_node waits in index order. A timeout at an earlier shard
      // can lose this one's exit code even though both reports are intact.
      if (ci && !/^\d+$/.test(code)) {
        reports.push(failingEntry(
          `shard ${i}/${codes.length} has no valid exit status`,
          'Its tests finished and are included above.'));
      } else if (ci && code !== '0' && !report.counts.failures && !report.counts.errors) {
        const message =
          `shard ${i}/${codes.length} exited with code ${code} after writing a passing report`;
        console.error(`FAILED run_node.sh: ${message}`);
        reports.push(failingEntry(
          message, `Its log: ${path.join(dir, `${i}.log`)}`,
          'every shard exits cleanly', 'run_node.sh', 'shard failure'));
      }
    } catch (error) {
      console.error(`merge_junit: leaving out ${input}: ${error.message}`);
      missing.push(stopped ? i : missingReport(
        `${i}/${codes.length}`, code, path.join(dir, `${i}.log`), running(dir, i)));
    }
  });
  const entries = stopped && missing.length > 0
    ? [stoppedReport(missing, codes.length, dir)] : missing;
  if (!missing.length && reports.every(({ counts }) => counts.tests === counts.skipped)) {
    console.error(`merge_junit: no tests ran, so ${out} is not written`);
    return 1;
  }
  const failures = reportLaws(parts, ci && missing.length === 0);
  reports.push(...failures);
  fs.writeFileSync(out, merge([...reports, ...entries]).xml);
  const failed = ci && (codes.some(code => code !== '0') ||
    reports.some(({ counts }) => counts.failures || counts.errors));
  return summarize(reports, missing, codes) || Number(failed || failures.length > 0);
}

function summarize(reports, missing, codes) {
  const total = (key) =>
    reports.reduce((sum, report) => sum + report.counts[key], 0);
  // The entries for missing reports are not tests, so these leave them out.
  console.log(
    `${total('tests')} tests: ${total('failures') + total('errors')} failed, ` +
      `${total('skipped')} skipped`);
  // Alcotest shows only the first failure of each shard by its full name.
  reports.flatMap(failedTests).forEach((name) => console.log(`FAILED ${name}`));
  if (missing.length === 0) return 0;
  console.log(
    `${missing.length} of ${codes.length} shards left no complete report: ` +
      'their tests are missing from these totals');
  return 1;
}

if (require.main === module) process.exitCode = main(process.argv.slice(2));

module.exports = { merge, parse };
