// Merges the JUnit reports of haz3ltest's shards into one that reads like an
// unsharded run's: a single <testsuite> with the summed counts, which is what
// the report steps in .github/workflows/ expect.
//
//   node merge_junit.js OUT IN...
//
// Prints the totals. A report that is missing or cut short (its shard crashed)
// is named and left out, the others are still merged, and the exit code is 1.
// It is 1 too if no test ran, and then, as when no report can be read, there is
// no OUT: one left by an earlier run is removed.
'use strict';

const fs = require('fs');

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

function main([out, ...inputs]) {
  fs.rmSync(out, { force: true });
  const reports = [];
  for (const input of inputs) {
    try {
      reports.push(parse(fs.readFileSync(input, 'utf8')));
    } catch (error) {
      console.error(`merge_junit: leaving out ${input}: ${error.message}`);
    }
  }
  const merged = reports.length > 0 ? merge(reports) : null;
  if (!merged || merged.counts.tests === merged.counts.skipped) {
    console.error(`merge_junit: no tests ran, so ${out} is not written`);
    return 1;
  }
  const { counts, xml } = merged;
  fs.writeFileSync(out, xml);
  console.log(
    `${counts.tests} tests: ${counts.failures + counts.errors} failed, ` +
      `${counts.skipped} skipped`);
  return reports.length === inputs.length ? 0 : 1;
}

if (require.main === module) process.exitCode = main(process.argv.slice(2));

module.exports = { merge, parse };
