#!/usr/bin/env python3
"""Refuses a test that reads a clock or waits for a while: such a test fails
when the machine is busy, and passes when the code has become slower on a fast
one. Count the work instead (test/evaluator/Test_PerfBudgets.re, bench/scaling)
or let the two sides tell each other that they are ready. A line-based search:
a comment that names one of these is found too, so word it otherwise."""
import re
import sys
from pathlib import Path

CLOCK = re.compile(
    r"\b(Sys\.time|gettimeofday|hrtime|cpuUsage|resourceUsage|date_now|new Date"
    r"|(performance|Date|Time_ns|Time_float|Time_unix)\.now"
    r"|Unix\.(times?|sleepf?|nanosleep)|Core_unix\.(sleep|nanosleep)"
    r"|Thread\.delay|Time_ns\.pause|Atomics\.wait|set(Timeout|Interval)"
    r"|TimeUtil\.timed|JsUtil\.(precise_)?timestamp)\b"
)
# Nothing passes or fails by these. A file, and what its line holds.
ALLOWED = [
    ("SuiteRunner.re", '"cpuUsage"'),  # shown beside each case, as advice
    ("merge_junit.js", "new Date().toISOString()"),  # the date of a report
    ("Test_LoadTimeline.re", "var set"),  # the page's timers, played
    ("Test_LateResults.re", '("setTimeout"'),  # the same
]


def clocks(name, text):
    return [
        (n, line.strip())
        for n, line in enumerate(text.splitlines(), 1)
        if CLOCK.search(line)
        and not any(name == f and held in line for f, held in ALLOWED)
    ]


if __name__ == "__main__":
    # So that the check itself cannot go blind.
    assert clocks("T.re", "let t = Unix.gettimeofday();") and clocks("t.js", "setTimeout(f, 9)")
    assert not clocks("T.re", "let time = count(steps);")
    found = [
        f"{path}:{n}: {line}"
        for path in sorted(Path("test").rglob("*"))
        if path.suffix in {".re", ".rei", ".ml", ".mli", ".js", ".cjs", ".mjs"}
        for n, line in clocks(path.name, path.read_text(encoding="utf-8"))
    ]
    if found:
        sys.exit("A test reads a clock (scripts/check_test_clocks.py):\n" + "\n".join(found))
