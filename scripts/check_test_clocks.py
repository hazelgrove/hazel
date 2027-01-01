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
    r"|sleep|Thread\.delay|Time_ns\.pause|Atomics\.wait|set(Timeout|Interval)"
    r"|TimeUtil\.timed|JsUtil\.(precise_)?timestamp)\b"
)
# Each exemption covers one statement in one file, once.
ALLOWED = {
    # The separate CI cost limit uses processor time directly when instruction
    # counts are unavailable.
    ("test/SuiteRunner.re", 'Unsafe.meth_call(Unsafe.pure_js_expr("process"), "cpuUsage", [||]);'),
    ("test/merge_junit.js", '` timestamp="${new Date().toISOString().slice(0, 19)}"` +'),
    # The page's timers are played back by the test.
    ("test/Test_LoadTimeline.re", "var setInterval = function (f) { ticks.push(f); return f; };"),
    ("test/Test_LoadTimeline.re", "var setTimeout = function (f) { timeouts.push(f); };"),
}


def clocks(path, text):
    allowed = ALLOWED.copy()
    found = []
    for n, line in enumerate(text.splitlines(), 1):
        if CLOCK.search(line):
            key = (path, line.strip())
            if key in allowed:
                allowed.remove(key)
            else:
                found.append((n, line.strip()))
    return found


if __name__ == "__main__":
    # So that the check itself cannot go blind.
    assert clocks("T.re", "let t = Unix.gettimeofday();") and clocks("t.js", "setTimeout(f, 9)")
    assert clocks("test/t.js", '"$0" --require "$1" -e "$2" | { sleep 1; wc -c; }')
    assert clocks("test/merge_junit.js", 'require("node:assert")(Date.now() < 1000, new Date().toISOString());')
    assert not clocks("T.re", "let time = count(steps);")
    found = [
        f"{path}:{n}: {line}"
        for path in sorted(Path("test").rglob("*"))
        if path.suffix in {".re", ".rei", ".ml", ".mli", ".js", ".cjs", ".mjs", ".sh", ".bash", ".t"}
        for n, line in clocks(path.as_posix(), path.read_text(encoding="utf-8"))
    ]
    if found:
        sys.exit("A test reads a clock (scripts/check_test_clocks.py):\n" + "\n".join(found))
