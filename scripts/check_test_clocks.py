#!/usr/bin/env python3
"""Check test sources for clock reads and timed waits, including in comments.

Count work as in test/WorkCount.re or bench/scaling, or wait for a signal.
"""
import re
import sys
from pathlib import Path

CLOCK = re.compile(
    r"\b(Sys\.time|gettimeofday|hrtime|cpuUsage|resourceUsage|date_now|new\s+Date|sleep"
    r"|(performance|Date|Time_ns|Time_float|Time_unix)\.now"
    r"|(Unix|Core_unix)\.(times?|sleepf?|nanosleep)"
    r"|Thread\.delay|Time_ns\.pause|Atomics\.wait|set(Timeout|Interval)"
    r"|TimeUtil\.timed|JsUtil\.(precise_)?timestamp)\b"
)
# Reporting and the fake timer in the page test.
ALLOWED = {
    ("test/SuiteRunner.re", 'Unsafe.meth_call(Unsafe.pure_js_expr("process"), "cpuUsage", [||]);'),
    ("test/merge_junit.js", '` timestamp="${new Date().toISOString().slice(0, 19)}"` +'),
    ("test/Test_LoadTimeline.re", "var setInterval = function (f) { ticks.push(f); return f; };"),
    ("test/Test_LoadTimeline.re", "var setTimeout = function (f) { timeouts.push(f); };"),
}


def clocks(name, text):
    return [
        (n, line.strip())
        for n, line in enumerate(text.splitlines(), 1)
        if CLOCK.search(line) and (name, line.strip()) not in ALLOWED
    ]


if __name__ == "__main__":
    assert clocks("T.re", "let t = Stdlib.Sys.time();")
    assert clocks("t.js", "setTimeout(f, 9)")
    assert clocks("t.sh", "sleep 1")
    assert not clocks("T.re", "let time = count(steps);")
    found = [
        f"{path}:{n}: {line}"
        for path in sorted(Path("test").rglob("*"))
        if path.suffix in {".re", ".rei", ".ml", ".mli", ".js", ".cjs", ".mjs", ".sh"}
        for n, line in clocks(str(path), path.read_text(encoding="utf-8"))
    ]
    if found:
        sys.exit("A test reads a clock (scripts/check_test_clocks.py):\n" + "\n".join(found))
