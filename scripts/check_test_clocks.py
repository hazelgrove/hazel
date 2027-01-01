#!/usr/bin/env python3
"""Scan test/ and bench/ for clock reads and waits. A timed test fails
when the machine is busy, and passes when the code has become slower on a fast
one. Count the work instead (test/evaluator/Test_PerfBudgets.re, bench/scaling)
or let the two sides tell each other that they are ready. A line-based search:
a comment that names one of these is found too, so word it otherwise."""
import re
import sys
from pathlib import Path
from tempfile import TemporaryDirectory

CLOCK = re.compile(
    r"\b(Sys\s*\.\s*time|gettimeofday|hrtime|cpuUsage|resourceUsage|date_now|new\s+Date|Date(?=\s*\()"
    r"|(performance|Date|Time_ns|Time_float|Time_unix|Time)\s*(\.|##)\s*now"
    r"|time\s*\.\s*time(_ns)?|time(_ns)?(?=\()|(monotonic|perf_counter|process_time|thread_time)(_ns)?(?=\s*\()"
    r"|datetime\.(utcnow|now)|Unix\.(times?|sleepf?|nanosleep)|Core_unix\.(sleep|nanosleep)"
    r"|sleep|Thread\.delay|Time_ns\.pause|Atomics\.wait|set(Timeout|Interval)"
    r"|TimeUtil\.timed|JsUtil\.(precise_)?timestamp)\b"
)
# In Reason prose "time (" can introduce an aside. In Python it also
# calls a directly imported function.
PYTHON_CLOCK = re.compile(CLOCK.pattern + r"|\btime(_ns)?(?=\s+\()")

# Each exemption covers one statement in one file, once.
ALLOWED = {
    # The separate CI cost limit uses processor time directly when instruction
    # counts are unavailable.
    ("test/SuiteRunner.re", 'Unsafe.meth_call(Unsafe.pure_js_expr("process"), "cpuUsage", [||]);'),
    # JUnit report metadata.
    ("test/merge_junit.js", '` timestamp="${new Date().toISOString().slice(0, 19)}"` +'),
    # Optional timing reports. The incremental harness also caps sampling time.
    ("bench/hazel_bench.re", "Js_of_ocaml.Js.Unsafe.global##.performance##now()##valueOf"),
    ("bench/perf_incr.re", "Js_of_ocaml.Js.Unsafe.global##.performance##now()##valueOf"),
    # Wait for build load to settle before collecting manual timings.
    ("bench/perf_report.py", "deadline = time.monotonic() + SETTLE_S"),
    ("bench/perf_report.py", "while os.getloadavg()[0] > MAX_LOAD and time.monotonic() < deadline:"),
    ("bench/perf_report.py", "time.sleep(5)"),
    # The tests of that wait mock the sleeper and count calls to it.
    ("bench/test_perf_report.py", 'with self.subTest(loads=loads), mock.patch.object(pr.time, "sleep") as sleep, \\'),
    ("bench/test_perf_report.py", 'self.assertEqual(sleep.call_count, waits)'),
    ("bench/test_perf_report.py", 'with mock.patch.object(pr.time, "sleep"), \\'),
    # The page's timers are played back by the test.
    ("test/Test_LoadTimeline.re", "var setInterval = function (f) { ticks.push(f); return f; };"),
    ("test/Test_LoadTimeline.re", "var setTimeout = function (f) { timeouts.push(f); };"),
    ("test/Test_LateResults.re", '("setTimeout", Js.Unsafe.inject(Js.wrap_callback(set_timer))),'),
}


def clocks(path, text):
    allowed = ALLOWED.copy()
    found = []
    lines = text.split("\n")
    # Searched as a whole, as `Date` and `.now()` can stand on two lines.
    pattern = PYTHON_CLOCK if path.endswith(".py") else CLOCK
    offset, n = 0, 1
    previous = None
    for match in pattern.finditer(text):
        n += text.count("\n", offset, match.start())
        offset = match.start()
        if n == previous:
            continue
        previous = n
        key = (path, lines[n - 1].strip())
        if key in allowed:
            allowed.remove(key)
        else:
            found.append((n, lines[n - 1].strip()))
    return found


def scan(root):
    suffixes = {".re", ".rei", ".ml", ".mli", ".js", ".cjs", ".mjs", ".sh", ".bash", ".t", ".py"}
    return [
        f"{path}:{n}: {line}"
        for path in sorted(root.rglob("*"))
        # A cram test can be a directory that ends in .t.
        if path.is_file() and (path.name == "dune" or path.suffix in suffixes)
        for n, line in clocks(path.as_posix(), path.read_text(encoding="utf-8"))
    ]


if __name__ == "__main__":
    # So that the check itself cannot go blind.
    assert clocks("T.re", "let t = Unix.gettimeofday();") and clocks("t.js", "setTimeout(f, 9)")
    assert clocks("test/t.js", '"$0" --require "$1" -e "$2" | { sleep 1; wc -c; }')
    assert clocks("test/merge_junit.js", 'require("node:assert")(Date.now() < 1000, new Date().toISOString());')
    assert clocks("bench/t.re", "let t = Js.Unsafe.global##.performance##now();")
    assert clocks("bench/t.py", "assert time.perf_counter() - start < 1")
    for text in ("const t = Date();", "new\n  Date()", "Date(0)", "Date\n  .now()", "time.monotonic ()"):
        assert clocks("test/t.js", text), text
    for path, line in ALLOWED:
        assert CLOCK.search(line) and clocks(path, line + "\n" + line) == [(2, line)]
    assert not clocks("T.re", "let time = count(steps);")
    for name in ("time", "time_ns"):
        call = f"assert {name} () > 0"
        assert clocks("test/t.py", f"from time import {name}\n{call}") == [(2, call)]
    assert clocks("test/t.js", "performance\n.now(); Date.now(); Date.now()") == [
        (1, "performance"), (2, ".now(); Date.now(); Date.now()")]
    with TemporaryDirectory() as root:
        cram = Path(root) / "example.t"
        cram.mkdir()
        run = cram / "run.t"
        run.write_text("  $ echo ok\n", encoding="utf-8")
        assert scan(Path(root)) == []
        run.write_text("  $ sleep 1\n", encoding="utf-8")
        assert scan(Path(root)) == [f"{run}:1: $ sleep 1"]
    found = scan(Path("test")) + scan(Path("bench"))
    if found:
        sys.exit("A test reads a clock (scripts/check_test_clocks.py):\n" + "\n".join(found))
