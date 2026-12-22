#!/usr/bin/env python3
"""Compare two builds of Hazel's performance measurements and render the
report. What is measured, and what counts as significant:
docs/performance.md, which names the constants below rather than restating
them.

Each side is a directory into which bench/perf-compare.sh copied the
perf_work.bc.js, perf_incr.bc.js and hazel_bench.bc.js it built; any may be
missing, which makes that measurement unavailable rather than an error.

Writes OUT/report.json, OUT/report.md (for the job summary), OUT/comment.md
(the same without the per-program list, for the PR comment) and
OUT/significant ("true", "false" or "incomplete"). Standard library only; tested by
bench/test_perf_report.py.
"""

import argparse
import json
import os
import statistics
import subprocess
import sys

# Replaying #2993 added only ~9.6% calls on let500/move despite a much
# larger time regression. Identical builds varied by less than 0.1%.
EDITOR_CALL_PCT = 5.0
WORK_PCT = 1.0
WORK_MIN_STEPS = 20
TIME_PCT = 10.0
# The smallest benchmarks take 1-6 ms, where a 10% move is well inside
# what a shared runner's jitter can do even with disjoint ranges.
TIME_MIN_MS = 1.0
# Per harness invocation. A full work-count run takes seconds, an
# incremental round one to two minutes and a timing round well under one, so
# this is only hit by a hang; three of them (work, incremental and timings)
# still leave the job inside its 60-minute limit.
RUN_TIMEOUT_S = 10 * 60
# Editor profiling takes seconds and runs once a side, so it gets less.
EDITOR_TIMEOUT_S = 2 * 60
# Fewer rounds than this and timings are shown but never flagged. With 5
# rounds a side, two identical builds have disjoint ranges for a benchmark
# 2 times in 252 (0.8%); with 2 a side, 1 time in 3.
TIME_MIN_ROUNDS = 5

# Incremental re-evaluation (bench/perf_incr.re): a program counts as slower
# incrementally when its incremental time is over its from-scratch time by
# more than TIME_PCT. Fewer rounds than the timings, as each round evaluates
# the whole corpus several times over: they are compared through medians
# over all programs, which a few noisy programs cannot move much.
INCR_ROUNDS = 1
INCR_REPS = 1
# Per program and round: reps stop once it has taken this long, parsing
# and statics included.
INCR_BUDGET_MS = 1000

NODE = ["node", "--stack-size=8192"]


def bundle(bundles_dir, name):
    path = os.path.join(bundles_dir, name)
    return os.path.abspath(path) if os.path.exists(path) else None


def last_line(text):
    lines = [l for l in (text or "").splitlines() if l.strip()]
    return lines[-1][-300:] if lines else ""


def run_json(cmd, out_path, timeout):
    """Run a harness that writes JSON to out_path. Returns (data, None), or
    (None, failure) if it exits non-zero or outlives the timeout; failure
    says which, with the last line it wrote to stderr (the harnesses name
    the program or benchmark they start on there)."""
    print("+ " + " ".join(cmd), file=sys.stderr, flush=True)
    try:
        result = subprocess.run(cmd, stdout=subprocess.DEVNULL, stderr=subprocess.PIPE,
                                text=True, timeout=timeout)
    except subprocess.TimeoutExpired as e:
        err = e.stderr.decode(errors="replace") if isinstance(e.stderr, bytes) else e.stderr
        print((err or "")[-4000:], file=sys.stderr)
        print(f"timed out after {timeout:g} s", file=sys.stderr)
        return None, {"kind": "timeout", "timeout": timeout, "last_line": last_line(err)}
    if result.returncode != 0:
        print(result.stderr[-4000:], file=sys.stderr)
        return None, {"kind": "crash", "exit": result.returncode,
                      "last_line": last_line(result.stderr)}
    with open(out_path) as f:
        return json.load(f), None


# A side's run of one harness: "unbuilt" (no bundle), "failed" (it crashed or
# timed out; "failure" says how), "not-run" (the head, when the base's run
# failed) or "ok".


def measure_work(js, programs, scratch, side, timeout):
    if js is None:
        return {"status": "unbuilt"}
    out = os.path.join(scratch, f"work-{side}.json")
    data, failure = run_json(NODE + [js, "--out", out] + programs, out, timeout)
    if data is None:
        return {"status": "failed", "failure": failure}
    return {"status": "ok", "programs": {p["program"]: p for p in data["programs"]},
            "editor_supported": data.get("editor_calls_supported", False)}


def measure_editor(js, scratch, side, timeout):
    """One side's editor call counts, in a process of their own so that no
    failure here touches the evaluator's counts."""
    out = os.path.join(scratch, f"editor-{side}.json")
    try:
        data, failure = run_json(NODE + [js, "--editor-calls", "--out", out], out, timeout)
        if data is not None:
            return {"status": "ok", "calls": dict(data["editor_calls"])}
    except (OSError, ValueError, KeyError, TypeError) as e:
        # exited 0 without writing usable counts
        failure = {"kind": "crash", "exit": 0, "last_line": repr(e)}
    return {"status": "failed", "failure": failure}


def editor_sides(base, head, measure):
    """Both sides' editor counts, measure(side) running one, or (None, None)
    where there is nothing to compare: a side's evaluator run did not finish,
    or the base's harness predates the counters. A head without them counts
    as measuring nothing, so that dropping a counter shows."""
    if not (base["status"] == head["status"] == "ok" and base.get("editor_supported")):
        return None, None
    b = measure("base")
    if b["status"] != "ok":
        return b, {"status": "not-run"}
    if not head.get("editor_supported"):
        return b, {"status": "ok", "calls": {}}
    return b, measure("head")


def compare_editor(base, head):
    """Rows, and which side's profiling failed, if either did."""
    result = {"editor_calls": [], "editor_failed": None, "editor_failure": None}
    if base is None or head is None:
        return result
    for side, m in (("base", base), ("head", head)):
        if m["status"] == "failed":
            result.update(editor_failed=side, editor_failure=m["failure"])
            return result
    for name, b in sorted(base["calls"].items()):
        h = head["calls"].get(name)
        pct = 100.0 * (h - b) / b if h is not None else None
        # Held to the threshold as displayed, so that two rows which read the
        # same are flagged the same.
        result["editor_calls"].append(
            {"name": name, "base": b, "head": h, "pct": pct,
             "significant": pct is None or abs(float(f"{pct:.1f}")) >= EDITOR_CALL_PCT})
    return result


def work_sides(work_js, measure):
    """Both sides' work counts, measure(side) running one. A side is run
    only if the other has a bundle too: alone, it has nothing to be compared
    with. The head is not run if the base's run failed: there would be
    nothing to compare its counts with, and a hang would cost another
    timeout."""
    if not (work_js["base"] and work_js["head"]):
        return tuple({"status": "ok" if work_js[s] else "unbuilt"}
                     for s in ("base", "head"))
    base = measure("base")
    head = measure("head") if base["status"] == "ok" else {"status": "not-run"}
    return base, head


def head_failed_where_base_ran(base, head):
    return base["status"] == "ok" and head["status"] == "failed"


def compare_work(base, head):
    if base["status"] != "ok" or head["status"] != "ok":
        return {"available": False, "base": base, "head": head,
                "significant": head_failed_where_base_ran(base, head)}
    editor = compare_editor(base.get("editor"), head.get("editor"))
    base, head = base["programs"], head["programs"]
    rows = []
    total_base = total_head = 0
    compared = 0
    for program in sorted(set(base) | set(head)):
        b = base.get(program, {"status": "absent", "steps": None})
        h = head.get(program, {"status": "absent", "steps": None})
        row = {"program": program, "base": b["steps"], "head": h["steps"],
               "base_status": b["status"], "head_status": h["status"],
               "significant": False}
        if b["status"] == "ok" and h["status"] == "ok":
            compared += 1
            total_base += b["steps"]
            total_head += h["steps"]
            delta = h["steps"] - b["steps"]
            row["delta"] = delta
            row["pct"] = 100.0 * delta / b["steps"] if b["steps"] else 0.0
            row["changed"] = delta != 0
            row["significant"] = (abs(delta) >= WORK_MIN_STEPS
                                  and abs(row["pct"]) >= WORK_PCT)
        else:
            row["delta"] = row["pct"] = None
            row["changed"] = b["status"] != h["status"]
            # Finishing on the base and not on the head is a regression
            # (over the step limit, or a crash). The other way round is
            # usually a program the base cannot parse.
            row["significant"] = b["status"] == "ok"
        rows.append(row)
    return {
        "available": True,
        "programs": rows,
        "compared": compared,
        **editor,
        "total_base": total_base,
        "total_head": total_head,
        "significant": editor["editor_failed"] == "head"
        or any(r["significant"] for r in rows + editor["editor_calls"]),
    }


# --- Incremental re-evaluation ---


def incr_sides(incr_js, rounds, reps, programs, scratch, timeout):
    """Alternate rounds between base and head when both bundles exist.
    Stop at the first failed harness run, as a hang would only repeat."""
    sides = {s: {"status": "ok" if incr_js[s] else "unbuilt", "programs": {},
                 "rounds": 0}
             for s in ("base", "head")}
    if not (incr_js["base"] and incr_js["head"]):
        return sides["base"], sides["head"]
    for r in range(rounds):
        order = ["base", "head"] if r % 2 == 0 else ["head", "base"]
        for side in order:
            out = os.path.join(scratch, f"incr-{side}-{r}.json")
            # Forcing a full collection twice per program dominates this run.
            cmd = NODE + [incr_js[side], "--reps", str(reps),
                          "--budget-ms", str(INCR_BUDGET_MS), "--out", out] + programs
            data, failure = run_json(cmd, out, timeout)
            if data is None:
                sides[side]["status"] = "failed"
                sides[side]["failure"] = failure
                if side == "base" and r == 0:
                    sides["head"]["status"] = "not-run"
                return sides["base"], sides["head"]
            add_incr_round(sides[side], data["programs"])
    return sides["base"], sides["head"]


INCR_COUNTS = ("statics", "prev_steps", "scratch_steps", "incr_steps",
               "reused_entries", "reused_nodes")
INCR_TIMES = ("scratch_ms", "incr_ms", "pass_ms")


def incr_round_status(p, kept):
    """Validate a run against the first successful round, before pooling."""
    if p["status"] != "ok":
        return p["status"]
    if not p.get("scratch_ms") or len({len(p.get(k, [])) for k in INCR_TIMES}) != 1:
        return "invalid timing samples"
    if not all(isinstance(p.get(k), int) for k in INCR_COUNTS):
        return "invalid counts"
    if "literal" not in kept:
        return "ok"
    if kept["literal"] != p["literal"]:
        return "edit mismatch"
    changed = [f"{k} {kept[k]} → {p[k]}" for k in INCR_COUNTS if kept[k] != p[k]]
    return "count mismatch (" + ", ".join(changed) + ")" if changed else "ok"


def add_incr_round(side, programs):
    """A missing, failed or inconsistent round disqualifies the program
    on this side. Keep the reasons even if a later round succeeds."""
    current = {p["program"]: p for p in programs}
    for name in sorted(side["programs"].keys() | current.keys()):
        p = current.get(name, {"status": "absent"})
        kept = side["programs"].setdefault(name, {
            "program": name, "round_statuses": ["absent"] * side["rounds"],
            "round_ratios": []})
        statuses = kept["round_statuses"]
        statuses.append(incr_round_status(p, kept))
        if statuses[-1] == "ok" and "literal" not in kept:
            kept.update({k: p[k] for k in ("literal", *INCR_COUNTS)})
        if len(set(statuses)) == 1:
            kept["status"] = statuses[0]
        else:
            kept["status"] = ", ".join(f"round {i} {s}" for i, s in enumerate(statuses, 1))
        if kept["status"] != "ok":
            continue
        for k in INCR_TIMES:
            kept.setdefault(k, []).extend(p[k])
        kept["round_ratios"].append(time_ratio(p))
    side["rounds"] += 1


def time_ratio(p):
    """Incremental over from-scratch time, medians of the samples."""
    s = statistics.median(p["scratch_ms"])
    return statistics.median(p["incr_ms"]) / s if s > 0 else None


def incr_stats(p):
    """One side's numbers for one measured program."""
    scratch, incr = statistics.median(p["scratch_ms"]), statistics.median(p["incr_ms"])
    ratio = incr / scratch if scratch > 0 else None
    return {
        "literal": p["literal"],
        "scratch_steps": p["scratch_steps"], "incr_steps": p["incr_steps"],
        "reused_nodes": p["reused_nodes"], "statics": p["statics"],
        "scratch_ms": scratch, "incr_ms": incr,
        "pass_ms": statistics.median(p["pass_ms"]),
        "samples": len(p["incr_ms"]),
        "ratio": ratio,
        "step_ratio": (p["incr_steps"] / p["scratch_steps"]
                       if p["scratch_steps"] else None),
        "pass_share": statistics.median(p["pass_ms"]) / incr if incr > 0 else None,
        "slower": ratio is not None and ratio > 1 + TIME_PCT / 100,
    }


def incr_aggregate(rows, side):
    """A side's aggregates over the programs measured on both sides."""
    stats = [r[side] for r in rows if r[side] is not None]

    def med(key):
        xs = [s[key] for s in stats if s[key] is not None]
        return statistics.median(xs) if xs else None

    scratch = sum(s["scratch_ms"] for s in stats)
    return {
        "programs": len(stats),
        "slower": sum(1 for s in stats if s["slower"]),
        "ratio": med("ratio"),
        "step_ratio": med("step_ratio"),
        "pass_share": med("pass_share"),
        "total_ratio": (sum(s["incr_ms"] for s in stats) / scratch
                        if scratch > 0 else None),
    }


def compare_incr(base, head):
    if base["status"] != "ok" or head["status"] != "ok" or not base["rounds"]:
        return {"available": False, "base": base, "head": head,
                "significant": head_failed_where_base_ran(base, head)
                and base["rounds"] > 0}
    rows = []
    skipped = {}
    names = sorted(set(base["programs"]) | set(head["programs"]))
    for program in names:
        b = base["programs"].get(program, {"status": "absent"})
        h = head["programs"].get(program, {"status": "absent"})
        if b["status"] != "ok" and h["status"] != "ok":
            status = h["status"] if b["status"] == h["status"] else (
                f"base {b['status']}, head {h['status']}")
            skipped.setdefault(status, []).append(program)
            continue
        row = {"program": program, "base_status": b["status"],
               "head_status": h["status"],
               "base": incr_stats(b) if b["status"] == "ok" else None,
               "head": incr_stats(h) if h["status"] == "ok" else None,
               "significant": False}
        if row["base"] and row["head"]:
            bs, hs = row["base"], row["head"]
            delta = hs["incr_steps"] - bs["incr_steps"]
            pct = 100.0 * delta / bs["incr_steps"] if bs["incr_steps"] else 0.0
            row["steps_delta"], row["steps_pct"] = delta, pct
            row["reused_delta"] = hs["reused_nodes"] - bs["reused_nodes"]
            row["counts_changed"] = (delta != 0 or row["reused_delta"] != 0
                                     or hs["scratch_steps"] != bs["scratch_steps"])
            # Deterministic, so held to the work counts' rule.
            row["significant"] = (abs(delta) >= WORK_MIN_STEPS
                                  and abs(pct) >= WORK_PCT)
            row["newly_slower"] = hs["slower"] and not bs["slower"]
            row["no_longer_slower"] = bs["slower"] and not hs["slower"]
        else:
            row["counts_changed"] = True
            row["newly_slower"] = row["no_longer_slower"] = False
            # measured on the base and not on the head: a regression
            row["significant"] = row["base"] is not None
        rows.append(row)
    both = [r for r in rows if r["base"] and r["head"]]
    agg = {s: incr_aggregate(both, s) for s in ("base", "head")}
    rounds = min(base["rounds"], head["rounds"])
    # Fix the population before computing any round's median. A zero
    # scratch time in even one round makes that program's ratio undefined.
    sides = {"base": base, "head": head}
    paired = [r["program"] for r in both
              if all(None not in side["programs"][r["program"]]["round_ratios"]
                     for side in sides.values())]
    ranges, round_statuses = {}, {}
    for key, side in sides.items():
        programs = side["programs"]
        round_statuses[key] = {
            name: programs[name]["round_statuses"] if name in programs
            else ["absent"] * side["rounds"] for name in names}
        ratios = [programs[name]["round_ratios"] for name in paired]
        ranges[key] = [statistics.median(xs) for xs in zip(*ratios)]
    # The headline: the median of the rounds' medians, so that it lies in
    # the range shown beside it and flagged on.
    for side in ("base", "head"):
        agg[side]["round_ratio"] = (statistics.median(ranges[side])
                                    if ranges[side] else None)
    b_med, h_med = agg["base"]["round_ratio"], agg["head"]["round_ratio"]
    ratio_pct = (100.0 * (h_med - b_med) / b_med
                 if b_med and h_med is not None else None)
    disjoint = bool(ranges["base"] and ranges["head"]) and (
        max(ranges["base"]) < min(ranges["head"])
        or max(ranges["head"]) < min(ranges["base"]))
    # The aggregate time ratio, flagged as the timings are: only with enough
    # rounds, by more than TIME_PCT, with disjoint per-round ranges.
    ratio_significant = (rounds >= TIME_MIN_ROUNDS and ratio_pct is not None
                         and abs(ratio_pct) > TIME_PCT and disjoint)
    return {
        "available": True,
        "rounds": rounds,
        "programs": rows,
        "skipped": skipped,
        "round_statuses": round_statuses,
        "aggregate": agg,
        "ratio_programs": len(paired),
        "round_medians": ranges,
        "ratio_pct": ratio_pct,
        "ratio_disjoint": disjoint,
        "ratio_significant": ratio_significant,
        "significant": ratio_significant or any(r["significant"] for r in rows),
    }


# --- Timings ---


def measure_timings(js_by_side, rounds, reps, eval_bench, scratch, timeout):
    """Alternating rounds. Stops at the first round that fails: a harness
    that crashed or hung once will again, and each hang costs a timeout."""
    sides = {s: {"status": "ok", "samples": {}, "skipped": {}, "rounds": 0}
             for s in ("base", "head")}
    for r in range(rounds):
        order = ["base", "head"] if r % 2 == 0 else ["head", "base"]
        for side in order:
            out = os.path.join(scratch, f"time-{side}-{r}.json")
            cmd = (["node", "--expose-gc", "--stack-size=8192", js_by_side[side],
                    "--reps", str(reps), "--out", out]
                   + (["--eval-bench", eval_bench] if eval_bench else []))
            data, failure = run_json(cmd, out, timeout)
            if data is None:
                sides[side]["status"] = "failed"
                sides[side]["failure"] = failure
                return sides
            sides[side]["rounds"] += 1
            for name, ms in data["results"].items():
                sides[side]["samples"].setdefault(name, []).append(ms)
            # Older harnesses do not report skips.
            for name, msg in data.get("skipped", {}).items():
                skip = sides[side]["skipped"].setdefault(
                    name, {"reason": msg, "rounds": 0})
                skip["rounds"] += 1
    return sides


def skipped_rounds(side, name):
    """In how many of side's rounds the benchmark result `name` belongs to
    was skipped."""
    key = skip_key(side["skipped"], name)
    return side["skipped"][key]["rounds"] if key is not None else 0


def skip_key(skipped, name):
    """The skipped benchmark that result `name` belongs to, if any: a
    skipped benchmark is named by a prefix of its results (`eval-bench` for
    `eval-bench/plain`, `let100` for all of `let100/...` if the chain could
    not be set up)."""
    for key in skipped:
        if name == key or name.startswith(key + "/"):
            return key
    return None


def compare_timings(base, head, rounds, reps):
    if base["status"] != "ok" or head["status"] != "ok" or not base["rounds"]:
        return {"available": False, "base": base, "head": head,
                "significant": head_failed_where_base_ran(base, head)
                and base["rounds"] > 0}
    rows = []
    # With few rounds, disjoint ranges are too likely by chance to flag.
    flaggable = rounds >= TIME_MIN_ROUNDS
    names = list(base["samples"]) + [n for n in head["samples"]
                                     if n not in base["samples"]]
    grouped = {}  # (side, skipped benchmark) -> its row
    for name in names:
        b, h = base["samples"].get(name), head["samples"].get(name)
        if not b or not h:
            # Ran on one side only: skipped (it raised) on the other, or not
            # in the other's harness at all (the base fell back to its own).
            # A skipped benchmark gets one row, not one per result.
            missing = "head" if b else "base"
            other = head if b else base
            key = skip_key(other["skipped"], name)
            if key is not None and (missing, key) in grouped:
                grouped[(missing, key)]["results"] += 1
                continue
            row = {
                "benchmark": name if key is None else key, "missing": missing,
                "skipped": key is not None,
                "reason": (other["skipped"][key]["reason"] if key is not None
                           else "not in its harness"),
                "results": 1,
                # the side that has it: its result, or for a skipped
                # benchmark's several results, none
                "value": statistics.median(b or h) if key is None else None,
                # A benchmark the base ran and the head could not.
                "significant": missing == "head" and key is not None,
            }
            if key is not None:
                grouped[(missing, key)] = row
            rows.append(row)
            continue
        mb, mh = statistics.median(b), statistics.median(h)
        (b_lo, b_hi), (h_lo, h_hi) = (min(b), max(b)), (min(h), max(h))
        pct = 100.0 * (mh - mb) / mb if mb else 0.0
        disjoint = b_hi < h_lo or h_hi < b_lo
        is_sum = name.endswith("/total")
        # Ran on both sides, but raised in some rounds: compared on the
        # rounds where it ran, and the skips are shown. Skipped on the head
        # in rounds where the base never skipped it is significant, as
        # skipping it altogether would be.
        b_skips, h_skips = skipped_rounds(base, name), skipped_rounds(head, name)
        rows.append({
            "benchmark": name,
            "base_median": mb, "head_median": mh,
            "base_range": [b_lo, b_hi], "head_range": [h_lo, h_hi],
            "base_rounds": b, "head_rounds": h,
            "pct": pct,
            "ranges_disjoint": disjoint,
            "sum": is_sum,
            "base_skipped_rounds": b_skips,
            "head_skipped_rounds": h_skips,
            "significant": ((h_skips > 0 and b_skips == 0) or (
                flaggable and not is_sum and abs(pct) > TIME_PCT
                and abs(mh - mb) >= TIME_MIN_MS and disjoint)),
        })
    # Skipped on both sides: no row above, but still worth a line.
    seen = set(base["samples"]) | set(head["samples"])
    neither = sorted(k for k in set(base["skipped"]) | set(head["skipped"])
                     if not any(n == k or n.startswith(k + "/") for n in seen))
    return {
        "available": True,
        "rounds": rounds,
        "reps": reps,
        "flaggable": flaggable,
        "benchmarks": rows,
        "skipped_both": [{"benchmark": k,
                          "base": base["skipped"].get(k, {}).get("reason"),
                          "head": head["skipped"].get(k, {}).get("reason")}
                         for k in neither],
        "significant": any(r["significant"] for r in rows),
    }


# --- Rendering ---


def md(text):
    """Harness output (an exception, a status) made safe for a markdown table
    cell or line: one line, no column breaks, no HTML (the PR comment's
    hidden markers are HTML comments)."""
    text = " ".join(str(text).split())
    text = text.replace("\\", "\\\\").replace("|", "\\|").replace("`", "\\`")
    text = text.replace("<", "&lt;").replace(">", "&gt;")
    return text if len(text) <= 300 else text[:297] + "..."


def code(text):
    """text as an inline code span, safe in a table cell. Inside a code span
    backslash escapes and HTML entities show literally, so md() will not do:
    the fence is made longer than any run of backticks in the text, and only
    `|` is escaped (GitHub unescapes it in a table cell, even in code)."""
    text = " ".join(str(text).split()).replace("|", "\\|")
    if len(text) > 300:
        text = text[:297] + "..."
    longest = run = 0
    for ch in text:
        run = run + 1 if ch == "`" else 0
        longest = max(longest, run)
    fence = "`" * (longest + 1)
    pad = " " if text.startswith("`") or text.endswith("`") else ""
    return f"{fence}{pad}{text}{pad}{fence}"


def fmt_int(n):
    return "–" if n is None else f"{n:,}"


def fmt_pct(p):
    return "–" if p is None else f"{p:+.1f}%"


def fmt_ms(x):
    return f"{x:.1f}" if x >= 10 else f"{x:.2f}"


def failure_kind(f):
    if f["kind"] not in ("timeout", "crash"):
        raise ValueError(f"unknown harness failure kind {f['kind']!r}")
    return f["kind"]


def fmt_failure(f):
    if failure_kind(f) == "timeout":
        return f"timed out after {f['timeout'] / 60:g} min"
    return f"crashed (exit code {f['exit']})"


def fmt_last_line(f):
    """The harness's last line on stderr: the program or benchmark it had
    started on."""
    if not f.get("last_line"):
        return ""
    return f" The last line it wrote: “{md(f['last_line'])}”."


HARNESS_FILE = {"work": "bench/perf_work.re", "incr": "bench/perf_incr.re",
                "time": "bench/hazel_bench.re"}


TITLE = {"work": "Work counts", "incr": "Incremental measurements",
         "time": "Timings"}
NOUN = {"work": "work counter", "incr": "incremental harness",
        "time": "timing harness"}


def unavailable(m, harness):
    """Why measurement m ({"base": .., "head": ..}) is unavailable."""
    key = harness["key"]
    base, head = m["base"], m["head"]
    if head_failed_where_base_ran(base, head):
        return (f"**⚠️ The head's {NOUN[key]} {fmt_failure(head['failure'])}**, "
                f"where the base's ran to the end.{fmt_last_line(head['failure'])}")
    if head["status"] == "unbuilt":
        return f"{TITLE[key]} unavailable: the harness did not build on the head."
    if base["status"] == "failed":
        return (f"{TITLE[key]} unavailable for this base: the {NOUN[key]} "
                f"{fmt_failure(base['failure'])} on the base."
                f"{fmt_last_line(base['failure'])}")
    if base["status"] == "unbuilt" and harness["own"]:
        return (f"{TITLE[key]} unavailable for this base: neither the head's "
                f"`{HARNESS_FILE[key]}` nor the base's own builds against it.")
    if base["status"] == "unbuilt":
        return (f"{TITLE[key]} unavailable for this base: the head's "
                f"`{HARNESS_FILE[key]}` does not build against it (e.g. the base "
                f"predates an API it uses), and the base has no harness of its "
                f"own.")
    return f"{TITLE[key]} unavailable."


def harness_note(harness):
    if harness["used"] != "base":
        return None
    return (f"The base was measured with its own `{HARNESS_FILE[harness['key']]}`: "
            f"the head's does not build against it (an API it calls changed). "
            f"Where the two harnesses differ, their numbers may not be comparable.")


def render_editor(work, lines):
    side = work.get("editor_failed")
    if side:
        f = work["editor_failure"]
        lines.extend(["### Editor work (V8 function calls)", ""])
        if side == "head":
            lines.append(f"**⚠️ The head's editor profiling {fmt_failure(f)}**, where "
                         f"the base's ran to the end.{fmt_last_line(f)}")
        else:
            lines.append(f"**⚠️ Editor work was not compared:** editor profiling "
                         f"{fmt_failure(f)} on the base.{fmt_last_line(f)}")
        lines.extend(["The other measurements are unaffected.", ""])
    elif work.get("editor_calls"):
        lines.extend(["### Editor work (V8 function calls)", "",
                      f"Primed statics and syntax passes. Changes of at least "
                      f"{EDITOR_CALL_PCT:g}% are significant independently of timing.", "",
                      "| Pass | Base | Head | Δ% | |", "|:--|--:|--:|--:|:-:|"])
        for r in work["editor_calls"]:
            head = fmt_int(r["head"]) if r["head"] is not None else "absent"
            pct = fmt_pct(r["pct"]) if r["pct"] is not None else "–"
            flag = "⚠️" if r["significant"] else ""
            lines.append(f"| {code(r['name'])} | {fmt_int(r['base'])} | {head} | {pct} | {flag} |")
        lines.append("")


def render_work(work, lines, full, harness):
    render_editor(work, lines)
    lines.append("### Evaluator work (steps)")
    lines.append("")
    if not work["available"]:
        lines.append(unavailable(work, harness))
        lines.append("")
        return
    note = harness_note(harness)
    if note:
        lines.append(note)
        lines.append("")
    rows = work["programs"]
    changed = [r for r in rows if r["changed"]]
    tb, th = work["total_base"], work["total_head"]
    tpct = 100.0 * (th - tb) / tb if tb else 0.0
    lines.append(
        f"Steps the evaluator's trampoline takes on a cold run "
        f"(`Evaluator.evaluate_counting_work_limited`), over {work['compared']} programs "
        f"(`hazel-programs/` and `bench/eval-bench.hz`). Deterministic: any "
        f"difference is a real one. Significant: a change of at least "
        f"{WORK_PCT:g}% and {WORK_MIN_STEPS} steps.")
    lines.append("")
    lines.append("| | Base | Head | Δ | Δ% |")
    lines.append("|:--|--:|--:|--:|--:|")
    lines.append(f"| **Total** | {fmt_int(tb)} | {fmt_int(th)} | "
                 f"{th - tb:+,} | {fmt_pct(tpct)} |")
    lines.append("")

    def cell(r, side):
        return fmt_int(r[side]) if r[side + "_status"] == "ok" else md(r[side + "_status"])

    if not changed:
        lines.append("No program's step count changed.")
        lines.append("")
    else:
        lines.append(f"{len(changed)} program(s) changed:")
        lines.append("")
        lines.append("| Program | Base | Head | Δ | Δ% | |")
        lines.append("|:--|--:|--:|--:|--:|:-:|")
        for r in sorted(changed, key=lambda r: (not r["significant"],
                                                -abs(r["pct"] or 0))):
            if r["delta"] is None:
                delta = pct = "–"
            else:
                delta, pct = f"{r['delta']:+,}", fmt_pct(r["pct"])
            flag = "⚠️" if r["significant"] else ""
            lines.append(f"| {code(r['program'])} | {cell(r, 'base')} | "
                         f"{cell(r, 'head')} | {delta} | {pct} | {flag} |")
        lines.append("")
    if not full:
        return
    lines.append("<details><summary>All programs</summary>")
    lines.append("")
    lines.append("| Program | Base | Head |")
    lines.append("|:--|--:|--:|")
    for r in rows:
        lines.append(f"| {code(r['program'])} | {cell(r, 'base')} | {cell(r, 'head')} |")
    lines.append("")
    lines.append("</details>")
    lines.append("")


def fmt_ratio(x):
    return "–" if x is None else f"{x:.2f}×"


def fmt_share(x):
    return "–" if x is None else f"{100 * x:.0f}%"


def fmt_rel(b, h):
    """head against base, as a percentage."""
    return "–" if not b or h is None else fmt_pct(100.0 * (h - b) / b)


def render_incr(incr, lines, full, harness):
    lines.append("### Incremental re-evaluation")
    lines.append("")
    if not incr["available"]:
        lines.append(unavailable(incr, harness))
        lines.append("")
        return
    note = harness_note(harness)
    if note:
        lines.append(note)
        lines.append("")
    agg, rows = incr["aggregate"], incr["programs"]
    b, h = agg["base"], agg["head"]
    # A base's or older branch's harness may emit corpus rows only.
    names = [r["program"] for r in rows] + [p for ps in incr["skipped"].values() for p in ps]
    generated = [label for label, name in (("early", "generated/early-literal"),
                                           ("structural", "generated/structural"))
                 if name in names]
    intro = (f"Alongside generated {' and '.join(generated)} "
             f"edit{'s' if len(generated) > 1 else ''}, the" if generated else "The")
    lines.append(
        f"{intro} harness edits "
        f"the last number or string literal in each corpus program, "
        f"keeping ids. Both paths time evaluation after statics and elaboration. "
        f"Incremental time includes the reuse pre-pass against the unedited "
        f"program's cache. The comparison covers {h['programs']} programs "
        f"measured in all {incr['rounds']} rounds on both sides "
        f"(`hazel-programs/`, tutorial solutions, `bench/eval-bench.hz`). "
        f"Ratios below 1× favor incremental evaluation. *Slower* means by "
        f"more than {TIME_PCT:g}%. Steps are counted separately. The harness "
        f"exercises both paths regardless of the eval worker's size threshold "
        f"(`WorkerServer.wants_incremental`).")
    lines.append("")
    if incr["ratio_programs"] != h["programs"]:
        lines.append(f"The median time ratio uses the {incr['ratio_programs']} "
                     "programs with a positive from-scratch time in every "
                     "round on both sides.")
        lines.append("")
    rng = incr["round_medians"]

    def rounds_range(side):
        xs = rng[side]
        return f" ({fmt_ratio(min(xs))}–{fmt_ratio(max(xs))})" if len(xs) > 1 else ""

    flag = "⚠️" if incr["ratio_significant"] else ""
    lines.append("| | Base | Head | Δ | |")
    lines.append("|:--|--:|--:|--:|:-:|")
    lines.append(f"| Median time ratio (range over rounds) | "
                 f"{fmt_ratio(b['round_ratio'])}{rounds_range('base')} | "
                 f"{fmt_ratio(h['round_ratio'])}{rounds_range('head')} | "
                 f"{fmt_pct(incr['ratio_pct'])} | {flag} |")
    lines.append(f"| Programs where incremental is slower | {b['slower']} | "
                 f"{h['slower']} | {h['slower'] - b['slower']:+d} | |")
    lines.append(f"| Median step ratio | {fmt_ratio(b['step_ratio'])} | "
                 f"{fmt_ratio(h['step_ratio'])} | "
                 f"{fmt_rel(b['step_ratio'], h['step_ratio'])} | |")
    lines.append(f"| Median share of incremental time in the reuse pre-pass | "
                 f"{fmt_share(b['pass_share'])} | {fmt_share(h['pass_share'])} | "
                 f"{fmt_rel(b['pass_share'], h['pass_share'])} | |")
    lines.append(f"| Total time ratio (all programs summed) | "
                 f"{fmt_ratio(b['total_ratio'])} | {fmt_ratio(h['total_ratio'])} | "
                 f"{fmt_rel(b['total_ratio'], h['total_ratio'])} | |")
    lines.append("")
    if incr["rounds"] < TIME_MIN_ROUNDS:
        lines.append(f"With fewer than {TIME_MIN_ROUNDS} rounds a side the "
                     f"time ratio is shown but not flagged; changes in the "
                     f"incremental run's steps (by the work counts' rule) are.")
        lines.append("")
    else:
        lines.append(f"The median time ratio is flagged when it moves by more "
                     f"than {TIME_PCT:g}% and the sides' ranges of round "
                     f"medians do not overlap; the incremental run's steps by "
                     f"the work counts' rule.")
        lines.append("")

    def program_cells(r, side):
        st = r[side]
        if st is None:
            return [md(r[side + "_status"])] * 2
        return [f"{fmt_ms(st['incr_ms'])} / {fmt_ms(st['scratch_ms'])}",
                fmt_ratio(st["ratio"]) + (" 🐢" if st["slower"] else "")]

    changed = [r for r in rows if r["counts_changed"]]
    if changed:
        lines.append(f"{len(changed)} program(s) whose counts changed "
                     f"(incremental steps; reused nodes):")
        lines.append("")
        lines.append("| Program | Base | Head | Δ steps | Δ% | Δ reused | |")
        lines.append("|:--|--:|--:|--:|--:|--:|:-:|")
        for r in sorted(changed, key=lambda r: (not r["significant"],
                                                -abs(r.get("steps_pct") or 0))):
            cells = []
            for side in ("base", "head"):
                st = r[side]
                cells.append(md(r[side + "_status"]) if st is None else
                             f"{fmt_int(st['incr_steps'])}; {fmt_int(st['reused_nodes'])}")
            if r["base"] and r["head"]:
                d = (f"{r['steps_delta']:+,} | {fmt_pct(r['steps_pct'])} | "
                     f"{r['reused_delta']:+,}")
            else:
                d = "– | – | –"
            lines.append(f"| {code(r['program'])} | {cells[0]} | {cells[1]} | "
                         f"{d} | {'⚠️' if r['significant'] else ''} |")
        lines.append("")
    else:
        lines.append("No program's step or reuse counts changed.")
        lines.append("")
    # Near a ratio of 1 noise moves programs across the line, so only the
    # job summary lists them.
    flipped = [r for r in rows if r["newly_slower"] or r["no_longer_slower"]]
    if flipped and full:
        lines.append("Programs that crossed the line (🐢: incremental slower), "
                     "incremental / from scratch ms and their ratio:")
        lines.append("")
        lines.append("| Program | Base | | Head | |")
        lines.append("|:--|--:|--:|--:|--:|")
        for r in sorted(flipped, key=lambda r: -(r["head"]["ratio"] or 0)):
            cells = program_cells(r, "base") + program_cells(r, "head")
            lines.append(f"| {code(r['program'])} | " + " | ".join(cells) + " |")
        lines.append("")
    for status, programs in sorted(incr["skipped"].items()):
        lines.append(f"Not measured ({md(status)}): "
                     + ", ".join(code(p) for p in programs) + ".")
        lines.append("")
    if not full:
        return
    lines.append("<details><summary>All programs</summary>")
    lines.append("")
    lines.append("Incremental / from-scratch ms, and their ratio, a side; then "
                 "the head's steps from scratch → incremental, nodes reused, "
                 "and the pre-pass's ms; 🐢 incremental slower.")
    lines.append("")
    lines.append("| Program | Edit | Base | | Head | | Steps | Reused | Pre-pass |")
    lines.append("|:--|:--|--:|--:|--:|--:|--:|--:|--:|")
    for r in sorted(rows, key=lambda r: -((r["head"] or r["base"])["ratio"] or 0)):
        st = r["head"] or r["base"]
        cells = program_cells(r, "base") + program_cells(r, "head")
        head = r["head"]
        work = "– | – | –" if head is None else (
            f"{fmt_int(head['scratch_steps'])} → {fmt_int(head['incr_steps'])}"
            f" | {fmt_int(head['reused_nodes'])} | {fmt_ms(head['pass_ms'])}")
        lines.append(
            f"| {code(r['program'])} | {code(st['literal'])} | "
            + " | ".join(cells) + f" | {work} |")
    lines.append("")
    lines.append("</details>")
    lines.append("")


def skipped_note(k, rounds):
    return f", skipped in {k} of {rounds} rounds" if k else ""


def render_timings(timings, lines, harness):
    lines.append("### Timings (ms)")
    lines.append("")
    if not timings["available"]:
        lines.append(unavailable(timings, harness))
        lines.append("")
        return
    note = harness_note(harness)
    if note:
        lines.append(note)
        lines.append("")
    lines.append(
        f"js_of_ocaml under node, release profile. {timings['rounds']} rounds per "
        f"side, alternating base and head; each round is the median of "
        f"{timings['reps']} runs. Shown: the median of the round medians, with "
        f"their range (min–max). Wall time on a shared runner is noisy, so a "
        f"change is significant only when it exceeds {TIME_PCT:g}% and "
        f"{TIME_MIN_MS:g} ms **and** the two ranges do not overlap; a `total` "
        f"is never flagged on its own. `letN` is a chain of N `let`s through "
        f"the editor's `CachedStatics` and `CachedSyntax` passes: `cold` a "
        f"program no cache has seen, `move` and `edit` one action after priming (whole passes, not the editor's "
        f"incremental update path). `eval-bench` is `bench/eval-bench.hz` "
        f"evaluated as `hazel bench-eval` times it.")
    lines.append("")
    if not timings["flaggable"]:
        lines.append(f"With fewer than {TIME_MIN_ROUNDS} rounds a side, ranges "
                     f"are too often disjoint by chance, so no timing is "
                     f"flagged.")
        lines.append("")
    lines.append("| Benchmark | Base | Head | Δ% | |")
    lines.append("|:--|--:|--:|--:|:-:|")
    for r in timings["benchmarks"]:
        flag = "⚠️" if r["significant"] else ""
        if "missing" in r:
            gone = ("skipped: " if r["skipped"] else "") + md(r["reason"])
            ran = (fmt_ms(r["value"]) if r["value"] is not None
                   else f"ran ({r['results']} results)")
            b = gone if r["missing"] == "base" else ran
            h = gone if r["missing"] == "head" else ran
            name = r["benchmark"] + ("/…" if r["results"] > 1 else "")
            lines.append(f"| {code(name)} | {b} | {h} | – | {flag} |")
            continue
        b = f"{fmt_ms(r['base_median'])} ({fmt_ms(r['base_range'][0])}–{fmt_ms(r['base_range'][1])})"
        h = f"{fmt_ms(r['head_median'])} ({fmt_ms(r['head_range'][0])}–{fmt_ms(r['head_range'][1])})"
        b += skipped_note(r["base_skipped_rounds"], timings["rounds"])
        h += skipped_note(r["head_skipped_rounds"], timings["rounds"])
        lines.append(f"| {code(r['benchmark'])} | {b} | {h} | {fmt_pct(r['pct'])} | {flag} |")
    lines.append("")
    for s in timings["skipped_both"]:
        lines.append(f"{code(s['benchmark'])} was skipped on both sides "
                     f"(head: {md(s['head'] or 'not in its harness')}; "
                     f"base: {md(s['base'] or 'not in its harness')}).")
        lines.append("")


def summary(report):
    """The significant findings, one phrase each."""
    sig = []
    work, timings = report["work"], report["timings"]
    incr = report["incr"]
    for key, m in (("work", work), ("incr", incr), ("time", timings)):
        if not m["available"] and m["significant"]:
            how = ("timed out" if failure_kind(m["head"]["failure"]) == "timeout"
                   else "crashed")
            sig.append(f"the head's {NOUN[key]} {how} where the base's ran")
    if work["available"] and work["significant"]:
        n = sum(1 for r in work["programs"] if r["significant"])
        if any(r["significant"] for r in work.get("editor_calls", [])):
            sig.append("editor work")
        if work.get("editor_failed") == "head":
            how = ("timed out" if failure_kind(work["editor_failure"]) == "timeout"
                   else "crashed")
            sig.append(f"the head's editor profiling {how} where the base's ran")
        if n:
            sig.append(f"evaluator work ({n} program{'s' if n != 1 else ''})")
    if incr["available"] and incr["significant"]:
        n = sum(1 for r in incr["programs"] if r["significant"])
        parts = ([f"{n} program{'s' if n != 1 else ''}"] if n else []) + (
            ["the median time ratio"] if incr["ratio_significant"] else [])
        sig.append(f"incremental re-evaluation ({', '.join(parts)})")
    if timings["available"] and timings["significant"]:
        n = sum(1 for r in timings["benchmarks"] if r["significant"])
        sig.append(f"timings ({n} benchmark{'s' if n != 1 else ''})")
    return sig


def render(report, full=True):
    """The report; full=False leaves out the per-program list, for the PR
    comment (the job summary has it)."""
    lines = []
    sig = summary(report)
    lines.append(f"Head `{report['head_label']}` against its merge base with "
                 f"`dev`, `{report['base_label']}`.")
    lines.append("")
    if sig:
        lines.append("**⚠️ Significant change: " + "; ".join(sig) + ".** "
                     "Advisory only: this check never blocks a merge. The "
                     "deterministic budgets in `test/evaluator/Test_PerfBudgets.re` "
                     "are the gate.")
    elif report["work"].get("editor_failed"):
        lines.append("**⚠️ Incomplete: editor work was not compared.** No significant "
                     "change in what was. Advisory only: this check never blocks a "
                     "merge.")
    else:
        lines.append("No significant change. Advisory only: this check never "
                     "blocks a merge.")
    lines.append("")
    render_work(report["work"], lines, full, report["harness"]["work"])
    render_incr(report["incr"], lines, full, report["harness"]["incr"])
    render_timings(report["timings"], lines, report["harness"]["time"])
    lines.append("What this measures and how to run it locally: "
                 "[docs/performance.md](https://github.com/hazelgrove/hazel/blob/dev/docs/performance.md).")
    return "\n".join(lines) + "\n"


def positive_int(text):
    n = int(text)
    if n <= 0:
        raise argparse.ArgumentTypeError("must be a positive integer")
    return n


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--base-bundles", required=True,
                    help="directory with the base's built bundles")
    ap.add_argument("--head-bundles", required=True,
                    help="directory with the head's built bundles")
    ap.add_argument("--base-work-harness", choices=["head", "base", "none"],
                    default="head", help="whose perf_work.re the base's bundle is")
    ap.add_argument("--base-incr-harness", choices=["head", "base", "none"],
                    default="head", help="whose perf_incr.re the base's bundle is")
    ap.add_argument("--base-time-harness", choices=["head", "base", "none"],
                    default="head", help="whose hazel_bench.re the base's bundle is")
    ap.add_argument("--base-has-harness", action="store_true",
                    help="the base has bench/ harness files of its own")
    ap.add_argument("--programs", nargs="+", required=True,
                    help="programs or directories of .hz files to count work on")
    ap.add_argument("--eval-bench", help="program to time evaluation of")
    ap.add_argument("--rounds", type=positive_int, default=5)
    ap.add_argument("--reps", type=positive_int, default=1)
    ap.add_argument("--incr-rounds", type=positive_int, default=INCR_ROUNDS)
    ap.add_argument("--incr-reps", type=positive_int, default=INCR_REPS)
    ap.add_argument("--timeout", type=float, default=RUN_TIMEOUT_S,
                    help="seconds per harness run before it counts as hung")
    ap.add_argument("--base-label", default="base")
    ap.add_argument("--head-label", default="head")
    ap.add_argument("--out", required=True)
    args = ap.parse_args()

    os.makedirs(args.out, exist_ok=True)
    scratch = os.path.join(args.out, "raw")
    os.makedirs(scratch, exist_ok=True)
    dirs = {"base": args.base_bundles, "head": args.head_bundles}

    work_js = {s: bundle(d, "perf_work.bc.js") for s, d in dirs.items()}
    base_work, head_work = work_sides(
        work_js, lambda side: measure_work(work_js[side], args.programs, scratch,
                                           side, args.timeout))
    base_work["editor"], head_work["editor"] = editor_sides(
        base_work, head_work, lambda side: measure_editor(
            work_js[side], scratch, side, min(args.timeout, EDITOR_TIMEOUT_S)))
    work = compare_work(base_work, head_work)

    incr_js = {s: bundle(d, "perf_incr.bc.js") for s, d in dirs.items()}
    incr = compare_incr(*incr_sides(incr_js, args.incr_rounds, args.incr_reps,
                                    args.programs, scratch, args.timeout))

    time_js = {s: bundle(d, "hazel_bench.bc.js") for s, d in dirs.items()}
    if time_js["base"] and time_js["head"]:
        sides = measure_timings(time_js, args.rounds, args.reps,
                                args.eval_bench, scratch, args.timeout)
    else:
        sides = {s: {"status": "ok" if time_js[s] else "unbuilt", "samples": {},
                     "skipped": {}, "rounds": 0} for s in dirs}
    timings = compare_timings(sides["base"], sides["head"], args.rounds, args.reps)

    report = {
        "base_label": args.base_label,
        "head_label": args.head_label,
        "harness": {
            "work": {"key": "work", "used": args.base_work_harness,
                     "own": args.base_has_harness},
            "incr": {"key": "incr", "used": args.base_incr_harness,
                     "own": args.base_has_harness},
            "time": {"key": "time", "used": args.base_time_harness,
                     "own": args.base_has_harness},
        },
        "work": work,
        "incr": incr,
        "timings": timings,
        "significant": bool(work["significant"] or incr["significant"]
                            or timings["significant"]),
    }
    with open(os.path.join(args.out, "report.json"), "w") as f:
        json.dump(report, f, indent=2)
    with open(os.path.join(args.out, "report.md"), "w") as f:
        f.write(render(report))
    with open(os.path.join(args.out, "comment.md"), "w") as f:
        f.write(render(report, full=False))
    with open(os.path.join(args.out, "significant"), "w") as f:
        # "incomplete": nothing significant in what was compared, but editor
        # work was not, so perf_comment.js must not resolve an alert.
        f.write("true\n" if report["significant"] else
                "incomplete\n" if work.get("editor_failed") else "false\n")
    print(render(report))


if __name__ == "__main__":
    main()
