#!/usr/bin/env python3
"""Compare two builds of Hazel's performance measurements and render the
report. What is measured, and what counts as significant:
docs/performance.md, which names the constants below rather than restating
them.

Each side is a directory into which bench/perf-compare.sh copied the
perf_work.bc.js, perf_incr.bc.js and hazel_bench.bc.js it built; any may be
missing, which makes that measurement unavailable. Whether that, or anything
else, fails the run: `failures`.

Writes OUT/report.json, OUT/report.md (for the job summary), OUT/comment.md
(the same without the per-program list, for the PR comment) and
OUT/significant (see `verdict`), and then exits with 1 if there are failures. Standard library only; tested by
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
# timed out; "failure" says how), "not-run" (there would be nothing to compare
# it with), "unsupported" (the harness has no such measurement) or "ok".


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
    """Both sides' editor counts, measure(side) running one, given both
    sides' evaluator runs. A head without the counters counts as measuring
    nothing, so that dropping a counter shows."""
    if "unbuilt" in (base["status"], head["status"]):
        return {"status": base["status"]}, {"status": head["status"]}
    if not (base["status"] == head["status"] == "ok"):
        return {"status": "not-run"}, {"status": "not-run"}
    if not base.get("editor_supported"):
        return {"status": "unsupported"}, {"status": "not-run"}
    b = measure("base")
    if b["status"] != "ok":
        return b, {"status": "not-run"}
    if not head.get("editor_supported"):
        return b, {"status": "ok", "calls": {}}
    return b, measure("head")


# Round-validation failure statuses returned by incr_round_status.
INCR_ROUND_FAILURES = {
    "timing": "invalid timing samples",
    "counts": "invalid counts",
    "edit": "edit mismatch",
    "count_mismatch": "count mismatch",
}
# Status prefixes that always mean a bug on the head (crashes/mismatches from
# perf_work.re and perf_incr.re, plus round-validation failures above) rather
# than an ordinary skipped program.
HEAD_BROKEN_PREFIXES = ("error:", "mismatch:", *INCR_ROUND_FAILURES.values())


def head_broken(h):
    """A head status that is always a bug on the head (a crash, an
    incremental/from-scratch mismatch, or inconsistent rounds), not a
    program the harness simply skips."""
    statuses = h.get("round_statuses") or [h["status"]]
    return any(s.startswith(HEAD_BROKEN_PREFIXES) for s in statuses)


def as_read(b, h):
    """The base's result for a program, given the head's. Both sides run the
    head's programs, so a base with more static errors than the head (syntax
    the PR adds, say) evaluated another program than the head did: its
    result is nothing to compare with, unless the head itself crashed or
    mismatched."""
    if (not head_broken(h)
            and b.get("static_errors", 0) > h.get("static_errors", float("inf"))):
        return {**b, "status": "static-errors", "steps": None}
    return b


def head_failed_where_base_ran(base, head):
    return base["status"] == "ok" and head["status"] == "failed"


# Every comparison below says whether it was made ("available") and whether it
# found something ("significant"); `verdict` follows from those alone. If both
# sides ran but no result of the base has one to compare with, it was not made
# either, though what each side has is still shown.


def not_made(base, head):
    """A comparison without results, which keeps the sides to say why. The
    head failing where the base ran is itself a finding."""
    return {"available": False, "base": base, "head": head,
            "significant": head_failed_where_base_ran(base, head)}


def compare_editor(base, head):
    if base["status"] != "ok" or head["status"] != "ok":
        return not_made(base, head)
    rows = []
    for name, b in sorted(base["calls"].items()):
        h = head["calls"].get(name)
        pct = 100.0 * (h - b) / b if h is not None else None
        # Held to the threshold as displayed, so that two rows which read the
        # same are flagged the same.
        rows.append(
            {"name": name, "base": b, "head": h, "pct": pct,
             "significant": pct is None or abs(float(f"{pct:.1f}")) >= EDITOR_CALL_PCT})
    return {"available": bool(rows), "passes": rows,
            "significant": any(r["significant"] for r in rows)}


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


def compare_work(base, head):
    if base["status"] != "ok" or head["status"] != "ok":
        return not_made(base, head)
    base, head = base["programs"], head["programs"]
    rows = []
    total_base = total_head = 0
    compared = 0
    for program in sorted(set(base) | set(head)):
        b = base.get(program, {"status": "absent", "steps": None})
        h = head.get(program, {"status": "absent", "steps": None})
        b = as_read(b, h)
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
        "available": any(r["base_status"] == "ok" for r in rows),
        "programs": rows,
        "compared": compared,
        "total_base": total_base,
        "total_head": total_head,
        "significant": any(r["significant"] for r in rows),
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
INCR_TIMES = ("scratch_ms", "incr_ms")


# How perf_incr.re's status starts where evaluating with the cache and from
# scratch give different results: a fault in the evaluator, not a measurement.
STALE = "mismatch: "


def incr_round_status(p, kept):
    """Validate a run against the first successful round, before pooling."""
    if p["status"] != "ok":
        return p["status"]
    if not p.get("scratch_ms") or len({len(p.get(k, [])) for k in INCR_TIMES}) != 1:
        return INCR_ROUND_FAILURES["timing"]
    if not all(isinstance(p.get(k), int) for k in INCR_COUNTS):
        return INCR_ROUND_FAILURES["counts"]
    if "literal" not in kept:
        return "ok"
    if kept["literal"] != p["literal"]:
        return INCR_ROUND_FAILURES["edit"]
    changed = [f"{k} {kept[k]} → {p[k]}" for k in INCR_COUNTS if kept[k] != p[k]]
    return (f"{INCR_ROUND_FAILURES['count_mismatch']} (" + ", ".join(changed) + ")"
            if changed else "ok")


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
        if p["status"].startswith(STALE):
            # A fault in one round is a fault. Older harnesses give no details.
            kept.setdefault("stale", {
                "program": name, "what": p["status"][len(STALE):],
                "literal": p.get("literal"), "difference": p.get("difference")})
        if "static_errors" in p:
            kept["static_errors"] = p["static_errors"]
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
        "samples": len(p["incr_ms"]),
        "ratio": ratio,
        "step_ratio": (p["incr_steps"] / p["scratch_steps"]
                       if p["scratch_steps"] else None),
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
        "total_ratio": (sum(s["incr_ms"] for s in stats) / scratch
                        if scratch > 0 else None),
    }


def compare_incr(base, head):
    """A wrong result (`stale`) is a finding of its own: it stands even if a
    later round stopped, so that the comparison as a whole was not made."""
    stale = {key: [p["stale"] for _, p in sorted(side.get("programs", {}).items())
                   if "stale" in p]
             for key, side in (("base", base), ("head", head))}
    if base["status"] != "ok" or head["status"] != "ok":
        made = not_made(base, head)
        return {**made, "stale": stale,
                "significant": made["significant"] or bool(stale["head"])}
    rows = []
    skipped = {}
    names = sorted(set(base["programs"]) | set(head["programs"]))
    for program in names:
        b = base["programs"].get(program, {"status": "absent"})
        h = head["programs"].get(program, {"status": "absent"})
        b = as_read(b, h)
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
        # A wrong result is something found, even if no program could be timed.
        "available": any(r["base"] for r in rows) or bool(stale["head"]),
        "rounds": rounds,
        "stale": stale,
        "programs": rows,
        "skipped": skipped,
        "round_statuses": round_statuses,
        "aggregate": agg,
        "ratio_programs": len(paired),
        "round_medians": ranges,
        "ratio_pct": ratio_pct,
        "ratio_disjoint": disjoint,
        "ratio_significant": ratio_significant,
        # A wrong result on the head counts even if the base has it too.
        "significant": (ratio_significant or bool(stale["head"])
                        or any(r["significant"] for r in rows)),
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


def compare_timings(base, head, rounds, reps, *, counted=()):
    if base["status"] != "ok" or head["status"] != "ok":
        return not_made(base, head)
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
                flaggable and not is_sum and name not in counted
                and abs(pct) > TIME_PCT
                and abs(mh - mb) >= TIME_MIN_MS and disjoint)),
        })
    # Skipped on both sides: no row above, but still worth a line.
    seen = set(base["samples"]) | set(head["samples"])
    neither = sorted(k for k in set(base["skipped"]) | set(head["skipped"])
                     if not any(n == k or n.startswith(k + "/") for n in seen))
    return {
        "available": any(r["significant"] or "missing" not in r for r in rows),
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


HARNESS_FILE = {"editor": "bench/perf_work.re", "work": "bench/perf_work.re",
                "incr": "bench/perf_incr.re", "time": "bench/hazel_bench.re"}


# The comparisons, in the report's order, as the opening line names them.
NAME = {"editor": "editor work", "work": "evaluator work",
        "incr": "incremental re-evaluation", "time": "timings"}
NOUN = {"editor": "editor profiling", "work": "work counter",
        "incr": "incremental harness", "time": "timing harness"}


def unavailable(m, harness):
    """Why comparison m was not made."""
    key = harness["key"]
    if "base" not in m:
        return "**⚠️ Not compared:** the two sides' runs have no result in common."
    base, head = m["base"], m["head"]
    if head_failed_where_base_ran(base, head):
        return (f"**⚠️ The head's {NOUN[key]} {fmt_failure(head['failure'])}**, "
                f"where the base's ran to the end.{fmt_last_line(head['failure'])}")
    last_line = ""
    if head["status"] == "unbuilt":
        why = f"the head's `{HARNESS_FILE[key]}` did not build"
    elif base["status"] == "failed":
        why = f"the {NOUN[key]} {fmt_failure(base['failure'])} on the base"
        last_line = fmt_last_line(base["failure"])
    elif base["status"] == "unbuilt" and harness["own"]:
        why = (f"neither the head's `{HARNESS_FILE[key]}` nor the base's own "
               f"builds against the base")
    elif base["status"] == "unbuilt":
        why = (f"the head's `{HARNESS_FILE[key]}` does not build against the base "
               f"(e.g. the base predates an API it uses), and the base has no "
               f"harness of its own")
    elif base["status"] == "unsupported":
        why = "the base's harness has no call counters"
    else:
        why = "it is measured only once the work counter has run on both sides"
    return f"**⚠️ Not compared:** {why}.{last_line}"


def harness_note(harness):
    if harness["used"] != "base":
        return None
    return (f"The base was measured with its own `{HARNESS_FILE[harness['key']]}`: "
            f"the head's does not build against it (an API it calls changed). "
            f"Where the two harnesses differ, their numbers may not be comparable.")


def render_editor(editor, lines, harness):
    lines.extend(["### Editor work (V8 function calls)", ""])
    if not editor["available"]:
        lines.extend([unavailable(editor, harness), ""])
        return  # the base has no pass to show
    note = harness_note(harness)
    if note:
        lines.extend([note, ""])
    lines.extend([f"Cold and primed editor passes. Changes of at least "
                  f"{EDITOR_CALL_PCT:g}% are significant independently of timing.", "",
                  "| Pass | Base | Head | Δ% | |", "|:--|--:|--:|--:|:-:|"])
    for r in editor["passes"]:
        head = fmt_int(r["head"]) if r["head"] is not None else "absent"
        flag = "⚠️" if r["significant"] else ""
        lines.append(f"| {code(r['name'])} | {fmt_int(r['base'])} | {head} | "
                     f"{fmt_pct(r['pct'])} | {flag} |")
    lines.append("")


def render_work(work, lines, full, harness):
    lines.append("### Evaluator work (steps)")
    lines.append("")
    if not work["available"]:
        lines.append(unavailable(work, harness))
        lines.append("")
        if "base" in work:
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


def fmt_rel(b, h):
    """head against base, as a percentage."""
    return "–" if not b or h is None else fmt_pct(100.0 * (h - b) / b)


def render_stale(stale, lines):
    """The programs whose results the cache changes, before any number."""
    head, base = stale["head"], stale["base"]
    if head:
        known = {s["program"] for s in base}
        lines.append(f"**❌ Wrong results on the head: after an edit, {n_programs(len(head))} "
                     "give another result with the cache than from scratch.** "
                     "`make test-perf`, a step of the required `Fast checks`, fails on this.")
        lines.append("")
        for s in head:
            edit = f", after the edit {code(s['literal'])}" if s["literal"] else ""
            detail = f": {code(s['difference'])}" if s["difference"] else ""
            lines.append(f"- {code(s['program'])}{edit}, in the {md(s['what'])}{detail}"
                         + (" (on the base too)" if s["program"] in known else ""))
        lines.append("")
    gone = [s for s in base if s["program"] not in {h["program"] for h in head}]
    if gone:
        lines.append("Wrong results with the cache on the base, and not on the head: "
                     + ", ".join(code(s["program"]) for s in gone) + ".")
        lines.append("")


def n_programs(n, kind=""):
    return f"{n} {kind}program{'s' if n != 1 else ''}"


def render_incr(incr, lines, full, harness):
    lines.append("### Incremental re-evaluation")
    lines.append("")
    if "stale" in incr:
        render_stale(incr["stale"], lines)
    if not incr["available"]:
        lines.append(unavailable(incr, harness))
        lines.append("")
        if "base" in incr:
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
        f"The incremental run has the unedited program's cache. The comparison covers {h['programs']} programs "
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
                 "the head's steps from scratch → incremental, and nodes "
                 "reused; 🐢 incremental slower.")
    lines.append("")
    lines.append("| Program | Edit | Base | | Head | | Steps | Reused |")
    lines.append("|:--|:--|--:|--:|--:|--:|--:|--:|")
    for r in sorted(rows, key=lambda r: -((r["head"] or r["base"])["ratio"] or 0)):
        st = r["head"] or r["base"]
        cells = program_cells(r, "base") + program_cells(r, "head")
        head = r["head"]
        work = "– | –" if head is None else (
            f"{fmt_int(head['scratch_steps'])} → {fmt_int(head['incr_steps'])}"
            f" | {fmt_int(head['reused_nodes'])}")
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
        if "base" in timings:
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
        f"is never flagged on its own. Where the same row appears in editor work, "
        f"only its call count triggers a change alert. `letN` is a chain of N `let`s through "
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


def wrong_results(m):
    """The programs whose results the head's cache changes, in comparison m."""
    return {s["program"] for s in m.get("stale", {}).get("head", [])}


def summary(report):
    """The significant findings, one phrase each."""
    sig = []
    for key in NAME:
        m = report[key]
        if not m["significant"]:
            continue
        if not m["available"]:
            wrong = len(wrong_results(m))
            if wrong:
                sig.append(f"{NAME[key]} (❌ wrong results in {n_programs(wrong)})")
            if head_failed_where_base_ran(m["base"], m["head"]):
                how = ("timed out" if failure_kind(m["head"]["failure"]) == "timeout"
                       else "crashed")
                sig.append(f"the head's {NOUN[key]} {how} where the base's ran")
        elif key == "editor":
            sig.append(NAME[key])
        elif key == "time":
            n = sum(1 for r in m["benchmarks"] if r["significant"])
            sig.append(f"{NAME[key]} ({n} benchmark{'s' if n != 1 else ''})")
        else:
            # A wrong result also leaves the program without a measurement on
            # the head, which is significant by itself: count it once.
            wrong = wrong_results(m)
            n = sum(1 for r in m["programs"]
                    if r["significant"] and r["program"] not in wrong)
            parts = ([f"❌ wrong results in {n_programs(len(wrong))}"] if wrong else []) + (
                [n_programs(n, "other " if wrong else "")] if n else []) + (
                ["the median time ratio"] if m.get("ratio_significant") else [])
            sig.append(f"{NAME[key]} ({', '.join(parts)})")
    return sig


def not_compared(report):
    """The names of the comparisons that were not made. A head that failed
    where the base ran is in `summary` instead."""
    return [NAME[key] for key, m in ((key, report[key]) for key in NAME)
            if not m["available"] and not (
                "base" in m and head_failed_where_base_ran(m["base"], m["head"]))]


# The harnesses, and the comparisons each one's bundle is needed for.
TARGETS = {"perf_work": ("editor", "work"), "perf_incr": ("incr",),
           "hazel_bench": ("time",)}
LOG_TAIL_LINES = 30


def nothing_compared(report):
    return not any(report[key]["available"] for key in NAME)


def log_tail(out, name):
    """The end of the build log OUT/build-NAME.log, or None."""
    try:
        with open(os.path.join(out, f"build-{name}.log"), errors="replace") as f:
            lines = f.read().splitlines()
    except OSError:
        return None
    return "\n".join(l[-300:] for l in lines[-LOG_TAIL_LINES:])


def failures(report, built, base_own, out):
    """Why the run did not do its work, which makes it fail: a harness that
    did not build on the head, or on the base although the base has one of its
    own to fall back on; or nothing compared. built[side] holds the harnesses
    with a bundle, base_own those the base has files for. A base from before
    the harness existed is no failure, even if that leaves nothing compared."""
    found = []

    def add(message, targets, logs):
        found.append({"message": message, "targets": targets,
                      "logs": [{"name": f"build-{n}.log", "tail": tail}
                               for n in logs
                               for tail in [log_tail(out, n)] if tail is not None]})

    for target in TARGETS:
        if target not in built["head"]:
            add(f"`bench/{target}.re` did not build on the head", [target],
                [f"head-{target}"])
        elif target not in built["base"] and target in base_own:
            add(f"`bench/{target}.re` did not build on the base, neither the "
                f"head's nor the base's own", [target],
                [f"base-own-{target}", f"base-{target}"])
    too_old = not base_own and not built["base"]
    if nothing_compared(report) and not found and not too_old:
        add("no comparison could be made", [], [])
    return found


def verdict(report):
    """What perf_comment.js acts on: "unmeasured" if nothing was compared, or
    the run failed and found nothing significant in the rest (an earlier
    comment's findings then stay); "true" if anything is significant; "false" if
    everything was compared, or "incomplete: " and the names of what was not,
    in which case an alert must not be resolved."""
    if wrong_results(report["incr"]):
        return "true"
    if nothing_compared(report):
        return "unmeasured"
    if summary(report):
        return "true"
    if report.get("failures"):
        return "unmeasured"
    missing = not_compared(report)
    return "incomplete: " + ", ".join(missing) if missing else "false"


def render(report, full=True):
    """The report; full=False leaves out the per-program list, for the PR
    comment (the job summary has it)."""
    lines = []
    sig = summary(report)
    head_line = (f"Head `{report['head_label']}` against its merge base, "
                 f"`{report['base_label']}`.")
    missing = not_compared(report)
    advisory = "Advisory only: this check never blocks a merge."
    failed = report.get("failures", [])
    unmeasured = bool(failed) or nothing_compared(report)
    if not unmeasured:
        lines.extend([head_line, ""])
    if unmeasured:
        # The first line, which perf_comment.js puts above its heading.
        keys = [k for f in failed for t in f["targets"] for k in TARGETS[t]]
        which = ("" if nothing_compared(report)
                 else " for " + ", ".join(NAME[k] for k in NAME if k in keys))
        rest = "" if nothing_compared(report) else " in the rest"
        why = [f["message"] for f in failed]
        lines.append(f"**⚠️ Nothing was measured{which}.** "
                     + "".join(f"{m[0].upper()}{m[1:]}. " for m in why)
                     + (f"Significant change{rest}: {'; '.join(sig)}. "
                        if sig else "") + advisory)
        lines.extend(["", head_line])
        for log in (log for f in failed for log in f["logs"]):
            # Build output is the pull request's: keep it inside its fence, and
            # free of the comment's markers.
            tail = log["tail"].replace("<!--", "<! --").replace("```", "` ` `")
            lines.extend(["", f"<details><summary>End of {log['name']}</summary>",
                          "", "```", tail, "```", "", "</details>"])
    elif sig:
        lines.append("**⚠️ Significant change: " + "; ".join(sig) + ".** "
                     + (f"Not compared: {', '.join(missing)}. " if missing else "")
                     + advisory + " The deterministic budgets in "
                     "`test/evaluator/Test_PerfBudgets.re` are the gate.")
    elif missing:
        lines.append(f"**⚠️ Incomplete. Not compared: {', '.join(missing)}.** "
                     + ("No significant change in the rest. "
                        if len(missing) < len(NAME) else "") + advisory)
    else:
        lines.append("No significant change. " + advisory)
    lines.append("")
    harness = report["harness"]
    render_editor(report["editor"], lines, harness["editor"])
    render_work(report["work"], lines, full, harness["work"])
    render_incr(report["incr"], lines, full, harness["incr"])
    render_timings(report["time"], lines, harness["time"])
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
    ap.add_argument("--base-own-harness", action="append", default=[],
                    choices=list(TARGETS), metavar="TARGET",
                    help="the base has this harness among its own bench/ files "
                         "(repeatable)")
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
    editor = compare_editor(*editor_sides(
        base_work, head_work, lambda side: measure_editor(
            work_js[side], scratch, side, min(args.timeout, EDITOR_TIMEOUT_S))))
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
    counted = {r["name"] for r in editor.get("passes", [])}
    timings = compare_timings(sides["base"], sides["head"], args.rounds, args.reps,
                              counted=counted)

    report = {
        "base_label": args.base_label,
        "head_label": args.head_label,
        "harness": {key: {"key": key, "used": used, "own": bool(args.base_own_harness)}
                    for key, used in (("editor", args.base_work_harness),
                                      ("work", args.base_work_harness),
                                      ("incr", args.base_incr_harness),
                                      ("time", args.base_time_harness))},
        "editor": editor,
        "work": work,
        "incr": incr,
        "time": timings,
    }
    built = {side: [t for t in TARGETS if bundle(d, f"{t}.bc.js")]
             for side, d in dirs.items()}
    report["failures"] = failures(report, built, args.base_own_harness, args.out)
    report["verdict"] = verdict(report)
    with open(os.path.join(args.out, "report.json"), "w") as f:
        json.dump(report, f, indent=2)
    with open(os.path.join(args.out, "report.md"), "w") as f:
        f.write(render(report))
    with open(os.path.join(args.out, "comment.md"), "w") as f:
        f.write(render(report, full=False))
    with open(os.path.join(args.out, "significant"), "w") as f:
        f.write(report["verdict"] + "\n")
    print(render(report), flush=True)
    for failure in report["failures"]:
        print(f"::error::Not measured: {failure['message']}", flush=True)
        for log in failure["logs"]:
            print(f"--- end of {log['name']} ---\n{log['tail']}", flush=True)
    # The one finding that fails the run: not a measurement, but a wrong result.
    wrong = sorted(wrong_results(incr))
    for program in wrong:
        print(f"::error::Wrong result with the evaluator's cache after an edit: {program}",
              flush=True)
    if report["failures"] or wrong:
        sys.exit(1)


if __name__ == "__main__":
    main()
