#!/usr/bin/env python3
"""Compare two builds of Hazel's performance measurements and render the
report. What is measured, and what counts as significant:
docs/performance.md. Pass --time for the separate, calibrated local experiment.

Each side is a directory into which bench/perf-compare.sh copied the
perf_work.bc.js, perf_incr.bc.js and hazel_bench.bc.js it built; any may be
missing, which makes that measurement unavailable. Whether that, or anything
else, fails the run: `failures`.

Writes OUT/report.json, OUT/report.md (for the job summary), OUT/comment.md
(counts and findings for the PR comment) and
OUT/significant (see `verdict`), and then exits with 1 if there are failures. Standard library only; tested by
bench/test_perf_report.py.
"""

import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import statistics
import subprocess
import sys
import time

# See docs/performance.md for the calibration. Once hazel_bench.re aligns
# Id.mk's counter and block_runs isolates every benchmark in its own process,
# same-build runs and unrelated changes (unused functions in src/web or
# src/haz3lcore, a live module-init Id.mk shift, #2628, #2764) move 0 blocks
# across all 111 stages, so no floor beyond 1% is needed.
BLOCK_PCT = 1
COUNTER = os.path.join(os.path.dirname(os.path.abspath(__file__)), "scaling", "count_work.js")
WORK_PCT = 1.0
WORK_MIN_STEPS = 20
# Per harness invocation. A full work-count run takes seconds, an
# incremental round one to two minutes and a timing round well under one, so
# this is only hit by a hang; three of them (work, incremental and timings)
# still leave the job inside its 60-minute limit.
RUN_TIMEOUT_S = 10 * 60
# Limit each family separately.
BLOCK_TIMEOUT_S = 2 * 60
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
    (None, failure) on a crash, timeout or missing or invalid output."""
    # A successful exit without a write must not reuse a previous run's counts.
    try:
        Path(out_path).unlink(missing_ok=True)
    except OSError as error:
        return None, {"kind": "invalid", "last_line": str(error)}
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
    try:
        with open(out_path) as f:
            return json.load(f), None
    except (OSError, ValueError) as error:
        return None, {"kind": "invalid", "last_line": str(error)}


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
    return {"status": "ok", "programs": {p["program"]: p for p in data["programs"]}}


def block_runs(js, scratch, side, timeout, eval_bench, families):
    def measure(family):
        out = os.path.join(scratch, f"blocks-{side}-{family.replace('/', '-')}.json")
        cmd = NODE + ["--expose-gc", "-r", COUNTER, js, "--filter", family, "--out", out]
        if family == "eval-bench":
            cmd += ["--eval-bench", eval_bench]
        return family, *run_json(cmd, out, timeout)

    # Read the program names from a small benchmark we already run. Older
    # PR heads have just the two let chains and no list in their output.
    # Run every benchmark in its own process so none inherits another's
    # bounded memo tables (e.g. CanonicalCompletion.for_editor) or ids.
    if families is None:
        family, data, failure = measure("rich/cold")
        yield family, data, failure
        programs = data.get("editor_programs", ["let100", "let500"])
        # Each worker needs its own filter and output file.
        reserved = {"rich", "eval-bench", "type-name", "paste", "paste-list", "paste-tuple"}
        if (not isinstance(programs, list) or not programs
                or not all(isinstance(p, str) and p and "/" not in p and "\0" not in p
                           for p in programs)
                or len(set(programs) - reserved) != len(programs)):
            yield family, None, {"kind": "invalid", "last_line": "invalid editor program list"}
            return
        families = (
            "rich/tydi",
            *(f"{p}/{kind}" for p in programs for kind in ("cold", "move", "edit")),
            "type-name/alone", "type-name/int", "type-name/bool",
            "paste/list64", "paste/list256", "paste/tuple64", "paste/tuple256",
        )
    if eval_bench:
        families = ("eval-bench", *families)
    # Like scaling/run.js, overlap independent counters only.
    with ThreadPoolExecutor(max_workers=3) as pool:
        yield from pool.map(measure, families)


def measure_blocks(js, scratch, side, timeout, eval_bench=None, families=None):
    """A fresh memo table and pinned ids for every benchmark, as in scaling/run.js."""
    blocks, heap, skipped = {}, {}, {}
    measured = []
    for family, data, failure in block_runs(js, scratch, side, timeout, eval_bench, families):
        if failure:
            return {"status": "failed", "failure": failure}
        measured.append(family)
        if "blocks" not in data and side == "base":
            return {"status": "unsupported"}
        counts, errors = data.get("blocks"), data.get("skipped", {})
        if (not isinstance(counts, dict) or not isinstance(errors, dict)
                or not all(
                    type(n) in (int, float) and 0 < n < 2**53 and n == int(n)
                    for n in counts.values())):
            return {"status": "failed", "failure": {
                "kind": "invalid", "last_line": f"{family}: missing or invalid block counts"}}
        # Either harness may predate the family. Keep the other measurements.
        if not counts and not errors:
            continue
        skipped.update(errors)
        blocks.update({name: int(n) for name, n in counts.items()})
        heap.update(data.get("heap", {}))
    if not blocks:
        who = (", ".join(measured) if 1 <= len(measured) <= 3
               else f"{len(measured)} benchmarks")
        reason = f"{who}: missing or invalid block counts"
        if skipped:
            name = next(iter(skipped))
            reason += f" ({name}: {skipped[name]})"
        return {"status": "failed", "failure": {"kind": "invalid", "last_line": reason}}
    return {"status": "ok", "blocks": blocks, "heap": heap, "skipped": skipped}


# Round-validation failure statuses returned by incr_round_status.
INCR_ROUND_FAILURES = {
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
    head's programs, so a base that evaluated another program than the head
    did — more static errors than the head (syntax the PR adds, say), or a
    result that is not a value where the head's is one — is nothing to
    compare with, unless the head itself crashed or mismatched. The other
    direction stays compared, so a head that introduces errors or stops
    giving a value is not hidden."""
    if head_broken(h):
        return b
    if b.get("static_errors", 0) > h.get("static_errors", float("inf")):
        return {**b, "status": "static-errors", "steps": None}
    if b.get("is_value") is False and h.get("is_value") is True:
        return {**b, "status": "no-value", "steps": None}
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


def compare_blocks(base, head):
    if base["status"] != "ok" or head["status"] != "ok":
        return not_made(base, head)
    # A benchmark can have several stages. Report its exception only once,
    # even when it failed during setup and the entire family was skipped.
    b_errors, h_errors = base.get("skipped", {}), head.get("skipped", {})
    lost = set()
    rows = []
    for name, b in sorted(base["blocks"].items()):
        key = skip_key(h_errors, name)
        if key is not None:
            lost.add(key)
            continue
        h = head["blocks"].get(name)
        rows.append({
            "name": name, "base": b, "head": h,
            "pct": 100 * (h - b) / b if h is not None else None,
            "significant": h is None or 100 * abs(h - b) >= BLOCK_PCT * b,
        })
    skipped = [{"name": key, "base": b_errors.get(key), "head": h_errors.get(key),
                "significant": key in lost} for key in sorted(b_errors.keys() | h_errors.keys())]
    b, h = base.get("heap", {}), head.get("heap", {})
    heap = [{"name": name, "base": int(b[name]), "head": int(h[name])}
            for name in sorted(b.keys() & h.keys())]
    return {"available": bool(base["blocks"]), "passes": rows, "heap": heap,
            "skipped": skipped, "significant": bool(lost) or any(r["significant"] for r in rows)}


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
        valid = p.get("scratch_ms") and len(p["scratch_ms"]) == len(p.get("incr_ms", []))
        for k in INCR_TIMES:
            kept.setdefault(k, []).extend(p[k] if valid else [])
        kept["round_ratios"].append(time_ratio(p) if valid else None)
    side["rounds"] += 1


def time_ratio(p):
    """Incremental over from-scratch time, medians of the samples."""
    s = statistics.median(p["scratch_ms"])
    return statistics.median(p["incr_ms"]) / s if s > 0 else None


def incr_stats(p):
    """One side's numbers for one measured program."""
    scratch, incr = (statistics.median(p[k]) if p[k] else None for k in INCR_TIMES)
    ratio = incr / scratch if scratch and scratch > 0 else None
    return {
        "literal": p["literal"],
        "scratch_steps": p["scratch_steps"], "incr_steps": p["incr_steps"],
        "reused_nodes": p["reused_nodes"], "statics": p["statics"],
        "scratch_ms": scratch, "incr_ms": incr,
        "samples": len(p["incr_ms"]),
        "ratio": ratio,
        "step_ratio": (p["incr_steps"] / p["scratch_steps"]
                       if p["scratch_steps"] else None),
    }


def incr_aggregate(rows, side):
    """A side's aggregates over the programs measured on both sides."""
    stats = [r[side] for r in rows if r[side] is not None]

    def med(key):
        xs = [s[key] for s in stats if s[key] is not None]
        return statistics.median(xs) if xs else None

    scratch = sum(s["scratch_ms"] for s in stats if s["samples"])
    return {
        "programs": len(stats),
        "ratio": med("ratio"),
        "step_ratio": med("step_ratio"),
        "total_ratio": (sum(s["incr_ms"] for s in stats if s["samples"]) / scratch
                        if scratch and scratch > 0 else None),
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
        else:
            row["counts_changed"] = True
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
    # The headline uses the same program population in every round.
    for side in ("base", "head"):
        agg[side]["round_ratio"] = (statistics.median(ranges[side])
                                    if ranges[side] else None)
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
        # A wrong result on the head counts even if the base has it too.
        "significant": (bool(stale["head"])
                        or any(r["significant"] for r in rows)),
    }


# --- Timings ---


def measure_timings(js_by_side, rounds, reps, eval_bench, scratch, timeout, *, manual=False):
    """Alternating rounds. Stops at the first round that fails: a harness
    that crashed or hung once will again, and each hang costs a timeout."""
    sides = {s: {"status": "ok", "samples": {}, "skipped": {}, "rounds": 0}
             for s in ("base", "head")}
    for r in range(rounds):
        order = ["base", "head"] if r % 2 == 0 else ["head", "base"]
        for side in order:
            if manual:
                quiet_machine()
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
    if base["status"] != "ok" or head["status"] != "ok":
        return {"available": False, "base": base, "head": head, "significant": False}
    rows = []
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
            }
            if key is not None:
                grouped[(missing, key)] = row
            rows.append(row)
            continue
        mb, mh = statistics.median(b), statistics.median(h)
        (b_lo, b_hi), (h_lo, h_hi) = (min(b), max(b)), (min(h), max(h))
        pct = 100.0 * (mh - mb) / mb if mb else 0.0
        disjoint = b_hi < h_lo or h_hi < b_lo
        b_skips, h_skips = skipped_rounds(base, name), skipped_rounds(head, name)
        rows.append({
            "benchmark": name,
            "base_median": mb, "head_median": mh,
            "base_range": [b_lo, b_hi], "head_range": [h_lo, h_hi],
            "base_rounds": b, "head_rounds": h,
            "pct": pct,
            "ranges_disjoint": disjoint,
            "base_skipped_rounds": b_skips,
            "head_skipped_rounds": h_skips,
        })
    # Skipped on both sides: no row above, but still worth a line.
    seen = set(base["samples"]) | set(head["samples"])
    neither = sorted(k for k in set(base["skipped"]) | set(head["skipped"])
                     if not any(n == k or n.startswith(k + "/") for n in seen))
    return {
        "available": any("missing" not in r for r in rows),
        "rounds": rounds,
        "reps": reps,
        "benchmarks": rows,
        "skipped_both": [{"benchmark": k,
                          "base": base["skipped"].get(k, {}).get("reason"),
                          "head": head["skipped"].get(k, {}).get("reason")}
                         for k in neither],
        "significant": False,
    }


# Only the local --time experiment uses a timing to draw a conclusion.
MAX_LOAD = 2.0
# How long to wait for the load of the builds just before to go.
SETTLE_S = 5 * 60


def quiet_machine():
    load = os.getloadavg()[0]
    if load > MAX_LOAD:
        raise SystemExit(f"Use a quiet machine. One-minute load {load:.2f} exceeds {MAX_LOAD:g}.")


def settle():
    """perf-compare.sh has just built both sides, which alone puts the load
    over the limit. Later samples refuse at once: that load is not ours."""
    deadline = time.monotonic() + SETTLE_S
    while os.getloadavg()[0] > MAX_LOAD and time.monotonic() < deadline:
        time.sleep(5)


def manual_difference(control, trial):
    """Require a complete pair of experiments and a change larger than
    twice the entire same-build range, even if its two medians coincide."""
    if not trial["ranges_disjoint"]:
        return False
    samples = control["base_rounds"] + control["head_rounds"]
    if min(samples + trial["base_rounds"] + trial["head_rounds"]) <= 0:
        return False
    noise = 100 * (max(samples) - min(samples)) / statistics.median(samples)
    return abs(trial["pct"]) > max(5, 2 * noise, 2 * abs(control["pct"]))


def timing_experiment(args, scratch, label, base, other):
    print(label, flush=True)
    path = os.path.join(scratch, label)
    os.makedirs(path, exist_ok=True)
    sides = measure_timings({"base": base, "head": other}, args.rounds,
                            args.reps, args.eval_bench, path, args.timeout, manual=True)
    quiet_machine()
    if any(s["status"] != "ok" or s["skipped"] for s in sides.values()):
        raise SystemExit("Timing failed or skipped a benchmark. No comparison.")
    rows = compare_timings(**sides, rounds=args.rounds, reps=args.reps)["benchmarks"]
    if not rows or any("missing" in r or len(r["base_rounds"]) != args.rounds
                       or len(r["head_rounds"]) != args.rounds for r in rows):
        raise SystemExit("Missing benchmark in timing experiment.")
    return {r["benchmark"]: r for r in rows}


def manual_timing(args, js, scratch):
    if not all(js.values()) or args.base_time_harness != "head":
        raise SystemExit("Timing needs the same harness built on both revisions.")
    print(f"Use a quiet machine. Maximum one-minute load is {MAX_LOAD:g}.", flush=True)
    settle()

    control = timing_experiment(args, scratch, "base-base", js["base"], js["base"])
    trial = timing_experiment(args, scratch, "base-head", js["base"], js["head"])
    if control.keys() != trial.keys():
        raise SystemExit("Incomplete timing experiment.")
    for name, row in trial.items():
        same = control[name]
        answer = fmt_pct(row["pct"]) if manual_difference(same, row) else "no difference seen"
        samples = same["base_rounds"] + same["head_rounds"]
        print(f"{name}  base/base {fmt_pct(same['pct'])} "
              f"({fmt_ms(min(samples))}–{fmt_ms(max(samples))} ms)  "
              f"{fmt_ms(row['base_median'])} → {fmt_ms(row['head_median'])} ms  {answer}")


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
    return "–" if x is None else f"{x:.1f}" if x >= 10 else f"{x:.2f}"


def failure_kind(f):
    if f["kind"] not in ("timeout", "crash", "invalid"):
        raise ValueError(f"unknown harness failure kind {f['kind']!r}")
    return f["kind"]


def fmt_failure(f):
    if failure_kind(f) == "invalid":
        return "returned invalid output"
    if failure_kind(f) == "timeout":
        return f"timed out after {f['timeout'] / 60:g} min"
    return f"crashed (exit code {f['exit']})"


def fmt_last_line(f):
    """The harness's last line on stderr: the program or benchmark it had
    started on."""
    if not f.get("last_line"):
        return ""
    return f" The last line it wrote: “{md(f['last_line'])}”."


HARNESS_FILE = {"blocks": "bench/hazel_bench.re", "work": "bench/perf_work.re",
                "incr": "bench/perf_incr.re", "time": "bench/hazel_bench.re"}


# The comparisons, in the report's order, as the opening line names them.
NAME = {"blocks": "stage work", "work": "evaluator work",
        "incr": "incremental re-evaluation"}
NOUN = {"blocks": "block counter", "work": "work counter",
        "incr": "incremental harness"}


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
        why = "the base's harness has no block counters"
    else:
        raise ValueError(f"no reason for {base['status']!r} and {head['status']!r}")
    return f"**⚠️ Not compared:** {why}.{last_line}"


def harness_note(harness):
    if harness["used"] != "base":
        return None
    return (f"The base was measured with its own `{HARNESS_FILE[harness['key']]}`: "
            f"the head's does not build against it (an API it calls changed). "
            f"Where the two harnesses differ, their numbers may not be comparable.")


def better(row):
    """Only a significant reduction in measured work is an improvement."""
    return row["significant"] and (row.get("steps_pct", row.get("pct")) or 0) < 0


class Tables:
    """Keep each table's units and columns when moving findings to the top."""

    def __init__(self):
        self.worse, self.better, self.details = [], [], []

    def add(self, header, rows, cells):
        worse, improved, rest = [], [], []
        for row in rows:
            if not row["significant"]:
                rest.append(f"| {cells(row)} |  |")
            elif better(row):
                improved.append(f"| {cells(row)} |  |")
            else:
                worse.append(f"| {cells(row)} | ⚠️ |")
        for lines, body in ((self.worse, worse), (self.better, improved), (self.details, rest)):
            if body:
                lines.extend([*header, *body, ""])

    def not_compared(self, m, harness):
        """Why m was not compared: above everything else if the head broke it."""
        if "base" in m and head_failed_where_base_ran(m["base"], m["head"]):
            self.worse.extend([unavailable(m, harness), ""])
            self.details.extend(["The failure is at the top.", ""])
        else:
            self.details.extend([unavailable(m, harness), ""])

    def render(self):
        lines = self.worse.copy()
        if self.better:
            lines.extend(["<details><summary>Better</summary>", "", *self.better, "</details>", ""])
        return lines + self.details


def render_blocks(blocks, tables, full, harness):
    lines = tables.details
    lines.extend(["### Stage work (V8 block counts)", ""])
    if blocks.get("skipped"):
        tables.add(["| Skipped benchmark | Base error | Head error | |", "|:--|:--|:--|:-:|"],
                   blocks["skipped"], lambda r:
                   f"{code(r['name'])} | {md(r['base'] or '—')} | {md(r['head'] or '—')}")
    if not blocks["available"]:
        tables.not_compared(blocks, harness)
        return  # the base has no pass to show
    note = harness_note(harness)
    if note:
        lines.extend([note, ""])
    rows = [r for r in blocks["passes"] if full or r["base"] != r["head"]]
    if not rows:
        if blocks["passes"]:
            lines.extend(["No stage counts changed.", ""])
        return
    lines.extend([f"A change of at least {BLOCK_PCT}% before rounding in either direction is significant.", ""])

    def cells(r):
        head = fmt_int(r["head"]) if r["head"] is not None else "absent"
        return f"{code(r['name'])} | {fmt_int(r['base'])} | {head} | {fmt_pct(r['pct'])}"

    tables.add(["| Stage (V8 blocks) | Base | Head | Δ% | |", "|:--|--:|--:|--:|:-:|"],
               rows, cells)
    if full and blocks["heap"]:
        lines.extend(["### Live JS heap after full collection (bytes)", "",
                      "Process totals for information only.", "",
                      "| Stage | Base | Head | Δ% |", "|:--|--:|--:|--:|"])
        for row in blocks["heap"]:
            b, h = row["base"], row["head"]
            lines.append(f"| {code(row['name'])} | {fmt_int(b)} | {fmt_int(h)} | {fmt_rel(b, h)} |")
        lines.append("")


def render_work(work, tables, full, harness):
    lines = tables.details
    lines.append("### Evaluator work (steps)")
    lines.append("")
    if not work["available"]:
        tables.not_compared(work, harness)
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
        def cells(r):
            delta = "–" if r["delta"] is None else f"{r['delta']:+,}"
            return (f"{code(r['program'])} | {cell(r, 'base')} | {cell(r, 'head')} | "
                    f"{delta} | {fmt_pct(r['pct'])}")

        tables.add(["| Program (cold steps) | Base | Head | Δ | Δ% | |",
                    "|:--|--:|--:|--:|--:|:-:|"],
                   sorted(changed, key=lambda r: -abs(r["pct"] or 0)), cells)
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
        verb = "gives" if len(head) == 1 else "give"
        lines.append(f"**❌ Wrong results on the head: after an edit, {n_programs(len(head))} "
                     f"{verb} another result with the cache than from scratch.** "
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


def render_incr(incr, tables, full, harness):
    lines = tables.details
    lines.append("### Incremental re-evaluation")
    lines.append("")
    if "stale" in incr:
        render_stale(incr["stale"], tables.worse if wrong_results(incr) else lines)
    if not incr["available"]:
        tables.not_compared(incr, harness)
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
        f"keeping ids. The incremental run has the unedited program's cache. "
        f"The comparison covers {n_programs(h['programs'])} measured on both sides "
        f"(`hazel-programs/`, tutorial solutions, `bench/eval-bench.hz`). "
        f"A change of at least {WORK_PCT:g}% and {WORK_MIN_STEPS} incremental steps "
        f"is significant.")
    lines.append("")
    if full:
        lines.extend(["Times are for information only. Ratios below 1× favor reuse.", "",
                      "| Incremental / scratch | Base | Head | Δ |", "|:--|--:|--:|--:|"])
        for label, key in [("Median time", "round_ratio"), ("Total time", "total_ratio"),
                           ("Median steps", "step_ratio")]:
            lines.append(f"| {label} ratio | {fmt_ratio(b[key])} | {fmt_ratio(h[key])} | "
                         f"{fmt_rel(b[key], h[key])} |")
        lines.append("")

    def program_cells(r, side):
        st = r[side]
        if st is None:
            return [md(r[side + "_status"])] * 2
        return [f"{fmt_ms(st['incr_ms'])} / {fmt_ms(st['scratch_ms'])}", fmt_ratio(st["ratio"])]

    changed = [r for r in rows if r["counts_changed"]]
    if changed:
        def counts(r):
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
            return f"{code(r['program'])} | {cells[0]} | {cells[1]} | {d}"

        tables.add(["| Program (incremental steps, reused nodes) | Base | Head | Δ steps | Δ% | Δ reused | |",
                    "|:--|--:|--:|--:|--:|--:|:-:|"],
                   sorted(changed, key=lambda r: -abs(r.get("steps_pct") or 0)), counts)
    else:
        lines.append("No program's step or reuse counts changed.")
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
                 "reused.")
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
        lines.append("Timings unavailable. See the harness log for details.")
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
        "their range (min–max). Times are for information only.")
    lines.extend(["", "| Benchmark | Base | Head | Δ% |", "|:--|--:|--:|--:|"])
    for r in timings["benchmarks"]:
        if "missing" in r:
            gone = ("skipped: " if r["skipped"] else "") + md(r["reason"])
            ran = (fmt_ms(r["value"]) if r["value"] is not None
                   else f"ran ({r['results']} results)")
            b = gone if r["missing"] == "base" else ran
            h = gone if r["missing"] == "head" else ran
            name = r["benchmark"] + ("/…" if r["results"] > 1 else "")
            lines.append(f"| {code(name)} | {b} | {h} | – |")
            continue
        b = f"{fmt_ms(r['base_median'])} ({fmt_ms(r['base_range'][0])}–{fmt_ms(r['base_range'][1])})"
        h = f"{fmt_ms(r['head_median'])} ({fmt_ms(r['head_range'][0])}–{fmt_ms(r['head_range'][1])})"
        b += skipped_note(r["base_skipped_rounds"], timings["rounds"])
        h += skipped_note(r["head_skipped_rounds"], timings["rounds"])
        lines.append(f"| {code(r['benchmark'])} | {b} | {h} | {fmt_pct(r['pct'])} |")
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
    """Count each significant stage, program or failed harness once."""
    sig = []
    worse = improved = 0
    for key in NAME:
        m = report[key]
        if not m["significant"]:
            continue
        wrong = wrong_results(m)
        worse += len(wrong)
        if not m["available"]:
            if wrong:
                sig.append(f"{NAME[key]} (❌ wrong results in {n_programs(len(wrong))})")
            if head_failed_where_base_ran(m["base"], m["head"]):
                worse += 1
                how = {"timeout": "timed out", "crash": "crashed", "invalid": "returned invalid output"}[
                    failure_kind(m["head"]["failure"])]
                sig.append(f"the head's {NOUN[key]} {how} where the base's ran")
            continue
        rows = m["passes"] + m["skipped"] if key == "blocks" else m["programs"]
        # A wrong result also leaves its program without a measurement.
        changed = [r for r in rows if r["significant"] and r.get("program") not in wrong]
        n = sum(map(better, changed))
        improved += n
        worse += len(changed) - n
        if key == "blocks":
            sig.append(NAME[key])
        else:
            parts = ([f"❌ wrong results in {n_programs(len(wrong))}"] if wrong else []) + (
                [n_programs(len(changed), "other " if wrong else "")] if changed else [])
            sig.append(f"{NAME[key]} ({', '.join(parts)})")
    if not sig:
        return ""
    counts = f"⚠️ Worse: {worse}, better: {improved}" if worse else f"Better: {improved}"
    return counts + " — " + ", ".join(sig)


def not_compared(report):
    """The names of the comparisons that were not made. A head that failed
    where the base ran is in `summary` instead."""
    return [NAME[key] for key, m in ((key, report[key]) for key in NAME)
            if not m["available"] and not (
                "base" in m and head_failed_where_base_ran(m["base"], m["head"]))]


# The harnesses, and the comparisons each one's bundle is needed for.
TARGETS = {"perf_work": ("work",), "perf_incr": ("incr",),
           "hazel_bench": ("blocks",)}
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
        why = [f["message"] for f in failed]
        lines.append(f"**⚠️ Nothing was measured{which}.** "
                     + "".join(f"{m[0].upper()}{m[1:]}. " for m in why)
                     + (f"Significant change. {sig}. " if sig else "") + advisory)
        lines.extend(["", head_line])
        for log in (log for f in failed for log in f["logs"]):
            # Build output is the pull request's: keep it inside its fence, and
            # free of the comment's markers.
            tail = log["tail"].replace("<!--", "<! --").replace("```", "` ` `")
            lines.extend(["", f"<details><summary>End of {log['name']}</summary>",
                          "", "```", tail, "```", "", "</details>"])
    elif sig:
        lines.append(f"**{sig}.** "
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
    tables = Tables()
    render_blocks(report["blocks"], tables, full, harness["blocks"])
    render_work(report["work"], tables, full, harness["work"])
    render_incr(report["incr"], tables, full, harness["incr"])
    lines.extend(tables.render())
    if full:
        render_timings(report["time"], lines, harness["time"])
    lines.append("What this measures and how to run it locally: "
                 "[docs/performance.md](https://github.com/hazelgrove/hazel/blob/dev/docs/performance.md).")
    return "\n".join(lines) + "\n"


def positive_int(text):
    n = int(text)
    if n <= 0:
        raise argparse.ArgumentTypeError("must be a positive integer")
    return n


def parse_options(ap):
    ap.add_argument("--time", action="store_true",
                    help="time on a quiet machine, first comparing the base with itself")
    ap.add_argument("--rounds", type=positive_int)
    ap.add_argument("--reps", type=positive_int, default=1)
    ap.add_argument("--incr-rounds", type=positive_int, default=INCR_ROUNDS)
    ap.add_argument("--incr-reps", type=positive_int, default=INCR_REPS)
    ap.add_argument("--timeout", type=float, default=RUN_TIMEOUT_S,
                    help="seconds per harness run before it counts as hung")
    args = ap.parse_args()
    if args.rounds is None:
        args.rounds = 5 if args.time else 1
    if args.time and args.rounds < 5:
        ap.error("Use at least five rounds for --time.")
    return args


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
    ap.add_argument("--base-label", default="base")
    ap.add_argument("--head-label", default="head")
    ap.add_argument("--out", required=True)
    args = parse_options(ap)

    os.makedirs(args.out, exist_ok=True)
    scratch = os.path.join(args.out, "raw")
    os.makedirs(scratch, exist_ok=True)
    dirs = {"base": args.base_bundles, "head": args.head_bundles}

    time_js = {s: bundle(d, "hazel_bench.bc.js") for s, d in dirs.items()}
    if args.time:
        return manual_timing(args, time_js, scratch)

    work_js = {s: bundle(d, "perf_work.bc.js") for s, d in dirs.items()}
    base_work, head_work = work_sides(
        work_js, lambda side: measure_work(work_js[side], args.programs, scratch,
                                           side, args.timeout))
    work = compare_work(base_work, head_work)

    incr_js = {s: bundle(d, "perf_incr.bc.js") for s, d in dirs.items()}
    incr = compare_incr(*incr_sides(incr_js, args.incr_rounds, args.incr_reps,
                                    args.programs, scratch, args.timeout))

    blocks = compare_blocks(*work_sides(time_js, lambda side: measure_blocks(
        time_js[side], scratch, side, min(args.timeout, BLOCK_TIMEOUT_S), args.eval_bench)))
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
        "harness": {key: {"key": key, "used": used, "own": bool(args.base_own_harness)}
                    for key, used in (("blocks", args.base_time_harness),
                                      ("work", args.base_work_harness),
                                      ("incr", args.base_incr_harness),
                                      ("time", args.base_time_harness))},
        "blocks": blocks,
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
