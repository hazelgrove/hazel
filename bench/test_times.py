#!/usr/bin/env python3
"""What the quick tests cost: the processor time of building the test program
and of running it. What for, and what a person does about it:
docs/performance.md, "Test times".

  measure   after `make ci-test-quick`: write the numbers to a JSON file
  limits    fail if one test or one module is over its limit
  compare   set the numbers beside dev's stored ones (needs gh and GH_TOKEN)

The times are those of the actions themselves: dune's trace of its last build
(_build/trace.csexp, which it always writes) has each process's, and haz3ltest
writes each test's. Standard library only; tested by bench/test_test_times.py.
"""

import argparse
import glob
import hashlib
import json
import os
import platform
import subprocess
import sys
import tempfile

VERSION = 1
# Processor seconds. Far above what noise can reach from what is usual.
TEST_LIMIT_S = 10
MODULE_LIMIT_S = 30
# What is over a limit for now: name -> (seconds, reason). It may grow to
# KNOWN_SLACK times its seconds. The scaling check's list is `known` in
# bench/scaling/scaling.re.
KNOWN_TESTS = {}
KNOWN_MODULES = {}
KNOWN_SLACK = 1.5
# The seconds held to the limits are those of the faster of GitHub's machines,
# which runs this many instructions of the tests in one. Where they cannot be
# counted, UNCOUNTED_SLACK times as long is allowed, as the machine may be what is
# slow.
REFERENCE_RATE = 8e9
UNCOUNTED_SLACK = 2
# An entry is stale once what it names is gone or below this share of the limit.
# Low, as a new test moves others between the processes, and what ran before a
# test in its process can double or halve its time.
STALE_SHARE = 0.3

# A difference is told when it is over this and over twice the spread.
TOLD_PCT = 5.0
BUILD, RUN = "Building the test program", "Running the quick tests"
SCRIPTS = "Tests of scripts"
# How much two runs of one commit differed at most, of ten on 2026-12-24. The
# build's is for when every module of ours has changed: what has not changed
# adds no noise, so it is scaled by the share that has.
SPREAD_PCT = {BUILD: 5.1, RUN: 2.4}
# The same for the tests' run where perf cannot count instructions.
UNCOUNTED_SPREAD_PCT = 81.0
# Unchanged steps that take less than this do not tell how fast a machine is.
CALIBRATION_S = 5
# A test or module is listed as slower when it is by both of these: single tests
# vary more than the total does, so one or so is still listed by chance.
SLOWER_MIN_S, SLOWER_PCT = 1.0, 50.0
# What a quick test should take at most (test/README.md). Blocks nothing: the
# check names the tests that are new, or slower by SLOWER_PCT, and over it by as
# much again, as a single test's time varies by chance; and at most so many. mm,
# the team's dashboard, reads them from its JSON.
SLOW_TEST_S, SLOW_TESTS_NAMED = 0.5, 30
# How many dev commits to go back for stored numbers, and how many of the
# latest to show.
LOOK_BACK, SHOWN_RUNS = 30, 5


# --- Measuring ---


def digest(path):
    with open(path, "rb") as f:
        return hashlib.md5(f.read()).hexdigest()[:16]


def machine():
    """The kind of machine: times are compared only within one."""
    where = os.environ.get("RUNNER_ENVIRONMENT", "local")
    return f"{where}-{platform.system()}-{platform.machine()}-{os.cpu_count()}cpu"


def processes(events):
    """(targets, arguments, processor seconds, exit code) of each process dune
    ran."""
    for line in events:
        if '"finish"' not in line:
            continue
        event = json.loads(line)
        if (event["cat"], event["name"]) != ("process", "finish"):
            continue
        args = event["args"]
        usage = args.get("rusage", {})
        nanoseconds = usage.get("user_cpu_time", 0) + usage.get("system_cpu_time", 0)
        yield args.get("target_files", []), args["process_args"], nanoseconds / 1e9, args.get("exit")


def read_trace(events, root):
    """({step: seconds}, seconds of the main test process or None, whether both
    test processes ran and passed, seconds of the other tests (scripts)).
    The last field is the separate small-stack test process's seconds or None.
    A step is a build action, named by its main output below `root`."""
    steps, run, small, passed, scripts = {}, None, None, True, 0
    for targets, args, seconds, code in processes(events):
        # dune gives them relative to the workspace, unless --build-dir is not.
        paths = [os.path.abspath(t) for t in targets]
        inside = [t[len(root) + 1:] for t in paths if t.startswith(root + "/")]
        # First, as its report may be a target too.
        if args[-1:] == ["-q"] and any(a.endswith("run_node.sh") for a in args):
            # bash's own time has that of the processes it waited for.
            run = seconds
            passed &= code == 0
        elif "test/junit_tests_small_quick.xml" in inside:
            small = seconds
            passed &= code == 0
        elif inside:
            main = next((t for t in inside if t.endswith(".cmo")), inside[0])
            steps[main] = steps.get(main, 0) + seconds
        elif not {"-modules", "-config", "--version", "--build-config"} & set(args):
            scripts += seconds
    # A cached process contributes no time here. Only compare complete runs.
    return steps, run, passed and run is not None and small is not None, scripts, small


def cached_seconds(entry, own_rate):
    """Processor seconds of a cached step at `own_rate`, from its history entry
    `[seconds, rate]` (or a plain number in an older history file)."""
    seconds, saved_rate = entry if isinstance(entry, list) else (entry, None)
    if seconds is None:
        return None
    if saved_rate and own_rate:
        return seconds * saved_rate / own_rate
    if saved_rate:
        return seconds * saved_rate / REFERENCE_RATE
    return None if own_rate else seconds


def with_cached(steps, root, history, own_rate=None):
    """{step: [digest, seconds]}, with the steps that came from dune's cache:
    their seconds are from the run on this machine that did them, scaled to
    `own_rate`, or None."""
    done = {name: [digest(os.path.join(root, name)), seconds]
            for name, seconds in steps.items()
            if os.path.isfile(os.path.join(root, name))}
    for folder, _, files in os.walk(root):
        for file in files:
            name = os.path.relpath(os.path.join(folder, file), root)
            if name not in done and file.endswith((".cmo", ".cmi", ".pp.ml", ".js")):
                key = digest(os.path.join(root, name))
                done[name] = [key, cached_seconds(history.get(f"{name} {key}"), own_rate)]
    return done


def read_tests(build_dir):
    """({test: seconds}, processes, their instructions or None) of the latest
    run."""
    # dune's build context holds the times of a run in one process, beside the
    # quick tests' report.
    written = (glob.glob(f"{build_dir}/haz3ltest-shards/*/*.times")
               + glob.glob(f"{build_dir}/default/test/junit_tests_quick.times"))
    latest = os.path.dirname(max(written, key=os.path.getmtime)) if written else ""
    files = [f for f in written if os.path.dirname(f) == latest]
    count = (1 if latest == f"{build_dir}/default/test"
             else len(glob.glob(f"{latest}/*.log")) if latest else 0)
    counted = [read_instructions(f"{os.path.dirname(f)}/{os.path.basename(f)[:-6]}.perf")
               for f in files]
    return read_cases(files), count, sum(counted) if counted and None not in counted else None


def read_cases(files):
    tests = {}
    for file in files:
        with open(file, encoding="utf-8") as f:
            for line in f:
                suite, name, seconds = line.rstrip("\n").split("\t")
                test = f"{suite} › {name}"
                tests[test] = round(tests.get(test, 0) + float(seconds), 4)
    return tests


def read_instructions(file):
    """From `perf stat -x,`: "1234,,instructions:u,..."."""
    if os.path.exists(file):
        with open(file) as f:
            for line in f:
                count, *rest = line.split(",")
                if len(rest) > 1 and rest[1].startswith("instructions") and count.isdigit():
                    return int(count)
    return None


def measure(args):
    history = {}
    if os.path.exists(args.history):
        with open(args.history) as f:
            history = json.load(f)
    trace = subprocess.run(["dune", "trace", "cat"], stdout=subprocess.PIPE,
                           text=True, check=True).stdout
    root = os.path.abspath(f"{args.build_dir}/default")
    ran, run_secs, passed, scripts, small = read_trace(trace.split("\n"), root)
    if run_secs is None:
        # What is on disk is of an earlier run.
        tests, shards, instructions = {}, 0, None
        if small is None:
            print("The quick tests did not run here (dune had their result, or the build "
                  "stopped before them): there are no times of the run.")
    else:
        tests, shards, instructions = read_tests(args.build_dir)
    run = {"secs": run_secs and round(run_secs, 1), "passed": passed,
           "instructions": instructions, "tests": tests}
    if small is not None:
        tests.update(read_cases(glob.glob(f"{root}/test/junit_tests_small_quick.times")))
        # Only run_node.sh counts instructions. Keep its denominator for calibration.
        run["counted_secs"] = run["secs"]
        run["secs"] = round((run_secs or 0) + small, 1)
    own_rate = rate(run)
    steps = with_cached(ran, root, history, own_rate)
    data = {"version": VERSION, "head": args.head, "kind": machine(), "shards": shards,
            "build": {"secs": round(sum(ran.values()), 1), "steps": {
                n: [d, s if s is None else round(s, 4)] for n, (d, s) in sorted(steps.items())}},
            "run": run,
            "scripts": {"secs": round(scripts, 1)}}
    with open(args.out, "w") as f:
        json.dump(data, f, ensure_ascii=False)
    if args.github_output:
        with open(os.environ["GITHUB_OUTPUT"], "a") as f:
            f.write(f"kind={data['kind']}\n")
    # Beside dune's cache, and as long-lived: the newest 50,000 steps.
    for n, (d, s) in data["build"]["steps"].items():
        if n in ran and (own_rate or f"{n} {d}" not in history):
            history[f"{n} {d}"] = [s, own_rate]
    os.makedirs(os.path.dirname(args.history), exist_ok=True)
    with tempfile.NamedTemporaryFile("w", dir=os.path.dirname(args.history), delete=False) as f:
        json.dump(dict(list(history.items())[-50_000:]), f)
    os.replace(f.name, args.history)


# --- The limits ---


def module_of(step):
    """test/.hazelTests.objs/byte/hazelTests__Test_Editing.cmo and
    test/Test_Editing.re.pp.ml are steps of Test_Editing."""
    file = os.path.basename(step)
    if file.endswith((".cma.js", ".bc.js", ".cma")):
        return file
    name = file.split(".")[0].split("__")[-1]
    return name[:1].upper() + name[1:]


def module_times(steps):
    modules = {}
    for step, (_, seconds) in steps.items():
        name = module_of(step)
        modules[name] = modules.get(name, 0) + (seconds or 0)
    return modules


def over(times, limit, known, slack):
    """What is over `slack` times its limit, and the entries of `known` nothing
    needs."""
    def allowed(name):
        return slack * (known[name][0] * KNOWN_SLACK if name in known else limit)
    return ({n: (s, allowed(n)) for n, s in times.items() if s > allowed(n)},
            [n for n in known if times.get(n, 0) < STALE_SHARE * limit])


def limits(args):
    with open(args.numbers) as f:
        data = json.load(f)
    own_rate = rate(data["run"])
    factor = own_rate / REFERENCE_RATE if own_rate else 1
    failed = False
    slack = 1 if own_rate else UNCOUNTED_SLACK
    for what, times, limit, known, todo in (
            ("test", data["run"]["tests"], TEST_LIMIT_S, KNOWN_TESTS,
             "Mark it `Slow (the nightly run has it) or lower its count."),
            ("module", module_times(data["build"]["steps"]), MODULE_LIMIT_S, KNOWN_MODULES,
             "Split a large list of tests into several values.")):
        slow, stale = over({n: s * factor for n, s in times.items()}, limit, known, slack)
        for name, (seconds, allowed) in slow.items():
            failed = True
            doing = "running" if what == "test" else "compiling"
            speed = " at the speed of GitHub's faster machines" if own_rate else ""
            keep = (f"raise the seconds of its entry in KNOWN_{what.upper()}S in bench/test_times.py" if name in known
                    else f"add it to KNOWN_{what.upper()}S in bench/test_times.py with the reason")
            print(f"::error title=One {what} is too slow::{name}: {doing} it takes "
                  f"{seconds:.1f} s of processor time{speed}, over the limit of {allowed:g} s. {todo} If it has to stay, "
                  f"{keep}.")
        for name in stale if times else []:
            print(f"::warning title=Stale exception::{name} no longer needs its entry in "
                  f"KNOWN_{what.upper()}S in bench/test_times.py: remove it.")
    if not failed:
        print("No test and no module is over its limit.")
    return int(failed)


# --- Comparing with dev ---


def part(label, base, head, base_secs, head_secs, spread):
    """One entry of the check run's JSON. `base` and `head` are the seconds of
    each test or module."""
    slower = [{"name": n, "baseSecs": round(base[n], 1), "headSecs": round(head[n], 1)}
              for n in base.keys() & head.keys()
              if head[n] - base[n] > SLOWER_MIN_S and head[n] > base[n] * (1 + SLOWER_PCT / 100)]
    slower.sort(key=lambda t: t["baseSecs"] - t["headSecs"])
    added = sum(head[n] for n in head.keys() - base.keys())
    dropped = sum(base[n] for n in base.keys() - head.keys())
    return {"label": label, "baseSecs": round(base_secs, 1), "headSecs": round(head_secs, 1),
            "repeats": 1, "spreadPct": round(spread, 1),
            "newTestsSecs": round(added - dropped, 1), "slower": slower[:20]}


def slow_tests(recent, head):
    """The quick tests clearly over SLOW_TEST_S that are new or got slower, slowest first.
    Times are at the speed of the latest dev run's machine; without one nothing is
    new. A test's time on dev is its slowest in the recent runs: V8 collects garbage
    during any test, which can take longer than the test."""
    if not recent:
        return []
    old, new = {}, on_machine_of(recent[0], head)["tests"]
    for run in recent:
        for n, s in on_machine_of(recent[0], run)["tests"].items():
            old[n] = max(s, old.get(n, 0))
    clearly = 1 + SLOWER_PCT / 100
    slow = [n for n, s in new.items() if s > SLOW_TEST_S * clearly
            and (n not in old or s > old[n] * clearly)]
    return [{"name": n, "secs": round(new[n], 2),
             **({"baseSecs": round(old[n], 2)} if n in old else {})}
            for n in sorted(slow, key=new.get, reverse=True)[:SLOW_TESTS_NAMED]]


def same_steps(base, head):
    """Both sides' steps without what is only noise or missing. A step with the
    same output did the same work, so it gets the base's seconds, and tells how
    much slower the head's machine was, by which the others are divided. One
    that nobody timed, as dune's cache had it, counts as unchanged."""
    base, head = dict(base), dict(head)
    both = [(base[n], head[n]) for n in base.keys() & head.keys()]
    same = [(b[1], h[1]) for b, h in both if b[0] == h[0] and b[1] and h[1]]
    before, after = (sum(side) for side in zip(*same)) if same else (0, 0)
    slowness = after / before if before > CALIBRATION_S else 1
    for name, (key, seconds) in head.items():
        old, old_seconds = base.get(name, (None, None))
        if seconds is None or (old == key and old_seconds is not None):
            head[name] = [key, old_seconds]
        else:
            head[name] = [key, seconds / slowness]
            if name in base and old_seconds is None:
                base[name] = [old, head[name][1]]
    return base, head


def rate(run):
    """Instructions per second: how fast the machine ran the tests. Instructions
    hardly vary, whatever the machine; seconds do by half."""
    seconds = run.get("counted_secs", run["secs"])
    return run["instructions"] / seconds if run["instructions"] and seconds else None


def on_machine_of(base, head):
    """The head's numbers as the base's machine would have had them: seconds of
    each module and test, and of the whole run and the scripts' tests."""
    old, new = base["run"], head["run"]
    factor = rate(new) / rate(old) if rate(old) and rate(new) else 1
    return {"modules": module_times(same_steps(base["build"]["steps"], head["build"]["steps"])[1]),
            "tests": {n: s * factor for n, s in new["tests"].items()},
            RUN: new["secs"] * factor, SCRIPTS: head["scripts"]["secs"] * factor}


def compare_numbers(base, head):
    steps = same_steps(base["build"]["steps"], head["build"]["steps"])
    before, here = module_times(steps[0]), on_machine_of(base, head)
    total = sum(before.values())
    changed = sum(s or 0 for n, (key, s) in steps[0].items() if steps[1].get(n, [key])[0] != key)
    counted = rate(base["run"]) and rate(head["run"])
    # Nothing to compare with if dune's cache had all of the base's steps and
    # nobody had timed them.
    build = [part(BUILD, before, here["modules"], total, sum(here["modules"].values()),
                  SPREAD_PCT[BUILD] * changed / total)] if round(total, 1) else []
    return [*build,
            part(RUN, base["run"]["tests"], here["tests"], base["run"]["secs"], here[RUN],
                 SPREAD_PCT[RUN] if counted else UNCOUNTED_SPREAD_PCT)]


def change_pct(p):
    return 100 * (p["headSecs"] - p["baseSecs"]) / p["baseSecs"]


def told(p):
    return abs(change_pct(p)) > max(TOLD_PCT, 2 * p["spreadPct"])


def sentence(parts):
    if not parts:
        return "Not compared: dev has no stored numbers for this kind of machine."
    changes = [f"{p['label'][0].lower()}{p['label'][1:]} takes {p['headSecs']:.1f} s of processor "
               f"time, {abs(change_pct(p)):.1f}% {'more' if change_pct(p) > 0 else 'less'} than "
               f"on dev ({p['baseSecs']:.1f} s), {p['newTestsSecs']:+.1f} s from what is new or gone"
               for p in parts if told(p)]
    text = "; ".join(changes) or "the test program builds and runs in about the time it takes on dev"
    return text[0].upper() + text[1:] + "."


def summary(head, base, parts, recent):
    """The job's summary: the parts, then the slowest tests and modules."""
    here = on_machine_of(base or head, head)
    lines = ["## Test times", "", sentence(parts), "",
             f"Seconds of processor time on `{head['kind']}`, {head['shards']} test processes"
             + (f", at the speed of the machine that ran dev's {base['head'][:10]}." if base else "."),
             "", "| | here | dev | change | new or gone | dev's last runs |",
             "|---|--:|--:|--:|--:|--:|"]
    runs = [on_machine_of(base, r) for r in recent]
    for label in (BUILD, RUN, SCRIPTS):
        p = next((p for p in parts if p["label"] == label), None)
        secs = [sum(r["modules"].values()) if label == BUILD else r[label] for r in runs]
        now = sum(here["modules"].values()) if label == BUILD else here[label]
        lines.append(f"| {label} | {now:.1f} | " + (
            f"{p['baseSecs']:.1f} | {change_pct(p):+.1f}% | {p['newTestsSecs']:+.1f} | " if p
            else f"{secs[0]:.1f} | | | " if secs else "- | | | ")
            + (f"{min(secs):.1f} to {max(secs):.1f} ({len(secs)}) |" if secs else "- |"))
    for title, label in (("Tests", RUN), ("Modules to compile", BUILD)):
        p = next((p for p in parts if p["label"] == label), None)
        if p and p["slower"]:
            items = "; ".join(f"{t['name']} {t['baseSecs']:.1f} s -> {t['headSecs']:.1f} s"
                              for t in p["slower"])
            lines += ["", f"{title} slower than on dev: {items}"]
    if base:
        items = "; ".join(f"{t['name']} {t['secs']:g} s"
                          + (f" (dev {t['baseSecs']:g} s)" if "baseSecs" in t else " (new)")
                          for t in slow_tests(recent, head))
        lines += ["", f"A quick test should take at most {SLOW_TEST_S:g} s (test/README.md). "
                      f"New or slower ones clearly over that: {items or 'none'}"]
    for title, times, old in (
            ("tests", here["tests"], base and base["run"]["tests"]),
            ("modules to compile", here["modules"],
             base and module_times(base["build"]["steps"]))):
        lines += ["", f"The slowest {title}:", "", "| | here | dev |", "|---|--:|--:|"]
        for name in sorted(times, key=times.get, reverse=True)[:10]:
            before = f"{old[name]:.1f}" if old and name in old else "-"
            lines.append(f"| {name.replace('|', chr(92) + '|')} | {times[name]:.1f} | {before} |")
    return "\n".join(lines) + "\n"


def gh(path, *args, stdin=None):
    return json.loads(subprocess.run(["gh", "api", path, *args], input=stdin, text=True,
                                     stdout=subprocess.PIPE, check=True).stdout)


def download(repo, artifact):
    with tempfile.TemporaryDirectory() as folder:
        subprocess.run(["gh", "run", "download", str(artifact["workflow_run"]["id"]), "-R", repo,
                        "-n", artifact["name"], "-D", folder], check=True)
        with open(f"{folder}/test-times.json") as f:
            data = json.load(f)
    return data if data["version"] == VERSION else None


def dev_commits(repo, dev, head):
    """dev's own commits, newest first: the merge base of the head and the
    first parents before it. A commit of dev is compared with the one before."""
    start = gh(f"repos/{repo}/compare/{dev}...{head}")["merge_base_commit"]["sha"]
    parents = {}

    def parent(sha):
        # A page also lists the commits of merged branches, so its 100 hold only
        # some 10 to 20 of dev's own.
        if sha not in parents:
            parents.update({c["sha"]: c["parents"][0]["sha"] if c["parents"] else None for c in gh(
                f"repos/{repo}/commits?sha={sha}&per_page=100")})
        return parents[sha]
    sha = parent(start) if start == head else start
    for _ in range(LOOK_BACK):
        if sha is None:
            return
        yield sha
        sha = parent(sha)


def stored(repo, commits, like):
    """The numbers of the latest of these commits that have them, from the same
    kind of machine and number of test processes."""
    found = []
    for sha in commits:
        for a in gh(f"repos/{repo}/actions/artifacts?name=test-times-{like['kind']}-{sha}")["artifacts"]:
            run = a["workflow_run"]
            # A fork's run could upload under any name.
            if (a["expired"] or run["head_sha"] != sha
                    or run["head_repository_id"] != run["repository_id"]):
                continue
            data = download(repo, a)
            if data and data["run"]["passed"] and data["shards"] == like["shards"]:
                found.append(data)
                break
        if len(found) == SHOWN_RUNS:
            break
    return found


def compare(args):
    own = [a for a in gh(f"repos/{args.repo}/actions/runs/{args.run_id}/artifacts")["artifacts"]
           if a["name"].startswith("test-times-")]
    head = download(args.repo, max(own, key=lambda a: a["created_at"])) if own else None
    if not head or not head["run"]["passed"]:
        print("Nothing to compare: the quick tests did not run here, or did not pass.")
        return 0
    recent = stored(args.repo, dev_commits(args.repo, args.dev, head["head"]), head)
    base = recent[0] if recent else None
    parts = compare_numbers(base, head) if base else []
    text = summary(head, base, parts, recent)
    print(text)
    if "GITHUB_STEP_SUMMARY" in os.environ:
        with open(os.environ["GITHUB_STEP_SUMMARY"], "a") as f:
            f.write(text)
    if args.check:
        gh(f"repos/{args.repo}/check-runs", "--input", "-", stdin=json.dumps({
            "name": "Test times", "head_sha": head["head"], "status": "completed",
            "conclusion": "neutral" if any(map(told, parts)) else "success",
            "output": {"title": sentence(parts), "summary": text, "text": json.dumps({
                "version": VERSION, "head": head["head"], "base": base and base["head"],
                "parts": parts, "slowTestSecs": SLOW_TEST_S,
                "slowTests": slow_tests(recent, head)}, ensure_ascii=False)}}))
    return 0


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n", maxsplit=1)[0])
    commands = parser.add_subparsers(required=True)
    p = commands.add_parser("measure")
    p.add_argument("--head", required=True, help="the commit that was built")
    p.add_argument("--github-output", action="store_true", help="tell the workflow the kind")
    p.add_argument("--build-dir", default="_build")
    p.add_argument("--out", default="test-times.json")
    p.add_argument("--history", default=os.path.expanduser("~/.cache/hazel-test-times/steps.json"))
    p.set_defaults(run=measure)
    p = commands.add_parser("limits")
    p.add_argument("numbers")
    p.set_defaults(run=limits)
    p = commands.add_parser("compare")
    p.add_argument("--repo", required=True)
    p.add_argument("--run-id", required=True, help="the run with the head's numbers")
    p.add_argument("--dev", default="dev")
    p.add_argument("--check", action="store_true", help="write the check run (needs checks: write)")
    p.set_defaults(run=compare)
    args = parser.parse_args()
    return args.run(args)


if __name__ == "__main__":
    sys.exit(main())
