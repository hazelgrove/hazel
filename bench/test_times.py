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
# An entry is stale once what it names is gone or below this share of the limit.
STALE_SHARE = 0.7

# A difference is told when it is over this and over twice the spread.
TOLD_PCT = 5.0
BUILD, RUN = "Building the test program", "Running the quick tests"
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
    """(targets, arguments, processor seconds) of each process dune ran."""
    for line in events:
        if '"finish"' not in line:
            continue
        event = json.loads(line)
        if (event["cat"], event["name"]) != ("process", "finish"):
            continue
        args = event["args"]
        usage = args.get("rusage", {})
        nanoseconds = usage.get("user_cpu_time", 0) + usage.get("system_cpu_time", 0)
        yield args.get("target_files", []), args["process_args"], nanoseconds / 1e9


def read_trace(events, root):
    """({step: seconds}, seconds of the test processes or None, seconds of the
    other tests that test-quick runs: those of scripts). A step is a build
    action, named by its main output below `root`."""
    steps, run, scripts = {}, None, 0
    for targets, args, seconds in processes(events):
        # dune gives them relative to the workspace, unless --build-dir is not.
        paths = [os.path.abspath(t) for t in targets]
        inside = [t[len(root) + 1:] for t in paths if t.startswith(root + "/")]
        if inside:
            main = next((t for t in inside if t.endswith(".cmo")), inside[0])
            steps[main] = steps.get(main, 0) + seconds
        elif args[-1:] == ["-q"] and any(a.endswith("run_node.sh") for a in args):
            # bash's own time has that of the processes it waited for.
            run = seconds
        elif not {"-modules", "-config", "--version", "--build-config"} & set(args):
            scripts += seconds
    return steps, run, scripts


def with_cached(steps, root, history):
    """{step: [digest, seconds]}, with the steps that came from dune's cache:
    their seconds are from the run on this machine that did them, or None."""
    done = {name: [digest(os.path.join(root, name)), seconds]
            for name, seconds in steps.items()
            if os.path.isfile(os.path.join(root, name))}
    for folder, _, files in os.walk(root):
        for file in files:
            name = os.path.relpath(os.path.join(folder, file), root)
            if name not in done and file.endswith((".cmo", ".cmi", ".pp.ml", ".js")):
                key = digest(os.path.join(root, name))
                done[name] = [key, history.get(f"{name} {key}")]
    return done


def read_tests(build_dir):
    """({test: seconds}, processes) of the latest run."""
    # dune's build context holds the report of a run in one process.
    shards = glob.glob(f"{build_dir}/haz3ltest-shards/*/*.times")
    if shards:
        latest = os.path.dirname(max(shards, key=os.path.getmtime))
        files, count = glob.glob(f"{latest}/*.times"), len(glob.glob(f"{latest}/*.log"))
    else:
        files, count = glob.glob(f"{build_dir}/default/test/junit_tests.times"), 1
    tests = {}
    for file in files:
        with open(file, encoding="utf-8") as f:
            for line in f:
                suite, name, seconds = line.rstrip("\n").split("\t")
                test = f"{suite} › {name}"
                tests[test] = round(tests.get(test, 0) + float(seconds), 4)
    return tests, count


def measure(args):
    history = {}
    if os.path.exists(args.history):
        with open(args.history) as f:
            history = json.load(f)
    trace = subprocess.run(["dune", "trace", "cat"], stdout=subprocess.PIPE,
                           text=True, check=True).stdout
    root = os.path.abspath(f"{args.build_dir}/default")
    ran, run_secs, scripts = read_trace(trace.splitlines(), root)
    steps = with_cached(ran, root, history)
    tests, shards = read_tests(args.build_dir)
    data = {"version": VERSION, "head": args.head, "kind": machine(), "shards": shards,
            "build": {"secs": round(sum(ran.values()), 1), "steps": {
                n: [d, s if s is None else round(s, 4)] for n, (d, s) in sorted(steps.items())}},
            "run": {"secs": run_secs and round(run_secs, 1), "tests": tests},
            "scripts": {"secs": round(scripts, 1)}}
    with open(args.out, "w") as f:
        json.dump(data, f, ensure_ascii=False)
    # Beside dune's cache, and as long-lived: the newest 50,000 steps.
    history.update({f"{n} {d}": s for n, (d, s) in data["build"]["steps"].items() if n in ran})
    os.makedirs(os.path.dirname(args.history), exist_ok=True)
    with tempfile.NamedTemporaryFile("w", dir=os.path.dirname(args.history), delete=False) as f:
        json.dump(dict(list(history.items())[-50_000:]), f)
    os.replace(f.name, args.history)


# --- The limits ---


def module_of(step):
    """test/.haz3ltest.eobjs/jsoo/dune__exe__Test_Editing.cmo.js and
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


def over(times, limit, known):
    """What is over its limit, and the entries of `known` nothing needs."""
    def allowed(name):
        return known[name][0] * KNOWN_SLACK if name in known else limit
    return ({n: s for n, s in times.items() if s > allowed(n)},
            [n for n in known if times.get(n, 0) < STALE_SHARE * limit])


def limits(args):
    with open(args.numbers) as f:
        data = json.load(f)
    failed = False
    for what, times, limit, known, todo in (
            ("test", data["run"]["tests"], TEST_LIMIT_S, KNOWN_TESTS,
             "Mark it `Slow (the nightly run has it) or lower its count."),
            ("module", module_times(data["build"]["steps"]), MODULE_LIMIT_S, KNOWN_MODULES,
             "Split a large list of tests into several values.")):
        slow, stale = over(times, limit, known)
        for name, seconds in slow.items():
            failed = True
            verb = "takes" if what == "test" else "takes to compile"
            print(f"::error title=One {what} is too slow::{name} {verb} {seconds:.1f} s of "
                  f"processor time, over the limit of {limit} s. {todo} If it has to stay, "
                  f"add it to KNOWN_{what.upper()}S in bench/test_times.py with the reason.")
        for name in stale if times else []:
            print(f"::warning title=Stale exception::{name} no longer needs its entry in "
                  f"KNOWN_{what.upper()}S in bench/test_times.py: remove it.")
    if not failed:
        print(f"No test is over {TEST_LIMIT_S} s, no module over {MODULE_LIMIT_S} s.")
    return int(failed)


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n", maxsplit=1)[0])
    commands = parser.add_subparsers(required=True)
    p = commands.add_parser("measure")
    p.add_argument("--head", required=True)
    p.add_argument("--build-dir", default="_build")
    p.add_argument("--out", default="test-times.json")
    p.add_argument("--history", default=os.path.expanduser("~/.cache/hazel-test-times/steps.json"))
    p.set_defaults(run=measure)
    p = commands.add_parser("limits")
    p.add_argument("numbers")
    p.set_defaults(run=limits)
    return (lambda args: args.run(args))(parser.parse_args())


if __name__ == "__main__":
    sys.exit(main())
