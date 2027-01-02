#!/usr/bin/env python3
"""Run the PR's laws, then replay only failures at the pinned merge bases."""

import argparse
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys
import tempfile
import xml.etree.ElementTree as ET

import test_times


def plan(repo, head, base, stacked):
    """Use the event SHAs, as in perf-report.yml. Resolve dev before any build."""
    def common(a, b):
        try:
            return test_times.merge_base(repo, a, b)
        except (KeyError, ValueError, subprocess.CalledProcessError) as error:
            print(f"Could not find the merge base of {a} and {b}: {error}")
            return ""

    parent = common(base, head)
    return parent, common("dev", parent) if stacked and parent else parent


class Incomplete(Exception):
    """No verdict on a law (including failures of the harness itself)."""


def report(path, status):
    # junit's printer uses numeric references for controls, illegal in XML
    # 1.0. merge_junit.js drops them, but single-process replays bypass it.
    try:
        xml = re.sub(rb"&#27;\[[0-9;]*m", b"", path.read_bytes())
        xml = re.sub(rb"&#(?:[0-8]|1[124-9]|2[0-9]|3[01]);", b"", xml)
        suite = ET.fromstring(xml).find("testsuite")
    except (OSError, ET.ParseError) as error:
        raise Incomplete(f"the runner left no complete report (exit {status})") from error
    cases = {}
    if suite is None or suite.get("tests") != str(len(suite.findall("testcase"))):
        raise Incomplete("the runner left an incomplete report")
    for case in suite.findall("testcase"):
        group, name = case.get("classname"), case.get("name")
        if group == "run_node.sh":
            raise Incomplete("a shard crashed and left no complete report")
        if not group or not name or case.find("skipped") is not None:
            raise Incomplete("the runner skipped a case or omitted its name")
        key = (group, name)
        failure = case.find("error")
        if failure is None:
            failure = case.find("failure")
        detail = None if failure is None else (failure.text or "No detail was reported.")
        if key in cases:
            # merge_junit.js adds a separate missed-aim failure at the unnumbered
            # name; for a one-part law that matches the passing case's own name.
            if (cases[key] is None and failure is not None
                    and failure.get("type") == "missed aim"):
                cases[key] = detail
                continue
            raise Incomplete(f"two cases have the same name {key}")
        cases[key] = detail
    failed = sum(detail is not None for detail in cases.values())
    errors = sum(case.find("error") is not None for case in suite.findall("testcase"))
    if (suite.get("failures"), suite.get("errors")) != (str(failed - errors), str(errors)):
        raise Incomplete("the report disagrees with its failure counts")
    if not cases or status != int(failed > 0):
        raise Incomplete(f"the runner exited {status} with {failed} reported failures")
    return by_law(cases)


def by_law(cases):
    """As in report-extended.js, all numbered parts share one key.
    A sharded missed aim is an extra failure at the unnumbered name."""
    parts = {}
    laws = {}
    for (group, name), detail in cases.items():
        part = re.search(r" \((\d+)/(\d+)\)$", name)
        key = (group, name[:part.start()] if part else name)
        if part:
            i, count = map(int, part.groups())
            expected, seen = parts.setdefault(key, (count, set()))
            if count != expected or not 1 <= i <= count or i in seen:
                raise Incomplete(f"inconsistent parts for {key}")
            seen.add(i)
        failures = laws.setdefault(key, [])
        if detail is not None:
            failures.append(detail)
    for key, (count, seen) in parts.items():
        if len(seen) != count:
            raise Incomplete(f"missing parts for {key}")
    return {key: "\n\n".join(details) or None for key, details in laws.items()}


def command(seed, key):
    # An explicit 'test' asks run_node.sh for one process. A lone law
    # would otherwise start a whole set of empty shards beside it.
    return f"QCHECK_SEED={seed} HAZEL_TEST_LAWS={shlex.quote(' :: '.join(key))} ./run_tests test"


def run_laws(root, seed, key=None):
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "laws.xml"
        env = dict(os.environ, QCHECK_SEED=str(seed), HAZEL_JUNIT_PATH=str(path),
                   HAZEL_TEST_LAWS=" :: ".join(key) if key else "all")
        args = ["bash", "test/run_node.sh"]
        if key:
            args.append("test")
        log = Path(tmp) / "run.log"
        # A full draw of all laws took 51 minutes with two workers.
        # Keep the shorter limit for a single replay. The workflow also
        # bounds the whole comparison, including builds, at 95 minutes.
        limit = "15m" if key else "55m"
        # Stop the whole process group, including any Node shards.
        with log.open("w") as out:
            status = subprocess.run(["timeout", "-k", "30", limit, *args], cwd=root,
                                    env=env, stdout=out, stderr=subprocess.STDOUT).returncode
        output = log.read_text(errors="replace")
        print(output, flush=True)
        if status in (124, 137, -9):
            raise Incomplete("the law run timed out or was killed")
        if key and status == 3 and "No such law: " + env["HAZEL_TEST_LAWS"] in output:
            return {}
        cases = report(path, status)
        if key and set(cases) != {key}:
            raise Incomplete("the runner did not replay exactly the requested law")
        return cases


def build_base(sha):
    if not sha or not re.fullmatch("[0-9a-f]{40}", sha):
        raise Incomplete("the merge base is missing")
    root = Path("_laws") / sha
    if subprocess.run(["git", "cat-file", "-e", sha], stderr=subprocess.DEVNULL).returncode:
        if subprocess.run(["git", "fetch", "--no-tags", "--depth=1", "origin", sha]).returncode:
            raise Incomplete(f"could not fetch merge base {sha}")
    if subprocess.run(["git", "worktree", "add", "--detach", str(root), sha]).returncode:
        raise Incomplete(f"could not check out merge base {sha}")
    # As for the performance report, supply the harness to older branches.
    # Leave every suite and the whole implementation at the base revision.
    supply_runner(root)
    print(f"Building {sha}", flush=True)
    try:
        status = subprocess.run(["dune", "build", "--root", ".", "test/haz3ltest.bc.js",
                                 "test/idb_stub.js", "--profile", "dev"], cwd=root,
                                timeout=900).returncode
    except subprocess.TimeoutExpired as error:
        raise Incomplete(f"the build timed out at {sha}") from error
    if status:
        raise Incomplete(f"the build failed at {sha}")
    return root


def supply_runner(root):
    target = root / "test"
    if (target / "LawCases.re").exists():
        return
    tooling = Path(__file__).resolve().parents[1] / "test"
    # A branch can have its own generators, counts and QuickAndSlow helpers.
    # Install the selector at the two registration sites, never replace those
    # definitions. Refuse a runner with a different layout.
    def insert(name, before, after):
        path = target / name
        text = path.read_text()
        if text.count(before) != 1:
            raise Incomplete(f"cannot install the law selector in {path}")
        path.write_text(text.replace(before, after))

    case = "(slow_name, `Slow, reported(i, slow_name, share))"
    insert("QuickAndSlow.re", case, f"LawCases.register(~full, {case})")
    insert("SuiteRunner.re", "  keep_shard(suites)", "  LawCases.select(name, suites) |> keep_shard")
    insert("SuiteShard.re", "List.filter_map(draw_variables,",
           'List.filter_map(["HAZEL_TEST_LAWS", ...draw_variables],')
    # Keep the revision's own libraries and build rules.
    setup, found, _ = (tooling / "dune").read_text().partition("; The test modules")
    if not found:
        raise Incomplete("cannot locate the lawCases library")
    insert("dune", "(include_subdirs unqualified)", setup)
    insert("dune", r"(modules :standard \ ", r"(modules :standard \ LawCases ")
    insert("dune", "(:standard -open Core))", "(:standard -open Core -open LawCases))")
    insert("dune", "(libraries\n  core", "(libraries\n  core\n  lawCases")
    shutil.copyfile(tooling / "LawCases.re", target / "LawCases.re")


def decide(key, parent, dev):
    """A missing key is different from a passing test (None)."""
    if key not in parent:
        return False, "This law is new to the pull request and fails."
    if parent[key] is None:
        return False, "The law passes on the base branch, so this pull request broke it."
    if dev.get(key) is None:
        return True, "The base branch already fails this law, but dev does not."
    return True, "The law also fails on dev, so this is an old fault."


def say(message):
    print(message, flush=True)
    if "GITHUB_STEP_SUMMARY" in os.environ:
        with open(os.environ["GITHUB_STEP_SUMMARY"], "a") as summary:
            print(message, file=summary)


def compare(seed, head, parent, dev, build=build_base, replay=run_laws):
    failures = {key: detail for key, detail in head.items() if detail is not None}
    if not failures:
        say(f"All {len(head)} laws passed with seed {seed}.")
        return True

    # Build each revision at most once, even if its build fails.
    bases = {}
    old = ET.Element("testsuite")
    green = True

    def check(sha, key):
        if sha not in bases:
            try:
                bases[sha] = build(sha)
            except (Incomplete, OSError) as error:
                bases[sha] = error
        if isinstance(bases[sha], Exception):
            raise bases[sha]
        return replay(bases[sha], seed, key)

    for key, detail in failures.items():
        label = "dev" if parent == dev else "the base branch"
        try:
            branch = check(parent, key)
            baseline = branch
            if parent != dev and branch.get(key) is not None:
                label = "dev"
                baseline = check(dev, key)
            passed, sentence = decide(key, branch, baseline)
            if passed and baseline.get(key) is not None:
                case = ET.SubElement(old, "testcase", classname=key[0], name=key[1])
                ET.SubElement(case, "error").text = baseline[key]
        except (Incomplete, OSError) as error:
            passed, sentence = False, f"Could not compare with {label} because {error}."
        green &= passed
        say(f"### {' :: '.join(key)}\n\n{sentence}\n\n"
            f"````\n{detail.strip()}\n````\n\n```sh\n{command(seed, key)}\n```\n")
    if len(old):
        ET.ElementTree(old).write("old-laws.xml", encoding="unicode")
        if "GITHUB_OUTPUT" in os.environ:
            with open(os.environ["GITHUB_OUTPUT"], "a") as out:
                print("old=true", file=out)
    return green


def prepare():
    # Only this step needs GH_TOKEN. Compare API failures need not stop a
    # passing seed, but must be visible if a law needs replay.
    pr = json.loads(Path(os.environ["GITHUB_EVENT_PATH"]).read_text())["pull_request"]
    base = pr["base"]
    parent, dev = plan(os.environ["GITHUB_REPOSITORY"], pr["head"]["sha"],
                       base["sha"], base["ref"] != "dev")
    with open(os.environ["GITHUB_OUTPUT"], "a") as out:
        print(f"base={parent}\ndev={dev}", file=out)
    supply_runner(Path("."))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--seed", type=int, required=True)
    parser.add_argument("--base", required=True)
    parser.add_argument("--dev", required=True)
    args = parser.parse_args()
    say(f"## QCheck seed {args.seed}\n\nBase `{args.base}`, dev `{args.dev}`.\n")
    try:
        head = run_laws(Path("."), args.seed)
        return compare(args.seed, head, args.base, args.dev)
    except (Incomplete, OSError) as error:
        say(f"The comparison could not finish because {error}.")
        return False


if __name__ == "__main__":
    if sys.argv[1:] == ["prepare"]:
        prepare()
    else:
        green = main()
        if "GITHUB_OUTPUT" in os.environ:
            with open(os.environ["GITHUB_OUTPUT"], "a") as out:
                print("finished=true", file=out)
        sys.exit(0 if green else 1)
