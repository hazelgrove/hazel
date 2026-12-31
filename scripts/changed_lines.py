#!/usr/bin/env python3
"""Run a bounded Mutaml review of the new side of a Hazel diff."""

import argparse
from collections import defaultdict, deque
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import random
import re
import subprocess
import sys
import tempfile
import time

from coverage_diff import changed_hunks


def run(*args, **kw):
    return subprocess.run(args, check=True, **kw)


def git(*args):
    return subprocess.check_output(["git", *args], text=True).rstrip("\n")


def changes(base, head, only, skipped):
    result = {}
    for path, hunks in changed_hunks(base, head).items():
        if not path.endswith((".re", ".ml")) or (only and path not in only):
            continue
        generated = git("check-attr", "-z", "linguist-generated", "--", path).split("\0")[2]
        if generated not in ("set", "true"):
            # Dotted variants such as CoverageHook.enabled.re are copied
            # to a module name before preprocessing. The PPX never sees them.
            if "." in Path(path).stem or dune_for(path) is None:
                skipped[path] = "no PPX input under this name"
                continue
            result[path] = hunks
    return result


def interleave(groups, rng):
    queues = list(groups)
    rng.shuffle(queues)
    active = deque(map(iter, queues))
    while active:
        group = active.popleft()
        item = next(group, None)
        if item is not None:
            yield item
            active.append(group)


def sample(edits, cap, seed):
    if len(edits) <= cap:
        return edits
    rng = random.Random(seed)
    files = defaultdict(lambda: defaultdict(list))
    for edit in edits:
        files[edit["file"]][edit["hunk"]].append(edit)
    for groups in files.values():
        for group in groups.values():
            rng.shuffle(group)
    order = interleave((interleave(groups.values(), rng) for groups in files.values()), rng)
    return [next(order) for _ in range(cap)]


def replace(text, before, after):
    if text.count(before) != 1:
        raise ValueError(f"expected one occurrence of {before!r}")
    return text.replace(before, after)


# Mutaml's manifest describes edits in source bytes. Filter while constructing
# the AST too, so a pattern outside the diff can't make a GADT ill-typed.
FILTER = """
let eligible ctx (loc : Location.t) =
  let path = Base_exp_context.input_name ctx in
  let a, b = loc.loc_start, loc.loc_end in
  let last = b.pos_lnum - Bool.to_int (b.pos_cnum = b.pos_bol) in
  not loc.loc_ghost && a.pos_cnum < b.pos_cnum &&
  List.exists (fun (lo, hi) -> lo <= a.pos_lnum && last <= hi)
    (List.assoc path targets)

let comparison e = match e.pexp_desc with
  | Pexp_apply ({pexp_desc = Pexp_ident {txt = Lident
      ("=" | "<>" | "<" | ">" | "<=" | ">=" | "==" | "!="); _}; _}, [_; _]) -> true
  (* Only direct binary applications of these names are comparisons here.
     Other forms in Ppxlib's AST cannot satisfy that syntactic rule. *)
  | _ -> false
"""

COMPARE = """
    (* The guard selects the exact Ppxlib expression shape. All other
       expressions must fall through to Mutaml's own operators. *)
    | _ when comparison e && eligible ctx loc ->
      super#expression ctx e >>| fun e' ->
      let k, v = self#let_bind ~loc e' in
      k (self#mutaml_mutant ctx loc [%expr not [%e v]] v
        (string_of_exp [%expr not [%e e]]))
"""


def operators(text):
    text = replace(text, "method mutaml_mutant ctx loc e_new e_rec repl_str =",
                   """method mutaml_mutant ctx loc e_new e_rec repl_str =
    if not (eligible ctx loc) then e_rec else""")
    # Skip only the first statement, not everything to the end of the block.
    text = replace(text, "loc(*e0.pexp_loc*) [%expr ()] e0' (string_of_exp e1)",
                   'e0.pexp_loc [%expr ()] e0\' "()"')
    # Preserve the sequence's attributes instead of copying its first statement's.
    text = replace(text, "{ e0 with pexp_desc = Pexp_sequence",
                   "{ e with pexp_desc = Pexp_sequence")
    # Mutaml measures arms after mapping them. A generated let can carry
    # just its operand's location, so restore the entire RHS at this boundary.
    text = replace(text, "method! cases ctx cases =",
                   """method! case ctx original =
    super#case ctx original >>| fun mapped ->
    { mapped with pc_rhs =
        { mapped.pc_rhs with pexp_loc = original.pc_rhs.pexp_loc } }

  method! cases ctx cases =""")
    text = replace(text, "loc = { loc with loc_end = case2.pc_lhs.ppat_loc.loc_start }",
                   "loc")
    text = replace(text, "let mut_no,mut_id_exp = self#make_mut_number_and_id loc ctx in\n        let mut_guard",
                   """let span = if cases_contain_catch_all || case1.pc_guard <> None
          then loc else {loc with loc_end = case2.pc_lhs.ppat_loc.loc_end} in
        if not (eligible ctx span) then case1::cases' else
        let mut_no,mut_id_exp = self#make_mut_number_and_id loc ctx in
        let mut_guard""")
    # A comparison already gets the same negation when it is an if predicate.
    text = replace(text, "(* swap bool constructors *)", COMPARE + "    (* swap bool constructors *)")
    return replace(text, "Pexp_ifthenelse (e0,e1,e2_opt) when self#choose_to_mutate",
                   "Pexp_ifthenelse (e0,e1,e2_opt) when not (comparison e0) && self#choose_to_mutate")


# Match the same flat PPX lists for discovery and rewriting. Mask strings
# and comments without moving offsets in the original Dune file.
PPS = re.compile(r"\(pps\s+[^()\s][^()]*\)")


def dune_code(text):
    return re.sub(r'"(?:[^"\\]|\\.)*"|;[^\n]*', lambda m: " " * len(m[0]), text)


def dune_for(path):
    # A nested Dune file may only supply a rule (e.g. src/web/util).
    for folder in Path(path).parents:
        dune = folder / "dune"
        if dune.is_file() and PPS.search(dune_code(dune.read_text())):
            return dune
    return None


def instrument_dune(dune, seed):
    text = dune.read_text()
    code = dune_code(text)
    insertions = [(m.end() - 1, f" mutaml -- -seed {seed} -mut-rate 100 -gadt false")
                  for m in PPS.finditer(code)]
    libraries = list(re.finditer(r"\(libraries\b", code))
    if libraries:
        insertions.extend((m.end(), " changed_trace") for m in libraries)
    else:
        insertions.extend((m.start(), "(libraries changed_trace) ")
                          for m in re.finditer(r"\(preprocess\b", code))
    for offset, extra in sorted(insertions, reverse=True):
        text = text[:offset] + extra + text[offset:]
    dune.write_text(text)


def instrument(hunks, seed):
    ppx = Path("vendortrial/mutaml/src/ppx")
    targets = []
    for path, ranges in hunks.items():
        spans = ";".join(f"({n},{n + size - 1})" for n, size in ranges)
        targets.append(f"({json.dumps(path, ensure_ascii=False)}, [{spans}])")
    mapper = ppx / "mutaml_ppx.ml"
    text = operators(mapper.read_text())
    text = replace(text, "module Options =", "let targets = [" + ";".join(targets)
                   + "]\n" + FILTER + "\nmodule Options =")
    text = replace(text, "match __MUTAML_MUTANT__ with None -> false",
                   "Changed_trace.hit m; match __MUTAML_MUTANT__ with None -> false")
    # An absolute output prefix also keys the PPX binary on this fresh clone.
    # Otherwise a cache hit could restore a .pp file without its .muts side effect.
    text = replace(text, 'Filename.(remove_extension input_name) ^ ".muts"',
                   f'Filename.concat {json.dumps(str(Path.cwd()), ensure_ascii=False)} (input_name ^ ".muts")')
    mapper.write_text(text)
    entry = ppx / "entry.ml"
    gate = replace(entry.read_text(), "let impl_mapper ctx ast =",
        """let impl_mapper ctx ast =
    if not (List.mem_assoc (Ppxlib.Expansion_context.Base.input_name ctx)
              Mutaml_ppx.targets) then ast else begin""")
    entry.write_text(replace(gate, "ctx ast in", "ctx ast end in"))
    for dune in sorted({dune_for(path) for path in hunks}):
        instrument_dune(dune, seed)


TRACE = """
let hits : (string, unit) Hashtbl.t = Hashtbl.create 64
(* Some targets, e.g. the builtins index, also run at module initialization.
   Leave evidence before a selected arm can raise, even before Alcotest starts. *)
let pending = ref (Sys.getenv_opt "MUTAML_MUTANT")
let hit id =
  Hashtbl.replace hits id ();
  match !pending with
  | Some key when String.equal key id ->
    pending := None;
    Out_channel.with_open_text (Sys.getenv "CHANGED_LOG" ^ ".active")
      (fun ch -> output_string ch id)
  | None | Some _ -> ()
"""

CASES = r"""
let log = open_out (Sys.getenv "CHANGED_LOG")
let wrap i (name, speed, run) =
  let case () =
    Hashtbl.clear Changed_trace.hits;
    let status = match run () with
      | () -> "ok"
      | exception Alcotest_engine.V1.Core.Skip -> "skip"
      (* Exceptions are open. Every non-skip must leave a failure row
         and reach Alcotest unchanged for its normal reporting. *)
      | exception exn ->
        Printf.fprintf log "fail\t%d\n%!" i;
        raise exn
    in
    Printf.fprintf log "%s\t%d" status i;
    Hashtbl.iter (fun id () -> Printf.fprintf log "\t%s" id) Changed_trace.hits;
    Printf.fprintf log "\n%!";
    if status = "skip" then raise Alcotest_engine.V1.Core.Skip
  in name, speed, case

let select suites =
  let n = ref 0 in
  let indexed = List.map (fun (suite, cases) ->
    suite, List.map (fun case ->
      incr n; wrap !n case) cases) suites in
  match Sys.getenv_opt "CHANGED_PLAN" with
  | None -> indexed
  | Some plan ->
    let all = Array.of_list (List.concat_map snd indexed) in
    let chosen = In_channel.with_open_text plan In_channel.input_lines in
    ["Selected", List.map (fun s -> all.(int_of_string s - 1)) chosen]
"""


def hook_tests():
    lib = Path("changed_review")
    lib.mkdir()
    (lib / "dune").write_text("""
(library (name changed_trace) (modules Changed_trace))
(library (name changed_cases) (modules Changed_cases)
 (libraries changed_trace alcotest))
""")
    (lib / "changed_trace.ml").write_text(TRACE)
    (lib / "changed_cases.ml").write_text(CASES)
    dune = Path("test/dune")
    dune.write_text(dune.read_text().replace("(libraries", "(libraries changed_cases", 1))
    # Number cases before SuiteShard partitions them. All runs still go through
    # SuiteRunner's timing, failure handling and Alcotest quick filter.
    runner = Path("test/SuiteRunner.re")
    runner.write_text(replace(runner.read_text(), "keep_shard(suites)",
                              "keep_shard(Changed_cases.select(suites))"))


def build(hunks, seed):
    for name, package in [("mutaml", "mutaml.0.4"), ("random", "stdlib-random.1.2.0"),
                          ("yojson", "ppx_deriving_yojson.3.10.0")]:
        run("opam", "source", package, "--dir=vendortrial/" + name)
    with open("dune", "a") as f:
        f.write("\n(vendored_dirs vendortrial)\n")
    instrument(hunks, seed)
    hook_tests()
    dune = ["opam", "exec", "--", "dune", "build", "--root", ".", "--sandbox=none", "-j", "4"]
    run(*dune, "@check")
    run(*dune, "test/haz3ltest.bc.js", "test/idb_stub.js")


def render_edit(left, span, right, replacement):
    if replacement is None:
        return b"(omit arm)"
    # Reason lowers a ternary to a match whose two patterns have locations
    # on '?' and ':'. Mutaml merges them into the second arm.
    if replacement == "true | false" and span.startswith(b"?") and span.endswith(b":"):
        return b"(always take else) " + right.lstrip()
    if replacement.startswith("not ") and span.startswith(b"(") and span.endswith(b")"):
        replacement = "(" + replacement + ")"
    return left + replacement.encode() + right


def manifest(hunks, skipped):
    edits = []
    for path, ranges in hunks.items():
        muts = Path(path + ".muts")
        if not muts.is_file():
            skipped[path] = "no mutation manifest from the PPX"
            continue
        source = Path(path).read_bytes()
        for mutant in json.loads(muts.read_text()):
            loc = mutant["loc"]
            a, b = loc["loc_start"], loc["loc_end"]
            first = a["pos_lnum"]
            last = b["pos_lnum"] - (b["pos_cnum"] == b["pos_bol"])
            hunk = next(n for n, size in ranges if n <= first <= last < n + size)
            start, end = a["pos_cnum"], b["pos_cnum"]
            left = source[a["pos_bol"]:start]
            right = source[end:].partition(b"\n")[0] if end != b["pos_bol"] else b""
            before = left + source[start:end] + right
            after = render_edit(left, source[start:end], right, mutant["repl"])
            edits.append(dict(id=f"{os.path.splitext(path)[0]}:{mutant['number']}",
                              file=path, line=first, last_line=last, hunk=hunk,
                              before=before.decode().strip(), after=after.decode().strip()))
    return edits


def invoke(tag, *, plan=None, mutant=None, timeout=None):
    env = {k: v for k, v in os.environ.items() if not k.startswith(
        ("CHANGED_", "ALCOTEST_", "QCHECK_", "HAZEL_TEST_", "MUTAML_", "TEST_JS", "IDB_STUB",
        "HAZEL_FRESH", "HAZEL_LAW_REPORT", "UPDATE_"))}
    env.update(CHANGED_LOG=f"{tag}.hits", HAZEL_JUNIT_PATH=f"{tag}.xml",
               HAZEL_TEST_SHARDS="1", NODE_COMPILE_CACHE=str(Path.cwd() / "_build/node-cache"),
               QCHECK_SEED="42")
    if plan:
        env["CHANGED_PLAN"] = plan
    else:
        env["HAZEL_TEST_SHARD"] = f"{tag}/2"
    if mutant:
        env["MUTAML_MUTANT"] = mutant
    start = time.monotonic()
    log = Path(f"{tag}.log")
    with log.open("wb") as out:
        try:
            code = subprocess.run(["bash", "test/run_node.sh", "-q", "--bail"], env=env,
                                  stdout=out, stderr=subprocess.STDOUT, timeout=timeout).returncode
        except subprocess.TimeoutExpired:
            code = None
    elapsed = time.monotonic() - start
    return score(tag, mutant, code, log, Path(env["CHANGED_LOG"]), elapsed)


def score(tag, mutant, code, log, hits, elapsed):
    rows = [s.split("\t") for s in hits.read_text().splitlines()] if hits.exists() else []
    if mutant:
        active = Path(str(hits) + ".active")
        if not active.exists() or active.read_text() != mutant:
            raise RuntimeError(f"{mutant} never activated (exit {code})\n" +
                               log.read_text(errors="replace")[-1600:])
        if code is None:
            return "hung", rows, elapsed
        if code == 1 and rows and rows[-1][0] == "fail":
            return "noticed", rows, elapsed
        if code == 2 and not rows:
            # The OCaml runtime and Core use different exception printers.
            fatal = re.search(r"^(?:Fatal error: exception|Uncaught exception:)\s+(.+)",
                              log.read_text(errors="replace"), re.M)
            if fatal:
                return "startup", fatal[1][:300], elapsed
        # SuiteRunner reserves 1 for a test failure, which needs a fail row.
        # A signal or another abnormal exit can leave a partial case log.
        if code not in (0, 1):
            return "aborted", code, elapsed
    if code != 0 or not rows or any(row[0] not in ("ok", "skip") for row in rows):
        raise RuntimeError(f"{tag}: invalid run, exit {code}\n" +
                           log.read_text(errors="replace")[-2400:])
    # The activation marker includes startup. Each case clears its own hit set.
    if mutant and not any(mutant in row[2:] for row in rows if row[0] == "ok"):
        return "not_reached", rows, elapsed
    return "unnoticed", rows, elapsed


def coverage(pool):
    cases = defaultdict(list)
    seen = set()
    for shard, (_, rows, _) in enumerate(pool.map(invoke, (0, 1))):
        times = Path(f"{shard}.times").read_text().splitlines()
        if len(times) != len(rows):
            raise ValueError(f"incomplete test timings on shard {shard}")
        for (status, index, *ids), timing in zip(rows, times):
            suite, _, seconds = timing.split("\t")
            if index in seen:
                raise ValueError(f"case {index} ran twice")
            seen.add(index)
            if status == "ok":
                for key in ids:
                    cases[key].append((float(seconds), int(index), suite))
    print(f"Quick control: {len(seen)} cases", file=sys.stderr, flush=True)
    return cases


def check_plan(indices, rows, name):
    # --bail stops at the failing case. Every preceding case must have passed.
    failed = rows and rows[-1][0] == "fail"
    expected = indices[:len(rows)] if failed else indices
    actual = tuple(int(row[1]) for row in rows)
    passed = rows[:-1] if failed else rows
    if actual != tuple(expected) or any(row[0] != "ok" for row in passed):
        raise ValueError(f"{name} did not run the planned cases in order")


def control(item):
    indices, name = item
    plan = name + ".plan"
    Path(plan).write_text("".join(f"{i}\n" for i in indices))
    _, rows, seconds = invoke(name, plan=plan)
    check_plan(indices, rows, name)
    return plan, seconds


def exercise(edits):
    with ThreadPoolExecutor(max_workers=2) as pool:
        cases = coverage(pool)
        plans = {}
        for edit in edits:
            ordered = sorted(cases[edit["id"]])
            edit["suites"] = list(dict.fromkeys(suite for _, _, suite in ordered))
            edit["cases"] = [i for _, i, _ in ordered]
            if ordered:
                plans.setdefault(tuple(edit["cases"]), f"control{len(plans)}")
            else:
                edit["status"] = "not_reached"
        controls = dict(zip(plans, pool.map(control, plans.items())))
        print(f"Checked {len(plans)} distinct control plans", file=sys.stderr, flush=True)

        def attempt(item):
            index, edit = item
            if not edit["cases"]:
                return
            plan, seconds = controls[tuple(edit["cases"])]
            status, result, elapsed = invoke(f"edit{index}", plan=plan, mutant=edit["id"],
                                             timeout=10 * seconds)
            if status in ("noticed", "unnoticed", "not_reached"):
                check_plan(edit["cases"], result, edit["id"])
            edit.update(status=status, control_seconds=seconds, wall_seconds=elapsed)
            if status == "noticed":
                edit["failed_case"] = int(result[-1][1])
            if status == "startup":
                edit["startup_exception"] = result
            if status == "aborted":
                edit["exit_code"] = result
            print(edit["id"], status, file=sys.stderr, flush=True)

        list(pool.map(attempt, enumerate(edits)))


def review(args, clone):
    base, head = [git("rev-parse", "--verify", "--end-of-options", ref + "^{commit}")
                  for ref in (args.base, args.head)]
    fork = git("merge-base", base, head)
    report = dict(base=base, head=head, merge_base=fork, cap=args.cap, seed=args.seed,
                  generated=0, edits=[], skipped_files={})
    root = git("rev-parse", "--show-toplevel")
    run("git", "clone", "-q", "--shared", "--no-checkout", root, clone)
    os.chdir(clone)
    run("git", "switch", "-q", "--detach", head)
    hunks = changes(fork, head, args.only, report["skipped_files"])
    if hunks:
        run("steve", "build", "--mem", "1", "--cpu", "1", "--", "npm", "ci", stdout=sys.stderr)
        build(hunks, args.seed)
        edits = manifest(hunks, report["skipped_files"])
        report["generated"] = len(edits)
        report["edits"] = sample(edits, args.cap, args.seed)
        if report["edits"]:
            exercise(report["edits"])
    return report


def summarize(report):
    statuses = [edit["status"] for edit in report["edits"]]
    counts = {key: statuses.count(key) for key in
              ("noticed", "unnoticed", "hung", "startup", "aborted", "not_reached")}
    counts["tried"] = len(statuses) - counts["not_reached"]
    counts["left_out"] = report["generated"] - len(statuses)
    report["counts"] = counts
    print(f"{report['generated']} edits in {report['wall_minutes']} minutes")
    print("  ".join(f"{k}={v}" for k, v in counts.items()))
    for path, reason in report["skipped_files"].items():
        print(f"Not tried  {path} ({reason})")
    for status, label in [("unnoticed", "Survived"), ("not_reached", "No quick case hit the edit"),
                          ("aborted", "Process aborted")]:
        for edit in report["edits"]:
            if edit["status"] != status:
                continue
            print(f"\n{label}  {edit['file']}:{edit['line']}")
            for prefix, key in [("-", "before"), ("+", "after")]:
                print(prefix, " ".join(edit[key].splitlines()))
            if edit["cases"]:
                suites = edit["suites"]
                more = f" and {len(suites) - 3} more suites" if len(suites) > 3 else ""
                print(f"  {len(edit['cases'])} control cases in {', '.join(suites[:3])}{more}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--base", required=True)
    parser.add_argument("--head", required=True)
    parser.add_argument("--only", nargs="+")
    parser.add_argument("--cap", type=int, default=60)
    parser.add_argument("--seed", type=int, default=42, help="edit sampling seed (QCheck stays at 42)")
    parser.add_argument("--json", type=Path)
    args = parser.parse_args()
    if args.cap < 0:
        parser.error("--cap must be nonnegative")
    tmp = Path(os.environ["TMPDIR"]).resolve()
    os.environ.update(DUNE_CACHE="enabled", XDG_CONFIG_HOME=str(tmp / "config"),
                      npm_config_cache=str(tmp / "npm"))
    start = time.monotonic()
    original = Path.cwd()
    # Resolve a directory-local switch before leaving the checkout.
    os.environ["OPAMSWITCH"] = subprocess.check_output(["opam", "switch", "show"], text=True).strip()
    clone = Path(tempfile.mkdtemp(prefix="changed-lines-", dir=tmp))
    print(f"Review clone {clone}", file=sys.stderr)
    try:
        report = review(args, clone)
    finally:
        os.chdir(original)
        run("steve", "trash", "--client", "hazel", clone, stdout=sys.stderr)
    report["wall_minutes"] = round((time.monotonic() - start) / 60, 3)
    summarize(report)
    if args.json:
        args.json.write_text(json.dumps(report, indent=2, ensure_ascii=False) + "\n")


if __name__ == "__main__":
    main()
