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
import resource
import subprocess
import sys
import tempfile
import time


OPAM = ["opam", "exec", "--switch=hazel-js-upgrade", "--"]
SCRIPT = Path(__file__).resolve()


def run(*args, **kw):
    return subprocess.run(args, check=True, **kw)


def output(*args):
    return subprocess.check_output(args, text=True).rstrip("\n")


def git(*args):
    return output("git", *args)


def steve(cpu, mem, *cmd, **kw):
    run("steve", "build", "--cpu", str(cpu), "--mem", str(mem), "--", *cmd, **kw)


def changes(base, head, only):
    # Keep both sides of renames in the pathspec. A pathspec with just the
    # new name makes git show the entire file as newly added.
    names = git("diff", "--name-status", "-z", "-M", "--diff-filter=AMR",
                base, head, "--").split("\0")
    result = {}
    fields = iter(names[:-1])
    for status in fields:
        paths = [next(fields), next(fields)] if status.startswith("R") else [next(fields)]
        path = paths[-1]
        if not path.startswith("src/") or not path.endswith((".re", ".ml")):
            continue
        if only and path not in only:
            continue
        if git("check-attr", "-z", "linguist-generated", "--", path).split("\0")[2] in (
                "set", "true"):
            continue
        patch = git("diff", "--no-ext-diff", "--no-color", "-M", "-U0",
                    base, head, "--", *paths)
        hunks = [(int(n), int(size or 1)) for n, size in
                 re.findall(r"^@@ -[\d,]+ \+(\d+)(?:,(\d+))? @@", patch, re.M) if size != "0"]
        if hunks:
            result[path] = hunks
    return result


# Count token-bearing lines using the same lexers as the build. In particular,
# a comment can start before a diff hunk, and strings can contain /* and //.
TOKENS = """
let emit (a : Lexing.position) (b : Lexing.position) =
  for i = a.pos_lnum to b.pos_lnum - Bool.to_int (b.pos_cnum = b.pos_bol) do
    Printf.printf "%d " i
  done

let scan path =
  In_channel.with_open_bin path (fun channel ->
    let buf = Lexing.from_channel channel in
    Location.init buf path;
    if Filename.check_suffix path ".re" then (
      let state = Reason.Reason_lexer.init buf in
      let rec loop () =
        match Reason.Reason_lexer.token state with
        | Reason.Reason_parser.EOF, _, _ -> ()
        | (DOCSTRING _ | COMMENT _ | EOL), _, _ -> loop ()
        | _, a, b -> emit a b; loop ()
      in loop ()
    ) else (
      Lexer.init ();
      while Lexer.token buf <> Parser.EOF do
        emit buf.lex_start_p buf.lex_curr_p
      done
    ));
  print_newline ()

let () = Array.iteri (fun i path -> if i > 0 then scan path) Sys.argv
"""


def source_count(hunks):
    Path("tokens.ml").write_text(TOKENS)
    run(*OPAM, "ocamlfind", "ocamlopt", "-package", "reason,compiler-libs.common",
        "-linkpkg", "tokens.ml", "-o", "tokens.exe")
    lines = subprocess.check_output(["./tokens.exe", *hunks], text=True).splitlines()
    if len(lines) != len(hunks):
        raise ValueError("incomplete lexer output")
    count = 0
    for ranges, raw in zip(hunks.values(), lines):
        code = set(map(int, raw.split()))
        count += sum(i in code for n, size in ranges for i in range(n, n + size))
    return count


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
  | _ -> false
"""

COMPARE = """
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
    # Keep the original location of a branch even after mapping its children.
    text = replace(text, "{ e0 with pexp_desc = Pexp_sequence",
                   "{ e with pexp_desc = Pexp_sequence")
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


def dune_for(path):
    # A nested Dune file may only supply a rule (e.g. src/web/util).
    for folder in Path(path).parents:
        dune = folder / "dune"
        if dune.is_file() and "(pps" in dune.read_text():
            return dune
    raise ValueError(f"no PPX configuration for {path}")


def instrument(hunks, seed):
    ppx = Path("vendortrial/mutaml/src/ppx")
    targets = []
    for path, ranges in hunks.items():
        spans = ";".join(f"({n},{n + size - 1})" for n, size in ranges)
        targets.append(f"({json.dumps(path)}, [{spans}])")
    mapper = ppx / "mutaml_ppx.ml"
    text = operators(mapper.read_text())
    text = replace(text, "module Options =", "let targets = [" + ";".join(targets)
                   + "]\n" + FILTER + "\nmodule Options =")
    text = replace(text, "match __MUTAML_MUTANT__ with None -> false",
                   "Changed_trace.hit m; match __MUTAML_MUTANT__ with None -> false")
    # An absolute output prefix also keys the PPX binary on this fresh clone.
    # Otherwise a cache hit could restore a .pp file without its .muts side effect.
    text = replace(text, 'Filename.(remove_extension input_name) ^ ".muts"',
                   f'Filename.concat {json.dumps(str(Path.cwd()))} (input_name ^ ".muts")')
    mapper.write_text(text)
    entry = ppx / "entry.ml"
    gate = replace(entry.read_text(), "let impl_mapper ctx ast =",
        """let impl_mapper ctx ast =
    if not (List.mem_assoc (Ppxlib.Expansion_context.Base.input_name ctx)
              Mutaml_ppx.targets) then ast else begin""")
    entry.write_text(replace(gate, "ctx ast in", "ctx ast end in"))
    for dune in sorted({dune_for(path) for path in hunks}):
        text, n = re.subn(r"\(pps\s+([^()]+)\)",
                          rf"(pps \1 mutaml -- -seed {seed} -mut-rate 100 -gadt false)",
                          dune.read_text())
        if not n:
            raise ValueError(f"no PPX list in {dune}")
        if "(libraries" in text:
            text = text.replace("(libraries", "(libraries changed_trace")
        else:
            text = text.replace("(preprocess", "(libraries changed_trace) (preprocess")
        dune.write_text(text)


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
  | _ -> ()
"""

CASES = r"""
let log = open_out (Sys.getenv "CHANGED_LOG")
let cpu () =
  let open Js_of_ocaml.Js in
  let usage = Unsafe.meth_call (Unsafe.pure_js_expr "process") "cpuUsage" [||] in
  let field name = float_of_number (Unsafe.get usage name) in
  (field "user" +. field "system") /. 1e6

let wrap suite i (name, speed, run) =
  let case () =
    Hashtbl.clear Changed_trace.hits;
    let before = cpu () in
    let status = match run () with
      | () -> "ok"
      | exception Alcotest_engine.V1.Core.Skip -> "skip"
      | exception exn ->
        Printf.fprintf log "fail\t%d\n%!" i;
        raise exn
    in
    let elapsed = cpu () -. before in
    let plain = String.map (function '\t' | '\r' | '\n' -> ' ' | c -> c) in
    Printf.fprintf log "%s\t%d\t%.6f\t%s" status i elapsed (plain suite);
    Hashtbl.iter (fun id () -> Printf.fprintf log "\t%s" id) Changed_trace.hits;
    Printf.fprintf log "\n%!";
    if status = "skip" then raise Alcotest_engine.V1.Core.Skip
  in name, speed, case

let select suites =
  let n = ref 0 in
  let indexed = List.map (fun (suite, cases) ->
    suite, List.map (fun case ->
      incr n; !n, wrap suite !n case) cases) suites in
  match Sys.getenv_opt "CHANGED_PLAN" with
  | None -> List.map (fun (title, cases) -> title, List.map snd cases) indexed
  | Some plan ->
    let all = Array.of_list (List.concat_map snd indexed) in
    let chosen = In_channel.with_open_text plan In_channel.input_lines in
    ["Selected", List.map (fun s -> snd all.(int_of_string s - 1)) chosen]
"""


def hook_tests():
    lib = Path("changed_review")
    lib.mkdir()
    (lib / "dune").write_text("""
(library (name changed_trace) (modules Changed_trace))
(library (name changed_cases) (modules Changed_cases)
 (libraries changed_trace js_of_ocaml alcotest))
""")
    (lib / "changed_trace.ml").write_text(TRACE)
    (lib / "changed_cases.ml").write_text(CASES)
    dune = Path("test/dune")
    dune.write_text(dune.read_text().replace("(libraries", "(libraries changed_cases"))
    runner = Path("test/haz3ltest.re")
    text = runner.read_text()
    for anchor in ("SuiteRunner.prepare(", "  keep_shard(", '"HazelTests",'):
        if anchor in text:
            text = replace(text, anchor, anchor + " Changed_cases.select(")
            text = replace(text, "],\n  )", "]),\n  )")
            break
    else:
        raise ValueError("unknown haz3ltest suite layout")
    if not Path("test/SuiteShard.re").exists():
        text = text.replace('"junit_tests.xml"', 'Stdlib.Sys.getenv("HAZEL_JUNIT_PATH")')
    runner.write_text(text)


def build(hunks, seed):
    for name, package in [("mutaml", "mutaml.0.4"), ("random", "stdlib-random.1.2.0"),
                          ("yojson", "ppx_deriving_yojson.3.10.0")]:
        run("opam", "source", "--switch=hazel-js-upgrade", package, "--dir=vendortrial/" + name)
    with open("dune", "a") as f:
        f.write("\n(vendored_dirs vendortrial)\n")
    instrument(hunks, seed)
    hook_tests()
    dune = [*OPAM, "dune", "build", "--root", ".", "--sandbox=none", "-j", "4"]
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


def manifest(hunks):
    edits = []
    for path, ranges in hunks.items():
        source = Path(path).read_bytes()
        for mutant in json.loads(Path(path + ".muts").read_text()):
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
        ("CHANGED_", "ALCOTEST_", "QCHECK_", "HAZEL_TEST_", "MUTAML_", "TEST_JS", "IDB_STUB"))}
    env.update(CHANGED_LOG=f"{tag}.hits", HAZEL_JUNIT_PATH=f"{tag}.xml",
               HAZEL_TEST_SHARDS="1", NODE_COMPILE_CACHE=str(Path.cwd() / "_build/node-cache"),
               QCHECK_SEED="42")
    if plan:
        env["CHANGED_PLAN"] = plan
    elif Path("test/SuiteShard.re").exists():
        env["HAZEL_TEST_SHARD"] = f"{tag}/2"
    if mutant:
        env["MUTAML_MUTANT"] = mutant
    start = time.monotonic()
    log = Path(f"{tag}.log")
    with log.open("wb") as out:
        try:
            proc = subprocess.run(["bash", "test/run_node.sh", "-q", "--bail"],
                                  env=env, stdout=out, stderr=subprocess.STDOUT, timeout=timeout)
        except subprocess.TimeoutExpired:
            return "hung", [], time.monotonic() - start
    elapsed = time.monotonic() - start
    return score(tag, mutant, proc.returncode, log, Path(env["CHANGED_LOG"]), elapsed)


def score(tag, mutant, code, log, hits, elapsed):
    rows = [s.split("\t") for s in hits.read_text().splitlines()] if hits.exists() else []
    if mutant:
        active = Path(str(hits) + ".active")
        if not active.exists() or active.read_text() != mutant:
            raise RuntimeError(f"{mutant} never activated (exit {code})\n" +
                               log.read_text(errors="replace")[-1600:])
        if code == 1 and rows and rows[-1][0] == "fail":
            return "noticed", rows, elapsed
        if code == 2 and not rows:
            # The OCaml runtime and Core use different exception printers.
            fatal = re.search(r"^(?:Fatal error: exception|Uncaught exception:)\s+(.+)",
                              log.read_text(errors="replace"), re.M)
            if fatal:
                return "startup", [[fatal[1][:300]]], elapsed
    if code or not rows or any(row[0] not in ("ok", "skip") for row in rows):
        raise RuntimeError(f"{tag}: invalid run, exit {code}\n" +
                           log.read_text(errors="replace")[-2400:])
    return "unnoticed", rows, elapsed


def coverage(pool):
    cases = defaultdict(list)
    seen = set()
    shards = (0, 1) if Path("test/SuiteShard.re").exists() else (0,)
    for _, rows, _ in pool.map(invoke, shards):
        for status, index, seconds, suite, *ids in rows:
            if index in seen:
                raise ValueError(f"case {index} ran twice")
            seen.add(index)
            if status == "ok":
                for key in ids:
                    cases[key].append((float(seconds), int(index), suite))
    print(f"Quick control: {len(seen)} cases", file=sys.stderr, flush=True)
    return cases


def control(item):
    indices, name = item
    plan = name + ".plan"
    Path(plan).write_text("".join(f"{i}\n" for i in indices))
    _, rows, seconds = invoke(name, plan=plan)
    if tuple(int(r[1]) for r in rows if r[0] == "ok") != indices:
        raise ValueError(f"filtered control did not run the planned cases in order: {name}")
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
            status, rows, elapsed = invoke(f"edit{index}", plan=plan, mutant=edit["id"],
                                           timeout=10 * seconds)
            if status == "unnoticed" and [int(r[1]) for r in rows if r[0] == "ok"] != edit["cases"]:
                raise ValueError(f"changed case selection for {edit['id']}")
            edit.update(status=status, control_seconds=seconds, wall_seconds=elapsed)
            if status == "noticed":
                edit["failed_case"] = int(rows[-1][1])
            if status == "startup":
                edit.update(status="noticed", startup_exception=rows[0][0])
            print(edit["id"], status, file=sys.stderr, flush=True)

        list(pool.map(attempt, enumerate(edits)))


def cpu():
    usage = resource.getrusage(resource.RUSAGE_CHILDREN)
    return usage.ru_utime + usage.ru_stime


def worker(stage):
    data = Path("review.json")
    report = json.loads(data.read_text())
    if stage == "build":
        hunks = report.pop("hunks")
        report["source_lines"] = source_count(hunks)
        edits = []
        if report["source_lines"]:
            build(hunks, report["seed"])
            edits = manifest(hunks)
        report["generated"] = len(edits)
        report["edits"] = sample(edits, report["cap"], report["seed"])
    else:
        exercise(report["edits"])
    data.write_text(json.dumps(report))


def review(args, clone):
    base, head = [git("rev-parse", "--verify", "--end-of-options", ref + "^{commit}")
                  for ref in (args.base, args.head)]
    fork = git("merge-base", base, head)
    start = time.monotonic()
    before = cpu()
    root = git("rev-parse", "--show-toplevel")
    steve(1, 1, "git", "clone", "-q", "--shared", "--no-checkout", root, clone)
    os.chdir(clone)
    steve(1, 1, "git", "switch", "-q", "--detach", head)
    hunks = changes(fork, head, args.only)
    report = dict(base=base, head=head, merge_base=fork, cap=args.cap, seed=args.seed,
                  generated=0, source_lines=0, edits=[])
    data = Path("review.json")
    if hunks:
        data.write_text(json.dumps(dict(report, hunks=hunks)))
        steve(1, 1, "npm", "ci", stdout=sys.stderr)
        steve(4, 6, sys.executable, SCRIPT, "_build_review", stdout=sys.stderr)
        report = json.loads(data.read_text())
    built = cpu()
    if report["edits"]:
        steve(2, 6, sys.executable, SCRIPT, "_test_review", stdout=sys.stderr)
        report = json.loads(data.read_text())
    report.update(build_cpu=round(built - before, 3), runs_cpu=round(cpu() - built, 3),
                  wall_minutes=round((time.monotonic() - start) / 60, 3))
    return report


def summarize(report):
    statuses = [edit["status"] for edit in report["edits"]]
    counts = {key: statuses.count(key) for key in ("noticed", "hung", "unnoticed", "not_reached")}
    counts["tried"] = len(statuses) - counts["not_reached"]
    counts["noticed"] += counts["hung"]
    counts["left_out"] = report["generated"] - len(statuses)
    report["counts"] = counts
    print(f"{report['source_lines']} source lines, {report['generated']} edits")
    print("  ".join(f"{k}={v}" for k, v in counts.items()), "(noticed includes hung)")
    print(f"CPU seconds: build {report['build_cpu']}, runs {report['runs_cpu']}. "
          f"Wall minutes: {report['wall_minutes']}")
    print("Unnoticed\nfile:line\tbefore\tafter (OCaml replacement)\tsuites")
    for edit in report["edits"]:
        place = f"{edit['file']}:{edit['line']}"
        if edit["status"] == "unnoticed":
            print(place, *(" ".join(edit[k].splitlines()) for k in ("before", "after")),
                  ", ".join(edit["suites"]), sep="\t")
    for edit in report["edits"]:
        if edit["status"] == "not_reached":
            print(f"Not reached: {edit['file']}:{edit['line']} ({edit['id']})")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--base", required=True)
    parser.add_argument("--head", required=True)
    parser.add_argument("--only", nargs="+")
    parser.add_argument("--cap", type=int, default=60)
    parser.add_argument("--seed", type=int, default=42)
    parser.add_argument("--json", type=Path)
    args = parser.parse_args()
    if args.cap < 0:
        parser.error("--cap must be nonnegative")
    tmp = Path(os.environ["TMPDIR"]).resolve()
    os.environ.update(DUNE_CACHE="enabled", XDG_CONFIG_HOME=str(tmp / "config"),
                      npm_config_cache=str(tmp / "npm"))
    original = Path.cwd()
    clone = Path(tempfile.mkdtemp(prefix="changed-lines-", dir=tmp))
    print(f"Review clone {clone}", file=sys.stderr)
    try:
        report = review(args, clone)
    finally:
        os.chdir(original)
        run("steve", "trash", "--client", "hazel", clone, stdout=sys.stderr)
    summarize(report)
    if args.json:
        args.json.write_text(json.dumps(report, indent=2, ensure_ascii=False) + "\n")


if __name__ == "__main__":
    if sys.argv[1:] in (["_build_review"], ["_test_review"]):
        worker("build" if sys.argv[1] == "_build_review" else "test")
    else:
        main()
