"""PR 3585 diagnostic. From repo root, inside steve build, run
python3 -B bench/plain_probe.py MODE [revision ...] in this order.
Use opam exec --switch=hazel-js-upgrade -- for builds. Use an empty
TMPDIR subdirectory for diagnostics. Each build replaces the prior bundle.

self (requires the checkout's release bench/hazel_bench.bc.js)
build-count, count (recursive calls, effects, entries, trampoline, state)
build-warm, warm, trace (ms, state steps, scavenges, major GCs)
build-report, report-trace (ms, scavenges, major GCs in report order)
Only trace modes enable GC counting.
"""
import os
from pathlib import Path
import subprocess as sp
import sys

import perf_report

tmp = Path(os.environ["TMPDIR"]) / "plain-probe"
tmp.mkdir(exist_ok=True)
refs = ["252532b6fd", "e03630ad49", "48f82004c4", "976ca5ec48", "0c8bb44ad1"]
target = "bench/hazel_bench.bc.js"
program = "bench/eval-bench.hz"


def control():
    bundles = dict.fromkeys(["base", "head"], "_build/default/" + target)
    for i in range(3):
        folder = tmp / f"self-{i}"
        folder.mkdir(exist_ok=True)
        sides = perf_report.measure_timings(bundles, 5, 1, program, folder, 180)
        for side, data in sides.items():
            assert data["status"] == "ok", data
            print(i, side, data["samples"]["eval-bench/plain"], flush=True)


def archive(ref):
    root = tmp / ref
    root.mkdir(exist_ok=True)
    with sp.Popen(["git", "archive", ref], stdout=sp.PIPE) as archive:
        sp.run(["tar", "-x", "-C", root], stdin=archive.stdout, check=True)
        assert archive.wait() == 0
    if not (root / "node_modules").exists():
        (root / "node_modules").symlink_to(Path.cwd() / "node_modules")
    return root


def counters(root):
    # Only in a disposable archive, separately compiled from the timed bundle.
    source = root / "src/language/dynamics/Evaluator.re"
    code = source.read_text()
    marks = ["/* NOTE: This trampoline", "let.trampoline (is_finished",
             "let entry: IncrEval.entry"]
    for i, mark in enumerate(marks):
        assert code.count(mark) == 1
        code = code.replace(mark, f"calls[{i}] = calls[{i}] + 1; " + mark)
    source.write_text("let calls = [|0,0,0|];\n" + code)
    with source.with_suffix(".rei").open("a") as out:
        print("\nlet calls: array(int);", file=out)


count_body = r"""
  let ((_, state), work) =
    Evaluator.evaluate_counting_work(~env=Builtins.env_init, fresh());
  Array.iter(n => Printf.printf("%d ", n), Evaluator.calls);
  Printf.printf("%d %d\n%!", work, state.step_count);
"""

warm_body = r"""
  let run = () => {
    let elab = fresh();
    gc();
    Evaluator.evaluate(~env=Builtins.env_init, elab);
  };
  for (_i in 1 to 5) {ignore(run());};
  let elab = fresh();
  gc();
  print_endline("begin plain");
  let start = now();
  let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  let ms = now() -. start;
  Printf.printf("end plain %.3f %d\n%!", ms, state.step_count);
"""


def harness(count):
    code = Path("bench/hazel_bench.re").read_text()
    prepare = code[code.index("  let exp =", code.index("let eval_benchmark")):
                   code.index("  let (elab, eval_info)")]
    reader = code[code.index("let read_file"):code.index("/* What `hazel")]
    return code[:code.index("let now =" if count else "open EditorWork;")] + reader + r"""
let () = {
  let path = Sys.argv[1];
  let text = read_file(path) |> Util.StringUtil.strip_final_newline;
  let seen = ref([]);
  let fresh = () => {
""" + prepare + r"""
    let id = Exp.rep_id(exp);
    assert(!List.exists(Util.Id.equal(id), seen^));
    seen := [id, ...seen^];
    fst(StandaloneProgram.prepare(exp));
  };
""" + (count_body if count else warm_body) + "};\n"


def report_trace():
    code = Path("bench/hazel_bench.re").read_text()
    return code.replace("let t0 = now();\n    ignore(f());",
                        'print_endline("begin " ++ label);\n    let t0 = now();\n    ignore(f());'
                        ).replace("[(label, now() -. t0)];", r"""
    let ms = now() -. t0;
    Printf.printf("end %s %.3f\n%!", label, ms);
    [(label, ms)];""")


def build(ref, mode):
    count = mode == "build-count"
    root = archive(ref)
    if count:
        counters(root)
    (root / "bench/hazel_bench.re").write_text(
        report_trace() if mode == "build-report" else harness(count))
    for args in [["@check"], ["--profile", "release", target]]:
        sp.run(["dune", "build", "--root", root, *args], check=True)


def run(ref, mode, i):
    js = tmp / ref / "_build/default" / target
    cmd = ["node", "--stack-size=8192", "--expose-gc"]
    if "trace" in mode:
        cmd.append("--trace-gc")
    cmd.append(js)
    if mode == "report-trace":
        cmd.extend(["--reps", "1", "--eval-bench"])
    log = tmp / f"{mode}-{ref}-{i}.log"
    with log.open("w") as out:
        sp.run([*cmd, program], stdout=out, stderr=sp.STDOUT, check=True)
    data = log.read_text()
    if mode == "count":
        return data.strip()
    body = data.rsplit("begin plain\n", 1)[1]
    events, result = body.split("end plain ", 1)
    return (result.splitlines()[0], events.count("Scavenge"), events.count("Mark-"))


def rounds(mode, builds):
    # Alternate the direction, as in measure_timings. Never time two
    # processes together. Only the independent counts run concurrently.
    if mode == "count":
        from concurrent.futures import ThreadPoolExecutor
        with ThreadPoolExecutor(2) as pool:
            for ref, result in zip(builds, pool.map(lambda r: run(r, mode, 0), builds)):
                print(ref, result, flush=True)
        return
    for i in range(9 if mode == "warm" else 3):
        slots = list(enumerate(builds))
        for slot, ref in (slots if i % 2 == 0 else reversed(slots)):
            result = run(ref, mode, f"{i}-{slot}")
            print(i, ref, result, slot, flush=True)


if __name__ == "__main__":
    mode, *selected = sys.argv[1:]
    if not set(selected).issubset(refs):
        sys.exit(f"select from {refs}")
    if mode == "self":
        control()
    elif mode in ("build-count", "build-warm", "build-report"):
        for ref in selected or refs:
            build(ref, mode)
    elif mode in ("warm", "trace", "count", "report-trace"):
        rounds(mode, selected or refs)
    else:
        sys.exit("expected self, build-count, count, build-warm, warm trace, build-report or report-trace")
