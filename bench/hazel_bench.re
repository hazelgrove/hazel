/* Editor and evaluator timings for the performance report: whole
   CachedStatics and CachedSyntax passes on generated let-chains, in the
   scenarios defined in program_benches, and evaluation of a program as
   `hazel bench-eval` times it. What each scenario measures, and how the
   report compares and flags timings: docs/performance.md. Ported from
   David Moon's harness in #2161, without its per-phase hooks.

   One invocation is one round: each benchmark runs --reps times after one
   untimed run, and the median of the reps is written, in milliseconds, as
   JSON. A benchmark that raises is left out of "results" and listed with
   its exception under "skipped"; the others still run.

   Run under node with --expose-gc (a collection before each timed run,
   so one run's garbage is not charged to the next) and a large stack:
     node --expose-gc --stack-size=8192 hazel_bench.bc.js \
       [--reps N] [--filter SUBSTRING] [--eval-bench PATH] [--out FILE] */

open Haz3lcore;
open Language;

let now = (): float =>
  Js_of_ocaml.Js.Unsafe.global##.performance##now()##valueOf
  |> Js_of_ocaml.Js.float_of_number;

let gc = (): unit =>
  if (Js_of_ocaml.Js.Optdef.test(Js_of_ocaml.Js.Unsafe.global##.gc)) {
    Js_of_ocaml.Js.Unsafe.global##gc;
  };

open EditorWork;
/* One timed pass: (statics ms, syntax ms). */
let timed_pass = (~root, z: Zipper.t): (float, float) => {
  gc();
  let t0 = now();
  let st = statics(~root, z);
  let t1 = now();
  ignore(syntax(~root, z, st));
  let t2 = now();
  (t1 -. t0, t2 -. t1);
};

/* --- Statistics --- */

let median = (xs: list(float)): float => {
  let a = Array.of_list(xs);
  Array.sort(compare, a);
  let n = Array.length(a);
  n == 0 ? nan : n mod 2 == 1 ? a[n / 2] : (a[n / 2 - 1] +. a[n / 2]) /. 2.0;
};

/* --- Benchmarks --- */

type bench = {
  name: string,
  /* one timed run: its (label, ms) measurements */
  run: unit => list((string, float)),
};

let pipeline_bench = (~root, name: string, setup: unit => Zipper.t): bench => {
  name,
  run: () => {
    let z = setup();
    let (st, sy) = timed_pass(~root, z);
    [("statics", st), ("syntax", sy), ("total", st +. sy)];
  },
};

/* cold: a program no memo table has seen, as when one is loaded. move and
   edit: a whole pass after one action on a primed program, so most of it
   is a memo hit; a regression in the memo tables shows there. */
let program_benches = (~root, label: string, z: Zipper.t): list(bench) => [
  pipeline_bench(~root, label ++ "/cold", () => fresh_copy(z)),
  pipeline_bench(
    ~root,
    label ++ "/move",
    () => {
      let z = fresh_copy(z);
      prime(~root, z);
      perform(~root, z, move);
    },
  ),
  pipeline_bench(
    ~root,
    label ++ "/edit",
    () => {
      let z = fresh_copy(z);
      prime(~root, z);
      perform(~root, z, edit);
    },
  ),
];

let rich =
  "module Numbers = {let answer = 42} in\n"
  ++ "let identity = typfun A -> fun x : A -> x in\n"
  ++ "type Choice = +Empty +Full(Int) in\n"
  ++ "let get = fun c : Choice -> case c | Empty => 0 | Full(n) => identity@<Int>(n) end in\n"
  ++ String.concat(
       "",
       List.init(12, i =>
         Printf.sprintf("let value%d = get(Full(Numbers.answer)) in\n", i)
       ),
     );

let rich_benches = () => {
  let complete = zipper_of(~root=Exp, rich ++ "value11");
  let partial = zipper_of(~root=Exp, rich ++ "Numbers.an");
  [
    pipeline_bench(~root=Exp, "rich/cold", () => fresh_copy(complete)),
    {
      name: "rich/tydi",
      run: () => {
        let z = fresh_copy(partial);
        let st = statics(~root=Exp, z);
        gc();
        let start = now();
        let ci = Indicated.ci_for_completion(z, st.info_map);
        let result = TyDi.set_buffer(~root=Exp, ~ci, z);
        let elapsed = now() -. start;
        if (Option.is_none(result)) {
          failwith("missing module completion");
        };
        [("completion", elapsed)];
      },
    },
  ];
};

let paste_bench = (label, left, right, n) => {
  let text = items(left, right, n);
  {
    name: "paste/" ++ label ++ string_of_int(n),
    run: () => {
      let z = Zipper.init();
      gc();
      let start = now();
      let pasted = perform(~root=Exp, z, [Paste(text)]);
      let mid = now();
      ignore(MakeTerm.from_zip_for_sem(pasted, ~root=Exp));
      let finish = now();
      [("paste", mid -. start), ("makeTerm", finish -. mid)];
    },
  };
};

let read_file = (path: string): string => {
  let ic = open_in_bin(path);
  let s = really_input_string(ic, in_channel_length(ic));
  close_in(ic);
  s;
};

/* What `hazel bench-eval` does (src/CLI/Cli.re): parse and statics once,
   then time evaluation alone. */
let eval_benchmark = (path: string): bench => {
  let text = read_file(path) |> Util.StringUtil.strip_final_newline;
  let exp =
    switch (FastParse.of_text(~root=Exp, text)) {
    | Some(seg) => MakeTerm.go(seg).term
    | None => failwith("hazel_bench: cannot parse " ++ path)
    };
  let (elab, eval_info) = StandaloneProgram.prepare(exp);
  let timed = (label, f) => {
    gc();
    let t0 = now();
    ignore(f());
    [(label, now() -. t0)];
  };
  {
    name: "eval-bench",
    run: () =>
      timed("plain", () => Evaluator.evaluate(~env=Builtins.env_init, elab))
      @ timed("incr", () =>
          Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab)
        ),
  };
};

/* Runs a benchmark reps times after an untimed run; the median of each
   measurement. */
let run_bench = (~reps: int, b: bench): list((string, float)) => {
  ignore(b.run());
  let runs = List.init(reps, _ => b.run());
  List.map(
    ((label, _)) =>
      (
        b.name ++ "/" ++ label,
        median(List.map(run => List.assoc(label, run), runs)),
      ),
    List.hd(runs),
  );
};

let contains = (~sub: string, s: string): bool => {
  let n = String.length(sub);
  let rec go = i =>
    i + n <= String.length(s) && (String.sub(s, i, n) == sub || go(i + 1));
  go(0);
};

let () = {
  let rec parse_args = ((reps, filter, eval_bench, out)) =>
    fun
    | [] => (reps, filter, eval_bench, out)
    | ["--reps", n, ...rest] =>
      parse_args((int_of_string(n), filter, eval_bench, out), rest)
    | ["--filter", f, ...rest] =>
      parse_args((reps, Some(f), eval_bench, out), rest)
    | ["--eval-bench", p, ...rest] =>
      parse_args((reps, filter, Some(p), out), rest)
    | ["--out", p, ...rest] =>
      parse_args((reps, filter, eval_bench, Some(p)), rest)
    | [arg, ..._] => failwith("hazel_bench: unknown argument " ++ arg);
  let (reps, filter, eval_bench, out) =
    parse_args((5, None, None, None), List.tl(Array.to_list(Sys.argv)));
  /* Benchmarks that raised, setting one up or running it: (name,
     exception). Recorded and left out, so one bad benchmark does not cost
     the round the others. */
  let skipped = ref([]);
  /* unannotated, so it generalizes: used at two types below */
  let guard = (name, f, ~default) =>
    try(f()) {
    | e =>
      let msg = Printexc.to_string(e);
      Printf.eprintf("%s: skipped: %s\n%!", name, msg);
      skipped := [(name, msg), ...skipped^];
      default;
    };
  /* Setting a benchmark up (parsing its program) can fail too. */
  let benches =
    List.concat_map(
      ((label, root, text, n)) =>
        guard(
          label,
          () => program_benches(~root, label, zipper_of(~root, text(n))),
          ~default=[],
        ),
      [
        ("let100", Exp, let_chain, 100),
        ("let500", Exp, let_chain, 500),
        ("slide100", Mod, slide, 100),
        ("slide500", Mod, slide, 500),
      ],
    )
    @ guard("rich", rich_benches, ~default=[])
    @ List.concat_map(
        n =>
          [
            paste_bench("list", "[", "]", n),
            paste_bench("tuple", "(", ")", n),
          ],
        [64, 256],
      )
    @ (
      switch (eval_bench) {
      | Some(path) =>
        guard("eval-bench", () => [eval_benchmark(path)], ~default=[])
      | None => []
      }
    );
  let benches =
    switch (filter) {
    | Some(sub) => List.filter(b => contains(~sub, b.name), benches)
    | None => benches
    };
  let results =
    List.concat_map(
      b => {
        Printf.eprintf("%s\n%!", b.name);
        guard(b.name, () => run_bench(~reps, b), ~default=[]);
      },
      benches,
    );
  let json =
    Yojson.Safe.pretty_to_string(
      `Assoc([
        ("reps", `Int(reps)),
        (
          "results",
          `Assoc(List.map(((name, ms)) => (name, `Float(ms)), results)),
        ),
        (
          "skipped",
          `Assoc(
            List.rev_map(((name, msg)) => (name, `String(msg)), skipped^),
          ),
        ),
      ]),
    );
  switch (out) {
  | None => print_endline(json)
  | Some(path) =>
    let oc = open_out_bin(path);
    output_string(oc, json);
    close_out(oc);
  };
};
