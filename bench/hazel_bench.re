/* The performance report measures the same stages in two ways. Preload
   scaling/count_work.js to count one family once, or run without coverage
   to time warmed repetitions. See docs/performance.md.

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

/* The preload starts coverage before this bundle loads. A timing process
   never loads it. Keep the result live until after the heap sample. */
let counting =
  Js_of_ocaml.Js.Optdef.test(Js_of_ocaml.Js.Unsafe.global##.takeWork);

type sample = {
  label: string,
  value: float,
  heap: float,
};

let stage = (samples, label, run) =>
  switch (samples) {
  | None => run() /* warm-up needs neither coverage snapshots nor heap samples */
  | Some(samples) =>
    if (!counting) {
      gc();
    };
    let start = counting ? take_work() : now();
    let result = run();
    let value = counting ? take_work() : now() -. start;
    let heap =
      if (counting) {
        gc();
        Js_of_ocaml.Js.Unsafe.js_expr("process.memoryUsage().heapUsed");
      } else {
        0.;
      };
    let sample = {
      label,
      value,
      heap,
    };
    samples := [sample, ...samples^];
    result;
  };

/* --- Statistics --- */

let median = (xs: list(float)): float => {
  let a = Array.of_list(xs);
  Array.sort(compare, a);
  let n = Array.length(a);
  n mod 2 == 1 ? a[n / 2] : (a[n / 2 - 1] +. a[n / 2]) /. 2.0;
};

/* --- Benchmarks --- */

type bench = {
  name: string,
  run: option(ref(list(sample))) => unit,
};

let statics = z => EditorWork.statics(~is_dynamic_term=false, z);

/* A recovered program is a different workload. Check outside the count,
   only on complete programs (not between deletion and insertion). */
let check_program = (st: CachedStatics.t) =>
  switch (List.length(st.error_ids)) {
  | 0 => ()
  | n => failwith(Printf.sprintf("%d static error(s)", n))
  };

let pipeline = (samples, z) => {
  let st = stage(samples, "statics", () => statics(z));
  check_program(st);
  ignore(stage(samples, "syntax", () => syntax(z, st)));
  st;
};

let cold = (label, text) => {
  name: label ++ "/cold",
  run: samples => {
    let z = stage(samples, "read", () => zipper_of(text));
    ignore(
      stage(samples, "makeTerm", () =>
        MakeTerm.from_zip_for_sem(z, ~root=Exp)
      ),
    );
    ignore(pipeline(samples, z));
  },
};

let evaluate = (samples, label, ~prev=IncrEval.empty, st: CachedStatics.t) => {
  let eval_info = StandaloneProgram.eval_info(st.info_map);
  /* As in perf_incr.timed_evaluation, include the worker's outbox. */
  let result =
    stage(
      samples,
      label,
      () => {
        let evaluation =
          Evaluator.start_yielding_evaluation(
            ~prev,
            ~eval_info,
            ~env=Builtins.env_init,
            st.elaborated,
          );
        Evaluator.run_yielding_slice(~step_budget=max_int, evaluation);
      },
    );
  switch (result) {
  | EvaluationCompleted((_, state)) => state.incr_eval
  | EvaluationYielded(_) => failwith("evaluation did not finish")
  };
};

/* Editor.Update.update already has both caches when it calls Perform.go.
   In particular, refresh them between the two keystrokes outside the count. */
let perform = (samples, label, zipper, statics, syntax, action) => {
  let state: Perform.state = {
    zipper,
    col_target: None,
  };
  stage(samples, label, () =>
    switch (
      Perform.go(~settings, ~statics, ~syntax, ~root=Exp, action, state)
    ) {
    | Ok(z) => z
    | Error(_) => failwith("hazel_bench: an editor action failed")
    }
  );
};

let program_benches = (label, text) => {
  let action = (name, ~edited) => {
    name: label ++ "/" ++ name,
    run: samples => {
      let z = zipper_of(text);
      let st = statics(z);
      check_program(st);
      let syn = syntax(z, st);
      let prev = edited ? evaluate(samples, "eval", st) : IncrEval.empty;
      let changed =
        if (edited) {
          let delete = Action.Destruct(Local(Left, ByChar));
          let z = perform(samples, "delete", z, st, syn, delete);
          let st = statics(z);
          perform(samples, "insert", z, st, syntax(z, st), Insert("1"));
        } else {
          perform(samples, "action", z, st, syn, Move(Local(Left, ByChar)));
        };
      let after = pipeline(samples, changed);
      if (edited) {
        ignore(evaluate(samples, "re-eval", ~prev, after));
      };
    },
  };
  [
    cold(label, text),
    action("move", ~edited=false),
    action("edit", ~edited=true),
  ];
};

let complete = (z, st: CachedStatics.t) =>
  TyDi.set_buffer(
    ~info_map=st.info_map,
    ~ci=Indicated.ci_for_completion(z, st.info_map),
    z,
  );

/* The first two letters of a name typed at the end of [before], one
   keystroke at a time. Each expected type asks for other suggestions: any
   type, a number, and Bool, where the operands of comparisons count too. */
let name_bench = ((name, before)) => {
  name: "type-name/" ++ name,
  run: samples => {
    let z = zipper_of(before ++ "zz");
    let st = statics(z);
    /* Warm the completion tables before measuring either letter. */
    ignore(complete(z, st));
    let delete = Action.Destruct(Local(Left, ByChar));
    let z = EditorWork.perform(z, [delete, delete]);
    let type_letter = (z, letter) => {
      let st = statics(z);
      let z =
        perform(
          samples,
          letter ++ "/insert",
          z,
          st,
          syntax(z, st),
          Insert(letter),
        );
      let st = stage(samples, letter ++ "/statics", () => statics(z));
      ignore(stage(samples, letter ++ "/completion", () => complete(z, st)));
      z;
    };
    ignore(type_letter(type_letter(z, "O"), "n"));
  },
};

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

let rich_benches = () => [
  cold("rich", rich ++ "value11"),
  {
    name: "rich/tydi",
    run: samples => {
      let z = zipper_of(rich ++ "Numbers.an");
      let st = statics(z);
      let result = stage(samples, "completion", () => complete(z, st));
      if (Option.is_none(result)) {
        failwith("missing module completion");
      };
    },
  },
];

let paste_bench = (label, left, right, n) => {
  let text = items(left, right, n);
  {
    name: "paste/" ++ label ++ string_of_int(n),
    run: samples => {
      let z = Zipper.init();
      let pasted =
        perform(
          samples,
          "paste",
          z,
          CachedStatics.empty,
          CachedSyntax.init(z),
          Paste(text),
        );
      ignore(
        stage(samples, "makeTerm", () =>
          MakeTerm.from_zip_for_sem(pasted, ~root=Exp)
        ),
      );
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
  {
    name: "eval-bench",
    run: samples => {
      ignore(
        stage(samples, "plain", () =>
          Evaluator.evaluate(~env=Builtins.env_init, elab)
        ),
      );
      ignore(
        stage(samples, "incr", () =>
          Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab)
        ),
      );
    },
  };
};

let run_bench = (~reps, b: bench) => {
  let once = () => {
    let samples = ref([]);
    b.run(Some(samples));
    List.rev_map(s => (b.name ++ "/" ++ s.label, s), samples^);
  };
  if (counting) {
    once();
  } else {
    b.run(None);
    let runs = List.init(reps, _ => once());
    List.map(
      ((name, s)) => {
        let value =
          median(List.map(run => List.assoc(name, run).value, runs));
        (
          name,
          {
            ...s,
            value,
          },
        );
      },
      List.hd(runs),
    );
  };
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
      switch (int_of_string_opt(n)) {
      | Some(n) when n > 0 => parse_args((n, filter, eval_bench, out), rest)
      | _ =>
        prerr_endline("hazel_bench: --reps must be a positive integer");
        exit(2);
      }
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
  let guard = (~record=true, name, f, ~default) =>
    try(f()) {
    | e =>
      let msg = Printexc.to_string(e);
      Printf.eprintf("%s: skipped: %s\n%!", name, msg);
      if (record) {
        skipped := [(name, msg), ...skipped^];
      };
      default;
    };
  let selected = name =>
    Option.fold(~none=true, ~some=sub => contains(~sub, name), filter);
  let programs =
    /* End with a zero for the replacement in the edit scenario. */
    [
      ("let100", () => let_chain(100)),
      ("let500", () => let_chain(500)),
      ("labeled-records", () => labeled_records(25)),
      ("module", () => module_uses(~members=50, ~uses=10)),
      ("sum-type", () => sum_type(25) ++ " + 0"),
      ("nested-functions", () => annotated_nest(~functions=7, ~depth=6)),
    ];
  /* Preparing eval-bench allocates ids, so only do it if selected. */
  let benches =
    List.concat_map(
      ((label, text)) =>
        guard(label, () => program_benches(label, text()), ~default=[]),
      programs,
    )
    @ guard("rich", rich_benches, ~default=[])
    @ List.map(
        name_bench,
        [("alone", ""), ("int", "1 + "), ("bool", "true && ")],
      )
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
      | Some(path) when selected("eval-bench") =>
        guard("eval-bench", () => [eval_benchmark(path)], ~default=[])
      | _ => []
      }
    );
  let benches = List.filter(b => selected(b.name), benches);
  /* As in scaling.check, let a tiny program pay for process-wide setup.
     The measured programs still have fresh ids and cold memo tables. */
  if (counting) {
    /* Only real benchmarks belong in skipped, even if setup fails. */
    guard(
      ~record=false,
      "warmup",
      () => cold("warmup", let_chain(2)).run(None),
      ~default=(),
    );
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
        ("reps", `Int(counting ? 1 : reps)),
        (
          "editor_programs",
          `List(List.map(((name, _)) => `String(name), programs)),
        ),
        (
          counting ? "blocks" : "results",
          `Assoc(
            List.map(((name, s)) => (name, `Float(s.value)), results),
          ),
        ),
        (
          "heap",
          `Assoc(
            counting
              ? List.map(((name, s)) => (name, `Float(s.heap)), results)
              : [],
          ),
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
