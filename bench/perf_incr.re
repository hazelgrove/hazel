/* Incremental re-evaluation against evaluation from scratch, for the
   performance report: for each program named on the command line, its last
   numeric or string literal is edited in place, every id kept (as a text
   edit keeps them), and the edited program is evaluated both ways. What it
   measures, and how the report compares and flags it: docs/performance.md.

   Each program is set up as the CLI and the other harnesses set it up
   (StandaloneProgram.prepare), and parsed as perf_work.re parses it. A
   tutorial lesson (.hzt) is its @solution, or its @code if it has none.

   Each repetition first evaluates the original program to seed the cache.
   Both timed evaluations use the worker's yielding evaluator and outbox.
   The scratch run starts with an empty cache.

   Both edited programs are parsed, checked and elaborated before timing.
   The incremental edit shares ids with the original. The scratch run gets
   a fresh parse so the two timed runs cannot share objects through the
   Statics.mk memo table. This matches the worker, which deserializes each
   request separately.

   After both timers stop, check the results and count trampoline work in
   separate runs on the prepared inputs. Stop at --reps or --budget-ms of
   wall time per program, including setup, with at least one repetition.
   The work and reuse counts must agree across repetitions.

   With --compare it only compares: every program once, no counts and no
   output file. It exits with 1, and says which program, edit and result, if
   the two evaluations of one differ or cannot be compared. `make test-perf`
   runs this (bench/dune), so a stale result fails a required check.

   Usage: node --expose-gc --stack-size=8192 perf_incr.bc.js
            [--reps N] [--budget-ms MS] [--step-limit N] [--out FILE]
            FILE_OR_DIR...
          node --stack-size=8192 perf_incr.bc.js --compare
            [--step-limit N] FILE_OR_DIR...
   Directories are searched recursively for .hz and .hzt files.
   perf_incr.bc.js --same-result A B is for the smoke tests: it compares
   two programs' results as a repetition compares its two. */

open Haz3lcore;
open Language;

let now = (): float =>
  Js_of_ocaml.Js.Unsafe.global##.performance##now()##valueOf
  |> Js_of_ocaml.Js.float_of_number;

let gc = (): unit =>
  if (Js_of_ocaml.Js.Optdef.test(Js_of_ocaml.Js.Unsafe.global##.gc)) {
    Js_of_ocaml.Js.Unsafe.global##gc;
  };

let env = Builtins.env_init;

/* --- Programs --- */

let is_program = (path: string): bool =>
  Filename.check_suffix(path, ".hz") || Filename.check_suffix(path, ".hzt");

let rec find_programs = (path: string): list(string) =>
  switch (Sys.is_directory(path)) {
  | true =>
    Sys.readdir(path)
    |> Array.to_list
    |> List.sort(compare)
    |> List.concat_map(entry => find_programs(Filename.concat(path, entry)))
  | false => is_program(path) ? [path] : []
  /* Skip inaccessible entries such as dangling links inside a corpus. */
  | exception (Sys_error(_)) => []
  };

let read_file = (path: string): string => {
  let ic = open_in_bin(path);
  let s = really_input_string(ic, in_channel_length(ic));
  close_in(ic);
  s;
};

/* A lesson's sections as Web.TutorialText reads them: a line that is only
   a marker opens a section, text before any marker is @code. The solution
   is the program the lesson ends on; the code, where there is none. */
let lesson_program = (text: string): string => {
  let markers = [
    "@title",
    "@prompt",
    "@code",
    "@test",
    "@solution",
    "@hint",
    "@reference",
    "@hints",
    "@flags",
  ];
  let (lines, _) =
    List.fold_left(
      ((acc, cur), line) => {
        let marker = String.trim(line);
        List.mem(marker, markers)
          ? (acc, marker) : ([(cur, line), ...acc], cur);
      },
      ([], "@code"),
      String.split_on_char('\n', text),
    );
  let section = m =>
    List.rev(lines)
    |> List.filter_map(((m', line)) => m == m' ? Some(line) : None)
    |> String.concat("\n");
  let solution = section("@solution");
  String.trim(solution) == "" ? section("@code") : solution;
};

let parse_text = text => {
  text
  |> Util.StringUtil.trim_leading
  |> PersistentZipper.parse_text(~source="perf_incr", ~root=Exp)
  |> Option.map(z => {
       let (parsed, snapshot) =
         MakeTerm.from_zip_for_sem_with_completion(z, ~root=Exp);
       (parsed, Segment.IDs.all(snapshot.source));
     });
};

let parse = path => {
  let text = read_file(path);
  parse_text(
    Filename.check_suffix(path, ".hzt") ? lesson_program(text) : text,
  );
};

/* Change a dependency of the left branch while the right remains reusable. */
let fixture = {
  let branch = name =>
    String.concat(
      "",
      List.init(24, i =>
        Printf.sprintf("let %s%d = %s%d + 1 in\n", name, i + 1, name, i)
      ),
    );
  "let a0 = 2 in let b0 = 10 in\n"
  ++ branch("a")
  ++ branch("b")
  ++ "(a24, b24)";
};

type scenario =
  | Last
  | Early
  | Structural;

/* The literal the edit changes, and what it becomes: the same type, so the
   edited program typechecks as the original did. Bool is not one: there
   are two of them, and a flipped condition is a different program rather
   than a different value. Nor is a float that adding 1 leaves as it was
   (nan, an infinity, or one too large for 1 to register): that "edit"
   would not change the program. */
let bumped = (a: Atom.t): option(Atom.t) =>
  switch (a) {
  | Int(n) => Some(Int(Util.Bigint.(n + of_int(1))))
  | SInt(n) => Some(SInt(n + 1))
  | Nat(n) => Some(Nat(Util.Bigint.(n + of_int(1))))
  | Float(f) => Float.equal(f +. 1.0, f) ? None : Some(Float(f +. 1.0))
  | String(s) => Some(String(s ++ "!"))
  | Bool(_) => None
  };

/* Segment.IDs.all visits sibling tiles and their children in source order,
   including the syntax inside projectors. Search from the end for corpus edits
   and the start for generated edits, skipping e.g. patterns. */
let literal =
    (scenario, (parsed: MakeTerm.t, ids)): option((Id.t, Atom.t, Atom.t)) =>
  List.find_map(
    id =>
      switch (Id.Map.find(parsed.terms, id)) {
      | Some(Exp({ term: Atom(a), _ } as e)) =>
        Option.map(a' => (Exp.rep_id(e), a, a'), bumped(a))
      /* Skip patterns, types and non-atom expressions: only an expression
         atom has a value that can be bumped in place. */
      | _ => None
      },
    scenario == Last ? List.rev(ids) : ids,
  );

/* Keep the original literal as the left operand of a new subtree. */
let edit = (scenario, ~target: Id.t, ~to_: Atom.t, exp: Exp.t): Exp.t => {
  let f_exp = (continue, e: Exp.t): Exp.t =>
    switch (e.term) {
    | Atom(_) when scenario == Structural && Id.equal(Exp.rep_id(e), target) =>
      Exp.fresh(
        BinOp(Int(Plus), e, Exp.fresh(Atom(Int(Util.Bigint.of_int(1))))),
      )
    | Atom(_) when Id.equal(Exp.rep_id(e), target) => {
        ...e,
        term: Atom(to_),
      }
    /* Not the edit's target: leave this node's own form to the recursive
       expression mapper, which visits its children. */
    | _ => continue(e)
    };
  TermBase.Exp.map_term(~f_exp, exp);
};

let describe = (a: Atom.t): string =>
  switch (a) {
  | Int(n)
  | Nat(n) => Util.Bigint.to_string(n)
  | SInt(n) => string_of_int(n)
  | Float(f) => Printf.sprintf("%g", f)
  | String(s) =>
    let s = String.length(s) > 20 ? String.sub(s, 0, 17) ++ "..." : s;
    Printf.sprintf("%S", s);
  | Bool(b) => string_of_bool(b)
  };

/* --- Measurement --- */

type counts = {
  scratch_steps: int,
  incr_steps: int,
  /* The entries reused, not counting those inside one, and the nodes under
     them. */
  reused_entries: int,
  reused_nodes: int,
  statics: int,
  /* The unedited program's steps, as its cache records them. */
  prev_steps: int,
};

type rep = {
  scratch_ms: float,
  incr_ms: float,
  counts,
};

/* Where the incremental run differs from the one from scratch */
type difference = {
  /* "final result" or "test results" */
  what: string,
  /* the two, as far as they differ */
  detail: string,
};

type outcome =
  /* --compare: the two runs agree */
  | Compared
  | Measured({
      literal: string,
      reps: list(rep),
      counts,
    })
  | NoLiteral
  | ZeroSteps
  | OverLimit
  | Unparsed
  | Indeterminate
  | FailedTest
  | Mismatch({
      edit: string,
      difference,
    })
  | Failed(string);

exception Unmeasured(outcome);
exception Differs(difference);

/* Untimed. The work counter omits the worker's streaming outbox. */
let count_work = (~step_limit, ~prev=?, (elab, eval_info)) =>
  switch (
    Evaluator.evaluate_counting_work_limited(
      ~step_limit,
      ~prev?,
      ~eval_info,
      ~env,
      elab,
    )
  ) {
  | None => raise(Unmeasured(OverLimit))
  | Some(((_, state), steps)) => (state.incr_eval, steps)
  };

/* As in WorkerServer.start_evaluation, the scratch run has an empty cache. */
let timed_evaluation = (~step_limit, ~prev, (elab, eval_info)) => {
  gc();
  let t0 = now();
  let evaluation =
    Evaluator.start_yielding_evaluation(~prev, ~eval_info, ~env, elab);
  let result =
    Evaluator.run_yielding_slice(~step_budget=step_limit, evaluation);
  let t1 = now();
  switch (result) {
  | EvaluationCompleted((exp, state)) => (
      (exp, TestResults.mk_results(state.tests).test_map),
      t1 -. t0,
      state.incr_eval,
    )
  | EvaluationYielded(_) => raise(Unmeasured(OverLimit))
  };
};

/* A finished result in the form the evaluator returns it: functions
   substituted into, not closed over, so checked in substitution mode. In
   environment mode a substituted function would still step to a closure,
   and a finished program would count as indeterminate. */
let rec check_value = (~in_closure=?, env, d) =>
  ValueChecker.CV.transition(
    check_value,
    ~mode=`Substitution,
    ~in_closure?,
    env,
    d,
  );
let is_value = (exp: Exp.t): bool =>
  check_value(Environment.empty, exp) == ValueChecker.Value;

/* Equality.semantic compares literals with (==), under which nan is not
   nan. Both sides computing nan at the same place is agreement, so each
   nan becomes the same free variable before comparing. Not a hole, as a
   nan would then agree with a hole in its place. No parse can produce this name (it has a
   space), and a free variable without an environment equals only a
   variable of the same name, so it matches nothing but another nan. */
let nan_marker = "perf_incr nan";
let without_nans = (exp: Exp.t): Exp.t => {
  let f_exp = (continue, e: Exp.t): Exp.t =>
    switch (e.term) {
    | Atom(Float(f)) when Float.is_nan(f) => {
        ...e,
        term: Var(nan_marker),
      }
    /* not a nan, whatever form it is: keep it, and look inside */
    | _ => continue(e)
    };
  TermBase.Exp.map_term(~f_exp, exp);
};
/* Equality.semantic takes every hole as equal to every other, whatever is in
   them. An unfinished result can hold the edited literal in a hole, so here
   holes are compared by what they are and hold. */
let equality =
  Equality.equality({
    ...Equality.semantic_settings,
    ignore_unknown_provenance: false,
  });
let same_exp = (a: Exp.t, b: Exp.t): bool =>
  equality.exp(without_nans(a), without_nans(b));
/* ~a_is_value: is_value(a), for a caller that has already computed it. */
let same_result = (a: Exp.t, ~a_is_value=is_value(a), b: Exp.t): bool =>
  a_is_value == is_value(b) && same_exp(a, b);

/* --- What differs, for the message --- */

let show = (exp: Exp.t): string =>
  exp
  |> ExpToSegment.exp_to_segment(
       ~settings=ExpToSegment.Settings.editable(~inline=true),
       _,
     )
  |> Printer.of_segment(~holes="?", _);

/* Both texts from shortly before the first byte in which they differ, or from
   the start if they do not. Cut between characters, as the output is read as UTF-8. */
let excerpts = (a: string, b: string): (string, string) => {
  let shorter = min(String.length(a), String.length(b));
  let rec first_difference = i =>
    i < shorter && a.[i] == b.[i] ? first_difference(i + 1) : i;
  let start = a == b ? 0 : max(0, first_difference(0) - 40);
  let rec boundary = (s, i) =>
    i > 0 && i < String.length(s) && Char.code(s.[i]) land 0xC0 == 0x80
      ? boundary(s, i - 1) : min(i, String.length(s));
  let cut = s => {
    let from = boundary(s, start);
    let until = boundary(s, start + 160);
    (from > 0 ? "..." : "")
    ++ String.sub(s, from, until - from)
    ++ (until < String.length(s) ? "..." : "");
  };
  (cut(a), cut(b));
};

let versus = (scratch: string, incr: string): string =>
  Printf.sprintf("%s from scratch, %s with the cache", scratch, incr);

let show_both = (scratch: Exp.t, incr: Exp.t): string => {
  let (a, b) = (show(scratch), show(incr));
  if (a == b) {
    "both print as " ++ fst(excerpts(a, b));
  } else {
    let (a, b) = excerpts(a, b);
    versus("`" ++ a ++ "`", "`" ++ b ++ "`");
  };
};

/* The first test in which the runs differ, if any. The parses have different
   ids. Match test sites by source position and compare every instance,
   including repeated executions of the same test. */
let tests_difference =
    (
      ids,
      other_ids,
      tests: list(TestMap.report),
      other_tests: list(TestMap.report),
    )
    : option(string) => {
  let same_site = (id, other_id) =>
    List.find_index(Id.equal(id), ids)
    == List.find_index(Id.equal(other_id), other_ids);
  let rec instances =
          (
            n,
            reports: list(TestMap.instance_report),
            others: list(TestMap.instance_report),
          ) =>
    switch (reports, others) {
    | ([], []) => None
    | ([a, ..._], [b, ..._]) when a.status != b.status =>
      Some(
        Printf.sprintf(
          "run %d is %s: `%s`",
          n,
          versus(
            TestStatus.to_string(a.status),
            TestStatus.to_string(b.status),
          ),
          fst(excerpts(show(a.exp), show(a.exp))),
        ),
      )
    | ([a, ..._], [b, ..._]) when !same_exp(a.exp, b.exp) =>
      Some(Printf.sprintf("run %d is %s", n, show_both(a.exp, b.exp)))
    | ([a, ..._], [b, ..._]) when a.hint != b.hint =>
      let hint = Option.value(~default="none");
      Some(
        Printf.sprintf(
          "run %d has the hint %s",
          n,
          versus(hint(a.hint), hint(b.hint)),
        ),
      );
    | ([_, ...reports], [_, ...others]) =>
      instances(n + 1, reports, others)
    | ([], [_, ..._])
    | ([_, ..._], []) =>
      Some(
        "runs: "
        ++ versus(
             string_of_int(n - 1 + List.length(reports)),
             string_of_int(n - 1 + List.length(others)),
           ),
      )
    };
  let rec go = (n, tests, others) =>
    switch (tests, others) {
    | ([], []) => None
    | ([(id, reports), ...tests], [(other_id, others_reports), ...others]) =>
      let found =
        same_site(id, other_id)
          ? instances(1, reports, others_reports)
          : Some("another test in its place with the cache");
      switch (found) {
      | Some(what) => Some(Printf.sprintf("test %d, %s", n, what))
      | None => go(n + 1, tests, others)
      };
    | ([], [_, ..._])
    | ([_, ..._], []) =>
      Some(
        "tests that ran: "
        ++ versus(
             string_of_int(n - 1 + List.length(tests)),
             string_of_int(n - 1 + List.length(others)),
           ),
      )
    };
  go(1, tests, other_tests);
};

let check_results =
    (scratch_ids, incr_ids, (scratch, tests), (incr, incr_tests)) => {
  let finished = is_value(scratch);
  if (!same_result(scratch, ~a_is_value=finished, incr)) {
    let incr_finished = is_value(incr);
    let ending = finished => finished ? "finished" : "unfinished";
    raise(
      Differs({
        what: "final result",
        detail:
          show_both(scratch, incr)
          /* The two may print alike, and differ only in this. */
          ++ (
            finished == incr_finished
              ? ""
              : " ("
                ++ versus(ending(finished), ending(incr_finished))
                ++ ")"
          ),
      }),
    );
  };
  switch (tests_difference(scratch_ids, incr_ids, tests, incr_tests)) {
  | Some(detail) =>
    raise(
      Differs({
        what: "test results",
        detail,
      }),
    )
  | None => ()
  };
  let has_status = status =>
    List.exists(
      ((_, reports)) =>
        List.exists(
          (r: TestMap.instance_report) => r.status == status,
          reports,
        ),
      tests,
    );
  if (!finished || has_status(Indet)) {
    raise(Unmeasured(Indeterminate));
  };
  if (has_status(Fail)) {
    raise(Unmeasured(FailedTest));
  };
};

type input = {
  original: Exp.t,
  edited: Exp.t,
  /* in source order */
  ids: list(Id.t),
};

/* Evaluate the edited program both ways and compare the results: what every
   mode does with every program. `input` and what `fresh` gives are two parses
   of it. */
let compare_runs = (~step_limit, ~fresh: unit => input, input: input) => {
  let (prev, _) =
    count_work(~step_limit, StandaloneProgram.prepare(input.original));
  let other = fresh();
  let scratch = StandaloneProgram.prepare(other.edited);
  let incr = StandaloneProgram.prepare(input.edited);
  let (scratch_result, scratch_ms, _) =
    timed_evaluation(~step_limit, ~prev=IncrEval.empty, scratch);
  let (incr_result, incr_ms, cache) =
    timed_evaluation(~step_limit, ~prev, incr);
  check_results(other.ids, input.ids, scratch_result, incr_result);
  (prev, (scratch, scratch_ms), (incr, incr_ms, cache));
};

let rep = (~step_limit, ~fresh, input): rep => {
  let (prev, (scratch, scratch_ms), (incr, incr_ms, cache)) =
    compare_runs(~step_limit, ~fresh, input);
  let (_, scratch_steps) = count_work(~step_limit, scratch);
  /* Already a value (a lesson that is a bare 0): nothing to re-evaluate,
     and a ratio of two empty runs' overheads would only skew the report. */
  if (scratch_steps == 0) {
    raise(Unmeasured(ZeroSteps));
  };
  let (_, incr_steps) = count_work(~step_limit, ~prev, incr);
  let (_, eval_info) = incr;
  {
    scratch_ms,
    incr_ms,
    counts: {
      scratch_steps,
      incr_steps,
      reused_entries: Id.Map.length(cache.reused),
      reused_nodes: List.length(IncrEval.frozen_ids(cache)),
      statics: Id.Map.length(eval_info.statics),
      prev_steps: prev.steps,
    },
  };
};

let measure =
    (~reps, ~budget_ms, ~step_limit, ~literal, ~fresh, input): outcome => {
  let start = now();
  let first = rep(~step_limit, ~fresh, input);
  let rec go = (remaining, acc) =>
    if (remaining == 0 || now() -. start >= budget_ms) {
      List.rev(acc);
    } else {
      let next = rep(~step_limit, ~fresh, fresh());
      if (next.counts != first.counts) {
        failwith("inconsistent counts across repetitions");
      };
      go(remaining - 1, [next, ...acc]);
    };
  Measured({
    literal,
    reps: go(reps - 1, [first]),
    counts: first.counts,
  });
};

let compare_only = (~step_limit, ~literal as _, ~fresh, input): outcome => {
  ignore(compare_runs(~step_limit, ~fresh, input));
  Compared;
};

/* What `run` finds for a program and its edit */
let with_edit = (~run, scenario, path: string): outcome => {
  let load = () => scenario == Last ? parse(path) : parse_text(fixture);
  let edited = ((parsed: MakeTerm.t, ids) as program) =>
    Option.map(
      ((target, from, to_)) =>
        (
          scenario == Structural
            ? "2 -> (2 + 1)" : describe(from) ++ " -> " ++ describe(to_),
          {
            original: parsed.term,
            edited: edit(scenario, ~target, ~to_, parsed.term),
            ids,
          },
        ),
      literal(scenario, program),
    );
  let fresh = () =>
    switch (load()) {
    | Some(program) =>
      switch (edited(program)) {
      | Some((_, input)) => input
      | None => failwith("perf_incr: a second parse differs")
      }
    | None => failwith("perf_incr: a second parse failed")
    };
  try(
    switch (load()) {
    | None => Unparsed
    | Some(program) =>
      switch (edited(program)) {
      | None => NoLiteral
      | Some((literal, input)) =>
        try(run(~literal, ~fresh, input)) {
        | Differs(difference) =>
          Mismatch({
            edit: literal,
            difference,
          })
        }
      }
    }
  ) {
  | Unmeasured(outcome) => outcome
  | e => Failed(Printexc.to_string(e))
  };
};

let status = outcome =>
  switch (outcome) {
  | Compared
  | Measured(_) => "ok"
  | NoLiteral => "no-literal"
  | ZeroSteps => "zero-steps"
  | OverLimit => "over-limit"
  | Unparsed => "unparsed"
  | Indeterminate => "indet"
  | FailedTest => "failed-test"
  | Mismatch({ difference: { what, _ }, _ }) => "mismatch: " ++ what
  | Failed(msg) => "error: " ++ msg
  };

let json_of_outcome = (path: string, outcome: outcome): Yojson.Safe.t => {
  let floats = (f: rep => float, reps) =>
    `List(List.map(r => `Float(f(r)), reps));
  `Assoc(
    [("program", `String(path)), ("status", `String(status(outcome)))]
    @ (
      switch (outcome) {
      | Measured({ literal, reps, counts: r }) => [
          ("literal", `String(literal)),
          ("statics", `Int(r.statics)),
          ("prev_steps", `Int(r.prev_steps)),
          ("scratch_steps", `Int(r.scratch_steps)),
          ("incr_steps", `Int(r.incr_steps)),
          ("reused_entries", `Int(r.reused_entries)),
          ("reused_nodes", `Int(r.reused_nodes)),
          ("scratch_ms", floats(r => r.scratch_ms, reps)),
          ("incr_ms", floats(r => r.incr_ms, reps)),
        ]
      | Mismatch({ edit, difference }) => [
          ("literal", `String(edit)),
          ("difference", `String(difference.detail)),
        ]
      | Compared
      | NoLiteral
      | ZeroSteps
      | OverLimit
      | Unparsed
      | Indeterminate
      | FailedTest
      | Failed(_) => []
      }
    ),
  );
};

/* Same limit as the work counter (perf_work.re). */
let default_step_limit = 20_000_000;

/* For the smoke tests (test_perf_incr.py): evaluate two programs from
   scratch and say whether their results agree as check_results compares
   them: "same" on stdout and exit 0 if so, what differs, "different" and
   exit 1 if not. The output, not just the code, is the verdict: an uncaught
   exception exits nonzero too. */
let same_result_of_files = (a: string, b: string) => {
  let run = path =>
    switch (parse(path)) {
    | Some((parsed, ids)) =>
      let (results, _, _) =
        timed_evaluation(
          ~step_limit=default_step_limit,
          ~prev=IncrEval.empty,
          StandaloneProgram.prepare(parsed.term),
        );
      (ids, results);
    | None => failwith("perf_incr: cannot parse " ++ path)
    };
  let (ids, results) = run(a);
  let (other_ids, other_results) = run(b);
  switch (check_results(ids, other_ids, results, other_results)) {
  | ()
  /* They agree, on a program that the report does not time. */
  | exception (Unmeasured(Indeterminate | FailedTest)) =>
    print_endline("same");
    exit(0);
  | exception (Differs({ what, detail })) =>
    print_endline(what ++ ": " ++ detail);
    print_endline("different");
    exit(1);
  };
};

/* --compare: exits with 1 if the two evaluations of a program differ, or could
   not be compared, which must not pass for agreement. The results of a program
   that ends unfinished or with a failing test are compared like any other. */
let compare_programs = (~step_limit, programs) => {
  let outcomes =
    List.map(
      ((scenario, path)) =>
        (path, with_edit(~run=compare_only(~step_limit), scenario, path)),
      programs,
    );
  let problems =
    List.filter_map(
      ((path, outcome)) =>
        switch (outcome) {
        | Mismatch({ edit, difference: { what, detail } }) =>
          Some(
            Printf.sprintf(
              "%s, after the edit %s, in the %s: %s",
              path,
              edit,
              what,
              detail,
            ),
          )
        | OverLimit
        | Unparsed
        | Failed(_) =>
          Some(
            Printf.sprintf("%s: not compared: %s", path, status(outcome)),
          )
        | Compared
        | Measured(_)
        | NoLiteral
        | ZeroSteps
        | Indeterminate
        | FailedTest => None
        },
      outcomes,
    );
  let compared =
    List.length(outcomes)
    - List.length(List.filter(((_, o)) => o == NoLiteral, outcomes));
  if (problems == []) {
    Printf.printf(
      "Incremental evaluation: %d programs give the same after an edit as from scratch.\n",
      compared,
    );
    exit(0);
  } else {
    Printf.printf(
      "Incremental evaluation FAILED for %d of %d programs. Evaluated again after an edit, with the cache of the run before it, they do not give what an evaluation from scratch gives, or could not be compared. See docs/performance.md, \"Stale results\".\n",
      List.length(problems),
      compared,
    );
    List.iter(p => print_endline("  " ++ p), problems);
    exit(1);
  };
};

let () = {
  switch (List.tl(Array.to_list(Sys.argv))) {
  | ["--same-result", a, b] => same_result_of_files(a, b)
  /* Only the comparison mode is special: leave any other argv untouched
     for the option parser below. */
  | _ => ()
  };
  let invalid_reps = () => {
    prerr_endline("perf_incr: --reps must be a positive integer");
    exit(2);
  };
  let compare_only = ref(false);
  let rec parse_args = ((reps, budget_ms, step_limit, out, paths)) =>
    fun
    | [] => (reps, budget_ms, step_limit, out, List.rev(paths))
    | ["--reps"] => invalid_reps()
    | ["--reps", n, ...rest] =>
      switch (int_of_string_opt(n)) {
      | Some(n) when n > 0 =>
        parse_args((n, budget_ms, step_limit, out, paths), rest)
      | Some(_)
      | None => invalid_reps()
      }
    | ["--compare", ...rest] => {
        compare_only := true;
        parse_args((reps, budget_ms, step_limit, out, paths), rest);
      }
    | ["--budget-ms", n, ...rest] =>
      parse_args((reps, float_of_string(n), step_limit, out, paths), rest)
    | ["--step-limit", n, ...rest] =>
      parse_args((reps, budget_ms, int_of_string(n), out, paths), rest)
    | ["--out", path, ...rest] =>
      parse_args((reps, budget_ms, step_limit, Some(path), paths), rest)
    | [path, ...rest] =>
      parse_args(
        (reps, budget_ms, step_limit, out, [path, ...paths]),
        rest,
      );
  let (reps, budget_ms, step_limit, out, roots) =
    parse_args(
      /* Standalone runs check repeatability. The PR report passes --reps. */
      (3, 1000.0, default_step_limit, None, []),
      List.tl(Array.to_list(Sys.argv)),
    );
  List.iter(
    root =>
      if (!Sys.file_exists(root)) {
        Printf.eprintf("perf_incr: %s does not exist\n%!", root);
        exit(2);
      },
    roots,
  );
  let programs =
    List.map(path => (Last, path), List.concat_map(find_programs, roots))
    @ [
      (Early, "generated/early-literal"),
      (Structural, "generated/structural"),
    ];
  if (compare_only^) {
    compare_programs(~step_limit, programs);
  };
  let results =
    programs
    |> List.map(((scenario, path)) => {
         /* the path first, so a hang or crash names the program */
         Printf.eprintf("%s: %!", path);
         let outcome =
           with_edit(
             ~run=measure(~reps, ~budget_ms, ~step_limit),
             scenario,
             path,
           );
         Printf.eprintf(
           "%s\n%!",
           switch (outcome) {
           | Measured({ reps, counts, _ }) =>
             Printf.sprintf(
               "%d steps from scratch, %d incremental (%d reps)",
               counts.scratch_steps,
               counts.incr_steps,
               List.length(reps),
             )
           | Mismatch({ edit, difference }) =>
             Printf.sprintf(
               "%s, after %s: %s",
               status(outcome),
               edit,
               difference.detail,
             )
           | Compared
           | NoLiteral
           | ZeroSteps
           | OverLimit
           | Unparsed
           | Indeterminate
           | FailedTest
           | Failed(_) => status(outcome)
           },
         );
         json_of_outcome(path, outcome);
       });
  let json =
    `Assoc([
      ("reps", `Int(reps)),
      ("budget_ms", `Float(budget_ms)),
      ("step_limit", `Int(step_limit)),
      ("programs", `List(results)),
    ]);
  /* stdout is not ours alone (the slow parser logs to it) */
  switch (out) {
  | None => print_endline(Yojson.Safe.pretty_to_string(json))
  | Some(path) =>
    let oc = open_out_bin(path);
    output_string(oc, Yojson.Safe.pretty_to_string(json));
    close_out(oc);
  };
};
