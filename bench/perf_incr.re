/* Incremental re-evaluation against evaluation from scratch, for the
   performance report: for each program named on the command line, its last
   numeric or string literal is edited in place, every id kept (as a text
   edit keeps them), and the edited program is evaluated both ways. What it
   measures, and how the report compares and flags it: docs/performance.md.

   Each program is set up as the CLI and the other harnesses set it up
   (StandaloneProgram.prepare), and parsed as perf_work.re parses it. A
   tutorial lesson (.hzt) is its @solution, or its @code if it has none.

   Per program, each rep:
   - evaluates the unedited program from scratch, untimed: its cache is
     the `prev` an edit starts from;
   - from scratch: evaluates the edited program with no cache, timed;
   - incremental: evaluates the edited program with that cache, timed, as
     the eval worker does: the reuse pre-pass (ReusePass.reuse_pass, also
     timed on its own), then the evaluation, handed the pass's result.
   Each evaluation gets a program of its own, parsed afresh (the unedited
   program and its edit sharing ids, as an edit keeps them), and its own
   statics, untimed. Statics.mk is memoized on its input, so evaluating one
   parse twice would hand both runs the same objects, and a memo keyed on
   them (a hash, a comparison) would carry over from one run to the next,
   which never happens in the eval worker: its requests arrive
   deserialized, as new objects. Reps stop at --reps, or once a
   program has taken --budget-ms of wall time, parsing and statics
   included (they cost more than the evaluations on most programs), with
   at least one rep. The steps (the trampoline's,
   as perf_work counts them) and the reused entries are counts: the same in
   every rep and on every machine.

   Usage: node --expose-gc --stack-size=8192 perf_incr.bc.js
            [--reps N] [--budget-ms MS] [--step-limit N] [--out FILE]
            FILE_OR_DIR...
   Directories are searched recursively for .hz and .hzt files. */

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

let parse = (path: string): option(Exp.t) => {
  let text = read_file(path);
  let text =
    Filename.check_suffix(path, ".hzt") ? lesson_program(text) : text;
  text
  |> Util.StringUtil.trim_leading
  |> PersistentZipper.parse_text(~source="perf_incr", ~root=Exp)
  |> Option.map(z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term);
};

/* --- The edit --- */

/* The literal the edit changes, and what it becomes: the same type, so the
   edited program typechecks as the original did. Bool is not one: there
   are two of them, and a flipped condition is a different program rather
   than a different value. */
let bumped = (a: Atom.t): option(Atom.t) =>
  switch (a) {
  | Int(n) => Some(Int(Util.Bigint.(n + of_int(1))))
  | SInt(n) => Some(SInt(n + 1))
  | Nat(n) => Some(Nat(Util.Bigint.(n + of_int(1))))
  | Float(f) => Some(Float(f +. 1.0))
  | String(s) => Some(String(s ++ "!"))
  | Bool(_) => None
  };

/* The last literal in source order (map_term visits a term before its
   children, and children left to right) that bumped can change. */
let last_literal = (exp: Exp.t): option((Id.t, Atom.t, Atom.t)) => {
  let found = ref(None);
  let f_exp = (continue, e: Exp.t): Exp.t => {
    switch (e.term) {
    | Atom(a) =>
      switch (bumped(a)) {
      | Some(a') => found := Some((Exp.rep_id(e), a, a'))
      | None => ()
      }
    /* every other form is, by definition, not a literal: one added later
       is not either (and map_term still visits its children) */
    | _ => ()
    };
    continue(e);
  };
  ignore(TermBase.Exp.map_term(~f_exp, exp));
  found^;
};

/* exp with the literal at target replaced, every id kept */
let edit = (~target: Id.t, ~to_: Atom.t, exp: Exp.t): Exp.t => {
  let f_exp = (continue, e: Exp.t): Exp.t =>
    switch (e.term) {
    | Atom(_) when Id.equal(Exp.rep_id(e), target) => {
        ...e,
        term: Atom(to_),
      }
    /* not the literal, whatever form it is: keep it, and look inside */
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

exception Over_limit;

/* From scratch, under the limit: the cache it leaves and its steps. */
let evaluate = (~step_limit, ~prev=?, exp: Exp.t) => {
  let (elab, eval_info) = StandaloneProgram.prepare(exp);
  switch (
    Evaluator.evaluate_counting_work_limited(
      ~step_limit,
      ~prev?,
      ~eval_info,
      ~env,
      elab,
    )
  ) {
  | None => raise(Over_limit)
  | Some(((_, state), steps)) => (state.incr_eval, steps)
  };
};

type rep = {
  scratch_ms: float,
  /* the reuse pre-pass and the evaluation */
  incr_ms: float,
  /* the pre-pass alone */
  pass_ms: float,
  scratch_steps: int,
  /* top-level entries the pre-pass found reusable */
  reused_entries: int,
  /* the nodes under them, whose evaluation the cache skips */
  reused_nodes: int,
  statics: int,
  /* the unedited program's from-scratch steps, as its cache records them */
  prev_steps: int,
};

let timed = (f: unit => 'a): ('a, float) => {
  gc();
  let t0 = now();
  let x = f();
  (x, now() -. t0);
};

/* fresh() parses the program again: (the unedited program, its edit),
   sharing ids, and new ones each time. */
let rep = (~step_limit, ~fresh: unit => (Exp.t, Exp.t)): rep => {
  let (original, edited) = fresh();
  let (prev, _) = evaluate(~step_limit, original);
  let (_, other_edited) = fresh();
  let ((_, scratch_steps), scratch_ms) =
    timed(() => evaluate(~step_limit, other_edited));
  /* not evaluate: the pre-pass is timed on its own, and handed to the
     evaluation as the worker hands it (WorkerServer.start_evaluation) */
  let (elab, eval_info) = StandaloneProgram.prepare(edited);
  gc();
  let t0 = now();
  let stream = ReusePass.reuse_pass(~prev, ~eval_info, ~env, elab);
  let t1 = now();
  let evaluation =
    Evaluator.start_yielding_evaluation(
      ~prev,
      ~eval_info,
      ~env,
      ~reuse_stream=stream,
      elab,
    );
  let completed =
    switch (Evaluator.run_yielding_slice(~step_budget=step_limit, evaluation)) {
    | EvaluationCompleted(_) => true
    | EvaluationYielded(_) => false
    };
  let t2 = now();
  if (!completed) {
    raise(Over_limit);
  };
  {
    scratch_ms,
    incr_ms: t2 -. t0,
    pass_ms: t1 -. t0,
    scratch_steps,
    reused_entries: Id.Map.length(stream.entries),
    reused_nodes: List.length(IncrEval.visible_ids(stream)),
    statics: Id.Map.length(eval_info.statics),
    prev_steps: prev.steps,
  };
};

type outcome =
  | Measured({
      literal: string,
      reps: list(rep),
      incr_steps: int,
    })
  | NoLiteral
  | OverLimit
  | Unparsed
  | Failed(string);

let measure = (~reps, ~budget_ms, ~step_limit, path: string): outcome =>
  try(
    switch (parse(path)) {
    | None => Unparsed
    | Some(original) =>
      switch (last_literal(original)) {
      | None => NoLiteral
      | Some((_, from, to_)) =>
        let fresh = () =>
          switch (
            Option.bind(parse(path), e =>
              Option.map(l => (e, l), last_literal(e))
            )
          ) {
          | Some((original, (target, _, to_))) => (
              original,
              edit(~target, ~to_, original),
            )
          | None => failwith("perf_incr: a second parse differs")
          };
        let start = now();
        let rec go = acc =>
          if (List.length(acc) >= reps
              || acc != []
              && now()
              -. start >= budget_ms) {
            List.rev(acc);
          } else {
            go([rep(~step_limit, ~fresh), ...acc]);
          };
        let measured = go([]);
        /* The steps of the incremental run, untimed, on a parse of their
           own: they need the counting evaluation, which runs its own
           pre-pass. */
        let (original, edited) = fresh();
        let (prev, _) = evaluate(~step_limit, original);
        let (_, incr_steps) = evaluate(~step_limit, ~prev, edited);
        Measured({
          literal: describe(from) ++ " -> " ++ describe(to_),
          reps: measured,
          incr_steps,
        });
      }
    }
  ) {
  | Over_limit => OverLimit
  | e => Failed(Printexc.to_string(e))
  };

let json_of_outcome = (path: string, outcome: outcome): Yojson.Safe.t => {
  let floats = (f: rep => float, reps) =>
    `List(List.map(r => `Float(f(r)), reps));
  let status =
    switch (outcome) {
    | Measured(_) => "ok"
    | NoLiteral => "no-literal"
    | OverLimit => "over-limit"
    | Unparsed => "unparsed"
    | Failed(msg) => "error: " ++ msg
    };
  `Assoc(
    [("program", `String(path)), ("status", `String(status))]
    @ (
      switch (outcome) {
      | Measured({literal, reps, incr_steps}) =>
        let r = List.hd(reps);
        [
          ("literal", `String(literal)),
          ("statics", `Int(r.statics)),
          ("prev_steps", `Int(r.prev_steps)),
          ("scratch_steps", `Int(r.scratch_steps)),
          ("incr_steps", `Int(incr_steps)),
          ("reused_entries", `Int(r.reused_entries)),
          ("reused_nodes", `Int(r.reused_nodes)),
          ("scratch_ms", floats(r => r.scratch_ms, reps)),
          ("incr_ms", floats(r => r.incr_ms, reps)),
          ("pass_ms", floats(r => r.pass_ms, reps)),
        ];
      | NoLiteral
      | OverLimit
      | Unparsed
      | Failed(_) => []
      }
    ),
  );
};

/* Under the work counter's limit (perf_work.re): every program in the
   corpus finishes well inside it, and a run costs three evaluations a rep. */
let default_step_limit = 20_000_000;

let () = {
  let rec parse_args = ((reps, budget_ms, step_limit, out, paths)) =>
    fun
    | [] => (reps, budget_ms, step_limit, out, List.rev(paths))
    | ["--reps", n, ...rest] =>
      parse_args(
        (int_of_string(n), budget_ms, step_limit, out, paths),
        rest,
      )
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
      (5, 1000.0, default_step_limit, None, []),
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
  let results =
    List.concat_map(find_programs, roots)
    |> List.map(path => {
         /* the path first, so a hang or crash names the program */
         Printf.eprintf("%s: %!", path);
         let outcome = measure(~reps, ~budget_ms, ~step_limit, path);
         Printf.eprintf(
           "%s\n%!",
           switch (outcome) {
           | Measured({reps, incr_steps, _}) =>
             let r = List.hd(reps);
             Printf.sprintf(
               "%d steps from scratch, %d incremental (%d reps)",
               r.scratch_steps,
               incr_steps,
               List.length(reps),
             );
           | NoLiteral => "no literal to edit"
           | OverLimit => "over the step limit"
           | Unparsed => "did not parse"
           | Failed(msg) => msg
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
