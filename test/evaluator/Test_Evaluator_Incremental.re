open Alcotest;
open Language;
open Haz3lcore;
open Test_Evaluator_Prelude;

/* Tests for the incremental evaluator. Exercises the three key mechanisms:
 * reuse when the elaboration is unchanged, invalidation when a co-ctx
 * dependency is dirtied, and replay of captured probe samples.
 *
 * CRITICAL (why these tests don't just call parse_exp twice):
 *
 *   parse_exp mints fresh Id.t values for every token on every call. So
 *   parsing "let b = 2" and then "let b = 5" gives two Exp.t trees whose
 *   id spaces are disjoint, and `reuse_check` — which is keyed by id —
 *   never finds an entry in the prev map. That means tests that parse
 *   their "edited" variants are NOT actually exercising incremental
 *   reuse or dirty propagation; they just run two unrelated evaluations
 *   and check the second's answer, which succeeds even if the incremental
 *   machinery is completely broken.
 *
 *   The real UI preserves ids across edits via the Zipper: a text edit
 *   changes only the ids of the touched tokens, leaving all surrounding
 *   tile/token ids intact. We simulate that here with `replace_int_lit`,
 *   which walks a parsed Exp.t and replaces an Atom(Int(n)) payload
 *   in-place while keeping the surrounding IdTagged annotations untouched.
 *
 *   Tests that claim to exercise reuse / dirtying also check what the
 *   second run notes that it reused, so we can't silently regress into the
 *   "disjoint id spaces" failure mode again. */

/* Statics.mk now returns the info_map AND the elaborated expression
 * together (Elaborator.re was merged into statics on dev), so we always
 * grab both at once. */
let statics_and_elab = StandaloneProgram.statics_and_elab;

/* Run the incremental evaluator end-to-end, returning the evaluated Exp.t,
 * final EvaluatorState, and resulting incr_eval map (for test-readability we
 * surface the incr map separately even though it also lives in state). */
let eval_incr =
    (~prev: EvaluatorState.incr_eval=IncrEval.empty, exp: Exp.t)
    : (Exp.t, EvaluatorState.t, EvaluatorState.incr_eval) => {
  let (elab, eval_info) = StandaloneProgram.prepare(exp);
  let (result, state) =
    Evaluator.evaluate(~prev, ~eval_info, ~env=Builtins.env_init, elab);
  (result, state, state.incr_eval);
};

/* The batches of results that the page gets when the worker evaluates `exp` in
 * slices of `step_budget`, including reuse as it happens;
 * and the info map, and all that is finished at the end. */
let eval_in_batches =
    (~step_budget: int, ~prev: EvaluatorState.incr_eval, exp: Exp.t)
    : (
        StaticsBase.Map.t,
        list(IncrEval.outbox(EvaluatorState.t)),
        EvaluatorState.incr_eval,
      ) => {
  let (info_map, elab) = statics_and_elab(exp);
  let eval_info = StandaloneProgram.eval_info(info_map);
  let env = Builtins.env_init;
  let rec go = (batches, evaluation) => {
    let slice = Evaluator.run_yielding_slice(~step_budget, evaluation);
    let batch = Evaluator.drain_streaming_outbox(evaluation);
    let batches = [batch, ...batches];
    switch (slice) {
    | EvaluationYielded(evaluation) => go(batches, evaluation)
    | EvaluationCompleted((_, state)) => (
        info_map,
        List.rev(batches),
        state.incr_eval,
      )
    };
  };
  Evaluator.start_yielding_evaluation(~prev, ~eval_info, ~env, elab)
  |> go([]);
};

/* Replace Atom(Int(from)) with Atom(Int(to_)) everywhere in `exp`,
 * preserving the IdTagged annotation on every node (including on the
 * edited leaf itself — only the payload integer changes, the id stays).
 * This simulates a single-token text edit as the Zipper would produce it,
 * which is the only way to exercise true incremental reuse in tests. */
let replace_int_lit = (~from: int, ~to_: int, ~to_id=?, exp: Exp.t): Exp.t => {
  let f_exp = (continue, e: Exp.t): Exp.t =>
    switch (e.term) {
    | Atom(Int(n))
        when String.equal(Bigint.to_string(n), Int.to_string(from)) =>
      let new_term: Exp.term = Atom(Int(Bigint.of_int(to_)));
      {
        annotation: Option.value(~default=e.annotation, to_id),
        term: new_term,
      };
    | _ => continue(e)
    };
  TermBase.Exp.map_term(~f_exp, exp);
};

/* Simulates a structural edit that removes a let-wrapper while preserving
 * the ids of the body. Walks `exp` and replaces every
 *   Let(_, def, body)   where def is the int literal `rhs_val`
 * with `body` itself. The body's IdTagged annotation is untouched, so its
 * subtree retains the same ids it had inside the original Let.
 *
 * Pairs with replace_int_lit to give us TWO kinds of id-preserving edits:
 * - leaf edit (replace_int_lit): a single token mutates in place
 * - structural edit (strip_let_with_int_rhs): a wrapper is added/removed
 *   around an unchanged body
 *
 * The "added" direction is just: parse the WITH-wrapper version, derive the
 * WITHOUT-wrapper version by stripping, then run prev=without, curr=with. */
let strip_let_with_int_rhs = (~rhs_val: int, exp: Exp.t): Exp.t => {
  let rec go = (e: Exp.t): Exp.t => {
    let f_exp = (continue, e: Exp.t): Exp.t =>
      switch (e.term) {
      | Let(_, def, body)
          when
            switch (def.term) {
            | Atom(Int(n)) =>
              String.equal(Bigint.to_string(n), Int.to_string(rhs_val))
            | _ => false
            } =>
        go(body)
      | _ => continue(e)
      };
    TermBase.Exp.map_term(~f_exp, e);
  };
  go(exp);
};

/* A non-empty incremental map after a run of a non-trivial program. */
let test_populates_entries = () => {
  let src = "let x = 1 + 2 in let y = x + 10 in y";
  let exp = parse_exp(src);
  let (_, _, incr) = eval_incr(exp);
  check(
    bool,
    "Incremental map is non-empty after a fresh run",
    true,
    !IncrEval.is_empty(incr),
  );
};

let eval_info_of_statics = StandaloneProgram.eval_info;

/* What a run reused, as it notes it: an expression reused as a whole is there,
 * and not what is inside it (frozen_ids has that too). */
let has_reuse = (incr: EvaluatorState.incr_eval): bool =>
  !Id.Map.is_empty(incr.reused);

/* add_stream merges from the smaller side, but the side must not show: either
   way the stream's entry is the one kept. The number is the state of the
   entry, saying which cache it came from. */
let test_add_stream_keeps_the_streams_entry = () => {
  let ids = List.init(5, ~f=_ => Id.mk());
  let cache = (state: int, ids): IncrEval.t(int) =>
    List.fold_left(ids, ~init=IncrEval.empty, ~f=(cache, id) =>
      IncrEval.add_entry(
        id,
        IncrEval.{
          prev_program_term: parse_exp("1"),
          prev_ascribed: None,
          prev_reuse_map: empty_reuse_map,
          prev_probe_targets: ProbeTargets(SubexpProbeTargets.empty),
          value: parse_exp("1"),
          state,
        },
        cache,
      )
    );
  let states = (~stream, incr) => {
    let merged = IncrEval.add_stream(stream, incr);
    List.map(ids, ~f=id =>
      Option.map(Id.Map.find(merged.entries, id), ~f=entry => entry.state)
    );
  };
  let shared = List.take(ids, 1);
  check(
    list(option(int)),
    "into a larger cache",
    [Some(1), Some(0), Some(0), Some(0), Some(0)],
    states(~stream=cache(1, shared), cache(0, ids)),
  );
  check(
    list(option(int)),
    "into a smaller cache",
    [Some(1), Some(1), Some(1), Some(1), Some(1)],
    states(~stream=cache(1, ids), cache(0, shared)),
  );
};

/* The same for append and the probes: newest sample first, and shifted onto
   the base's timeline, whichever state holds more of them. */
let test_append_keeps_the_order_of_samples = () => {
  let ids = List.init(5, ~f=_ => Id.mk());
  let state = (~step_count: int, step: int, ids): EvaluatorState.t => {
    ...EvaluatorState.empty,
    step_count,
    probes:
      List.fold_left(ids, ~init=Sample.Log.empty, ~f=(probes, id) =>
        Sample.Log.add(
          Sample.mk(
            ~step_start=step,
            ~step_end=step + 1,
            id,
            parse_exp("1"),
            Environment.empty,
            CallStack.empty,
            Sample.empty_capture_spec,
          ),
          probes,
        )
      ),
  };
  let steps = (base, ext) => {
    let joined = EvaluatorState.append(base, ext);
    let probes = EvaluatorState.get_probes(joined);
    let display = EvaluatorState.finalized_probes(joined);
    let bounds = map =>
      List.map(ids, ~f=id =>
        Id.Map.find_exn(map, id)
        |> List.map(~f=(s: Sample.t) => (s.step_start, s.step_end))
      );
    check(
      list(list(pair(int, int))),
      "display order",
      bounds(Sample.Map.finalize(probes)),
      bounds(display),
    );
    bounds(probes);
  };
  let earlier = [(1, 2)];
  let shifted = [(12, 13)];
  let later = [(2, 3)];
  let shared = List.take(ids, 1);
  check(
    list(list(pair(int, int))),
    "to a larger state",
    [shifted @ earlier, earlier, earlier, earlier, earlier],
    steps(state(~step_count=10, 1, ids), state(~step_count=5, 2, shared)),
  );
  check(
    list(list(pair(int, int))),
    "to a smaller state",
    [shifted @ earlier, shifted, shifted, shifted, shifted],
    steps(state(~step_count=10, 1, shared), state(~step_count=5, 2, ids)),
  );
  check(
    list(list(pair(int, int))),
    "to a smaller state, on the same timeline",
    [later @ earlier, later, later, later, later],
    steps(state(~step_count=0, 1, shared), state(~step_count=5, 2, ids)),
  );
};

/* The newest theorem comes first. */
let test_append_keeps_the_order_of_theorems = () => {
  let state = (names): EvaluatorState.t => {
    ...EvaluatorState.empty,
    theorems:
      List.map(names, ~f=name =>
        (Id.mk(), name, Environment.empty, parse_exp("1"))
      )
      |> Util.JoinList.of_list,
  };
  let names = (base, ext) =>
    EvaluatorState.(get_theorems(append(state(base), state(ext))))
    |> List.map(~f=((_, name, _, _)) => name);
  check(
    list(string),
    "to one",
    ["c", "b", "a"],
    names(["a"], ["b", "c"]),
  );
  check(
    list(string),
    "of one",
    ["c", "b", "a"],
    names(["a", "b"], ["c"]),
  );
};

/* A sample outside of all calls stands for those inside of calls that come
   after it, also when it came with another state. */
let test_append_keeps_dominance = () => {
  let id = Id.mk();
  let sample = (step, call_stack) =>
    Sample.mk(
      ~step_start=step,
      ~step_end=step,
      id,
      parse_exp("1"),
      Environment.empty,
      call_stack,
      Sample.empty_capture_spec,
    );
  let in_call =
    CallStack.add_entry(
      CallStack.empty,
      {
        id: Id.mk(),
        name: None,
        fn_def_id: None,
      },
    );
  let log = samples =>
    List.fold_left(samples, ~init=Sample.Log.empty, ~f=(log, sample) =>
      Sample.Log.add(sample, log)
    );
  let steps = log =>
    Id.Map.find_exn(Sample.Log.to_map(log), id)
    |> List.map(~f=(s: Sample.t) => s.step_start);
  let outside = log([sample(1, CallStack.empty)]);
  let inside = log([sample(2, in_call), sample(3, in_call)]);
  let later = sample(4, in_call);
  check(
    list(int),
    "inside calls",
    [4, 3, 2],
    steps(Sample.Log.add(later, inside)),
  );
  List.iter(
    [
      ("the first has it", outside, inside, [3, 2, 1]),
      ("the last has it", inside, outside, [1, 3, 2]),
    ],
    ~f=((msg, first, last, expected)) =>
    check(
      list(int),
      msg,
      expected,
      steps(Sample.Log.add(later, Sample.Log.append(first, last))),
    )
  );
};

/* Sample.Log.add and Sample.Log.append match the list-of-samples model with
   ascription dominance, whichever side is larger. */
let qcheck_sample_log_matches_map = {
  let ids = Array.init(4, ~f=_ => Id.mk());
  let exp = parse_exp("1");
  let in_call =
    CallStack.add_entry(
      CallStack.empty,
      {
        id: Id.mk(),
        name: None,
        fn_def_id: None,
      },
    );
  let mk_sample = (probe, step, outside) =>
    Sample.mk(
      ~step_start=step,
      ~step_end=step,
      ids[probe],
      exp,
      Environment.empty,
      outside ? CallStack.empty : in_call,
      Sample.empty_capture_spec,
    );
  let add_all = (items, log) =>
    List.fold_left(items, ~init=log, ~f=(log, (probe, step, outside)) =>
      Sample.Log.add(mk_sample(probe, step, outside), log)
    );
  /* Reference model: RAW newest-first list per probe id, scanning for an
     empty call stack on every add. */
  let model_add = (map, (probe, step, outside)) => {
    let existing = Id.Map.find(map, ids[probe]) |> Option.value(~default=[]);
    let dominated = !outside && List.exists(existing, ~f=((_, o)) => o);
    dominated
      ? map
      : Id.Map.set(
          map,
          ~key=ids[probe],
          ~data=[(step, outside), ...existing],
        );
  };
  let model_of = items =>
    List.fold_left(items, ~init=Id.Map.empty, ~f=model_add);
  let model_append = (first, last) =>
    Id.Map.merge_skewed(first, last, ~combine=(~key as _, f, l) => l @ f);
  let shown = (log: Sample.Log.t) =>
    Sample.Log.to_map(log)
    |> Id.Map.to_alist
    |> List.map(~f=((id, ss)) =>
         (
           id,
           List.map(ss, ~f=(s: Sample.t) =>
             (s.step_start, List.is_empty(s.call_stack))
           ),
         )
       );
  let same = (model, log) =>
    List.equal(
      Tuple2.equal(
        ~eq1=Id.equal,
        ~eq2=List.equal(Tuple2.equal(~eq1=Int.equal, ~eq2=Bool.equal)),
      ),
      Id.Map.to_alist(model),
      shown(log),
    );
  let expected = (a, b, c, tail) =>
    List.fold_left(
      tail,
      ~init=
        model_append(model_append(model_of(a), model_of(b)), model_of(c)),
      ~f=model_add,
    );
  /* Grouping joins and saving the log both preserve which later samples survive. */
  let joins_match_lists = ((a, b, c, tail)) => {
    let log = items => add_all(items, Sample.Log.empty);
    let (la, lb, lc) = (log(a), log(b), log(c));
    let left = Sample.Log.append(Sample.Log.append(la, lb), lc);
    let right = Sample.Log.append(la, Sample.Log.append(lb, lc));
    let saved = Sample.Log.t_of_sexp(Sample.Log.sexp_of_t(left));
    let want = expected(a, b, c, tail);
    let agrees = joined => same(want, add_all(tail, joined));
    agrees(left) && agrees(right) && agrees(saved);
  };
  let batch = QCheck.(list_small(triple(int_bound(3), nat_small, bool)));
  QuickAndSlow.law(
    ~quick=20,
    ~count=500,
    "Sample.Log matches list append and dominance",
    QCheck.quad(batch, batch, batch, batch),
    joins_match_lists,
  );
};

/* The tests of append(first, last) are those of `first`, then those of `last`,
   where a test in both moves to the end and keeps its earlier reports before
   the later ones: what adding the reports of `last` one by one gives, the
   definition checked here. The two sizes vary so that each side is at times
   the larger one. A report is told by its hint. */
let qcheck_append_keeps_the_order_of_tests = {
  let ids = Array.init(8, ~f=_ => Id.mk());
  let exp = parse_exp("1");
  let extend_all = (reports, tests: TestMap.t): TestMap.t =>
    List.fold_left(reports, ~init=tests, ~f=(tests, (test, hint)) =>
      TestMap.extend(
        (
          ids[test],
          TestMap.{
            exp,
            status: Pass,
            hint: Some(Int.to_string(hint)),
          },
        ),
        tests,
      )
    );
  /* By the rule itself, over a list. */
  let model = reports =>
    List.fold_left(
      reports,
      ~init=[],
      ~f=(tests, (test, hint)) => {
        let earlier =
          List.Assoc.find(tests, test, ~equal=Int.equal)
          |> Option.value(~default=[]);
        List.Assoc.remove(tests, test, ~equal=Int.equal)
        @ [(test, earlier @ [Some(Int.to_string(hint))])];
      },
    );
  let shown = (tests: TestMap.t) =>
    List.map(TestMap.to_list(tests), ~f=((id, reports)) =>
      (id, List.map(reports, ~f=(r: TestMap.instance_report) => r.hint))
    );
  let runs = QCheck.(list_small(pair(int_bound(7), nat_small)));
  QuickAndSlow.law(
    ~quick=50,
    ~count=500,
    "append gives the tests that adding them one by one gives",
    QCheck.triple(runs, runs, runs),
    ((a, b, c)) => {
      let tests = extend_all(_, TestMap.empty);
      let expected =
        List.map(model(a @ b @ c), ~f=((test, hints)) =>
          (ids[test], hints)
        );
      let same = tests =>
        List.equal(
          Tuple2.equal(
            ~eq1=Id.equal,
            ~eq2=List.equal(Option.equal(String.equal)),
          ),
          expected,
          shown(tests),
        );

      same(tests(a @ b @ c))
      && same(
           TestMap.append(TestMap.append(tests(a), tests(b)), tests(c)),
         )
      && same(
           TestMap.append(tests(a), TestMap.append(tests(b), tests(c))),
         )
      && same(TestMap.t_of_sexp(TestMap.sexp_of_t(tests(a @ b @ c))));
    },
  );
};

let directly_reused = (id: Id.t, incr: EvaluatorState.incr_eval): bool =>
  Id.Map.mem(incr.reused, id);

/* The definition of the nth (from 0) `let` in a chain of top-level lets. */
let nth_top_level_rhs = (n, exp: Exp.t): Exp.t => {
  let rec go = (depth, e: Exp.t) =>
    switch (e.term) {
    | Let(_, rhs, _) when depth == n => rhs
    | Let(_, _, body) => go(depth + 1, body)
    | _ => failwith("nth_top_level_rhs: fewer top-level lets")
    };
  go(0, exp);
};

let rerun = (~prev: EvaluatorState.incr_eval, exp): EvaluatorState.incr_eval => {
  let (_, _, incr) = eval_incr(~prev, exp);
  incr;
};

let frozen_ids_for =
    (~prev: EvaluatorState.incr_eval, exp: Exp.t): list(Id.t) =>
  IncrEval.frozen_ids(rerun(~prev, exp));

/* Running twice with the SAME Exp.t (so ids are identical): the second run
 * should reuse lots of entries. Without replace_int_lit / id preservation
 * this works for the wrong reason (parse_exp twice on the same string
 * produces disjoint ids) — but feeding the SAME exp twice avoids that,
 * and the `reused` assertion below pins reuse actually firing. */
let test_reuse_same_program = () => {
  let src = "let x = 1 + 2 in let y = x + 10 in y";
  let exp = parse_exp(src);
  let (r1, _, incr1) = eval_incr(exp);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp);
  check(dhexp_typ, "Reuse preserves the result value", r1, r2);
  check(
    bool,
    "Second run actually reused entries (reused list non-empty)",
    true,
    has_reuse(incr2),
  );
};

let test_reuses_root_without_descending = () => {
  let exp = parse_exp("let x = 1 + 2 in let y = x + 10 in y");
  let (_, _, prev) = eval_incr(exp);
  let root_id = Exp.rep_id(snd(statics_and_elab(exp)));
  check(
    list(testable(Id.pp, Id.equal)),
    "only the root is noted as reused",
    [root_id],
    Id.Map.keys(rerun(~prev, exp).reused),
  );
};

/* The definition of z runs again, since the number in it changed. What comes
 * after the definition of a and b is reused too, though which value the pattern
 * takes apart is known only once that has been evaluated, or reused. */
let test_reuses_after_a_miss = () => {
  let exp =
    parse_exp(
      "let z = 100 in let (a, b) = (fun x -> (x, 2))(1) in let c = a + b in let d = c * 2 in (z, d)",
    );
  let (_, _, prev) = eval_incr(exp);
  let edited = replace_int_lit(~from=100, ~to_=200, exp);
  let incr = rerun(~prev, edited);
  let reused = n =>
    directly_reused(Exp.rep_id(nth_top_level_rhs(n, edited)), incr);
  check(
    list(bool),
    "which definitions are reused",
    [false, true, true, true],
    [reused(0), reused(1), reused(2), reused(3)],
  );
};

/* The stream tells the editor what was reused before the evaluation ends, and
 * all of it by then. */
let test_streams_what_is_reused = () => {
  let exp1 =
    parse_exp("let x = 1 + 2 in let y = x + 10 in let z = y + 100 in z");
  let (_, _, prev) = eval_incr(exp1);
  let exp2 = replace_int_lit(~from=100, ~to_=200, exp1);
  let (info_map, elab) = statics_and_elab(exp2);
  let rec run = (streamed, evaluation) => {
    let result = Evaluator.run_yielding_slice(~step_budget=1, evaluation);
    let streamed =
      IncrEval.merge_outbox(
        Evaluator.drain_streaming_outbox(evaluation),
        streamed,
      );
    let mid_run = !Id.Map.is_empty(streamed.completed.reused);
    switch (result) {
    | EvaluationYielded(evaluation) =>
      let (mid_run_later, streamed, incr) = run(streamed, evaluation);
      (mid_run || mid_run_later, streamed, incr);
    | EvaluationCompleted((_, state)) => (false, streamed, state.incr_eval)
    };
  };
  let (mid_run, streamed, incr) =
    run(
      IncrEval.empty_outbox,
      Evaluator.start_yielding_evaluation(
        ~prev,
        ~eval_info=eval_info_of_statics(info_map),
        ~env=Builtins.env_init,
        elab,
      ),
    );
  let ids = (entries: EvaluatorState.incr_eval) =>
    Id.Map.keys(entries.reused);
  check(bool, "something is reused", true, has_reuse(incr));
  check(bool, "and streamed before the end", true, mid_run);
  check(
    list(testable(Id.pp, Id.equal)),
    "all that was reused is streamed",
    ids(incr),
    ids(streamed.completed),
  );
  let collected = StreamCollector.collect_stream_state(streamed, elab);
  check(
    bool,
    "each has its entry in what is shown meanwhile",
    true,
    List.for_all(ids(incr), ~f=Id.Map.mem(collected.incr_eval.entries)),
  );
};

let eval_with_targets =
    (~prev: EvaluatorState.incr_eval=IncrEval.empty, ~term, ~targets, ()) => {
  let (info_map, elab) = statics_and_elab(term);
  let eval_info = EvalInfo.of_info_map(~targets, ~probe_all=false, info_map);
  Evaluator.evaluate(~prev, ~eval_info, ~env=Builtins.env_init, elab);
};

let replace_first_u_plus_one = (exp: Exp.t): Exp.t => {
  let changed = ref(false);
  let f_exp = (continue, e: Exp.t): Exp.t =>
    if (changed^) {
      continue(e);
    } else {
      switch (e.term) {
      | BinOp(Operators.Int(Operators.Plus), lhs, rhs) =>
        switch (lhs.term, rhs.term) {
        | (Var("u"), Atom(Int(n)))
            when String.equal(Bigint.to_string(n), "1") =>
          changed := true;
          lhs;
        | _ => continue(e)
        }
      | _ => continue(e)
      };
    };
  TermBase.Exp.map_term(~f_exp, exp);
};

/* Shared driver for the probe-replay regression tests below. Parses `src`
 * (which uses ^^probe syntax), evaluates it fresh, applies `edit` (an
 * id-preserving in-place transform), then evaluates the edited program both
 * from scratch and incrementally (prev = run 1's cache). The incremental
 * run's final probe samples must match the fresh run's: same sample count
 * (`count_msg`) and a sample present for every current target
 * (`targets_msg`). */
let check_probe_samples_survive_edit =
    (
      ~src: string,
      ~parse_fail: string,
      ~edit: Exp.t => Exp.t,
      ~count_msg: string,
      ~targets_msg: string,
      (),
    ) => {
  switch (Parser.to_zipper(~root=Exp, src)) {
  | None => failwith(parse_fail)
  | Some(z) =>
    let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
    let (info_map1, _) = statics_and_elab(term);
    let targets1 = targets_of_zipper(z, info_map1);
    let (_, state1) = eval_with_targets(~term, ~targets=targets1, ());
    let edited = edit(term);
    let (info_map2, _) = statics_and_elab(edited);
    let targets2 = targets_of_zipper(z, info_map2);
    let (_, fresh_state2) =
      eval_with_targets(~term=edited, ~targets=targets2, ());
    let (_, incr_state2) =
      eval_with_targets(
        ~prev=state1.incr_eval,
        ~term=edited,
        ~targets=targets2,
        (),
      );
    check(
      int,
      count_msg,
      Id.Map.length(EvaluatorState.get_probes(fresh_state2)),
      Id.Map.length(EvaluatorState.get_probes(incr_state2)),
    );
    check(
      bool,
      targets_msg,
      true,
      Id.Map.for_alli(targets2, ~f=(~key as id, ~data as _) =>
        Id.Map.mem(EvaluatorState.get_probes(incr_state2), id)
      ),
    );
  };
};

/* Pins: probe samples captured on run 1 (e.g. on the unedited `fib(u)`
 * probes) must be replayed into the FINAL incremental result after an
 * id-preserving edit (here: rewriting `fib(u+1)` to `fib(u)`). The magic
 * number 32 in `test y == 32` is just a literal near this program's fib
 * outputs (with u=6 and fib(0)=fib(1)=1, fib(u+1)=21, fib(8)=34);
 * whether the in-program `test` passes is irrelevant to the regression.
 * u is small because only evaluation time grows with it: the cache
 * entries, what is reused and probe samples are the same at u=15. */
let test_reused_probe_samples_survive_final_incremental_result = () =>
  check_probe_samples_survive_edit(
    ~src=
      {|let u = 6 in
let fib = fun x ->
  if x < 2 then 1 else fib(x-1) + fib(x-2) in
let x = ^^probe(fib(u)) in
print(x);
let y = ^^probe(fib(u+1)) in
test y == 32 end;
let z = fib(u) in
print(z);
let w = ^^probe(fib(u+2)) in
let u = ^^probe(fib(u+3)) in
(x,y,z,w)|},
    ~parse_fail="could not parse probe regression program",
    ~edit=replace_first_u_plus_one,
    ~count_msg="incremental final result preserves reused probe samples",
    ~targets_msg=
      "each current probe target has a sample after final incremental result",
    (),
  );

/* Pins: editing only a `test` expression's literal must not drop reused
 * probe samples on the probes downstream of it. The magic number 34 is
 * this program's fib output (with u=7 and fib(0)=fib(1)=1, y = fib(u+1) =
 * fib(8) = 34); the edit bumps it to 35 so only the test literal's token
 * changes while every probe's subtree keeps its ids. u is small for the
 * same reason as above (the same reuse as at u=16). */
let test_test_literal_edit_preserves_downstream_reused_probes = () =>
  check_probe_samples_survive_edit(
    ~src=
      {|let u = 7 in
let fib' = fun x ->
  if x < 2 then 1 else fib'(x-1) + fib'(x-2) in
let fib = fun ^^probe(x) -> fib'(x) in
let x = ^^probe(fib(u)) in
print(x);
let y = ^^probe(fib(u+1)) in
test y == 34 end;
let z = fib(u) in
print(z);
let w = ^^probe(fib(u-2)) in
let u = ^^probe(fib(u+1)) in
(x,y,z,w)|},
    ~parse_fail="could not parse test-literal probe regression program",
    /* 34 occurs exactly once in the source, so the replace-everywhere
     * helper is equivalent to the old replace-first traversal. */
    ~edit=exp => replace_int_lit(~from=34, ~to_=35, exp),
    ~count_msg="test literal edit preserves probe sample count",
    ~targets_msg=
      "each current probe target has samples after test literal edit",
    (),
  );

/* Non-deferred subtrees below the outer let should ALSO get cache entries.
 * Bug this pins: treating every Closure wrapper as a deferred boundary
 * causes let-bodies to be excluded from caching, leaving only the
 * outermost id in the map. */
let test_nested_lets_populate_entries = () => {
  let src = "let x = 1 + 2 in let y = x + 10 in let z = y + 100 in z";
  let exp = parse_exp(src);
  let (_, _, incr) = eval_incr(exp);
  let entry_count = Id.Map.length(incr.entries);
  check(
    bool,
    "At least 4 entries recorded for nested lets",
    true,
    entry_count >= 4,
  );
};

/* Editing only the innermost let: the edit in-place preserves all ids
 * except the changed literal's, so reuse should fire heavily on the
 * second run. Result: x=3, y=13, z=213. */
let test_partial_reuse_after_edit = () => {
  let src = "let x = 1 + 2 in let y = x + 10 in let z = y + 100 in z";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=100, ~to_=200, exp1);
  /* Sanity: the helper must actually change the expression. If
   * replace_int_lit is a no-op (wrong traversal, wrong pattern, etc.) the
   * rest of this test is vacuous — exp1 == exp2 means Run 2 reuses
   * everything trivially, and we'd be back to not testing anything. */
  check(
    bool,
    "replace_int_lit actually changed the expression",
    true,
    !Exp.fast_equal(exp1, exp2),
  );
  let (_, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(
    dhexp_typ,
    "Edit to z's rhs produces updated result",
    parse_exp("213"),
    r2,
  );
  /* Unchanged `x` and `y` RHSes must reuse. If reuse never fires we're
   * just re-running the whole program and proving nothing about
   * incrementality. */
  check(
    bool,
    "Unchanged subtrees reused from prev map",
    true,
    has_reuse(incr2),
  );
};

/* Changing the rhs of a let whose bound var is USED downstream must
 * invalidate that downstream entry via name-based dirty propagation.
 * Regression test for: editing `b` to a different value returning the
 * stale cached `sum` because co_ctx ids pointed at variable use-sites
 * (never in the id-dirty set), so the `sum` cache was reused even
 * though `b`'s value had shifted.
 *
 * Run 1: a=5, b=5, sum=a+b = 10.
 * Run 2: a=5, b=2 (edit only that literal, preserving ids), sum=a+b = 7.
 *   `sum`'s elab (the Exp.t `a + b`) is unchanged — same ids, same shape
 *   — so without dirty-name tracking the cached `sum = 10` would be
 *   reused. The dirty rule must mark `b` dirty after its rhs produces
 *   a new value, and `sum`'s co_ctx referring to `b` must invalidate. */
let test_dirty_propagates_to_downstream_sum = () => {
  /* Craft the base so the edited literal is unique: `b = 77`, not `b = 5`
   * (both `a` and `b` can't share a value or the targeted replacement
   * helper would hit both). */
  let src = "let a = 5 in let b = 77 in let sum = a + b in sum";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=77, ~to_=2, exp1);
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "First run sum = 5 + 77 = 82", parse_exp("82"), r1);
  check(
    dhexp_typ,
    "After editing b, sum reflects new b (not stale cache)",
    parse_exp("7"),
    r2,
  );
  /* Sanity: the second run should still reuse SOMETHING (`a`'s rhs
   * literal 5, the var uses, etc.) — if reused is empty we've degraded
   * into a non-incremental run and the test is vacuous. */
  check(
    bool,
    "Second run reuses at least some entries",
    true,
    has_reuse(incr2),
  );
};

/* Regression test: the dirty-propagation timing bug.
 *
 * Scenario (matches a user-reported repro):
 *   Run 1: initial program.
 *   Run 2: edit something AFTER `in` of let-X (in its body).
 *   Run 3: edit something BEFORE `in` of the SAME let-X (its RHS).
 *
 * Symptom (before fix): in run 3, L_X's RHS is recalculated and yields a
 * new value, but its body's elab is unchanged. The dirty-name marker for
 * the pattern used to fire inside L_X's outer Bind continuation — i.e.
 * AFTER the body had already been evaluated — so the body reused its
 * stale cached entry and the final result was wrong.
 *
 * Fix: mark the pattern dirty eagerly, right after the transition returns
 * the RHS's final value and before the body is recursively evaluated.
 *
 * This test uses in-place literal edits so the id space is preserved
 * across runs (a parse-every-time version would exercise nothing). */
let test_rhs_edit_after_body_edit_invalidates_body = () => {
  /* `let a = 5 in let b = 77 in a + b + 88`
   * Edits: 88 -> 99 (body of let-b), then 77 -> 2 (rhs of let-b). */
  let src = "let a = 5 in let b = 77 in a + b + 88";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=88, ~to_=99, exp1);
  let exp3 = replace_int_lit(~from=77, ~to_=2, exp2);
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  let (r3, _, incr3) = eval_incr(~prev=incr2, exp3);
  check(dhexp_typ, "Run 1: 5 + 77 + 88 = 170", parse_exp("170"), r1);
  check(dhexp_typ, "Run 2: 5 + 77 + 99 = 181", parse_exp("181"), r2);
  check(
    dhexp_typ,
    "Run 3: 5 + 2 + 99 = 106 (NOT the stale 181)",
    parse_exp("106"),
    r3,
  );
  /* The "disjoint id spaces" failure mode would produce the correct
   * answer trivially because nothing is reused. Assert reuse actually
   * fires on runs 2 and 3 so the test verifies incremental behavior. */
  check(
    bool,
    "Run 2 reused some entries (not a from-scratch eval)",
    true,
    has_reuse(incr2),
  );
  check(
    bool,
    "Run 3 reused some entries (not a from-scratch eval)",
    true,
    has_reuse(incr3),
  );
};

/* ========================================================================
 * Coverage for more Exp.t forms beyond let + binops. Each test uses
 * replace_int_lit for in-place edits (to preserve ids), checks the final
 * value, and (where reuse should fire) asserts that something was reused
 * so we can't silently degrade into a from-scratch re-evaluation. */

/* Function application: editing inside a function BODY should invalidate
 * every call site that depends on that function. Function bodies are
 * themselves deferred (not cached per-id inside), but the function binder
 * and the Ap sites in non-deferred positions are cached. The Ap entries'
 * co_ctx refers to the function name, so when the function binding's rhs
 * elab changes, the dirty-name marker forces both Ap calls to recompute. */
let test_function_body_edit_invalidates_apps = () => {
  /* Use a distinctive literal (9) inside the body so replace_int_lit only
   * targets the body and not the call sites. */
  let src = "let double = fun x -> x * 9 in double(5) + double(10)";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=9, ~to_=3, exp1);
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "Run 1: 45 + 90 = 135", parse_exp("135"), r1);
  check(
    dhexp_typ,
    "Run 2 after body edit: 15 + 30 = 45",
    parse_exp("45"),
    r2,
  );
  /* Literals 5 and 10 at the call sites are unchanged — they should reuse. */
  check(
    bool,
    "Second run still reuses some entries (call-site args)",
    true,
    has_reuse(incr2),
  );
};

/* Editing one call's ARGUMENT should leave the other call's result reusable.
 * The function itself isn't dirty (its elab unchanged), and the second Ap's
 * elab (same args) is also unchanged, so its cached value is valid. */
let test_function_arg_edit_reuses_other_calls = () => {
  /* Pick unique literals so replace_int_lit only hits the targeted arg. */
  let src = "let double = fun x -> x * 2 in double(7) + double(11)";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=7, ~to_=100, exp1);
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "Run 1: 14 + 22 = 36", parse_exp("36"), r1);
  check(
    dhexp_typ,
    "Run 2 after first-arg edit: 200 + 22 = 222",
    parse_exp("222"),
    r2,
  );
  check(bool, "Second run reuses some entries", true, has_reuse(incr2));
};

/* Editing an expression sequenced before a function call should not force
 * the call to rerun. User repro:
 *
 *   let f = fun x ->
 *     5;
 *   in
 *   6; f(20)
 *
 * Edit 6 -> 4. The application `f(20)` has the same elab and depends only
 * on `f`, whose binding is unchanged, so the Ap should be reused. */
let test_seq_edit_before_function_call_reuses_call = () => {
  let src = {|let f = fun x ->
  5;
in
6; f(20)|};
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=6, ~to_=4, exp1);
  check(
    bool,
    "replace_int_lit actually changed the expression",
    true,
    !Exp.fast_equal(exp1, exp2),
  );
  let f20_id = {
    let found = ref(None);
    let f_exp = (continue, e: Exp.t): Exp.t => {
      switch (e.term) {
      | Ap(_, _, arg) =>
        switch (arg.term) {
        | Atom(Int(n)) when String.equal(Bigint.to_string(n), "20") =>
          found := Some(Exp.rep_id(e))
        | _ => ()
        }
      | _ => ()
      };
      continue(e);
    };
    let _ = TermBase.Exp.map_term(~f_exp, exp1);
    switch (found^) {
    | Some(id) => id
    | None => failwith("could not locate `f(20)` Ap node")
    };
  };
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "Run 2 result is unchanged after 6 -> 4", r1, r2);
  check(
    bool,
    "f(20) is reused after editing only the preceding sequence expression",
    true,
    directly_reused(f20_id, incr2),
  );
};

/* If: editing the UNTAKEN branch leaves the result unchanged; reuse should
 * fire because nothing the taken branch depends on has moved. We bind the
 * condition via a let to keep the if's elab small; the unchanged literal in
 * the taken branch and the binding's rhs should reuse. */
let test_if_untaken_branch_edit_reuses = () => {
  let src = "let taken = 42 in let skipped = 77 in if true then taken else skipped";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=77, ~to_=999, exp1);
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "Run 1: taken branch = 42", parse_exp("42"), r1);
  check(
    dhexp_typ,
    "Run 2 after untaken-branch edit: still 42",
    parse_exp("42"),
    r2,
  );
  check(
    bool,
    "Untaken-branch edit leaves reusable entries",
    true,
    has_reuse(incr2),
  );
};

/* If: editing the TAKEN branch produces the new value. Sanity check that the
 * cache doesn't serve a stale answer when the result-producing branch moves. */
let test_if_taken_branch_edit_updates = () => {
  let src = "let taken = 42 in let skipped = 77 in if true then taken else skipped";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=42, ~to_=13, exp1);
  let (_, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(
    dhexp_typ,
    "Run 2 after taken-branch edit: 13 (not stale 42)",
    parse_exp("13"),
    r2,
  );
  check(
    bool,
    "Second run still reuses some entries",
    true,
    has_reuse(incr2),
  );
};

/* Match (case): editing an UNTAKEN arm's body should leave the result
 * unchanged and allow reuse. */
let test_match_untaken_arm_edit_reuses = () => {
  /* `case 0 | 0 => 11 | _ => 22 end`: arm 0 is taken. Edit the 22 arm. */
  let src = "case 0 | 0 => 11 | _ => 22 end";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=22, ~to_=333, exp1);
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "Run 1: matched 0 -> 11", parse_exp("11"), r1);
  check(
    dhexp_typ,
    "Run 2 after untaken-arm edit: still 11",
    parse_exp("11"),
    r2,
  );
  check(
    bool,
    "Untaken-arm edit leaves reusable entries",
    true,
    has_reuse(incr2),
  );
};

let test_value_after_empty_case = () => {
  let before =
    parse_exp("let absurd : Void -> Int = fun v -> case v end in 1");
  let (info, _) = statics_and_elab(before);
  check(bool, "no rule tile", false, Id.Map.mem(info, Id.invalid));
  let (_, _, prev) = eval_incr(before);
  let (value, _, _) =
    eval_incr(~prev, replace_int_lit(~from=1, ~to_=2, before));
  check(dhexp_typ, "the edited body", parse_exp("2"), value);
};

/* Match: editing the TAKEN arm produces the new value. */
let test_match_taken_arm_edit_updates = () => {
  let src = "case 0 | 0 => 11 | _ => 22 end";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=11, ~to_=555, exp1);
  let (_, _, incr1) = eval_incr(exp1);
  let (r2, _, _) = eval_incr(~prev=incr1, exp2);
  check(
    dhexp_typ,
    "Run 2 after taken-arm edit: 555 (not stale 11)",
    parse_exp("555"),
    r2,
  );
};

/* Tuple as a returned value: editing one tuple element should produce a
 * tuple whose corresponding position is updated. */
let test_tuple_literal_edit_updates = () => {
  let src = "let x = (10, 20, 30) in x";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=20, ~to_=200, exp1);
  let (r1, _, _) = eval_incr(exp1);
  let (r2, _, _) = eval_incr(exp2);
  check(dhexp_typ, "Run 1: x = (10, 20, 30)", parse_exp("(10, 20, 30)"), r1);
  check(
    dhexp_typ,
    "Run 2 after editing tuple middle: x = (10, 200, 30)",
    parse_exp("(10, 200, 30)"),
    r2,
  );
};

/* Tuple destructuring: editing one tuple element should update the value
 * and invalidate consumers that depend on the affected binding. */
let test_tuple_destructuring_edit_updates = () => {
  let src = "let (a, b, c) = (10, 20, 30) in a + b + c";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=20, ~to_=200, exp1);
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "Run 1: 10 + 20 + 30 = 60", parse_exp("60"), r1);
  check(
    dhexp_typ,
    "Run 2 after editing tuple middle: 10 + 200 + 30 = 240",
    parse_exp("240"),
    r2,
  );
  check(bool, "Second run reuses some entries", true, has_reuse(incr2));
};

/* List literal: same idea — editing one element shouldn't break the result.
 * We sum via a cons-accumulator-style expression to exercise Cons + fold. */
let test_list_literal_element_edit_updates = () => {
  /* Use length so the test is independent of fold syntax variations. */
  let src = "length([7, 8, 9])";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=8, ~to_=88, exp1);
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, _) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "Run 1: length [7, 8, 9] = 3", parse_exp("3"), r1);
  check(
    dhexp_typ,
    "Run 2 after element edit: length still 3",
    parse_exp("3"),
    r2,
  );
};

/* Shadowing: inner rebinding of the same name should not bleed changes out
 * to unrelated code paths. The outer `x`'s binding here (`x = 10`) is
 * referenced by `x + inner_result`, so editing the inner x's rhs should
 * update inner_result but leave outer x's contribution intact. */
let test_shadowing_inner_let_edit = () => {
  /* `let x = 10 in x + (let x = 7 in x)`
   * Run 1: 10 + 7 = 17.
   * Edit inner 7 -> 77: 10 + 77 = 87.
   * Outer x is shadowed inside the parenthesized let, so the outer x's
   * contribution of 10 must survive the inner edit. */
  let src = "let x = 10 in x + (let x = 7 in x)";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=7, ~to_=77, exp1);
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "Run 1: 10 + 7 = 17", parse_exp("17"), r1);
  check(
    dhexp_typ,
    "Run 2 after inner-x edit: 10 + 77 = 87",
    parse_exp("87"),
    r2,
  );
  check(bool, "Shadowing still allows reuse", true, has_reuse(incr2));
};

/* Function bodies are a DEFERRED boundary: no incremental entries are
 * recorded for ids inside a closure body. Regression test that running a
 * program containing a function creates entries for the function binder
 * and call sites, but the entry count doesn't balloon with per-id body
 * entries.
 *
 * We just assert that calling a function twice with the same args still
 * re-executes the body each time (no per-id reuse across calls), by
 * checking that the incremental map is populated (so the outer caching is
 * working) while the final value is correct. */
let test_function_body_is_deferred = () => {
  let src = "let f = fun x -> x + 1 in f(5) + f(5)";
  let exp = parse_exp(src);
  let (r, _, incr) = eval_incr(exp);
  check(dhexp_typ, "f(5) + f(5) = 12", parse_exp("12"), r);
  check(
    bool,
    "Entries recorded for non-deferred positions",
    true,
    !IncrEval.is_empty(incr),
  );
};

/* The implicit typfun's body keeps the source Fun's id across the edit.
 * Its specialized closure depends on the type argument at the call site. */
let test_edit_type_application = () => {
  let let_id = Id.mk();
  let pat = Pat.fresh(Var("id"));
  let def = parse_exp("fun (x : a) -> x");
  let program = body =>
    IdTagged.mk_internal(
      [let_id],
      Let(pat, def, parse_exp(body)): Exp.term,
    );
  let before = program("id@<Int>(1)");
  let after = program("if id@<Bool>(true) then 1 else 0");
  let (first, _, prev) = eval_incr(before);
  let (edited, _, incr) = eval_incr(~prev, after);
  let (fresh, _, _) = eval_incr(after);
  check(dhexp_typ, "Int call", parse_exp("1"), first);
  check(dhexp_typ, "Bool call", parse_exp("1"), fresh);
  let typfun = nth_top_level_rhs(0, snd(statics_and_elab(before)));
  check(
    bool,
    "the polymorphic definition was reused",
    true,
    directly_reused(Exp.rep_id(typfun), incr),
  );
  check(
    dhexp_typ,
    "editing the type argument agrees with fresh evaluation",
    fresh,
    edited,
  );
  check(
    bool,
    "the specialized function was not cached under its source id",
    false,
    Id.Map.mem(prev.entries, Exp.rep_id(def)),
  );
};

/* Probe replay: samples from a cached run show up on a reused run. */
let test_probe_replay_on_reuse = () => {
  let src = "let x = 1 + 2 in x + 10";
  let exp = parse_exp(src);
  let (info_map, elab) = statics_and_elab(exp);
  let eval_info =
    EvalInfo.of_info_map(~targets=Id.Map.empty, ~probe_all=false, info_map);
  /* First run: no probes targeted. */
  let (_, state1) =
    Evaluator.evaluate(
      ~prev=IncrEval.empty,
      ~eval_info,
      ~env=Builtins.env_init,
      elab,
    );
  /* Second run: same elaboration, same (empty) targets. Just confirm the
   * slice gets replayed and step_count advances. */
  let (_, state2) =
    Evaluator.evaluate(
      ~prev=state1.incr_eval,
      ~eval_info,
      ~env=Builtins.env_init,
      elab,
    );
  check(
    bool,
    "Reused run advances step_count via slice replay",
    true,
    EvaluatorState.get_step_count(state2) > 0,
  );
};

/* Regression for a counterexample shrunk out of
 * `qcheck_incremental_matches_fresh_after_edit`:
 *
 *   exp     = let (()) = (a=B, a=false) in 0
 *   edit    = 0 -> 1
 *   claim   = eval(edited, prev=empty) == eval(edited, prev=eval(exp).cache)
 *
 * The PBT reported the two sides disagreeing semantically. Both sides see
 * the same elaboration (we're only mutating the body literal in-place), so
 * any divergence implicates cache reuse, not semantics. The pattern is
 * intentionally weird (a 1-tuple of unit on the LHS, a 2-tuple with
 * duplicate label `a` on the RHS) to exercise whatever indet/error path
 * the generator stumbled onto. */
let test_pbt_regression_unit_pat_dup_label_dh_let = () => {
  let src = "let (()) = (a=B, a=false) in 0";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=0, ~to_=1, exp1);
  check(
    bool,
    "replace_int_lit actually changed the expression",
    true,
    !Exp.fast_equal(exp1, exp2),
  );
  let (r_fresh, _, _) = eval_incr(exp2);
  let (_, _, incr_prev) = eval_incr(exp1);
  let (r_incr, _, _) = eval_incr(~prev=incr_prev, exp2);
  check(
    dhexp_typ,
    "Incremental eval of edited matches fresh eval of edited",
    r_fresh,
    r_incr,
  );
};

/* Cross-module incremental reuse / UI tinting: when we edit a literal
 * inside module `a`, the unrelated module `c` should be visibly frozen
 * — every surface tile inside `c` should appear in the editor's
 * "frozen" decoration set.
 *
 * Background:
 *   A module elaborates to a `Module` whose items keep their surface ids.
 *   When the evaluator hits module `c` on run 2 and finds its cached entry,
 *   it short-circuits and marks only that one id as reused
 *   (`IncrEval.mark_reused`). The inner items
 *   `let x = fib(b)`, `let y = fib(b)`, `let z = x + y` are never visited
 *   during evaluation, so the UI must derive frozen ids by walking the
 *   reuse plan rather than visited output.
 *
 *   The "frozen set" is derived from the reused entries by walking each
 *   entry's `prev_program_term` and unioning all rep_ids encountered, including the
 *   ids of module items. That set is what the UI should paint as frozen.
 *   This test pins down the desired contents of that set. */
let test_module_c_inner_ids_in_frozen_set_after_edit_in_module_a = () => {
  let src = {|let fib = fun n ->
  if n < 2 then 1 else fib(n - 1) + fib(n - 2) in
let a = {
  let aa = 13;
  let xy = fib(aa);
  let yy = fib(aa);
  let zy = xy + yy
} in
let c = {
  let bb = 12;
  let x = fib(bb);
  let y = fib(bb);
  let z = x + y
} in (a, c)|};
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=13, ~to_=14, exp1);
  check(
    bool,
    "replace_int_lit actually changed the expression",
    true,
    !Exp.fast_equal(exp1, exp2),
  );
  /* Module c's RHS: the third top-level `let` (after fib, a). */
  let c_rhs = nth_top_level_rhs(2, exp1);
  /* Pull out the surface ids of the inner ModLet items: `let x = fib(b)`,
   * `let y = fib(b)`, `let z = x + y`. We assert these all end up in the
   * frozen set after the edit. (The first item `let bb = 12` becomes the
   * elab-outermost wrapper that DOES get reused directly, so it's not the
   * interesting case here.) */
  let c_inner_modlet_ids: list(Id.t) =
    switch (c_rhs.term) {
    | Module(items) =>
      switch (items) {
      | [_first, ...rest] =>
        List.filter_map(
          ~f=
            (item: Mod.t) =>
              switch (item.term) {
              | ModLet(_, _) => Some(Mod.rep_id(item))
              | _ => None
              },
          rest,
        )
      | [] => []
      }
    | _ => failwith("c_rhs is not a Module")
    };
  check(
    int,
    "expected 3 inner ModLet items in module c (let x, let y, let z)",
    3,
    List.length(c_inner_modlet_ids),
  );
  let (_, _, incr1) = eval_incr(exp1);
  /* The "frozen set" is what the UI should paint as frozen. What was
   * reused can be an ancestor that short-circuits evaluation; frozen ids
   * expand that to the elab-descendant closure by walking cached
   * prev_program_term (in `incr.entries`) and union all rep_ids. */
  let frozen = frozen_ids_for(~prev=incr1, exp2);
  let missing =
    List.filter(
      ~f=id => !List.mem(frozen, id, ~equal=Poly.equal),
      c_inner_modlet_ids,
    );
  check(
    int,
    "all inner ModLet ids of module c land in the frozen set",
    0,
    List.length(missing),
  );
};

/* A recursive helper inside a let's definition -- a module with a recursive
 * member, as every Livelit Playground slide's Drawing library has; a function
 * with a recursive helper inside -- must not stop the let from being reused.
 * The helper's FixF binds its name, but the enclosing let's co_ctx kept it,
 * and with no provenance for it in any reuse map, reuse_check refused the
 * let, its binding went dirty, and so did everything reading it: on the
 * Scenes slide every evaluation redid the whole program. */
let test_module_with_recursive_member_reuses_after_unrelated_edit = () => {
  let src = {|let lib = {
  let count : [Int] -> Int =
    fun xs -> case xs | [] => 0 | _ :: tl => 1 + count(tl) end;
  let five = count([1, 2, 3, 4, 5])
} in
let r = lib.five in
let knob = 7 in
r + knob|};
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=7, ~to_=8, exp1);
  let (_, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "result after the edit", parse_exp("13"), r2);
  /* A module is a value, cached at its own id: had `count` stayed free in
     the item, the module would read a name with no provenance and never
     be reused. */
  check(
    bool,
    "the module, unchanged, is reused",
    true,
    directly_reused(Exp.rep_id(nth_top_level_rhs(0, exp2)), incr2),
  );
  check(
    bool,
    "and so is r, which reads it",
    true,
    directly_reused(Exp.rep_id(nth_top_level_rhs(1, exp2)), incr2),
  );
};

/* The `a` of the typfun is known by its place, so a type `a` declared above it
 * leaves the elaborated term as it was. */
let test_alias_above_reuses_type_function = () => {
  let exp1 =
    parse_exp("let id = typfun a -> fun (x : a) -> x in id@<Int>(3)");
  let exp2 =
    Exp.fresh(
      TyAlias(
        Var(TyVar.of_written("a")) |> TPat.fresh,
        Atom(Bool) |> Typ.fresh,
        exp1,
      ),
    );
  let (_, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "result after the edit", parse_exp("3"), r2);
  check(
    bool,
    "the whole program below is reused",
    true,
    directly_reused(Exp.rep_id(exp1), incr2),
  );
};

let test_function_with_inner_recursive_let_reuses_after_unrelated_edit = () => {
  let src = {|let total = fun n ->
  let go : Int -> Int = fun i -> if i == 0 then 0 else i + go(i - 1) in
  go(n) in
let s = total(10) in
let knob = 7 in
s + knob|};
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=7, ~to_=8, exp1);
  let (_, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "result after the edit", parse_exp("63"), r2);
  check(
    bool,
    "the function, unchanged, is reused",
    true,
    directly_reused(Exp.rep_id(nth_top_level_rhs(0, exp2)), incr2),
  );
  check(
    bool,
    "and so is its call, which reads it",
    true,
    directly_reused(Exp.rep_id(nth_top_level_rhs(1, exp2)), incr2),
  );
};

/* An outer binding with the same name as an inner recursive one: the
 * name used to stay free in the enclosing let, where it resolved to the
 * OUTER binding, so editing that binding redid the enclosing let although
 * it never reads it. */
let test_inner_recursive_let_does_not_depend_on_shadowed_outer = () => {
  let src = {|let go = fun i -> 100 in
let h = (let go : Int -> Int = fun i -> if i == 0 then 0 else i + go(i - 1) in go(3)) in
let r = h + 1 in
r + go(0)|};
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=100, ~to_=200, exp1);
  let (_, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "result after the edit", parse_exp("207"), r2);
  check(
    bool,
    "h, which does not read the outer go, is reused",
    true,
    directly_reused(Exp.rep_id(nth_top_level_rhs(1, exp2)), incr2),
  );
  check(
    bool,
    "and so is r, which reads h",
    true,
    directly_reused(Exp.rep_id(nth_top_level_rhs(2, exp2)), incr2),
  );
  /* After an edit in the let too, only the function is left to reuse. */
  let exp3 = replace_int_lit(~from=3, ~to_=4, exp2);
  let (r3, _, incr3) = eval_incr(~prev=incr1, exp3);
  check(dhexp_typ, "result after both edits", parse_exp("211"), r3);
  let inner = nth_top_level_rhs(1, exp3) |> Exp.strip_wrappers;
  check(
    bool,
    "the inner go is reused",
    true,
    directly_reused(Exp.rep_id(nth_top_level_rhs(0, inner)), incr3),
  );
};

/* Statics-level invariant: the values of an elaborated Tuple's labeled
 * entries must have distinct rep_ids. The IncrEval cache is keyed by
 * rep_id; if two siblings collide on the same id, the cache silently
 * "last-write-wins" and one sibling's value gets returned for the
 * other's lookup whenever reuse fires below the parent.
 *
 * Regression for an earlier bug in Statics.uexp_to_info_map's Tuple arm:
 * each elaborated labeled entry was wrapped using the *outer Tuple's*
 * rewrap (the top-level shadow), so every labeled entry in a tuple
 * inherited the Tuple's id. This test pins that down by checking the
 * elaboration directly, independent of the evaluator. */
let test_tuple_elab_gives_distinct_tuplabel_ids = () => {
  let exp = parse_exp("let (()) = (a=B, a=false) in 0");
  let (_, elab) = statics_and_elab(exp);
  let rhs_tuple_elts =
    switch (DHExp.strip_ascriptions(elab).term) {
    | Let(_, rhs, _) =>
      /* The definition keeps the parentheses it is written with, and the
         ascription that says it does not fit the pattern. */
      switch (Exp.strip_wrappers(rhs).term) {
      | Tuple(elts) => elts
      /* a tuple elaborates to a tuple: any other term is a failure */
      | _ => fail("expected the definition to be a tuple")
      }
    /* and a let to a let */
    | _ => fail("expected an elaborated let")
    };
  let ids =
    List.map(
      ~f=entry => Exp.rep_id(TupleEntry.value(entry)),
      rhs_tuple_elts,
    );
  check(
    int,
    "RHS tuple has 2 elements after elaboration",
    2,
    List.length(rhs_tuple_elts),
  );
  switch (ids) {
  | [id0, id1] =>
    check(
      bool,
      "labeled entries have distinct rep_ids (no cache-key collision)",
      true,
      !Id.equal(id0, id1),
    )
  | _ => check(bool, "expected exactly 2 ids", true, false)
  };
};

/* Diagnostic: nested-module rhs change should mark the binder dirty.
 * Source: `let a = { let a = 5 } in let b = a in (b, 1)`.
 * Edit 5 -> 6. After re-eval, the result tuple's first component must
 * carry a=6, not the stale a=5 cached for `b`. If `a` is not marked
 * dirty for the body, `let b = a` reuses its stale value. */
let test_diag_nested_module_rhs_edit_marks_binder_dirty = () => {
  let src = {|let a = { let a = 5 } in let b = a in (b, 1)|};
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=5, ~to_=6, exp1);
  let (r1, _, incr1) = eval_incr(exp1);
  print_endline("=== run 2 begins ===");
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  print_endline("=== run 2 ends ===");
  print_endline("r1 = " ++ Exp.show(r1));
  print_endline("r2 = " ++ Exp.show(r2));
  check(
    bool,
    "r1 != r2 (edit propagated to result)",
    true,
    !Exp.fast_equal(r1, r2),
  );
  check(
    bool,
    "incr2 populated incremental entries",
    true,
    !IncrEval.is_empty(incr2),
  );
};

/* Repro: `let x = ({}, 0) in (x, 3)`. Edit `3` → `4`. The let-x rhs
 * `({}, 0)` is unchanged across runs, so the surface ids of:
 *   - `{}` (empty Module exp)
 *   - `0` (Atom)
 *   - the outer Tuple `({}, 0)` (the rhs)
 * should all land in `frozen_ids(incr2)`. Bug we're pinning: only `0`
 * tinted; `{}` and the Tuple didn't, because `SubexpProbeTargets`
 * pulled in synthetic ids that statics' lowering of a module body to
 * lets minted afresh on each run (that lowering has since been removed),
 * and the resulting MerkleSet construction shape diverged across runs. */
let test_diag_module_in_unchanged_rhs_tuple_lands_in_frozen = () => {
  let src = {|let x = ({}, 0) in (x, 3)|};
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=3, ~to_=4, exp1);
  check(
    bool,
    "replace_int_lit actually changed the expression",
    true,
    !Exp.fast_equal(exp1, exp2),
  );
  let rec find_let_x_rhs = (e: Exp.t): option(Exp.t) =>
    switch (e.term) {
    | Let(_, rhs, _) => Some(rhs)
    | Parens(inner) => find_let_x_rhs(inner)
    | _ => None
    };
  let rec unwrap_parens = (e: Exp.t): Exp.t =>
    switch (e.term) {
    | Parens(inner) => unwrap_parens(inner)
    | _ => e
    };
  let rhs =
    switch (find_let_x_rhs(exp1)) {
    | Some(rhs) => rhs
    | None => failwith("could not locate let x rhs")
    };
  let rhs_inner = unwrap_parens(rhs);
  let (tuple_id, module_id, zero_id) =
    switch (rhs_inner.term) {
    | Tuple([Unlabeled(fst), Unlabeled(snd)]) =>
      let module_id =
        switch (unwrap_parens(fst).term) {
        | Module(_) => Exp.rep_id(unwrap_parens(fst))
        | _ => failwith("first slot is not a Module")
        };
      let zero_id =
        switch (unwrap_parens(snd).term) {
        | Atom(Int(_)) => Exp.rep_id(unwrap_parens(snd))
        | _ => failwith("second slot is not an Atom")
        };
      (Exp.rep_id(rhs_inner), module_id, zero_id);
    | _ => failwith("rhs inner is not a 2-tuple")
    };
  let (_, _, incr1) = eval_incr(exp1);
  let frozen = frozen_ids_for(~prev=incr1, exp2);
  check(
    bool,
    "Atom 0 is in frozen set",
    true,
    List.mem(frozen, zero_id, ~equal=Poly.equal),
  );
  check(
    bool,
    "Module {} is in frozen set",
    true,
    List.mem(frozen, module_id, ~equal=Poly.equal),
  );
  check(
    bool,
    "Tuple ({}, 0) is in frozen set",
    true,
    List.mem(frozen, tuple_id, ~equal=Poly.equal),
  );
};

/* =========================================================================
 * Shadowing correctness bugs in dirty_names propagation.
 *
 * The dirty_names mechanism in Evaluator.re tracks variable NAMES, not
 * binder identities. That means three failure modes are possible — these
 * tests pin all three down as currently-failing.
 *
 * Setup notes:
 * - We parse the WITH-inner-let version once, then derive the WITHOUT
 *   version via strip_let_with_int_rhs. The body's ids are identical
 *   between the two variants, so the inner body's cache entry from one
 *   run is keyed by an id that's still present in the other run — exactly
 *   the situation that triggers the bug.
 * - Each test also checks what is reused so we can't silently degrade into
 *   a from-scratch eval and accidentally produce the right answer. */

/* (1) Deleting an inner Let that was shadowing an outer same-named binding.
 *
 * Run 1 (exp_with):    let x = 10 in let x = 1 in x + x   -> 2
 * Run 2 (exp_without): let x = 10 in x + x                -> 20
 *
 * The body `x + x` retains the same id across the two variants. On run 2:
 * - The inner Let is gone, so its id never appears as an ancestor effect,
 *   and dirty_names is never extended with `x` from "x's rhs changed".
 * - The outer Let's rhs is `10` in both runs — no change, no dirty either.
 * - The body's cached entry has elab `x + x` (unchanged), co_ctx [x],
 *   dirty_names []. Reuse fires, returns cached value 2.
 *
 * Correct answer is 20 (outer x = 10 is now visible to the body). */
let test_delete_inner_let_uncovers_outer_binding = () => {
  let src = "let x = 10 in let x = 1 in x + x";
  let exp_with = parse_exp(src);
  let exp_without = strip_let_with_int_rhs(~rhs_val=1, exp_with);
  check(
    bool,
    "strip_let_with_int_rhs actually changed the expression",
    true,
    !Exp.fast_equal(exp_with, exp_without),
  );
  let (r1, _, incr1) = eval_incr(exp_with);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp_without);
  check(dhexp_typ, "Run 1: inner x=1 wins, x+x = 2", parse_exp("2"), r1);
  check(
    dhexp_typ,
    "Run 2 after deleting inner Let: outer x=10 wins, x+x = 20",
    parse_exp("20"),
    r2,
  );
  check(
    bool,
    "Second run reuses at least some entries (not a from-scratch eval)",
    true,
    has_reuse(incr2),
  );
};

/* (2) Adding an inner Let that newly shadows an outer same-named binding.
 *
 * Run 1 (exp_without): let x = 10 in x + x                -> 20
 * Run 2 (exp_with):    let x = 10 in let x = 1 in x + x   -> 2
 *
 * On run 2: a new Let wraps the body. The new Let's id wasn't in prev, so
 * `id_value_changed` returns false for its rhs id (the (None, _) case in
 * newly_dirty_vars). No dirty propagation marks `x`. The inner body `x + x`
 * has the same id and elab as in run 1, co_ctx [x], dirty_names []. Reuse
 * fires, returns cached value 20.
 *
 * Correct answer is 2 (the new inner x=1 shadows outer x=10). */
let test_add_inner_let_shadows_outer_binding = () => {
  let src = "let x = 10 in let x = 1 in x + x";
  let exp_with = parse_exp(src);
  let exp_without = strip_let_with_int_rhs(~rhs_val=1, exp_with);
  let (r1, _, incr1) = eval_incr(exp_without);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp_with);
  check(dhexp_typ, "Run 1: only outer x=10, x+x = 20", parse_exp("20"), r1);
  check(
    dhexp_typ,
    "Run 2 after adding inner Let: inner x=1 shadows, x+x = 2",
    parse_exp("2"),
    r2,
  );
  check(
    bool,
    "Second run reuses at least some entries (not a from-scratch eval)",
    true,
    has_reuse(incr2),
  );
};

/* (3) Spurious recalculation of a recursive function's call after an edit
 * to an unrelated wildcard binding — but ONLY when the function body is
 * parenthesized.
 *
 * Minimal repro (user-reported, modules are irrelevant — the trigger is the
 * Parens wrapper around the Fun body of a recursive let-binding):
 *
 *   let f = (fun (n:Int) ->
 *     if n < 2 then 1 else f(n - 1)) in
 *   let _ = 55 in
 *   f(8)
 *
 * Edit: 55 -> 77.
 *
 * `f(8)` doesn't reference the `_` binding at all — its co_ctx is [f], and
 * f's rhs hasn't changed, so the reuse_check at f(8)'s id should fire and
 * return the cached value. The Ap id is stable across runs and its elab is
 * unchanged.
 *
 * User-reported observation: with `fun n -> ...` (no parens) reuse fires;
 * with `(fun (n:Int) -> ...)` it doesn't. The Parens / type-annotation
 * presumably changes how the rhs elaborates (FixF wrapping, Parens around
 * the Fun, etc.), making `newly_dirty_vars` see a different value at f's
 * rhs id and falsely flag `f` dirty — which invalidates f(8). */
let test_paren_recursive_fun_app_reuses_after_unrelated_edit = () => {
  let src = {|let f = (fun (n:Int) ->
  if n < 2 then 1 else f(n - 1)) in
let _ = 55 in
f(8)|};
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=55, ~to_=77, exp1);
  check(
    bool,
    "replace_int_lit actually changed the expression",
    true,
    !Exp.fast_equal(exp1, exp2),
  );
  /* The `f(8)` Ap is the top-level call; its argument is Atom(Int(8)).
   * The recursive call inside f's body is `f(n - 1)`, which has a BinOp
   * argument, not an Atom — so filtering on Atom(Int(8)) uniquely picks
   * the top-level Ap. */
  let f8_id = {
    let found = ref(None);
    let f_exp = (continue, e: Exp.t): Exp.t => {
      switch (e.term) {
      | Ap(_, _, arg) =>
        switch (arg.term) {
        | Atom(Int(n)) when String.equal(Bigint.to_string(n), "8") =>
          found := Some(Exp.rep_id(e))
        | _ => ()
        }
      | _ => ()
      };
      continue(e);
    };
    let _ = TermBase.Exp.map_term(~f_exp, exp1);
    switch (found^) {
    | Some(id) => id
    | None => failwith("could not locate `f(8)` Ap node")
    };
  };
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "Run 1: f(8) = 1", parse_exp("1"), r1);
  check(dhexp_typ, "Run 2: f(8) = 1 (unchanged)", parse_exp("1"), r2);
  check(
    bool,
    "Run 2 reuses something (sanity, not a from-scratch run)",
    true,
    has_reuse(incr2),
  );
  /* The actual bug we're pinning: `f(8)` should be reused — it doesn't
   * reference the `_ = 55` binding and `f`'s rhs is unchanged. With the
   * Parens around the Fun body, currently it lands in recalculated. */
  check(
    bool,
    "f(8) is reused on run 2 (it doesn't depend on the edited _-binding)",
    true,
    directly_reused(f8_id, incr2),
  );
};

/* (4) Three-run reuse: a leftmost BinOp that was reused on run 2 is reused
 * again on run 3, as its subtree hasn't moved.
 *
 *   Run 1: 1 + 2 + 3 + 4   -> 10
 *   Run 2: 1 + 2 + 3 + 5   -> 11  (edit 4 -> 5)
 *   Run 3: 1 + 2 + 4 + 5   -> 12  (edit 3 -> 4)
 *
 * Left-associative parse: `((1 + 2) + 3) + 4`. The `1 + 2` BinOp has a
 * stable id and unchanged elab across all three runs. On run 2 the `1 + 2`
 * subtree is reused from run 1, and on run 3 from run 2's cache.
 *
 * It is inside an expression reused as a whole on run 2, which therefore has to
 * keep the entries of all that is in it (IncrEval.copy_descendant_entries). */
let test_three_run_leftmost_binop_reuses_on_run3 = () => {
  let src = "1 + 2 + 3 + 4";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=4, ~to_=5, exp1);
  let exp3 = replace_int_lit(~from=3, ~to_=4, exp2);
  /* Locate the `1 + 2` BinOp id — uniquely identified by both operands
   * being Atom(Int) literals 1 and 2. */
  let plus_1_2_id = {
    let found = ref(None);
    let f_exp = (continue, e: Exp.t): Exp.t => {
      switch (e.term) {
      | BinOp(_, lhs, rhs) =>
        switch (lhs.term, rhs.term) {
        | (Atom(Int(a)), Atom(Int(b)))
            when
              String.equal(Bigint.to_string(a), "1")
              && String.equal(Bigint.to_string(b), "2") =>
          found := Some(Exp.rep_id(e))
        | _ => ()
        }
      | _ => ()
      };
      continue(e);
    };
    let _ = TermBase.Exp.map_term(~f_exp, exp1);
    switch (found^) {
    | Some(id) => id
    | None => failwith("could not locate `1 + 2` BinOp")
    };
  };
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  let (r3, _, incr3) = eval_incr(~prev=incr2, exp3);
  check(dhexp_typ, "Run 1: 1+2+3+4 = 10", parse_exp("10"), r1);
  check(dhexp_typ, "Run 2: 1+2+3+5 = 11", parse_exp("11"), r2);
  check(dhexp_typ, "Run 3: 1+2+4+5 = 12", parse_exp("12"), r3);
  /* Sanity: on run 2, `(1+2)+3` is unchanged from run 1, so it should be
   * reused — short-circuiting the descent. That means `1+2` itself is
   * NOT directly visited on run 2 (its parent's reuse subsumed it), but
   * its prev_program_term is covered by `frozen_ids`. */
  check(
    bool,
    "Run 2: `1 + 2` is in frozen_ids (subsumed by a reused ancestor)",
    true,
    List.mem(
      frozen_ids_for(~prev=incr1, exp2),
      plus_1_2_id,
      ~equal=Poly.equal,
    ),
  );
  /* On run 3, `(1+2)+3` becomes `(1+2)+4` so its parent
   * (and the parent's parent) must be recalculated. The evaluator descends
   * past them into `1 + 2`, whose subtree hasn't changed at all — so this
   * id should be reused directly in run 3. */
  check(
    bool,
    "Run 3: `1 + 2` is reused (its subtree is unchanged since run 1)",
    true,
    directly_reused(plus_1_2_id, incr3),
  );
};

/* (5) Outer-binding edit shouldn't dirty inner-shadowed use sites.
 *
 *   let x = 5 in
 *   let x = 4 in
 *   x
 *
 * The body `x` resolves to the inner `let x = 4`, not the outer `let x = 5`.
 * Editing 5 -> 6 changes the outer binding's rhs value but doesn't affect
 * the inner binding or the body, so the body's `x` (a Var node) should be
 * reused on run 2.
 *
 * Currently fails because `dirty_names` is a flat list of variable NAMES,
 * not (name, binder_id) pairs. The outer let dirties the name `x`, and
 * reuse_check at the body's `x` reference checks `co_ctx` name membership
 * against `dirty_names` without consulting which binder the use resolves
 * to. So the inner `x` use is wrongly invalidated even though it doesn't
 * depend on the edited outer binding. */
let test_outer_edit_does_not_dirty_inner_shadowed_use = () => {
  let src = "let x = 5 in let x = 4 in x";
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=5, ~to_=6, exp1);
  /* Locate the body `x` Var node — uniquely identifiable as the only
   * Exp.Var("x") in the source (the let pats are Pats, not Exps). */
  let body_x_id = {
    let found = ref(None);
    let f_exp = (continue, e: Exp.t): Exp.t => {
      switch (e.term) {
      | Var("x") => found := Some(Exp.rep_id(e))
      | _ => ()
      };
      continue(e);
    };
    let _ = TermBase.Exp.map_term(~f_exp, exp1);
    switch (found^) {
    | Some(id) => id
    | None => failwith("could not locate body `x` Var node")
    };
  };
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, _) = eval_incr(~prev=incr1, exp2);
  check(dhexp_typ, "Run 1: inner x=4 wins, x = 4", parse_exp("4"), r1);
  check(
    dhexp_typ,
    "Run 2 after outer x=5->6: still 4 (inner shadows outer)",
    parse_exp("4"),
    r2,
  );
  /* The body `x` is not recalculated. It's either directly in `reused`
   * or subsumed by an ancestor's reuse (in which case it appears in the
   * frozen-ids set derived from `reused`). Without binder-id-aware dirty
   * propagation, this id ends up in `recalculated` because the outer
   * let's name-based dirty `x` falsely invalidates the inner `x` use. */
  check(
    bool,
    "Body `x` is frozen on run 2 (resolves to inner let, not edited outer)",
    true,
    List.mem(
      frozen_ids_for(~prev=incr1, exp2),
      body_x_id,
      ~equal=Poly.equal,
    ),
  );
};

/* (6) Edit that turns a let's rhs into a hole-containing BinOp should
 * invalidate the let's body.
 *
 *   Run 1: let x = 4 in x + 1          -> 5
 *   Run 2: let x = 4 + ? in x + 1      -> body is indet (x is a hole)
 *
 * On run 2 the body `x + 1` shouldn't reuse the cached value 5 — x's
 * binding is now indeterminate. Concretely the body `x + 1` id should not
 * be reused in run 2, and the final result should differ from run 1's. */
let test_let_rhs_becomes_hole_invalidates_body = () => {
  let src = "let x = 4 + ? in x + 1";
  let exp_with_hole = parse_exp(src);
  /* Derive the without-hole version by finding the BinOp(Plus, 4, ?) and
   * replacing it with just its left operand (4). Preserves all surrounding
   * ids including the body `x + 1`. */
  let strip_plus_hole = (exp: Exp.t): Exp.t => {
    let f_exp = (continue, e: Exp.t): Exp.t =>
      switch (e.term) {
      | BinOp(_, lhs, rhs) =>
        switch (rhs.term) {
        | EmptyHole => lhs
        | _ => continue(e)
        }
      | _ => continue(e)
      };
    TermBase.Exp.map_term(~f_exp, exp);
  };
  let exp_without_hole = strip_plus_hole(exp_with_hole);
  check(
    bool,
    "strip_plus_hole actually changed the expression",
    true,
    !Exp.fast_equal(exp_with_hole, exp_without_hole),
  );
  /* Locate the body `x + 1` BinOp id — its lhs is Var("x") and rhs is
   * Atom(Int(1)). */
  let body_id = {
    let found = ref(None);
    let f_exp = (continue, e: Exp.t): Exp.t => {
      switch (e.term) {
      | BinOp(_, lhs, rhs) =>
        switch (lhs.term, rhs.term) {
        | (Var("x"), Atom(Int(n)))
            when String.equal(Bigint.to_string(n), "1") =>
          found := Some(Exp.rep_id(e))
        | _ => ()
        }
      | _ => ()
      };
      continue(e);
    };
    let _ = TermBase.Exp.map_term(~f_exp, exp_with_hole);
    switch (found^) {
    | Some(id) => id
    | None => failwith("could not locate body `x + 1` BinOp node")
    };
  };
  let (r1, _, incr1) = eval_incr(exp_without_hole);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp_with_hole);
  print_endline("DIAG r1 = " ++ Exp.show(r1));
  print_endline("DIAG r2 = " ++ Exp.show(r2));
  check(dhexp_typ, "Run 1: x = 4, x + 1 = 5", parse_exp("5"), r1);
  check(
    bool,
    "Run 2 result differs from Run 1 (x is now a hole, body shouldn't be 5)",
    true,
    !Exp.fast_equal(r1, r2),
  );
  check(
    bool,
    "Body `x + 1` is NOT reused on run 2 (its binding became indet)",
    false,
    directly_reused(body_id, incr2),
  );
};

let test_swap_counterexample = () => {
  let src = "let x = 1 in let x = 2 in x" |> parse_exp;
  let id1 = IdTagged.IdTag.fresh();
  let id2 = IdTagged.IdTag.fresh();
  let exp1 =
    src
    |> replace_int_lit(~from=1, ~to_=4, ~to_id=id1)
    |> replace_int_lit(~from=2, ~to_=5, ~to_id=id2);
  let exp2 =
    src
    |> replace_int_lit(~from=1, ~to_=5, ~to_id=id2)
    |> replace_int_lit(~from=2, ~to_=4, ~to_id=id1);
  let (_, _, incr1) = eval_incr(exp1);
  let (r2, _, _) = eval_incr(~prev=incr1, exp2);
  // check value is correct after swap
  check(dhexp_typ, "Run 1: inner x=2 wins, x = 2", parse_exp("4"), r2);
};

let test_reuse_provenance_distinguishes_pattern_shapes = () => {
  let source_id = Id.mk();
  let x = () => Pat.fresh(Var("x"));
  let provenance = pat =>
    IncrEval.pat_provenance(~source_id, ~flag=IncrEval.Clean, pat);
  let direct = provenance(x());
  let tuple = provenance(Pat.fresh(Tuple([Unlabeled(x())])));
  let list = provenance(Pat.fresh(ListLit([x()])));
  let cons = provenance(Pat.fresh(Cons(x(), Pat.fresh(Wild))));
  let some =
    provenance(Pat.fresh(Ap(Pat.fresh(Constructor("Some", None)), x())));
  check(
    bool,
    "Constructor payload provenance differs from direct binding",
    false,
    IncrEval.equal_reuse_map(
      ~same_typ=Equality.syntactic_with_annotations.typ,
      some,
      direct,
    ),
  );
  check(
    bool,
    "Tuple element provenance differs from list element provenance",
    false,
    IncrEval.equal_reuse_map(
      ~same_typ=Equality.syntactic_with_annotations.typ,
      tuple,
      list,
    ),
  );
  check(
    bool,
    "Tuple element provenance differs from cons-head provenance",
    false,
    IncrEval.equal_reuse_map(
      ~same_typ=Equality.syntactic_with_annotations.typ,
      tuple,
      cons,
    ),
  );
  let labeled = label =>
    provenance(
      Pat.fresh(
        Tuple([Labeled(IdTagged.IdTag.fresh(), Label.temp(label), x())]),
      ),
    );
  check(
    bool,
    "An unknown label's provenance differs from an explicit `_`'s",
    false,
    IncrEval.equal_reuse_map(
      ~same_typ=Equality.syntactic_with_annotations.typ,
      labeled(EmptyHole),
      labeled(ExplicitNonlabel),
    ),
  );
  /* A stuck value shows the type it is ascribed as it is written, so types of
     one meaning are told apart, as they are in a term. */
  let ascribed = entries =>
    provenance(Pat.fresh(Asc(x(), Typ.fresh(Prod(entries)))));
  let entry = (label): TupleEntry.t(Typ.t) =>
    switch (label) {
    | Some(label) =>
      Labeled(
        IdTagged.IdTag.fresh(),
        IdTagged.fresh(label: Label.term),
        Typ.fresh(Atom(Int)),
      )
    | None => Unlabeled(Typ.fresh(Atom(Int)))
    };
  let check_ascribed = (msg, same, entries1, entries2) =>
    check(
      bool,
      msg,
      same,
      IncrEval.equal_reuse_map(
        ~same_typ=Equality.syntactic_with_annotations.typ,
        ascribed(List.map(entries1, ~f=entry)),
        ascribed(List.map(entries2, ~f=entry)),
      ),
    );
  check_ascribed(
    "the same type",
    true,
    [Some(EmptyHole)],
    [Some(EmptyHole)],
  );
  check_ascribed(
    "a label hole or no label",
    false,
    [Some(EmptyHole)],
    [None],
  );
  check_ascribed(
    "`_` at the one entry or the other",
    false,
    [Some(ExplicitNonlabel), None],
    [None, Some(ExplicitNonlabel)],
  );
  check_ascribed(
    "a label hole or a malformed label",
    false,
    [Some(EmptyHole)],
    [Some(Invalid("1"))],
  );
};

/* Top-level application of a partially-applied (hence cast) function. The
 * cast-distribution fix makes the inner application reuse the call site's id;
 * at top level (call_stack==[], id in info_map) that id reaches IncrEval's
 * cache, where before it was a fresh (uncached) id. These guard against
 * re-entrant same-id caching corrupting the result or dirty propagation. */
let test_toplevel_cast_reuse = () => {
  let exp =
    parse_exp(
      "let add = fun (a, b) -> a + b in let g: Int -> Int = add(_, 1) in g(5)",
    );
  let (r1, _, incr1) = eval_incr(exp);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp);
  check(dhexp_typ, "cast call: reuse preserves result", r1, r2);
  check(bool, "cast call: reuse actually fired", true, has_reuse(incr2));
};

let test_toplevel_cast_edit = () => {
  let exp1 =
    parse_exp(
      "let add = fun (a, b) -> a + b in let g: Int -> Int = add(_, 1) in g(5)",
    );
  let (_, _, incr1) = eval_incr(exp1);
  let exp2 = replace_int_lit(~from=1, ~to_=2, exp1);
  /* g(5) = add(5, 2) = 7 after the edit; stale reuse of the cast call's id
     would wrongly keep 6 */
  let (expected, _, _) = eval_incr(exp2);
  let (r2, _, _) = eval_incr(~prev=incr1, exp2);
  check(
    dhexp_typ,
    "cast call: edit propagates (no stale reuse)",
    expected,
    r2,
  );
};

/* Reuse the tuple as a whole. Its child still owns the written id. */
let test_reuse_lifted_value = () =>
  List.iter(
    [
      "let a : (l=Int) = 1 in 2",
      "let a : (l=(l=Int)) = 1 in 2",
      "let a : (l=()) = test true end in 2",
    ],
    ~f=src => {
      let exp = parse_exp(src);
      let (_, _, prev) = eval_incr(exp);
      let edited = replace_int_lit(~from=2, ~to_=3, exp);
      let tuple = nth_top_level_rhs(0, snd(statics_and_elab(edited)));
      let (actual, _, incr) = eval_incr(~prev, edited);
      let (expected, _, _) = eval_incr(edited);
      check(dhexp_typ, src, expected, actual);
      check(bool, src, true, directly_reused(Exp.rep_id(tuple), incr));
    },
  );

/* A partial application that takes a label is cast to its type, and what is
 * bound is the cast. It has an entry of its own, or everything that uses the
 * function would run again. */
let test_cast_partial_application_reuse = () => {
  let exp =
    parse_exp(
      "let f = fun (a=x : Int, b=y : Int) -> x - y in let g = f(a=_, 3) in let r = g(10) in let _ = 55 in r",
    );
  let ap = nth_top_level_rhs(2, exp);
  let (r1, _, incr1) = eval_incr(exp);
  let (r2, _, incr2) =
    eval_incr(~prev=incr1, replace_int_lit(~from=55, ~to_=77, exp));
  check(dhexp_typ, "result unchanged", r1, r2);
  check(
    bool,
    "the call is reused after an unrelated edit",
    true,
    directly_reused(Exp.rep_id(ap), incr2),
  );
  let edited = replace_int_lit(~from=3, ~to_=4, exp);
  let (expected, _, _) = eval_incr(edited);
  let (r3, _, _) = eval_incr(~prev=incr1, edited);
  check(dhexp_typ, "an edit of the argument given counts", expected, r3);
};

/* Statics puts a cast around some expressions, with an id of its own. The entry
 * there is of the cast as the program has it, so it names what the expression
 * reads, and not the module of a type alias around it. */
let test_cast_has_the_entry_of_its_term = () =>
  List.iter(
    [
      (
        "defined",
        "module M = { type T = Int } in let f = fun (a=x : Int, b=y : Int) -> x - y in let g = (type T = M.T in f(a=_, 3)) in g",
        ["f"],
      ),
      (
        "not defined",
        "let f = fun (a=x : Int, b=y : Int) -> x - y in f(a=_, 3)",
        ["f"],
      ),
      (
        "of unknown type, as an argument",
        "let v : ? = 1 in let f = fun x : (a=Int) -> x in f(v)",
        ["v"],
      ),
      ("of another type than expected", "let v = 1 in v + true", []),
    ],
    ~f=((what, src, reads)) => {
      let (elab, eval_info) = StandaloneProgram.prepare(parse_exp(src));
      let cast = ref(None);
      let f_exp = (continue, e: Exp.t) => {
        switch (e.term) {
        | Asc({ term: DeferredAp(_) | Var("v") | Atom(Bool(_)), _ }, _) =>
          cast := Some(e)
        /* only the cast around these is asked about */
        | _ => ()
        };
        continue(e);
      };
      ignore(Exp.map_term(~f_exp, elab));
      switch (cast^) {
      | None => failf("%s: no cast in the program", what)
      | Some(cast) =>
        switch (EvalInfo.find_opt(Exp.rep_id(cast), eval_info)) {
        | None => failf("%s: no entry for the cast", what)
        | Some(entry) =>
          check(
            bool,
            what ++ ": the entry is of the cast",
            true,
            Exp.fast_equal_with_annotations(entry.program_term, cast),
          );
          check(
            list(string),
            what ++ ": what it reads",
            reads,
            List.map(Util.VarMap.to_list(entry.co_ctx.uses), ~f=fst),
          );
        }
      };
    },
  );

/* Applying a cast partial application (`let g : Int -> Int = f(0, _)`) must
 * not re-evaluate the already-evaluated DeferredAp and its captured arguments
 * on every call (regressing 10-partial-application.hzt after an edit from 219
 * to 245 incremental steps and re-walking captured values linearly). */
let test_annotated_partial_application_no_reeval = () => {
  let exp =
    parse_exp(
      {|let max = fun (a : Int, b : Int) -> if a > b then a else b in
let non_negative : Int -> Int = max(0, _) in
non_negative(5)|},
    );
  let edited = replace_int_lit(~from=5, ~to_=6, exp);
  let (_, _, prev) = eval_incr(exp);
  let (elab, eval_info) = StandaloneProgram.prepare(edited);
  let ((result, _), incr_steps) =
    Evaluator.evaluate_counting_work(
      ~prev,
      ~eval_info,
      ~env=Builtins.env_init,
      elab,
    );
  check(dhexp_typ, "edited result", parse_exp("6"), result);
  check(
    bool,
    Printf.sprintf(
      "incremental steps (%d) should not exceed dev's 219",
      incr_steps,
    ),
    true,
    incr_steps <= 219,
  );
  let edited_captured = replace_int_lit(~from=0, ~to_=10, exp);
  let (expected, _, _) = eval_incr(edited_captured);
  let (r3, _, _) = eval_incr(~prev, edited_captured);
  check(dhexp_typ, "editing captured arg still propagates", expected, r3);
  /* The cast overhead on a partial application must not grow with the size
     of its captured arguments. */
  let call_steps = (~annot, ~n) => {
    let xs = String.concat(~sep=", ", List.init(n, ~f=Int.to_string));
    let src =
      Printf.sprintf(
        "let f = fun (xs : [Int], y : Int) -> y in let g%s = f([%s], _) in g(1) + g(2)",
        annot,
        xs,
      );
    let (elab, eval_info) = StandaloneProgram.prepare(parse_exp(src));
    Evaluator.evaluate_counting_work(~eval_info, ~env=Builtins.env_init, elab)
    |> snd;
  };
  let overhead = n =>
    call_steps(~annot=" : Int -> Int", ~n) - call_steps(~annot="", ~n);
  check(
    int,
    "cast overhead is independent of captured list size",
    overhead(2),
    overhead(20),
  );
};

/* A function that calls itself through a cast partial application: each call
 * runs in a frame of its own, and none is given another's result. */
let test_recursion_through_cast_partial_application = () => {
  let exp =
    parse_exp(
      "let f : (Int, Int) -> Int = fun (a, n) -> if n < 1 then a else (let g : Int -> Int = f(a + n, _) in g(n - 1) * 2 + g(0)) in f(10, 3) + f(20, 2)",
    );
  let (_, _, prev) = eval_incr(exp);
  List.iter(
    [(10, 11), (3, 4), (20, 21), (2, 5)],
    ~f=((from, to_)) => {
      let edited = replace_int_lit(~from, ~to_, exp);
      let (expected, _, _) = eval_incr(edited);
      let (result, _, _) = eval_incr(~prev, edited);
      check(
        dhexp_typ,
        Printf.sprintf("%d becomes %d", from, to_),
        expected,
        result,
      );
    },
  );
};

/* So is a constructor that is bound to a name, at type arguments or not. */
let test_cast_constructor_reuse = () =>
  List.iter(
    [
      "let f : poly a -> a -> Option(a) = Some in let r = f@<Int>(10) in let _ = 55 in r",
      "let f = Some@<Int> in let r = f(10) in let _ = 55 in r",
      "type T = + C(Int) in let f = C in let r = f(10) in let _ = 55 in r",
      "type T(a) = + C(a, b=Int) in let f = C@<Int>(1, _) in let r = f(10) in let _ = 55 in r",
    ],
    ~f=src => {
      let exp = parse_exp(src);
      let body =
        switch (exp.term) {
        | TyAlias(_, _, body) => body
        | _ => exp
        };
      let call = nth_top_level_rhs(1, body);
      let (r1, _, incr1) = eval_incr(exp);
      let (r2, _, incr2) =
        eval_incr(~prev=incr1, replace_int_lit(~from=55, ~to_=77, exp));
      check(dhexp_typ, "result unchanged", r1, r2);
      check(bool, src, true, directly_reused(Exp.rep_id(call), incr2));
      let edited = replace_int_lit(~from=10, ~to_=11, exp);
      let (expected, _, _) = eval_incr(edited);
      let (r3, _, _) = eval_incr(~prev=incr1, edited);
      check(dhexp_typ, "an edit of the argument counts", expected, r3);
    },
  );

/* Regression test: builtins must participate in reuse.
 *
 * A subexpression that references a builtin (e.g. `string_length`) has that
 * builtin's name among those it reads. The builtin is bound in `Builtins.env_init`,
 * never via a let/pattern, so its name has no provenance entry unless the
 * reuse_map is seeded from the environment. Before that seeding,
 * an expression that reads a builtin could NEVER be reused — and neither could
 * anything downstream of it.
 *
 *   Run 1: n = string_length("hello"), _ = 55, n   -> 5
 *   Run 2: edit the unrelated `_ = 55` literal to 77.
 *
 * The `string_length("hello")` Ap is unrelated to the edited binding, so it
 * must be reused on run 2. */
let test_builtin_call_reuses_after_unrelated_edit = () => {
  let src = {|let n = string_length("hello") in
let _ = 55 in
n|};
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=55, ~to_=77, exp1);
  check(
    bool,
    "replace_int_lit actually changed the expression",
    true,
    !Exp.fast_equal(exp1, exp2),
  );
  /* Locate the `string_length("hello")` Ap by its string-literal argument. */
  let builtin_ap_id = {
    let found = ref(None);
    let f_exp = (continue, e: Exp.t): Exp.t => {
      switch (e.term) {
      | Ap(_, _, arg) =>
        switch (arg.term) {
        | Atom(String("hello")) => found := Some(Exp.rep_id(e))
        | _ => ()
        }
      | _ => ()
      };
      continue(e);
    };
    let _ = TermBase.Exp.map_term(~f_exp, exp1);
    switch (found^) {
    | Some(id) => id
    | None => failwith("could not locate `string_length(\"hello\")` Ap node")
    };
  };
  let (r1, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  check(
    dhexp_typ,
    "Run 1: string_length(\"hello\") = 5",
    parse_exp("5"),
    r1,
  );
  check(dhexp_typ, "Run 2: result unchanged = 5", parse_exp("5"), r2);
  /* The bug we're pinning: without seeding the reuse_map from env, the
   * builtin name that the Ap reads forces a permanent cache miss here. */
  check(
    bool,
    "string_length(\"hello\") Ap is reused on run 2",
    true,
    directly_reused(builtin_ap_id, incr2),
  );
};

/* Lexeme-only edits (e.g. an unknown operator @@ -> @@@) leave term
 * structure and ids intact, so reuse_check must compare lexeme traces —
 * otherwise the cached result displays the stale operator. */
let lexeme_edit_test =
  test_case(
    "lexeme-only edit invalidates reuse",
    `Quick,
    () => {
      let replace_lexeme = (from: string, to_: string, e: Exp.t): Exp.t =>
        Exp.map_term(
          ~f_exp=
            (continue, t: Exp.t) =>
              continue(
                Option.equal(String.equal, t.annotation.lexeme, Some(from))
                  ? {
                    ...t,
                    annotation: {
                      ...t.annotation,
                      lexeme: Some(to_),
                    },
                  }
                  : t,
              ),
          e,
        );
      let exp1 =
        switch (Haz3lcore.Parser.to_segment("let y = 1 @@ 2 in y", ~root=Exp)) {
        | Some(seg) => Haz3lcore.MakeTerm.go(seg).term
        | None => Alcotest.fail("parse failed")
        };
      let (r1, _, incr1) = eval_incr(exp1);
      let exp2 = replace_lexeme("@@", "@@@", exp1);
      let (r2, _, _) = eval_incr(~prev=incr1, exp2);
      let has_lex = (l, e: Exp.t) => {
        let has = ref(false);
        let f_exp = (continue, e: Exp.t) => {
          has :=
            has^ || Option.equal(String.equal, e.annotation.lexeme, Some(l));
          continue(e);
        };
        let _ = Exp.map_term(~f_exp, e);
        has^;
      };
      check(bool, "first result carries @@", true, has_lex("@@", r1));
      check(bool, "second result carries @@@", true, has_lex("@@@", r2));
      check(bool, "second result not stale @@", false, has_lex("@@", r2));
    },
  );

/* Replace every type node [from] by [to_] in [exp], preserving every other
 * id: an ascription edited in place. */
let retype = (~from: Typ.term, ~to_: Typ.term, exp: Exp.t): Exp.t => {
  let f_typ = (continue, t: Typ.t): Typ.t =>
    Typ.fast_equal(t, Typ.with_term(t, from))
      ? Typ.with_term(t, to_) : continue(t);
  TermBase.Exp.map_term(~f_typ, exp);
};

/* Evaluating [after] reusing the cache from evaluating [before] gives the
 * same result as evaluating [after] from scratch. [after] must be derived
 * from [before] by an id-preserving edit, or nothing is reused. */
let incremental_matches_fresh = (~before: Exp.t, ~after: Exp.t) => {
  check(
    bool,
    "the edit changed the expression",
    false,
    Exp.fast_equal(before, after),
  );
  let (r_fresh, _, _) = eval_incr(after);
  let (_, _, incr_prev) = eval_incr(before);
  let (r_incr, _, _) = eval_incr(~prev=incr_prev, after);
  check(dhexp_typ, "incremental matches fresh", r_fresh, r_incr);
};

/* An ascription is part of a binding's value: `1` bound as `x : Int` is `1`,
 * bound as `x : Bool` it is the failed cast, so editing the annotation must
 * invalidate the cached use of `x` rather than hand back the old `1`. */
let test_asc_edit_invalidates_binding = () => {
  let before = parse_exp({|let x : Int = 1 in x|});
  incremental_matches_fresh(
    ~before,
    ~after=retype(~from=Atom(Int), ~to_=Atom(Bool), before),
  );
};

let test_module_function_member_reused = () => {
  let before =
    parse_exp(
      {|module W = { let f = fun m -> m; let check = fun _ -> f(180) } in W.check(())|},
    );
  incremental_matches_fresh(
    ~before,
    ~after=replace_int_lit(~from=180, ~to_=181, before),
  );
};

let test_module_member_moved_above_dependency = () => {
  let before = parse_exp({|module M = { let x = 1; let y = x + 1 } in M.y|});
  let reorder = (continue, e: Exp.t): Exp.t =>
    switch (e.term) {
    | Module(items) => {
        ...e,
        term: Module(List.rev(items)),
      }
    | _ => continue(e)
    };
  incremental_matches_fresh(
    ~before,
    ~after=TermBase.Exp.map_term(~f_exp=reorder, before),
  );
};

/* Keep ids: these are annotation edits, not a freshly parsed program. */
let module_annotation_edits =
  List.map(
    [
      (
        "module member annotation",
        {|module M : {let x : Int} = {let x = 1} in M.x|},
      ),
      (
        "nested module signature",
        {|module M : {module N : {let x : Int}} = {module N = {let x = 1}} in M.N.x|},
      ),
      (
        "signature hole becomes concrete",
        {|module M : {let x : ?} = {let x = 1} in M.x|},
      ),
    ],
    ~f=((name, code)) =>
    test_case(
      name,
      `Quick,
      () => {
        let before = parse_exp(code);
        let after =
          TermBase.Exp.map_term(
            ~f_typ=
              (continue, t) =>
                switch (Typ.written_term(t)) {
                | Atom(Int)
                | Unknown(_) => Typ.with_term(t, Atom(Bool))
                | _ => continue(t)
                },
            before,
          );
        incremental_matches_fresh(~before, ~after);
        incremental_matches_fresh(~before=after, ~after=before);
      },
    )
  );

/* An edit that changes how the result is shown. As text: the comparison of terms
 * is what is tested. */
let check_shown_edit = (exp: Exp.t, edited: Exp.t) => {
  let (before, _, incr) = eval_incr(exp);
  let (fresh, _, _) = eval_incr(edited);
  let (reused, _, _) = eval_incr(~prev=incr, edited);
  let show = QCheck_Util.show_core_exp;
  check(
    bool,
    "the edit changes the result",
    false,
    String.equal(show(before), show(fresh)),
  );
  check(string, "as from scratch", show(fresh), show(reused));
};

/* `typfun a b` is a malformed type pattern, whose pieces the result shows. */
let test_malformed_type_pattern_edit = () => {
  let exp = parse_exp("let f = typfun a b -> 1 in f");
  let edited =
    Exp.map_term(
      ~f_tpat=
        (continue, t: TPat.t) =>
          switch (t.term) {
          | Var(x) when TyVar.equal(x, TyVar.of_written("b")) => {
              ...t,
              term: Var(TyVar.of_written("c")),
            }
          | Var(_)
          | Nonrec(_)
          | Param(_)
          | Tuple(_)
          | Parens(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => continue(t)
          },
      exp,
    );
  check_shown_edit(exp, edited);
};

/* Filter the whole scope independently, so even a mistake shared by
   fresh and extended projections has to agree with the definition. */
let matches_scope = (names, scope, projected) => {
  open IncrEval;
  module M = Util.Maps.StringMap;
  let used =
    M.filter_keys(scope, ~f=name =>
      List.Assoc.mem(names, name, ~equal=String.equal)
    );
  let dirty =
    M.exists(used, ~f=(p: provenance) => Poly.equal(p.flag, Dirty));
  let expected =
    M.map(used, ~f=(p: provenance) =>
      {
        ...p,
        flag: Clean,
      }
    );
  Bool.equal(dirty, is_dirty(projected))
  && M.equal(Poly.equal, expected, bindings(projected));
};

let qcheck_dependencies = {
  open IncrEval;
  let vars =
    QCheck.(list_size(Gen.int_bound(6), pair(int_bound(3), bool)));
  let apply = (init, vars) =>
    List.fold(vars, ~init, ~f=(map, (n, dirty)) =>
      Util.Maps.StringMap.set(
        map,
        ~key=Int.to_string(n),
        ~data={
          source: Id.mk(),
          path: [],
          flag: dirty ? Dirty : Clean,
        },
      )
    );
  QuickAndSlow.law(
    ~quick=50,
    ~count=1000,
    "A parent projection does not change the dependencies",
    QCheck.(triple(vars, vars, list_size(Gen.int_bound(6), int_bound(3)))),
    ((a, b, keys)) => {
      let before = apply(empty_reuse_map, a);
      let next_scopes = [
        apply(empty_reuse_map, b),
        apply(before, b),
        Util.Maps.StringMap.remove(before, "0"),
      ];
      let names = List.map(keys, ~f=n => (Int.to_string(n), []));
      let check = matches_scope(names);
      /* A name missing through one extension may be bound at the next. */
      List.for_all(
        [0, 1, 2],
        ~f=n => {
          let tail = project(~parent=None, before, List.drop(names, n));
          let extended = project(~parent=Some(tail), before, names);
          check(before, extended)
          && List.for_all(
               next_scopes,
               ~f=now => {
                 let fresh = project(~parent=None, now, names);
                 let after = parent =>
                   project(~parent=Some(parent), now, names);
                 check(now, fresh)
                 && check(now, after(tail))
                 && check(now, after(extended));
               },
             );
        },
      );
    },
  );
};

/* A comparison that remembers answers what `with_annotations(syntactic)` does,
   which lists all annotations instead of comparing each at its term, whatever it
   was asked before. The programs are versions of one, so that expressions in
   them share ids, as they do in the cache and the edited program: copied, with
   an expression replaced or in parentheses, and, for each sort of term, with
   only the spelling of one changed, or with a leading plus given to a sum. One
   memory compares the program with each version, both ways, and in them every
   two expressions and types with the same id, outermost first, as the reuse
   check asks. */
let qcheck_remembering_equality_agrees = {
  let terms = (e: Exp.t): (list(Exp.t), list(Typ.t)) => {
    let (exps, typs) = (ref([]), ref([]));
    let f_typ = (continue, t) => {
      typs := [t, ...typs^];
      continue(t);
    };
    /* As in EvalInfo, a module can be compared again starting at
       any binding, including after the item where a comparison failed. */
    let rec suffixes = items =>
      switch (items) {
      | [] => ()
      | [item, ...rest] =>
        if (Option.is_some(Mod.suffix_id(item))) {
          exps := [Mod.suffix(items), ...exps^];
        };
        suffixes(rest);
      };
    let f_exp = (continue, e: Exp.t) => {
      exps := [e, ...exps^];
      switch (e.term) {
      | Module([_, ...rest]) => suffixes(rest)
      | _ => ()
      };
      continue(e);
    };
    let _ = Exp.map_term(~f_exp, ~f_typ, e);
    (List.rev(exps^), List.rev(typs^));
  };
  let marked = (mark, t: IdTagged.t(_)) => {
    ...t,
    annotation:
      switch (mark) {
      | `Lexeme => {
          ...t.annotation,
          lexeme: Some("respelled"),
        }
      | `Mask => {
          ...t.annotation,
          incomplete: [
            (
              IdTagged.rep_id(t),
              {
                present: [0],
                prefixes: [],
              },
            ),
          ],
        }
      },
  };
  /* Only the number of a sum's ids tells of the plus. */
  let with_other_plus = (variants, t: Typ.t): Typ.t => {
    let written = Grammar.written(t);
    Grammar.typ({
      ...written,
      annotation: {
        ...written.annotation,
        ids:
          ConstructorMap.has_leading_plus(~ids=Typ.ids(t), variants)
            ? [Typ.rep_id(t)] : Typ.ids(t) @ List.init(50, ~f=_ => Id.mk()),
      },
    });
  };
  /* map_term also makes a temporary Var for each sum constructor so
     that ids can be renamed. Only a node in the grammar stores a change
     to its lexeme or mask. Choose among those actual annotations. */
  let written_annotations = e => {
    let found = ref([]);
    let _ =
      Grammar.map_exp_annotation(
        ann => {
          found := [ann, ...found^];
          ann;
        },
        e,
      );
    found^;
  };
  /* The n-th term of the kind changed, modulo how many there are, or None if
     there is none. */
  let change_nth = (n, mark, kind, e: Exp.t): option(Exp.t) => {
    let count = ref(0);
    let written = Poly.equal(kind, `Typ) ? written_annotations(e) : [];
    let visit = (at: option(int)) => {
      count := 0;
      let change = (here, changed, continue, t) =>
        if (here) {
          let chosen = Option.equal(Int.equal, at, Some(count^));
          count := count^ + 1;
          chosen ? changed(t) : continue(t);
        } else {
          continue(t);
        };
      let of_kind = (kind', continue, t: IdTagged.t(_)) =>
        change(Poly.equal(kind, kind'), marked(mark), continue, t);
      let f_exp = (continue, e: Exp.t) =>
        switch (kind) {
        | `Hole =>
          /* Make a real edit also when the chosen expression is a hole. */
          let changed = (e: Exp.t) =>
            switch (e.term) {
            | EmptyHole => IdTagged.FreshGrammar.Exp.int(~ann=e.annotation, 0)
            | _ => {
                ...e,
                term: EmptyHole,
              }
            };
          change(true, changed, continue, e);
        | `Paren => change(true, e => Exp.fresh(Parens(e)), continue, e)
        | _ => of_kind(`Exp, continue, e)
        };
      let visit_typ = Grammar.map_written(of_kind(`Typ));
      let f_typ = (continue, t: Typ.t) =>
        switch (kind, Typ.written_term(t)) {
        /* One entry alone always has the plus. */
        | (`Plus, Sum([_, _, ..._] as variants)) =>
          change(true, with_other_plus(variants), continue, t)
        | (`Typ, _)
            when
              !
                List.mem(
                  written,
                  Grammar.written(t).annotation,
                  ~equal=phys_equal,
                ) =>
          continue(t)
        | _ => visit_typ(continue, t)
        };
      Exp.map_term(
        ~f_exp,
        ~f_typ,
        ~f_pat=of_kind(`Pat),
        ~f_tpat=of_kind(`TPat),
        ~f_rul=of_kind(`Rul),
        ~f_mod=of_kind(`Mod),
        ~f_sig=of_kind(`Sig),
        ~f_mpat=of_kind(`MPat),
        ~f_hyp=of_kind(`Hyp),
        ~f_label=of_kind(`Label),
        e,
      );
    };
    ignore(visit(None));
    if (count^ > 0) {
      Some(visit(Some(n mod count^)));
    } else {
      switch (kind) {
      | `Hole
      | `Paren
      | `Exp
      | `Typ =>
        QCheck.Test.fail_report(
          "the ascribed expression did not supply a required edit",
        )
      | _ => None
      };
    };
  };
  /* A copy agrees, and each actual edit disagrees, with or without memoization. */
  let agrees = ((e, t, n, mark)) => {
    let e = Exp.fresh(Asc(e, t));
    let versions =
      [(`Copy, Exp.map_term(e))]
      @ List.filter_map(
          [
            `Hole,
            `Paren,
            `Plus,
            `Exp,
            `Pat,
            `Typ,
            `TPat,
            `Rul,
            `Mod,
            `Sig,
            `MPat,
            `Hyp,
            `Label,
          ],
          ~f=kind =>
          Option.map(change_nth(n, mark, kind, e), ~f=e => (kind, e))
        );
    let same = Equality.syntactic_with_annotations_remembering();
    let plain = Equality.syntactic_with_annotations;
    let listing = Equality.(with_annotations(syntactic));
    let agree = (id, same, listing, xs, ys) =>
      List.for_all(xs, ~f=x =>
        List.for_all(ys, ~f=y =>
          !Id.equal(id(x), id(y))
          || Bool.equal(same(x, y), listing(x, y))
        )
      );
    let (exps, typs) = terms(e);
    List.for_all(
      versions,
      ~f=((kind, version)) => {
        let (exps', typs') = terms(version);
        let expected = listing.exp(e, version);
        Bool.equal(plain.exp(e, version), expected)
        && Bool.equal(same.exp(e, version), expected)
        && Bool.equal(same.exp(version, e), expected)
        /* What was changed is seen: neither overlooks it. */
        && (
          switch (kind) {
          | `Copy => plain.exp(e, version)
          | _ => !plain.exp(e, version)
          }
        )
        && agree(Exp.rep_id, same.exp, listing.exp, exps, exps')
        && agree(Exp.rep_id, same.exp, listing.exp, exps', exps)
        && agree(Typ.rep_id, same.typ, listing.typ, typs, typs')
        && agree(Typ.rep_id, same.typ, listing.typ, typs', typs);
      },
    );
  };
  let cases = size =>
    QCheck.(
      quad(
        QCheck_Util.arb_exp_full(~size, ~fuel=2, ~loose_rules=true, ()),
        /* So few of the expressions have a type that some of its forms would
           hardly be drawn. */
        QCheck_Util.arb_typ_full(~size, ~fuel=2, ()),
        nat_small,
        make(Gen.oneof_list([`Lexeme, `Mask])),
      )
    );
  let members = {
    MenhirParser.AST.(
      QCheck.(
        quad(
          QCheck_Util.core_exps(
            make(gen_module_member(~size=2, ~fuel=1, ())),
          ),
          QCheck_Util.core_typs(
            make(gen_signature_member(~size=2, ~fuel=1, ())),
          ),
          nat_small,
          make(Gen.oneof_list([`Lexeme, `Mask])),
        )
      )
    );
  };
  let name = "Remembering comparisons does not change an answer";
  QuickAndSlow.law(
    ~quick=16,
    ~count=2000,
    ~slow_cases=cases(8),
    name,
    /* Comparing all descendants is quadratic. */
    cases(2),
    agrees,
  )
  /* The generated programs rarely have a member of either sort. */
  @ QuickAndSlow.law(
      ~quick=50,
      ~count=200,
      name ++ " for module and signature items",
      members,
      agrees,
    );
};

let parse_completed = (src: string): Exp.t =>
  switch (Haz3lcore.Parser.to_segment(src, ~root=Exp)) {
  | Some(seg) =>
    let result =
      CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
    let masks = CanonicalCompletion.masks_of_records(result.shard_records);
    MakeTerm.go_impl(~masks, result.completed_seg).term;
  | None => Alcotest.fail("parse failed")
  };

/* Clear the masks of the first node that has any (`~only_first`) or of
 * every node, simulating typing the missing closer(s). */
let clear_masks = (~only_first: bool, e: Exp.t): Exp.t => {
  let cleared = ref(false);
  Exp.map_term(
    ~f_exp=
      (continue, t: Exp.t) =>
        if (!List.is_empty(t.annotation.incomplete)
            && !(only_first && cleared^)) {
          cleared := true;
          continue({
            ...t,
            annotation: {
              ...t.annotation,
              incomplete: [],
            },
          });
        } else {
          continue(t);
        },
    e,
  );
};

/* Typing the `)` of `Water(5` completes the existing tile: structure,
 * ids and lexemes stay the same and only the shard-provenance masks go.
 * Reuse must notice, or the sample keeps printing `Water(5`. */
let completion_edit_test =
  test_case(
    "completing a tile invalidates reuse",
    `Quick,
    () => {
      let has_masks = (e: Exp.t) =>
        !Id.Map.is_empty(ExpToSegment.collect_shard_masks(Exp(e)));
      let exp1 =
        parse_completed("type W = Water(Int) in let y = Water(5 in y");
      let exp2 = clear_masks(~only_first=false, exp1);
      check(bool, "source carries a mask", true, has_masks(exp1));
      check(
        bool,
        "recompute gate sees the edit",
        false,
        Exp.fast_equal_with_annotations(exp1, exp2),
      );
      let (_, _, incr1) = eval_incr(exp1);
      let root = Exp.rep_id(snd(statics_and_elab(exp1)));
      check(
        bool,
        "unchanged program reuses the root",
        true,
        directly_reused(root, rerun(~prev=incr1, exp1)),
      );
      check(
        bool,
        "completed program is re-evaluated",
        false,
        directly_reused(root, rerun(~prev=incr1, exp2)),
      );
    },
  );

/* With several incomplete tiles, completing just one must still be seen. */
let partial_completion_edit_test =
  test_case(
    "completing one of several tiles invalidates reuse",
    `Quick,
    () => {
      let exp1 =
        parse_completed(
          "type W = Water(Int) in let y = Water(5 in let z = Water(6 in y",
        );
      let exp2 = clear_masks(~only_first=true, exp1);
      let exp3 = clear_masks(~only_first=false, exp1);
      check(
        bool,
        "one cleared mask is seen",
        false,
        Exp.fast_equal_with_annotations(exp1, exp2),
      );
      check(
        bool,
        "partial and full completion differ",
        false,
        Exp.fast_equal_with_annotations(exp2, exp3),
      );
      let (_, _, incr1) = eval_incr(exp1);
      let root = Exp.rep_id(snd(statics_and_elab(exp1)));
      check(
        bool,
        "partially completed program is re-evaluated",
        false,
        directly_reused(root, rerun(~prev=incr1, exp2)),
      );
    },
  );

/* [exp] with the type [from] written as [to_] where it is used, each node with
   the id it has. */
let replace_type_name = (~from: string, ~to_: string, exp: Exp.t): Exp.t => {
  let f_typ = (continue, ty: Typ.t): Typ.t =>
    switch (Typ.written_term(ty)) {
    | Var(x) when String.equal(TyVar.written(x), from) =>
      Typ.with_term(ty, Var(TyVar.of_written(to_)))
    | _ => continue(ty)
    };
  TermBase.Exp.map_term(~f_typ, exp);
};

/* A result is shown with the names its types were written by, so one from
   before an edit of such a name is stale, though the types are equal. */
let type_name_edit_test = (name, src) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp1 = parse_exp(src);
      let exp2 = replace_type_name(~from="Age", ~to_="Size", exp1);
      let (elab1, elab2) = (
        snd(statics_and_elab(exp1)),
        snd(statics_and_elab(exp2)),
      );
      check(
        bool,
        "recompute gate sees no edit where there is none",
        true,
        Exp.fast_equal_with_annotations(elab1, snd(statics_and_elab(exp1))),
      );
      check(
        bool,
        "recompute gate sees the edit",
        false,
        Exp.fast_equal_with_annotations(elab1, elab2),
      );
      let (_, _, incr1) = eval_incr(exp1);
      let (again, _, _) = eval_incr(~prev=incr1, exp2);
      let (afresh, _, _) = eval_incr(exp2);
      check(
        bool,
        "the result is as from scratch, names too",
        true,
        Exp.fast_equal_with_annotations(again, afresh),
      );
      let (before, _, _) = eval_incr(exp1);
      check(
        bool,
        "and not as before",
        false,
        Exp.fast_equal_with_annotations(again, before),
      );
    },
  );

/* Regression (#2462): directly under a `Closure`, a function value is left
 * unwrapped, since the enclosing `Closure` supplies its environment. Here
 * the `fun` is the body of `let b`, so it is evaluated under `let b`'s
 * `Closure`. Editing `b` invalidates the lets but not the `fun`, whose free
 * variables are unchanged, so the second run reuses its cached value. That
 * value must carry its environment: replayed without it, the enclosing
 * `Closure` has nothing to add and the result diverges from a fresh run
 * (the value is left without its bindings and evaluation gets stuck). */
let check_reuse_keeps_env = (src: string) => {
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=2, ~to_=3, exp1);
  let (_, _, incr1) = eval_incr(exp1);
  let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
  let (fresh, _, _) = eval_incr(exp2);
  check(bool, "second run reused entries", true, has_reuse(incr2));
  check(dhexp_typ, "incremental result matches a fresh run", fresh, r2);
};

let test_reuse_keeps_function_env = () =>
  check_reuse_keeps_env("let a = 1 in let b = 2 in fun x -> a + x");

/* The same for a type function, which is likewise left unwrapped under a
 * `Closure`. */
let test_reuse_keeps_type_function_env = () =>
  check_reuse_keeps_env("let a = 1 in let b = 2 in typfun T -> a");

/* What follows the top-level definitions of `exp`, replaced by `line`: the
 * edit of a program's last line, which leaves its definitions, and their
 * ids, as they were. */
let rec replace_last_line = (~line: string, exp: Exp.t): Exp.t =>
  switch (exp.term) {
  | Let(p, def, body) => {
      ...exp,
      term: Let(p, def, replace_last_line(~line, body)),
    }
  /* The last line is whatever is not a definition, in any form there is or
     will be. */
  | _ => parse_exp(line)
  };

/* `edited`, evaluated with the cache of `exp`, gives `expected`, as it does
 * from scratch. */
let check_edit = (~expected: string, exp: Exp.t, edited: Exp.t) => {
  let (_, _, prev) = eval_incr(exp);
  let (fresh, _, _) = eval_incr(edited);
  let (incremental, _, _) = eval_incr(~prev, edited);
  check(dhexp_typ, "from scratch", parse_exp(expected), fresh);
  check(dhexp_typ, "incrementally", parse_exp(expected), incremental);
};

/* The body of a type function depends on the type argument substituted into
 * it. Kept under its own id, the body for `Int` was served for `String`. */
let test_type_argument_edit = () => {
  let exp =
    parse_exp(
      "let f : poly a -> a -> a = typfun a -> fun x -> x in f@<Int>(1) + 1",
    );
  let line = {|f@<String>("s") ++ "t"|};
  check_edit(~expected={|"st"|}, exp, replace_last_line(~line, exp));
};

/* With two applications in one program, the cache kept the body of the later
 * one. The edit is in `f`'s definition, so both run again, and the first was
 * served the body for `String`. */
let test_two_type_arguments = () => {
  let exp =
    parse_exp(
      {|let f : poly a -> a -> a = (let k = 1 in typfun a -> fun x -> x) in
(f@<Int>(2), f@<String>("s"))|},
    );
  check_edit(
    ~expected={|(2, "s")|},
    exp,
    replace_int_lit(~from=1, ~to_=3, exp),
  );
};

/* The body of a type function runs in the environment of its definition. At
 * the application another `n` is in scope, which the edit leaves alone. */
let test_type_function_env_edit = () => {
  let exp =
    parse_exp(
      "let n = 1 in let f = typfun a -> n + 10 in let n = 2 in f@<Int> + n",
    );
  check_edit(~expected="17", exp, replace_int_lit(~from=1, ~to_=5, exp));
};

let replace_annotation = (~from: string, ~to_: string, exp: Exp.t): Exp.t => {
  let typ = (s: string): Typ.t =>
    switch (parse_exp("? : " ++ s).term) {
    | Asc(_, t) => t
    /* An ascription was written, so any other form means that the test's
       type does not parse. */
    | _ => failwith("replace_annotation: not a type: " ++ s)
    };
  let (from, to_) = (typ(from), typ(to_));
  TermBase.Exp.map_term(
    ~f_typ=
      (continue, t: Typ.t) =>
        Typ.fast_equal(t, from)
          ? Typ.with_term(t, Typ.written_term(to_)) : continue(t),
    exp,
  );
};

/* A type function applied at another type, and one that reads a variable which
 * another definition shadows where it is applied */
let test_type_functions_after_edit = () => {
  let shadowed =
    parse_exp(
      "let x = 1 in let f = typfun a -> x + 2 in let x = 100 in f@<Int>",
    );
  check_edit(
    ~expected="7",
    shadowed,
    replace_int_lit(~from=1, ~to_=5, shadowed),
  );
  List.iter(
    [
      ("let id = typfun a -> fun x : a -> x in id@<Int>(3)", "true"),
      (
        "let id = typfun a -> fun x : a -> x in if id@<Int>(3) then 7 else 8",
        "7",
      ),
    ],
    ~f=((src, expected)) => {
      let exp = parse_exp(src);
      let to_true = (continue, e: Exp.t): Exp.t =>
        switch (e.term) {
        | Atom(Int(n)) when Bigint.equal(n, Bigint.of_int(3)) => {
            ...e,
            term: Atom(Bool(true)),
          }
        /* Only the argument changes, whatever other forms exist. */
        | _ => continue(e)
        };
      check_edit(
        ~expected,
        exp,
        replace_annotation(~from="Int", ~to_="Bool", exp)
        |> Exp.map_term(~f_exp=to_true),
      );
    },
  );
};

/* Applying a function through an ascription evaluates the function's value
 * once more, at the application. It is `h`'s inner function, whose `n` is
 * the argument of `h`, not the outer `n` in scope at the application. */
let test_ascribed_function_value_edit = () => {
  let exp =
    parse_exp(
      {|let n = 1 in
let h : Int -> ? = fun n -> (fun (x, y) -> x + y + n)(_, 10) in
let g : Int -> Int = h(3) in g(100) + n|},
    );
  check_edit(~expected="115", exp, replace_int_lit(~from=3, ~to_=4, exp));
};

/* The same for a projection from each of a list of labeled tuples. */
let test_projected_function_value_edit = () => {
  let exp =
    parse_exp(
      {|let g = fun n -> [(a=fun x -> x + n)] in
let n = 7 in case g(3).a | [f] => f(100) + n | _ => 0 end|},
    );
  check_edit(~expected="111", exp, replace_int_lit(~from=3, ~to_=4, exp));
};

/* Replaces the annotation written `from` by `to_`, keeping its id. */

/* Statics casts the entries of a tuple that is the argument of a call to the
 * types of the parameters, so another tuple is evaluated after an edit of one
 * of these types. */
let test_parameter_type_edit = () => {
  let exp =
    parse_exp(
      "let v : ? = 1 in let f = fun (x : String, y : Bool) -> x in f(v, true)",
    );
  check_edit(
    ~expected="1",
    exp,
    replace_annotation(~from="String", ~to_="Int", exp),
  );
};

/* An ascription is pushed into the expression it is on: `y::[y]` is
 * evaluated as `(y : Int)::([y] : [Int])` under its own id, and its
 * elaboration says nothing of `Int`. */
let test_ascription_edit = () => {
  let exp =
    parse_exp(
      {|let y : ? = "s" in case (y::[y] : [Int]) | [a, b] => a ++ b | _ => "" end|},
    );
  check_edit(
    ~expected={|"ss"|},
    exp,
    replace_annotation(~from="[Int]", ~to_="[String]", exp),
  );
};

/* An annotated pattern ascribes the value it binds, so what reads `l`
 * depends on the annotation, with the definition as it was. */
let test_pattern_annotation_edit = () => {
  let exp =
    parse_exp(
      {|let y : ? = "s" in let l : [Int] = y::[y] in case l | [a, b] => a ++ b | _ => "" end|},
    );
  check_edit(
    ~expected={|"ss"|},
    exp,
    replace_annotation(~from="[Int]", ~to_="[String]", exp),
  );
};

/* A sum type is shown with its entries in the order in which they are written, */
let test_reversed_sum_edit = () => {
  let exp = parse_exp("let x : A + B = ? in x");
  let reversed =
    Exp.map_term(
      ~f_typ=
        (continue, t: Typ.t) =>
          switch (Typ.written_term(t)) {
          | Sum(entries) => Typ.with_term(t, Sum(List.rev(entries)))
          /* There is only the one sum. */
          | _ => continue(t)
          },
      exp,
    );
  check_shown_edit(exp, reversed);
};

/* and with those that repeat a constructor. */
let test_repeated_constructor_edit = () => {
  let exp = parse_exp("let x : A + A(Int) = ? in x");
  check_shown_edit(exp, replace_annotation(~from="Int", ~to_="String", exp));
};

/* `x` bound by each of these patterns to the same definition is a different
 * value, so what reads it is not reused when one becomes another. */
let test_provenance_tells_patterns_apart = () => {
  let provenance = (pat: string): IncrEval.reuse_map =>
    switch (parse_exp("let " ++ pat ++ " = ? in ?").term) {
    | Let(p, _, _) =>
      IncrEval.pat_provenance(~source_id=Id.invalid, ~flag=Clean, p)
    /* A let was written, so any other form means that the pattern does not
       parse. */
    | _ => failwith("not a pattern: " ++ pat)
    };
  let patterns = [
    "x",
    "(x, _)",
    "(_, x)",
    "(x, _, _)",
    "[x]",
    "[x, _]",
    "[_, x]",
    "x::_",
    "_::x",
    "A(x)",
    "B(x)",
    "(a=x, _)",
    "(b=x, _)",
    "x : Int",
    "x : String",
    "(x, _) : (Int, Int)",
    "(x : Int, _)",
  ];
  /* Parsed once each, not once for each pair */
  let patterns = List.map(patterns, ~f=pat => (pat, provenance(pat)));
  List.iteri(patterns, ~f=(i, (p, provenance_p)) =>
    List.iteri(patterns, ~f=(j, (q, provenance_q)) =>
      check(
        bool,
        p ++ " and " ++ q,
        i == j,
        IncrEval.equal_reuse_map(
          ~same_typ=Equality.syntactic_with_annotations.typ,
          provenance_p,
          provenance_q,
        ),
      )
    )
  );
};

/* In a recursive definition of several names, each read of a name inside it
 * matches the definition against the pattern again, so `h`'s closure holds
 * the annotation of `g`, though the definition says nothing of it. */
let test_recursive_pattern_annotation_edit = () => {
  let exp =
    parse_exp(
      {|let y : ? = "s" in
let (g : Int -> Int, h) = (fun n -> y, fun n -> g(n)) in h(1)|},
    );
  check_edit(
    ~expected={|"s"|},
    exp,
    replace_annotation(~from="Int -> Int", ~to_="Int -> String", exp),
  );
};

/* Under an annotation that stays, what is inside is reused as before. */
let test_annotated_reuses_after_unrelated_edit = () => {
  let exp =
    parse_exp(
      "let y : ? = 1 in let l : [Int] = (y + 2)::[y] in let knob = 7 in (l, knob)",
    );
  let edited = replace_int_lit(~from=7, ~to_=8, exp);
  let (_, _, prev) = eval_incr(exp);
  let (result, _, incr) = eval_incr(~prev, edited);
  check(dhexp_typ, "result", parse_exp("([3, 1], 8)"), result);
  let (_, elab) = statics_and_elab(edited);
  check(
    bool,
    "l's definition is reused",
    true,
    directly_reused(Exp.rep_id(nth_top_level_rhs(1, elab)), incr),
  );
};

/* The application of a type function is itself still reused. */
let test_type_application_reuses_after_unrelated_edit = () => {
  let exp =
    parse_exp(
      "let f : poly a -> a -> a = typfun a -> fun x -> x in let r = f@<Int>(1) in let knob = 7 in r + knob",
    );
  let edited = replace_int_lit(~from=7, ~to_=8, exp);
  let (_, _, prev) = eval_incr(exp);
  let (result, _, incr) = eval_incr(~prev, edited);
  check(dhexp_typ, "result", parse_exp("9"), result);
  check(
    bool,
    "f@<Int>(1) is reused",
    true,
    directly_reused(Exp.rep_id(nth_top_level_rhs(1, exp)), incr),
  );
};

/* Replace the float literal `from` with `to_` everywhere in `exp`, keeping
 * ids, as `replace_int_lit` does for ints. */
let replace_float_lit = (~from: float, ~to_: float, exp: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (continue, t: Exp.t) =>
        switch (t.term) {
        | Atom(Float(x)) =>
          Util.FloatUtil.same(x, from)
            ? {
              ...t,
              term: Atom(Float(to_)),
            }
            : t
        /* Intentionally a wildcard: only float literals change, and every
           other form, leaf or not, goes to `continue`, the standard
           traversal, which recurses into its children. So an expression form
           this doesn't name is still searched for floats rather than
           skipped, and listing them all would only add churn here. */
        | _ => continue(t)
        },
    exp,
  );

/* Reuse gates on term equality, which compares floats by bits, so
 * replacing the literal `from` with `to_` (same ids) must not reuse the stale
 * result, and the incremental run must agree with a fresh one. `1e-9` and
 * `2e-9` are close but not equal; `0.0` and `-0.0` are equal under
 * polymorphic equality, which `Statics.mk`'s memo key would otherwise use. */
let float_literal_edit_test = (~from: float, ~to_: float) =>
  test_case(
    Printf.sprintf(
      "float literal edit %h -> %h invalidates reuse",
      from,
      to_,
    ),
    `Quick,
    () => {
      let exp1 =
        IdTagged.FreshGrammar.(
          Exp.let_(
            Pat.var("x"),
            Exp.float(from),
            Exp.tuple([
              Exp.var("x"),
              Exp.bin_op(
                Operators.Float(Divide),
                Exp.float(1.0),
                Exp.var("x"),
              ),
            ]),
          )
        );
      let (_, _, incr1) = eval_incr(exp1);
      let root = Exp.rep_id(exp1);
      check(
        bool,
        "unchanged program is reused",
        true,
        directly_reused(root, rerun(~prev=incr1, exp1)),
      );
      let exp2 = replace_float_lit(~from, ~to_, exp1);
      check(
        bool,
        "edited program is re-evaluated",
        false,
        directly_reused(root, rerun(~prev=incr1, exp2)),
      );
      let (r2, _, _) = eval_incr(~prev=incr1, exp2);
      let (fresh, _, _) = eval_incr(exp2);
      let expected =
        IdTagged.FreshGrammar.(
          Exp.tuple([Exp.float(to_), Exp.float(1.0 /. to_)])
        );
      check(dhexp_typ, "incremental result matches a fresh run", fresh, r2);
      check(dhexp_typ, "after the edit", expected, r2);
    },
  );

/* Replace the float pattern literal `from` with `to_` everywhere in `exp`,
 * keeping ids; expression literals are left alone. */
let replace_float_pat = (~from: float, ~to_: float, exp: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_pat=
      (continue, t: Pat.t) =>
        switch (t.term) {
        | Atom(Float(x)) =>
          Util.FloatUtil.same(x, from)
            ? {
              ...t,
              term: Atom(Float(to_)),
            }
            : t
        /* Intentionally a wildcard: only float literals change, and every
           other form, leaf or not, goes to `continue`, the standard
           traversal, which recurses into its children. So a pattern form
           this doesn't name is still searched for floats rather than
           skipped, and listing them all would only add churn here. */
        | _ => continue(t)
        },
    exp,
  );

/* Patterns match floats by bits, so an id-preserving edit of a signed-zero
 * pattern flips which arm `0.0` takes. The edit changes only a pattern, so
 * it must still reach statics (whose memo key carries pattern float bits)
 * and invalidate reuse, and the incremental run must agree with a fresh
 * one. */
let signed_zero_pattern_edit_test = (~from: float, ~to_: float) =>
  test_case(
    Printf.sprintf(
      "float pattern edit %h -> %h invalidates reuse",
      from,
      to_,
    ),
    `Quick,
    () => {
      let exp1 =
        IdTagged.FreshGrammar.(
          Exp.match(
            Exp.float(0.0),
            [
              (Pat.float(from), Exp.bool(true)),
              (Pat.wild(), Exp.bool(false)),
            ],
          )
        );
      let takes_first = x =>
        IdTagged.FreshGrammar.Exp.bool(Util.FloatUtil.same(x, 0.0));
      let (r1, _, incr1) = eval_incr(exp1);
      check(dhexp_typ, "before the edit", takes_first(from), r1);
      let root = Exp.rep_id(exp1);
      check(
        bool,
        "unchanged program is reused",
        true,
        directly_reused(root, rerun(~prev=incr1, exp1)),
      );
      let exp2 = replace_float_pat(~from, ~to_, exp1);
      check(
        bool,
        "edited program is re-evaluated",
        false,
        directly_reused(root, rerun(~prev=incr1, exp2)),
      );
      let (r2, _, _) = eval_incr(~prev=incr1, exp2);
      let (fresh, _, _) = eval_incr(exp2);
      check(dhexp_typ, "incremental result matches a fresh run", fresh, r2);
      check(dhexp_typ, "after the edit", takes_first(to_), r2);
    },
  );

/* `==` takes `nan` as equal to itself, and an incremental run must agree
 * with a fresh one about that after the list's first element changes from
 * 0.0 to 1.0. */
let nan_edit_test =
  test_case(
    "[0.0, nan] -> [1.0, nan]: nan equality agrees with a fresh run",
    `Quick,
    () => {
      let exp1 =
        parse_exp(
          "let n = [nan] in let xs = [0.0, nan] in (xs == [1.0, nan], n == [nan], xs)",
        );
      let exp2 = replace_float_lit(~from=0.0, ~to_=1.0, exp1);
      /* The result tuple, as a value. */
      let expected = (eq, head) =>
        IdTagged.FreshGrammar.(
          Exp.tuple([
            Exp.bool(eq),
            Exp.bool(true),
            Exp.list_lit(
              ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
              [Exp.float(head), Exp.float(Float.nan)],
            ),
          ])
        );
      let (r1, _, incr1) = eval_incr(exp1);
      let (r2, _, incr2) = eval_incr(~prev=incr1, exp2);
      let (fresh, _, _) = eval_incr(exp2);
      check(dhexp_typ, "before the edit", expected(false, 0.0), r1);
      check(bool, "second run reused entries", true, has_reuse(incr2));
      check(dhexp_typ, "incremental result matches a fresh run", fresh, r2);
      check(dhexp_typ, "after the edit", expected(true, 1.0), r2);
    },
  );

/* A let puts its definition into the tuple of one labeled entry that its
 * pattern is, and a function its argument, under the id it had. So the
 * labels depend on an annotation that the expression at that id, as its own
 * rule elaborates it, says nothing of. */
let label_edits = [
  (
    "a definition loses its label",
    "let d : ? = 1 in let r : (a=Int) = (if true then d else 1) in r",
    ("(a=Int)", "Int"),
    "1",
  ),
  (
    "a definition gets a label",
    "let d : ? = 1 in let r : Int = (if true then d else 1) in r",
    ("Int", "(a=Int)"),
    "(a=1)",
  ),
  (
    "a definition gets another label",
    "let r : (a=Int) = 1 in r",
    ("(a=Int)", "(b=Int)"),
    "(b=1)",
  ),
  (
    "an argument loses its label",
    "let d : ? = 1 in let f : (a=Int) -> ? = fun x -> x in f(if true then d else 1)",
    ("(a=Int)", "Int"),
    "1",
  ),
  (
    "an element of a definition gets a label",
    "let d : ? = 1 in let (r : Int, s) = (d, 5) in (r, s)",
    ("Int", "(a=Int)"),
    "((a=1), 5)",
  ),
];

/* `edited` with the cache of `exp` has the samples that it has from scratch. */
let check_samples = (~probes_before, ~probes_after, exp: Exp.t, edited: Exp.t) => {
  let run = (~prev=IncrEval.empty, probes, exp) => {
    let (info_map, elab) = statics_with_probes(probes, exp);
    let eval_info = eval_info_with_probes(probes, exp, info_map);
    snd(Evaluator.evaluate(~prev, ~eval_info, ~env=Builtins.env_init, elab));
  };
  let prev = run(probes_before, exp).incr_eval;
  check_same_samples(
    "samples",
    written_ids(edited),
    EvaluatorState.get_probes(run(probes_after, edited)),
    EvaluatorState.get_probes(run(~prev, probes_after, edited)),
  );
};

/* Samples of a function are the same only if it holds the same values of the
 * names that it reads: here the probe on `g` has a function each time, and the
 * final result shows none of it. */
let test_same_samples_of_functions = () => {
  let same_after_edit = (~from, src) => {
    let (exp, elab, info_map, targets) = parse_with_probes(src);
    let samples = (elab, info_map) => {
      let eval_info =
        EvalInfo.of_info_map(~targets, ~probe_all=false, info_map);
      let (_, state) =
        Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab);
      EvaluatorState.get_probes(state);
    };
    let edited = replace_int_lit(~from, ~to_=10, exp);
    let (edited_info_map, edited_elab) = statics_and_elab(edited);
    let before = samples(elab, info_map);
    check(bool, "the probe has a sample", false, Id.Map.is_empty(before));
    switch (
      check_same_samples(
        "samples",
        written_ids(edited),
        samples(edited_elab, edited_info_map),
        before,
      )
    ) {
    | () => true
    | exception _ => false
    };
  };
  let differs = (msg, src) =>
    check(bool, msg, false, same_after_edit(~from=1, src));
  differs(
    "a value that the function reads",
    "let x = 1 in let g = fun n -> x in let h = ^^probe(g) in 5",
  );
  differs(
    "a value that a function inside it reads",
    "let x = 1 in let g = fun m -> fun n -> x in let h = ^^probe(g) in 5",
  );
  differs(
    "a value that a function it calls reads",
    "let x = 1 in let f = fun n -> x in let g = fun n -> f(n) in let h = ^^probe(g) in 5",
  );
  differs(
    "a value that a recursive function reads",
    "let x = 1 in let g = fun n -> if n == 0 then x else g(n - 1) in let h = ^^probe(g) in 5",
  );
  check(
    bool,
    "a value that is only in scope",
    true,
    same_after_edit(
      ~from=2,
      "let x = 1 in let y = 2 in let g = fun n -> x in let h = ^^probe(g) in 5",
    ),
  );
};

/* `fun n -> x`, and the same under a closure in which `x` is 1 */
let bare_function =
  IdTagged.FreshGrammar.(Exp.fn(Pat.var("n"), Exp.var("x"), None, None));
let closed = (value, body) =>
  IdTagged.FreshGrammar.(
    Exp.closure(Environment.of_list([("x", Exp.int(value))]), body)
  );

/* The comparison itself, of values that the evaluator makes in different ways */
let same_value = (e1, e2) => value_comparison().equal(e1, e2);
let test_same_value = () => {
  let expect = (msg, same, e1, e2) => {
    check(bool, msg, same, same_value(e1, e2));
    check(bool, msg ++ ", the other way round", same, same_value(e2, e1));
  };
  let with_own = closed(1, bare_function);
  let pair = (e1, e2) => IdTagged.FreshGrammar.Exp.tuple([e1, e2]);
  expect("without a closure", false, bare_function, with_own);
  expect(
    "under a closure, with and without its own",
    true,
    with_own,
    closed(1, with_own),
  );
  expect(
    "under a closure, with another value in its own",
    false,
    with_own,
    closed(1, closed(2, bare_function)),
  );
  expect(
    "one of two, with another value in its own",
    false,
    closed(1, pair(bare_function, bare_function)),
    closed(1, pair(closed(2, bare_function), bare_function)),
  );
  expect(
    "both in a closure, or each in its own",
    true,
    closed(1, pair(bare_function, bare_function)),
    pair(with_own, with_own),
  );
  /* A derivation term reads the names that it quotes. */
  let quoting =
    IdTagged.FreshGrammar.Exp.(
      fn(
        IdTagged.FreshGrammar.Pat.var("n"),
        Exp.fresh(DrvQuote(Exp(Drv.Exp.fresh(Quote("x"))), Exp)),
        None,
        None,
      )
    );
  expect(
    "a quoted name with the same value",
    true,
    closed(1, quoting),
    closed(1, quoting),
  );
  expect(
    "a quoted name with another value",
    false,
    closed(1, quoting),
    closed(2, quoting),
  );
  /* Each function reads the one before it twice, so there are 2^60 ways down. */
  let rec nested = depth =>
    depth == 0
      ? with_own
      : IdTagged.FreshGrammar.(
          Exp.closure(
            Environment.of_list([("x", nested(depth - 1))]),
            Exp.fn(
              Pat.var("n"),
              Exp.tuple([Exp.var("x"), Exp.var("x")]),
              None,
              None,
            ),
          )
        );
  expect("closures within closures", true, nested(60), nested(60));
};

/* Later items see the changed binding, as does the exported member. */
let test_module_member_edit = () => {
  let exp =
    parse_exp("module M = { let a = 1; let b = a + 2 } in (M.a, M.b)");
  check_edit(~expected="(5, 7)", exp, replace_int_lit(~from=1, ~to_=5, exp));
};

/* The later A does not replace what B names. After the last use of B
   the suffix can be taken from the cache, even after a whole-module hit. */
let test_module_suffix = () => {
  let exp =
    parse_exp(
      "{ module A = { type T = Int; let x = 1 }; module B = A; module A = { let x = 7 }; let both = ((B.x : B.T), A.x); let last = 42 }",
    );
  let (both, last) =
    switch (exp.term) {
    | Module([_, _, _, both, last]) => (Mod.rep_id(both), Mod.rep_id(last))
    | _ => fail("expected five members")
    };
  let (_, _, prev) = eval_incr(exp);
  let prev = rerun(~prev, exp);
  check(
    bool,
    "the unchanged module was reused",
    true,
    directly_reused(Exp.rep_id(exp), prev),
  );
  let edited = replace_int_lit(~from=1, ~to_=5, exp);
  let (value, _, cache) = eval_incr(~prev, edited);
  let (fresh, _, _) = eval_incr(edited);
  check(dhexp_typ, "both names have their current values", fresh, value);
  check(bool, "B was read again", false, directly_reused(both, cache));
  check(
    bool,
    "the suffix after the last read was reused",
    true,
    directly_reused(last, cache),
  );
  let frozen = IncrEval.frozen_ids(cache);
  let marked = id => List.mem(frozen, id, ~equal=Id.equal);
  check(bool, "the changed item is not frozen", false, marked(both));
  check(bool, "the reused item is frozen", true, marked(last));
  List.iter(
    [
      "module A = { let x = 1 } in module B = A in { let n = 0; module C = B; let y = C.x }",
      "module M = { module A = { let x = 1 }; let (b,z) = (A,0); module C = b; let y = C.x } in M.y",
      "module M = { module A = { let x = 1 }; module B = A; 0; let p = theorem t = B.x == 2 in B.x } in M",
      "let a = 1 in { let x = a; let (y,z) = ?; let w = x }",
    ],
    ~f=src => {
      let exp = parse_exp(src);
      check_shown_edit(exp, replace_int_lit(~from=1, ~to_=5, exp));
    },
  );
};

/* The meta-variables of a filter's pattern are not in the environment. */
let test_filter_reuses = () => {
  let exp = parse_exp("eval $e in let x = 1 + 2 in x");
  let (_, _, prev) = eval_incr(exp);
  check(
    bool,
    "the whole program is reused",
    true,
    directly_reused(Exp.rep_id(exp), rerun(~prev, exp)),
  );
};

/* Where a change of the labels decides whether an expression runs again, its
 * probe has the sample that a run from scratch has. */
let test_label_edit_keeps_probe_sample = () =>
  check_probe_samples_survive_edit(
    ~src=
      {|let r : (p=[Int], q=Int) = (p=^^probe([8]), q=3) in
let h = fun z -> [(p=z)] in
(r.p, h(r.p).p, r.q)|},
    ~parse_fail="could not parse the labeled probe program",
    ~edit=replace_annotation(~from="(p=[Int], q=Int)", ~to_="(?, q=Int)"),
    ~count_msg="as many sampled probes as from scratch",
    ~targets_msg="each probe has a sample",
    (),
  );

/* The same with every probe on. */
let test_label_edit_keeps_sample_with_all_probes = () => {
  let (exp, _, _, _) =
    parse_with_probes(
      {|let r : (p=[Int], q=Int) = (p=^^probe([8]), q=3) in
let h = fun z -> [(p=z)] in
(r.p, h(r.p).p, r.q)|},
    );
  let all = {
    all: true,
    own: [],
  };
  check_samples(
    ~probes_before=all,
    ~probes_after=all,
    exp,
    replace_annotation(~from="(p=[Int], q=Int)", ~to_="(?, q=Int)", exp),
  );
};

/* With every probe on, the samples have no bindings, except at an expression
 * that has a probe of its own. So one more probe has to run again there. */
let test_own_probe_gets_bindings_with_all_probes = () => {
  let exp = parse_exp("let x = 1 in let y = x + 2 in y");
  let probes_before = {
    all: true,
    own: [],
  };
  let probes_after = {
    all: true,
    own: [Exp.rep_id(nth_top_level_rhs(1, exp))],
  };
  check_samples(~probes_before, ~probes_after, exp, exp);
};

/* A probed value is in the program whatever the label of its field, so an edit
 * of the annotation's labels is no reason to run it or what is beside it
 * again. */
let test_label_edit_reuses_beside_probe = () => {
  let (exp, _, _, targets) =
    parse_with_probes(
      {|let u = 1 + 2 in
let r : (p=[Int], q=Int) = (p=^^probe([8]), q=3) in (u, r.p, r.q)|},
    );
  let edited =
    replace_annotation(~from="(p=[Int], q=Int)", ~to_="(?, q=Int)", exp);
  let probed = Id.Map.keys(targets);
  let probes = {
    all: false,
    own: probed,
  };
  let prepare = (exp: Exp.t) => {
    let (info_map, elab) = statics_with_probes(probes, exp);
    (elab, eval_info_with_probes(probes, exp, info_map));
  };
  let probed_in_program = (exp: Exp.t) =>
    List.map(probed, ~f=id =>
      Option.is_some(EvalInfo.find_opt(id, snd(prepare(exp))))
    );
  check(
    pair(list(bool), list(bool)),
    "the value is in the program before and after the edit",
    ([true], [true]),
    (probed_in_program(exp), probed_in_program(edited)),
  );
  let check_reuse = (msg, exp, edited) => {
    let (elab, eval_info) = prepare(exp);
    let (_, state) =
      Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab);
    let (elab, eval_info) = prepare(edited);
    let (_, { incr_eval: incr, _ }: EvaluatorState.t) =
      Evaluator.evaluate(
        ~prev=state.incr_eval,
        ~eval_info,
        ~env=Builtins.env_init,
        elab,
      );
    check(
      bool,
      msg ++ ": u is reused",
      true,
      directly_reused(Exp.rep_id(nth_top_level_rhs(0, elab)), incr),
    );
    check(
      bool,
      msg ++ ": r is reused",
      true,
      directly_reused(Exp.rep_id(nth_top_level_rhs(1, elab)), incr),
    );
  };
  check_reuse("edit", exp, edited);
  check_reuse("edit undone", edited, exp);
};

/* With every probe on, the ids in a definition are compared. Those that its
 * elaboration makes anew each time are none of the program's, and must not
 * count, or such a definition runs again at every edit. */
let test_reuses_with_all_probes = () => {
  /* The definition, without a cast that statics put around it: that has an id
     that is not the program's, and so no entry. */
  let definition_in = elab => {
    let rhs = nth_top_level_rhs(0, elab);
    switch (rhs.term) {
    | Asc({ term: DeferredAp(_), _ } as partial_application, _) => partial_application
    /* No cast is put around the other definitions tried. */
    | _ => rhs
    };
  };
  List.iter(
    [
      "{ let a = 1; let b = a + 2 }",
      "{ type t = Int; let f : t -> t = fun x -> x + 1; module N = { let c = f(2) } }",
      "((1, 2) : (a=Int, b=Int))",
      "(let r : (a=Int) = 1 in r)",
      "(let f = fun n -> if n < 1 then 0 else f(n - 1) in f(2))",
      "(let (g : Int -> Int, h) = (fun n -> n, fun n -> g(n)) in h(1))",
      "(fun (x, y) -> x + y)(1, _)",
      "(let f : (a=Int, b=Int) -> Int = fun (a, b) -> a + b in f(1, 2))",
      "(typfun t -> fun x : t -> x)@<Int>(1)",
      "(1, ...(a=2))",
      "of_alfa_exp 1 + 2 end",
      "case [1, 2] | [] => 0 | x::_ => x end",
    ],
    ~f=definition => {
      let exp =
        parse_exp("let d = " ++ definition ++ " in let k = 77 in (d, k)");
      let edited = replace_int_lit(~from=77, ~to_=78, exp);
      let prepare = exp => {
        let (info_map, elab) = statics_and_elab(exp);
        let all = {
          all: true,
          own: [],
        };
        (elab, eval_info_with_probes(all, exp, info_map));
      };
      let (elab, eval_info) = prepare(exp);
      let (_, state) =
        Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab);
      let (elab, eval_info) = prepare(edited);
      let (_, { incr_eval: incr, _ }: EvaluatorState.t) =
        Evaluator.evaluate(
          ~prev=state.incr_eval,
          ~eval_info,
          ~env=Builtins.env_init,
          elab,
        );
      check(
        bool,
        definition ++ " is reused",
        true,
        directly_reused(Exp.rep_id(definition_in(elab)), incr),
      );
    },
  );
};

/* A quoted derivation term reads the variables that it quotes. */
let test_quoted_variable_edit = () => {
  let exp =
    parse_exp(
      {|let $a = of_alfa_exp 1 end in
let $b = of_alfa_exp $a + 2 end in $b|},
    );
  let (_, _, prev) = eval_incr(exp);
  let edited =
    Exp.map_term(
      ~f_exp=
        (continue, e: Exp.t) =>
          switch (e.term) {
          | DrvQuote(Exp({ term: NumLit(_), _ } as n), sort) => {
              ...e,
              term:
                DrvQuote(
                  Exp({
                    ...n,
                    term: NumLit(Bigint.of_int(9)),
                  }),
                  sort,
                ),
            }
          /* Only the definition of $a is a number, whatever forms there
             are. */
          | _ => continue(e)
          },
      exp,
    );
  let expected = parse_exp("of_alfa_exp 9 + 2 end");
  let (fresh, _, _) = eval_incr(edited);
  let (incremental, _, _) = eval_incr(~prev, edited);
  check(dhexp_typ, "from scratch", expected, fresh);
  check(dhexp_typ, "incrementally", expected, incremental);
};

let test_quoted_variables_are_free = () => {
  let quoted: Drv.Any.t = {
    let exp = (term: Drv.Exp.term): Drv.Exp.t => IdTagged.fresh(term);
    let typ = (term: Drv.Typ.term): Drv.Typ.t => IdTagged.fresh(term);
    let pat = (term: Drv.Pat.term): Drv.Pat.t => IdTagged.fresh(term);
    let tpat = (term: Drv.TPat.term): Drv.TPat.t => IdTagged.fresh(term);
    let t = typ(Rec(tpat(Quote("$tpat")), typ(Quote("$typ"))));
    Exp(
      exp(Fun(pat(Cast(pat(Quote("$pat")), t)), exp(Quote("$exp")))),
    );
  };
  check(
    list(string),
    "the variables of all four sorts",
    ["$exp", "$pat", "$tpat", "$typ"],
    {
      let quote = Exp.fresh(DrvQuote(quoted, Exp));
      let (info_map, _) = statics_and_elab(quote);
      let co_ctx =
        Option.value_map(
          Statics.Map.lookup_exp(Exp.rep_id(quote), info_map),
          ~default=CoCtx.empty,
          ~f=Info.exp_co_ctx,
        );
      List.sort(
        ~compare=String.compare,
        List.map(Util.VarMap.to_list(co_ctx.uses), ~f=fst),
      );
    },
  );
};

/* An explicit probe captures bindings listed in its `refs_in` (from `co_ctx`),
 * which may include names absent from the elaborated expression's own free
 * variables (for example, a module type projection such as `M.T` that
 * elaboration has resolved to Int). Editing such a
 * binding must invalidate the probe's entry so its captured environment stays
 * fresh, while probe-only refs absent from the environment (like an unshadowed
 * recursive binder name) must not block reuse. */
let test_explicit_probe_captured_bindings_stay_fresh = () => {
  let first_id = (pred, exp) => {
    let found = ref(None);
    ignore(
      Exp.map_term(
        ~f_exp=
          (continue, e) => {
            if (Option.is_none(found^) && pred(e.term)) {
              found := Some(Exp.rep_id(e));
            };
            continue(e);
          },
        exp,
      ),
    );
    Option.value_exn(found^);
  };
  let check_probed_edit = (src, pred) => {
    let exp = parse_exp(src);
    let probe_id = first_id(pred, exp);
    let probes = {
      all: false,
      own: [probe_id],
    };
    check_samples(
      ~probes_before=probes,
      ~probes_after=probes,
      exp,
      replace_int_lit(~from=1, ~to_=9, exp),
    );
  };
  check_probed_edit(
    "module M = { let a = 1; type T = Int } in let x = (2 : M.T) in x",
    fun
    | Asc(_) => true
    /* Only the ascription is the probe target, whatever other forms exist. */
    | _ => false,
  );
  check_probed_edit(
    "module M = { let a = 1; type T = Int } in let f = fun (x : Int) -> (x : M.T) in f(2)",
    fun
    | Asc(_) => true
    /* Only the ascription is the probe target, whatever other forms exist. */
    | _ => false,
  );
  check_probed_edit(
    "module M = { let x = 1; type T = Int } in module N = M in { let a = 0; let b = (2 : N.T) }",
    fun
    | Asc(_) => true
    | _ => false,
  );
  check_probed_edit(
    "let a = 1 in let m = { let _ = a + 1; let z = 2 } in m.z",
    fun
    | Module(_) => true
    /* Only the module is the probe target, whatever other forms exist. */
    | _ => false,
  );
  /* Editing only which variables the module mentions, `M` here, leaves the
     elaborated program as it was. */
  let exp =
    parse_exp(
      {|module M = { let a = true; type T = String } in
module N = { let a = (let x : M.T = "t" in ["s"]) } in (N.a, 1)|},
    );
  let probes = {
    all: false,
    own: [
      first_id(
        fun
        /* N's, which has the one member */
        | Module([_]) => true
        | _ => false,
        exp,
      ),
    ],
  };
  check_samples(
    ~probes_before=probes,
    ~probes_after=probes,
    exp,
    replace_annotation(~from="M.T", ~to_="String", exp),
  );
  /* An unshadowed recursive function with an explicit probe still reuses on an
     unrelated edit (its `co_ctx` still names `f`, which is not in `reuse_map`). */
  let rec_exp =
    parse_exp(
      "let f : Int -> Int = fun n -> if n < 1 then 0 else f(n - 1) in let k = 77 in (f(2), k)",
    );
  let fun_id =
    first_id(
      fun
      | Fun(_) => true
      /* Only the function is the probe target, whatever other forms exist. */
      | _ => false,
      rec_exp,
    );
  let probes = {
    all: false,
    own: [fun_id],
  };
  let prepare = e => {
    let (im, el) = statics_with_probes(probes, e);
    (el, eval_info_with_probes(probes, e, im));
  };
  let (el1, ei1) = prepare(rec_exp);
  let (_, st1) =
    Evaluator.evaluate(~eval_info=ei1, ~env=Builtins.env_init, el1);
  let (el2, ei2) = prepare(replace_int_lit(~from=77, ~to_=78, rec_exp));
  let (_, { incr_eval: incr, _ }: EvaluatorState.t) =
    Evaluator.evaluate(
      ~prev=st1.incr_eval,
      ~eval_info=ei2,
      ~env=Builtins.env_init,
      el2,
    );
  check(
    bool,
    "explicitly probed recursive fun reuses after unrelated edit",
    true,
    directly_reused(fun_id, incr),
  );
};

/* A let writes its name into the function that it defines, through parentheses
 * and ascriptions too. Reuse must compare it, or the renamed function keeps the
 * old name. */
let check_renamed = (src: string) => {
  let exp = parse_exp(src);
  let edited =
    Exp.map_term(
      ~f_pat=
        (continue, p) =>
          switch (p.term) {
          | Var("f") => {
              ...p,
              term: Var("g"),
            }
          /* Only the `f` pattern is renamed, whatever other forms exist. */
          | _ => continue(p)
          },
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | Var("f") => {
              ...e,
              term: Var("g"),
            }
          /* Only the `f` reference is renamed, whatever other forms exist. */
          | _ => continue(e)
          },
      exp,
    );
  let (_, _, prev) = eval_incr(exp);
  let (fresh, _, _) = eval_incr(edited);
  let (incremental, _, _) = eval_incr(~prev, edited);
  check(
    option(string),
    "fresh run: " ++ src,
    Some("g"),
    Exp.get_fn_name(fresh),
  );
  check(
    option(string),
    "incremental run: " ++ src,
    Some("g"),
    Exp.get_fn_name(incremental),
  );
};

let test_rename_invalidates_reuse = () =>
  List.iter(
    [
      "let f = fun x -> x in f",
      "let f = typfun a -> fun x -> x in f",
      "let f = (fun x -> x) in f",
      "let f : ? = (fun x -> x) in f",
      "let f = (fun x -> x : Int -> Int) in f",
    ],
    ~f=check_renamed,
  );

/* A theorem records the values of the variables its statement reads. */
let test_theorem_after_edit = () => {
  let exp = parse_exp("let y = 1 in theorem t = y == 3 in ()");
  let edited = replace_int_lit(~from=1, ~to_=2, exp);
  let goals = state =>
    EvaluatorState.get_theorems(state)
    |> List.map(~f=((_, _, _, goal)) => QCheck_Util.show_core_exp(goal));
  let (_, _, prev) = eval_incr(exp);
  let (_, fresh, _) = eval_incr(edited);
  let (_, incremental, _) = eval_incr(~prev, edited);
  check(list(string), "fresh run", ["2 == 3"], goals(fresh));
  check(list(string), "incremental run", ["2 == 3"], goals(incremental));
};

/* A variable that nothing binds is not in the reuse map. An expression that
 * reads it is reused while it stays unbound, and not once something binds it. */
let test_unbound_variable_reuse = () => {
  let renamed = (~from, ~to_, exp) =>
    Exp.map_term(
      ~f_pat=
        (continue, p) =>
          switch (p.term) {
          | Var(x) when String.equal(x, from) => {
              ...p,
              term: Var(to_),
            }
          /* Only this name is changed, whatever other forms there are. */
          | _ => continue(p)
          },
      exp,
    );
  let exp = parse_exp("let z = 2 in let x = y + 1 in let k = 55 in (x, k)");
  let sum_id = ref(None);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | BinOp(_) => sum_id := Some(Exp.rep_id(e))
          /* The program has one sum, whatever other forms there are. */
          | _ => ()
          };
          continue(e);
        },
      exp,
    );
  let sum_id = Option.value_exn(sum_id^);
  let (_, _, prev) = eval_incr(exp);
  let check_edit = (msg, ~reused, edited) => {
    let (fresh, _, _) = eval_incr(edited);
    let (incremental, _, incr) = eval_incr(~prev, edited);
    check(dhexp_typ, msg ++ ": result", fresh, incremental);
    check(bool, msg ++ ": reused", reused, directly_reused(sum_id, incr));
  };
  check_edit(
    "still unbound",
    ~reused=true,
    replace_int_lit(~from=55, ~to_=77, exp),
  );
  check_edit("now bound", ~reused=false, renamed(~from="z", ~to_="y", exp));
};

/* Edits the `1` in `src` to `5`, keeping ids, and checks that evaluating with
 * the first run's cache gives what a fresh run gives. */
let check_builtin_edit = (src, ()) => {
  let exp1 = parse_exp(src);
  let exp2 = replace_int_lit(~from=1, ~to_=5, exp1);
  let (r1, _, incr1) = eval_incr(exp1);
  let (fresh, _, _) = eval_incr(exp2);
  let (incr, _, _) = eval_incr(~prev=incr1, exp2);
  check(
    bool,
    "the edit changes the result",
    false,
    Exp.fast_equal(r1, fresh),
  );
  check(dhexp_typ, "incremental matches fresh", fresh, incr);
};

/* Adds the probe written in `src` between two runs, and checks that it gets a
 * sample although the cache of the first run is used. */
let check_added_probe = (src, ()) => {
  let z = Option.value_exn(Parser.to_zipper(~root=Exp, src));
  let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let run = (~prev=IncrEval.empty, ~probed, ()) => {
    let probe_ids =
      probed ? CachedStatics.probe_ids_of_zipper(z) : Id.Map.empty;
    let (info_map, elab) =
      Statics.mk(
        ~probe_ids,
        CoreSettings.on,
        Builtins.ctx_init(Some(Operators.default_mode)),
        term,
      );
    let targets = probed ? targets_of_zipper(z, info_map) : Id.Map.empty;
    let eval_info =
      EvalInfo.of_info_map(~targets, ~probe_all=false, info_map);
    Evaluator.evaluate(~prev, ~eval_info, ~env=Builtins.env_init, elab) |> snd;
  };
  let before = run(~probed=false, ());
  let after = run(~prev=before.incr_eval, ~probed=true, ());
  check(
    int,
    "the added probe has a sample",
    1,
    Id.Map.length(EvaluatorState.get_probes(after)),
  );
};

/* [exp] with the `let` items of these names left out of its signatures and, unless
   it is one of those only, its modules, and every other id kept, as an edit does. */
let without_items =
    (~signatures_only, names: list(string), exp: Exp.t): Exp.t => {
  let is_kept = name => !List.mem(names, name, ~equal=String.equal);
  TermBase.Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Module(items) when !signatures_only =>
          continue({
            ...e,
            term:
              Module(
                List.filter(items, ~f=item =>
                  List.for_all(Mod.labels(item), ~f=is_kept)
                ),
              ),
          })
        | _ => continue(e)
        },
    ~f_typ=
      (continue, ty) =>
        switch (Typ.written_term(ty)) {
        | Sig(Open(items)) =>
          continue(
            Typ.with_term(
              ty,
              Sig(
                Open(
                  List.filter(items, ~f=item =>
                    switch (Sig.member_of_item(item)) {
                    | Some(Val(name, _)) => is_kept(name)
                    | Some(TypeManifest(_) | TypeAbstract(_))
                    | None => true
                    }
                  ),
                ),
              ),
            ),
          )
        | _ => continue(ty)
        },
    exp,
  );
};

/* The value of a program, and after an edit, each way: from nothing, and from
   what the run before the edit has left. */
let test_members_left_out = (~signatures_only=false, name, ~items, program) =>
  test_case(
    "An edit of members that a signature leaves out: " ++ name,
    `Quick,
    () => {
      let with_items = parse_exp(program);
      let without = without_items(~signatures_only, items, with_items);
      check(bool, "edited", false, Exp.fast_equal(with_items, without));
      List.iter(
        [(with_items, without), (without, with_items)],
        ~f=((before, after)) => {
          let (afresh, _, _) = eval_incr(after);
          let (_, _, prev) = eval_incr(before);
          let (again, _, _) = eval_incr(~prev, after);
          check(
            string,
            program,
            printed_with_ascriptions(afresh),
            printed_with_ascriptions(again),
          );
        },
      );
    },
  );
let members_left_out = [
  test_members_left_out(
    "of a module written out",
    ~items=["h"],
    "module M : { let x : Int } = { let h = 1; let x = 2 } in (M, M.x + 1)",
  ),
  test_members_left_out(
    "of a variable",
    ~items=["h"],
    "let m = { let h = 1; let x = 2 } in let a : { let x : Int } = m in (m, a, a.x + 1)",
  ),
  test_members_left_out(
    "of a module inside",
    ~items=["h"],
    "let m = { module I = { let h = 1; let x = 2 } } in (m : { module I : { let x : Int } }).I",
  ),
  test_members_left_out(
    "of the signature",
    ~signatures_only=true,
    ~items=["k"],
    "module M : { let k : Int; let x : Int } = { let k = 1; let x = 2 } in (M, M.x)",
  ),
];
/* Changes the `Int`s in a program's types to `String`, keeping every id: an
   edit to an annotation alone. */
let retype_int_to_string = (exp: Exp.t): Exp.t =>
  TermBase.Exp.map_term(
    ~f_typ=
      (continue, t: Typ.t) =>
        switch (Typ.written_term(t)) {
        | Atom(Int) => Typ.with_term(t, Atom(String))
        /* Intentionally a wildcard: only `Int` changes, and every other
           type, leaf or not, goes to `continue`, the standard traversal,
           which looks for `Int`s in its children. */
        | _ => continue(t)
        },
    exp,
  );

/* Only the annotation changes, so the `[]` keeps its id while its
   elaboration carries a new element type. */
let test_list_annotation_edit = () => {
  let exp = parse_exp("let xs : [Int] = [] in xs");
  let (_, _, incr) = eval_incr(exp);
  let (result, _, _) = eval_incr(~prev=incr, retype_int_to_string(exp));
  let (statics, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(None), result);
  check(
    option(testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal)),
    "the result's type",
    Some(List(Atom(String) |> Typ.fresh) |> Typ.fresh),
    Statics.Map.ty_of(Exp.rep_id(result), statics),
  );
};

/* --- What an edit leaves waiting --- */

/* Definitions one after another, a number or a module, whose parts read earlier
   ones. The first is the number that is edited. */
module Waiting = {
  type def = {
    is_module: bool,
    source: string,
    /* What it reads, by place. */
    reads: list(int),
  };
  let name = Printf.sprintf("d%d");

  let program: QCheck.Gen.t(list(def)) = {
    open QCheck.Gen;
    /* A number, or an earlier definition's. No literal is the edited one. */
    let part = (defs: list(def)) => {
      let* i = int_bound(List.length(defs) + 1);
      switch (List.nth(defs, i)) {
      | None => return((string_of_int(100 + i), []))
      | Some({ is_module, _ }) =>
        let+ member = oneof_list(["a", "b"]);
        (is_module ? name(i) ++ "." ++ member : name(i), [i]);
      };
    };
    let def = defs => {
      let* (a, read) = part(defs);
      let* (b, read') = part(defs);
      let+ (is_module, source) =
        oneof_list([
          (false, a ++ " + " ++ b),
          (true, Printf.sprintf("{ let a = %s; let b = a }", a)),
          (
            true,
            Printf.sprintf(
              "{ type T = Int; let a : T = %s; let i = { let a = a }; let b = i.a + %s }",
              a,
              b,
            ),
          ),
        ]);
      let mentions = read =>
        List.for_all(read, ~f=i =>
          String.is_substring(source, ~substring=name(i))
        );
      {
        is_module,
        source,
        reads: List.concat(List.filter([read, read'], ~f=mentions)),
      };
    };
    let edited = {
      is_module: false,
      source: "2",
      reads: [],
    };
    let* n = int_range(1, 6);
    List.fold(List.init(n, ~f=Fn.id), ~init=return([edited]), ~f=(defs, _) =>
      defs >>= (defs => def(defs) >|= (d => defs @ [d]))
    );
  };

  let source_of = defs =>
    String.concat(
      List.mapi(defs, ~f=(i, { source, _ }) =>
        Printf.sprintf("let %s = %s in ", name(i), source)
      ),
    )
    ++ name(0);

  /* The places of the definitions that have to run again. */
  let run_again = (defs: list(def)): list(int) =>
    List.foldi(defs, ~init=[], ~f=(i, again, { reads, _ }) =>
      i == 0 || List.exists(reads, ~f=List.mem(again, ~equal=Int.equal))
        ? [i, ...again] : again
    )
    |> List.rev;

  /* Each definition stops waiting once, including when its result
     and its parent's result arrive in different batches. */
  let finished_once = defs => {
    let e = parse_exp(source_of(defs));
    let (_, batches, _) =
      eval_in_batches(~step_budget=30, ~prev=IncrEval.empty, e);
    let (_, ids) =
      List.fold_map(
        batches,
        ~init=IncrEval.empty_outbox,
        ~f=(seen, batch) => {
          let ids =
            IncrEval.visible_ids(~finished=seen.completed, batch.completed);
          (IncrEval.merge_outbox(batch, seen), ids);
        },
      );
    let ids = List.concat(ids);
    List.for_alli(
      defs,
      ~f=(i, _) => {
        let id = Exp.rep_id(nth_top_level_rhs(i, e));
        let count = List.count(ids, ~f=Id.equal(id));
        count == 1
        || QCheck.Test.fail_reportf("%s finished %d times", name(i), count);
      },
    );
  };
  let programs = QCheck.make(~print=source_of, program);
  let law =
    QuickAndSlow.law(
      ~quick=7,
      ~count=500,
      "what runs again after an edit is what reads it, a module like a number",
      programs,
      defs => {
        let before = parse_exp(source_of(defs));
        let (_, _, prev) = eval_incr(before);
        let after = replace_int_lit(~from=2, ~to_=7, before);
        let (_, _, incr) = eval_incr(~prev, after);
        let not_run_again = IncrEval.frozen_ids(incr);
        let found =
          List.filter(List.init(List.length(defs), ~f=Fn.id), ~f=i =>
            !
              List.mem(
                not_run_again,
                Exp.rep_id(nth_top_level_rhs(i, after)),
                ~equal=Id.equal,
              )
          );
        List.equal(Int.equal, found, run_again(defs))
        || QCheck.Test.fail_reportf(
             "run again: %s",
             String.concat(~sep=" ", List.map(found, ~f=name)),
           );
      },
    )
    @ QuickAndSlow.law(
        ~quick=4,
        ~count=100,
        "each completed definition leaves the waiting list once",
        programs,
        finished_once,
      );
};

/* An edit visible in a returned closure must survive cache reuse. */
let closure_edit = (label, program, edit) =>
  test_case(
    label,
    `Quick,
    () => {
      let before = parse_exp(program);
      let after = edit(before);
      let (old, _, prev) = eval_incr(before);
      let (fresh, _, _) = eval_incr(after);
      let (reused, _, _) = eval_incr(~prev, after);
      check(
        bool,
        "edit changes the result",
        false,
        Equality.syntactic.exp(old, fresh),
      );
      check(
        bool,
        "incremental matches fresh",
        true,
        Equality.syntactic.exp(fresh, reused),
      );
    },
  );

let closure_edits = {
  let body = "let f = fun x -> ^^fold(x) in f";
  let model = {|((text "new_label"))|};
  [
    closure_edit("fold model edit", body, exp =>
      TermBase.Exp.map_term(
        ~f_exp=
          (continue, e: Exp.t) =>
            switch (e.term) {
            | Projector(data, inner) => {
                ...e,
                term:
                  Projector(
                    {
                      ...data,
                      model,
                    },
                    inner,
                  ),
              }
            | _ => continue(e)
            },
        exp,
      )
    ),
    closure_edit("fold replaced by parens", body, exp =>
      TermBase.Exp.map_term(
        ~f_exp=
          (continue, e: Exp.t) =>
            switch (e.term) {
            | Projector(_, inner) => {
                ...e,
                term: Parens(inner),
              }
            | _ => continue(e)
            },
        exp,
      )
    ),
    closure_edit(
      "pattern fold model edit", "let f = fun ^^fold(x) -> x in f", exp =>
      TermBase.Exp.map_term(
        ~f_pat=
          (continue, p: Pat.t) =>
            switch (p.term) {
            | Projector(data, inner) => {
                ...p,
                term:
                  Projector(
                    {
                      ...data,
                      model,
                    },
                    inner,
                  ),
              }
            | _ => continue(p)
            },
        exp,
      )
    ),
    closure_edit("moved parens", "let f = fun (x, y) -> (x) + y in f", exp =>
      TermBase.Exp.map_term(
        ~f_exp=
          (continue, e: Exp.t) =>
            switch (e.term) {
            | BinOp(op, { term: Parens(a), _ }, b) => {
                ...e,
                term: BinOp(op, a, IdTagged.FreshGrammar.Exp.parens(b)),
              }
            | _ => continue(e)
            },
        exp,
      )
    ),
  ];
};

let tests = (
  "Evaluator.Incremental",
  module_annotation_edits
  @ [
    test_case(
      "only the same environment shares its clean bindings",
      `Quick,
      () => {
        let clean = IncrEval.clean_reuse_map_of_env;
        let base = Builtins.env_init;
        let original = clean(base);
        let more = Environment.extend(base, ("local", parse_exp("1")));
        let has_local = env => Util.Maps.StringMap.mem(clean(env), "local");
        check(bool, "extended", true, has_local(more));
        check(bool, "original", false, has_local(base));
        check(bool, "empty", false, has_local(Environment.empty));
        check(bool, "shared", true, phys_equal(original, clean(base)));
      },
    ),
    test_case(
      "append keeps which samples stand for later ones",
      `Quick,
      test_append_keeps_dominance,
    ),
    test_case(
      "append keeps the order of theorems",
      `Quick,
      test_append_keeps_the_order_of_theorems,
    ),
    test_case(
      "Editing a type application preserves specialization",
      `Quick,
      test_edit_type_application,
    ),
    test_case(
      "An unbound variable is reused until something binds it",
      `Quick,
      test_unbound_variable_reuse,
    ),
    test_case(
      "Renaming a function updates its name in incremental eval",
      `Quick,
      test_rename_invalidates_reuse,
    ),
    test_case(
      "A theorem has the edited values of its variables",
      `Quick,
      test_theorem_after_edit,
    ),
    test_case(
      "Explicit probes keep captured bindings fresh after edits",
      `Quick,
      test_explicit_probe_captured_bindings_stay_fresh,
    ),
    test_case(
      "With all probes on, a label edit keeps each sample",
      `Quick,
      test_label_edit_keeps_sample_with_all_probes,
    ),
    test_case(
      "Samples of functions differ if the functions hold different values",
      `Quick,
      test_same_samples_of_functions,
    ),
    test_case(
      "Functions are the same if they read the same values",
      `Quick,
      test_same_value,
    ),
    test_case(
      "With all probes on, a probe of its own gets its bindings",
      `Quick,
      test_own_probe_gets_bindings_with_all_probes,
    ),
    test_case(
      "A label edit of a probed tuple reuses what is beside it",
      `Quick,
      test_label_edit_reuses_beside_probe,
    ),
    test_case(
      "With all probes on, definitions are reused after an unrelated edit",
      `Quick,
      test_reuses_with_all_probes,
    ),
    test_case(
      "Editing a quoted derivation term re-evaluates what quotes it",
      `Quick,
      test_quoted_variable_edit,
    ),
    test_case(
      "The variables that a derivation term quotes are free in it",
      `Quick,
      test_quoted_variables_are_free,
    ),
    lexeme_edit_test,
    test_case(
      "Editing a piece of a malformed type pattern re-evaluates it",
      `Quick,
      test_malformed_type_pattern_edit,
    ),
    float_literal_edit_test(~from=1e-9, ~to_=2e-9),
    float_literal_edit_test(~from=0.0, ~to_=-0.0),
    float_literal_edit_test(~from=-0.0, ~to_=0.0),
    signed_zero_pattern_edit_test(~from=0.0, ~to_=-0.0),
    signed_zero_pattern_edit_test(~from=-0.0, ~to_=0.0),
    nan_edit_test,
    completion_edit_test,
    partial_completion_edit_test,
    type_name_edit_test(
      "a result is called by the name a type is edited to",
      "type Age = Int in type Size = Int in let f = fun (x : Age) -> x in f",
    ),
    type_name_edit_test(
      "and so where it reads a variable of that type",
      "type Age = Int in type Size = Int in let u : ? = fun x -> x in let (g : Age -> Age) = u in let h = g in h",
    ),
    type_name_edit_test(
      "and where the name is an argument of a name",
      "type Age = Int in type Size = Int in type F(a) = a -> a in let f : F(Age) = fun x -> x in f",
    ),
    test_case(
      "Type functions after an edit of what they are applied to or read",
      `Quick,
      test_type_functions_after_edit,
    ),
    test_case(
      "Editing a type argument re-evaluates the type function's body",
      `Quick,
      test_type_argument_edit,
    ),
    test_case(
      "Two type arguments do not share the type function's body",
      `Quick,
      test_two_type_arguments,
    ),
    test_case(
      "A type function's body depends on its own environment",
      `Quick,
      test_type_function_env_edit,
    ),
    test_case(
      "A function applied through an ascription keeps its own environment",
      `Quick,
      test_ascribed_function_value_edit,
    ),
    test_case(
      "A function projected from a list keeps its own environment",
      `Quick,
      test_projected_function_value_edit,
    ),
    test_case(
      "Editing an ascription re-evaluates what it is pushed into",
      `Quick,
      test_ascription_edit,
    ),
    test_case(
      "The type of a parameter is edited",
      `Quick,
      test_parameter_type_edit,
    ),
    test_case(
      "Editing a pattern's annotation re-evaluates what reads its variables",
      `Quick,
      test_pattern_annotation_edit,
    ),
    test_case(
      "A variable's provenance tells apart the patterns that bind it",
      `Quick,
      test_provenance_tells_patterns_apart,
    ),
    test_case(
      "Editing a recursive pattern's annotation re-evaluates the definition",
      `Quick,
      test_recursive_pattern_annotation_edit,
    ),
    test_case(
      "An annotated definition is reused after an unrelated edit",
      `Quick,
      test_annotated_reuses_after_unrelated_edit,
    ),
    test_case(
      "A type application is reused after an unrelated edit",
      `Quick,
      test_type_application_reuses_after_unrelated_edit,
    ),
    test_case(
      "Editing a list's annotation re-evaluates the list it types",
      `Quick,
      test_list_annotation_edit,
    ),
    test_case(
      "Top-level cast call: incremental reuse preserves result",
      `Quick,
      test_toplevel_cast_reuse,
    ),
    test_case(
      "Top-level cast call: edit propagates (no stale reuse)",
      `Quick,
      test_toplevel_cast_edit,
    ),
    test_case(
      "DIAG module in unchanged rhs tuple lands in frozen",
      `Quick,
      test_diag_module_in_unchanged_rhs_tuple_lands_in_frozen,
    ),
    test_case(
      "DIAG nested-module rhs edit marks binder dirty",
      `Quick,
      test_diag_nested_module_rhs_edit_marks_binder_dirty,
    ),
    test_case(
      "PBT regression: let (()) = (a=B, a=false) in 0, edit 0 -> 1",
      `Quick,
      test_pbt_regression_unit_pat_dup_label_dh_let,
    ),
    test_case(
      "Tuple elab gives distinct rep_ids to labeled entries",
      `Quick,
      test_tuple_elab_gives_distinct_tuplabel_ids,
    ),
    test_case(
      "Module c inner ids land in frozen set after edit in module a",
      `Quick,
      test_module_c_inner_ids_in_frozen_set_after_edit_in_module_a,
    ),
    test_case(
      "add_stream keeps the stream's entry, whichever cache is larger",
      `Quick,
      test_add_stream_keeps_the_streams_entry,
    ),
    test_case(
      "append keeps the order of samples, whichever state is larger",
      `Quick,
      test_append_keeps_the_order_of_samples,
    ),
    test_case(
      "Reversing the entries of a sum type re-evaluates what shows it",
      `Quick,
      test_reversed_sum_edit,
    ),
    test_case(
      "Editing a repeated constructor re-evaluates what shows it",
      `Quick,
      test_repeated_constructor_edit,
    ),
    test_case(
      "Populates entries on fresh run",
      `Quick,
      test_populates_entries,
    ),
    test_case(
      "Reuses previous run when elaboration unchanged",
      `Quick,
      test_reuse_same_program,
    ),
    test_case(
      "A reused root is all that is noted as reused",
      `Quick,
      test_reuses_root_without_descending,
    ),
    test_case(
      "What follows a definition that runs again is reused",
      `Quick,
      test_reuses_after_a_miss,
    ),
    test_case(
      "Materialize streaming state marks reused entries",
      `Quick,
      test_streams_what_is_reused,
    ),
    test_case(
      "Reused probe samples survive final incremental result",
      `Quick,
      test_reused_probe_samples_survive_final_incremental_result,
    ),
    test_case(
      "Test literal edit preserves downstream reused probes",
      `Quick,
      test_test_literal_edit_preserves_downstream_reused_probes,
    ),
    test_case(
      "Nested let-bodies below outer let populate cache entries",
      `Quick,
      test_nested_lets_populate_entries,
    ),
    test_case(
      "Partial reuse: editing innermost let still produces right answer",
      `Quick,
      test_partial_reuse_after_edit,
    ),
    test_case(
      "Dirty propagates to downstream consumers (sum of a, b)",
      `Quick,
      test_dirty_propagates_to_downstream_sum,
    ),
    test_case(
      "RHS edit right after a body edit still invalidates body",
      `Quick,
      test_rhs_edit_after_body_edit_invalidates_body,
    ),
    test_case(
      "Function: edit inside body invalidates all call sites",
      `Quick,
      test_function_body_edit_invalidates_apps,
    ),
    test_case(
      "Function: editing one call's arg reuses the other call",
      `Quick,
      test_function_arg_edit_reuses_other_calls,
    ),
    test_case(
      "Function: seq edit before call reuses f(20)",
      `Quick,
      test_seq_edit_before_function_call_reuses_call,
    ),
    test_case(
      "If: untaken-branch edit preserves result and reuses",
      `Quick,
      test_if_untaken_branch_edit_reuses,
    ),
    test_case(
      "If: taken-branch edit produces new value (no stale cache)",
      `Quick,
      test_if_taken_branch_edit_updates,
    ),
    test_case(
      "Match: untaken-arm edit preserves result and reuses",
      `Quick,
      test_match_untaken_arm_edit_reuses,
    ),
    test_case(
      "Editing the value after an empty case",
      `Quick,
      test_value_after_empty_case,
    ),
    test_case(
      "Match: taken-arm edit produces new value",
      `Quick,
      test_match_taken_arm_edit_updates,
    ),
    test_case(
      "Tuple: editing literal element updates returned tuple",
      `Quick,
      test_tuple_literal_edit_updates,
    ),
    test_case(
      "Tuple destructuring: editing one element propagates correctly",
      `Quick,
      test_tuple_destructuring_edit_updates,
    ),
    test_case(
      "List literal: element edit keeps list consumers correct",
      `Quick,
      test_list_literal_element_edit_updates,
    ),
    test_case(
      "Shadowing: inner let edit doesn't bleed into outer scope",
      `Quick,
      test_shadowing_inner_let_edit,
    ),
    test_case(
      "Function bodies are a deferred boundary",
      `Quick,
      test_function_body_is_deferred,
    ),
    test_case(
      "Replays probe slice on reuse (step_count advances)",
      `Quick,
      test_probe_replay_on_reuse,
    ),
    test_case(
      "SHADOWING: deleting inner Let uncovers outer binding (wrong cache hit)",
      `Quick,
      test_delete_inner_let_uncovers_outer_binding,
    ),
    test_case(
      "SHADOWING: adding inner Let newly shadows outer binding (wrong cache hit)",
      `Quick,
      test_add_inner_let_shadows_outer_binding,
    ),
    test_case(
      "SHADOWING: parenthesized recursive Fun — f(8) reuses after unrelated _=55 edit",
      `Quick,
      test_paren_recursive_fun_app_reuses_after_unrelated_edit,
    ),
    test_case(
      "RECURSION INSIDE: a module with a recursive member reuses after an unrelated edit",
      `Quick,
      test_module_with_recursive_member_reuses_after_unrelated_edit,
    ),
    test_case(
      "RECURSION INSIDE: a function with an inner recursive let, and its call, reuse after an unrelated edit",
      `Quick,
      test_function_with_inner_recursive_let_reuses_after_unrelated_edit,
    ),
    test_case(
      "RECURSION INSIDE: editing a shadowed outer binding does not redo the let around the inner recursive one",
      `Quick,
      test_inner_recursive_let_does_not_depend_on_shadowed_outer,
    ),
    test_case(
      "TYPE VARIABLES: a type declared above does not redo a type function of a variable of its name",
      `Quick,
      test_alias_above_reuses_type_function,
    ),
    test_case(
      "THREE-RUN: leftmost `1+2` reuses on run 3 (1+2+3+4 -> 1+2+3+5 -> 1+2+4+5)",
      `Quick,
      test_three_run_leftmost_binop_reuses_on_run3,
    ),
    test_case(
      "SHADOWING: outer edit doesn't dirty inner-shadowed use (let x=5 in let x=4 in x)",
      `Quick,
      test_outer_edit_does_not_dirty_inner_shadowed_use,
    ),
    test_case(
      "HOLE: let rhs becoming `4 + ?` invalidates body `x + 1`",
      `Quick,
      test_let_rhs_becomes_hole_invalidates_body,
    ),
    test_case(
      "SWAP: swapping shadowed variables keeping their id",
      `Quick,
      test_swap_counterexample,
    ),
    test_case(
      "Reuse provenance distinguishes pattern projection shapes",
      `Quick,
      test_reuse_provenance_distinguishes_pattern_shapes,
    ),
    test_case(
      "The entry of a cast is that of the term it is around",
      `Quick,
      test_cast_has_the_entry_of_its_term,
    ),
    test_case(
      "An edit beside a lifted value reuses the whole tuple",
      `Quick,
      test_reuse_lifted_value,
    ),
    test_case(
      "What uses a partial application that is cast is reused",
      `Quick,
      test_cast_partial_application_reuse,
    ),
    test_case(
      "Calling an annotated partial application does not re-evaluate it",
      `Quick,
      test_annotated_partial_application_no_reeval,
    ),
    test_case(
      "Recursion through a cast partial application",
      `Quick,
      test_recursion_through_cast_partial_application,
    ),
    test_case(
      "What uses a constructor bound to a name is reused",
      `Quick,
      test_cast_constructor_reuse,
    ),
    test_case(
      "BUILTIN: string_length(\"hello\") reuses after unrelated _=55 edit",
      `Quick,
      test_builtin_call_reuses_after_unrelated_edit,
    ),
    test_case(
      "ASCRIPTION: retyping `x : Int` as `x : Bool` in place invalidates the cached x",
      `Quick,
      test_asc_edit_invalidates_binding,
    ),
    test_case(
      "MODULE: an edit beside a function member keeps the member's closure",
      `Quick,
      test_module_function_member_reused,
    ),
    test_case(
      "MODULE: a member moved above its dependency doesn't reuse its value",
      `Quick,
      test_module_member_moved_above_dependency,
    ),
    test_case(
      "Reuse keeps a function value's environment",
      `Quick,
      test_reuse_keeps_function_env,
    ),
    test_case(
      "Reused type function value keeps its environment (#2462)",
      `Quick,
      test_reuse_keeps_type_function_env,
    ),
    test_case(
      "an edited member of a module changes the module",
      `Quick,
      test_module_member_edit,
    ),
    test_case(
      "A module suffix after the last read of an alias",
      `Quick,
      test_module_suffix,
    ),
    test_case(
      "a program with a filter is reused",
      `Quick,
      test_filter_reuses,
    ),
    test_case(
      "an edit of labels keeps a probe's sample",
      `Quick,
      test_label_edit_keeps_probe_sample,
    ),
    test_case(
      "Edit under select_labels updates the result",
      `Quick,
      check_builtin_edit(
        {|let a = 1 in let t = (x=a, y=2) in select_labels(t, `x`)|},
      ),
    ),
    test_case(
      "Edit under omit_labels updates the result",
      `Quick,
      check_builtin_edit(
        {|let a = 1 in let t = (x=a, y=2) in omit_labels(t, `y`)|},
      ),
    ),
    test_case(
      "Edit under project_labels updates the result",
      `Quick,
      check_builtin_edit(
        {|let a = 1 in let t = (x=a, y=2) in project_labels(t, `x`)|},
      ),
    ),
    test_case(
      "Edit under select_labels on a written tuple updates the result",
      `Quick,
      check_builtin_edit({|let a = 1 in select_labels((x=a, y=2), `x`)|}),
    ),
    test_case(
      "Edit under group_by_label updates the result",
      `Quick,
      check_builtin_edit(
        {|let a = 1 in group_by_label([(k="g", v=a)], `k`)|},
      ),
    ),
    test_case(
      "Probe added under select_labels gets a sample",
      `Quick,
      check_added_probe({|select_labels((x=^^probe(1+1), y=2), `x`)|}),
    ),
    test_case(
      "Probe added under group_by_label gets a sample",
      `Quick,
      check_added_probe({|group_by_label([(k="g", v=^^probe(1+1))], `k`)|}),
    ),
    test_case(
      "Probe added under to_lvs gets a sample",
      `Quick,
      check_added_probe({|to_lvs((x=^^probe(1+1), y=2))|}),
    ),
    test_case(
      "Probe added under omit_all_labels gets a sample",
      `Quick,
      check_added_probe({|omit_all_labels((x=^^probe(1+1), y=2))|}),
    ),
    test_case(
      "Probe added under partial select_labels gets a sample",
      `Quick,
      check_added_probe({|select_labels((x=^^probe(1+1), y=2), _)|}),
    ),
    test_case(
      "Probe added under select_labels without labels gets a sample",
      `Quick,
      check_added_probe({|select_labels((x=^^probe(1+1), y=2))|}),
    ),
  ]
  @ members_left_out
  @ List.map(label_edits, ~f=((name, src, (from, to_), expected)) =>
      test_case(
        "edited annotation: " ++ name,
        `Quick,
        () => {
          let exp = parse_exp(src);
          check_edit(~expected, exp, replace_annotation(~from, ~to_, exp));
        },
      )
    )
  @ qcheck_append_keeps_the_order_of_tests
  @ closure_edits
  @ qcheck_sample_log_matches_map
  @ qcheck_remembering_equality_agrees
  @ qcheck_dependencies
  @ Waiting.law,
);
