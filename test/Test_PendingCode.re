/* The highlight on code that waits for evaluation: what is highlighted as
   results arrive, in batches of any size and order. The reference is the
   direct definition, which costs the whole program at each batch. */

open Alcotest;
open Language;
module Editor = Haz3lcore;

type program = {
  syntax: Editor.CachedSyntax.t,
  statics: Editor.CachedStatics.t,
  /* everything a whole evaluation finishes */
  finished: EvaluatorState.incr_eval,
};

let load = (text: string): program => {
  let z = EditorWork.zipper_of(text);
  let statics = EditorWork.statics(z);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=
        EvalInfo.of_info_map(
          ~probe_all=false,
          ~targets=Sample.no_targets,
          statics.info_map,
        ),
      ~env=Builtins.env_init,
      statics.elaborated,
    );
  {
    syntax: EditorWork.syntax(z, statics),
    statics,
    finished: state.incr_eval,
  };
};

let programs =
  lazy(
    List.map(
      ~f=load,
      [
        EditorWork.let_chain(40),
        /* definitions in definitions, several lines long, blank lines, and
           two that wait on one line */
        {|let a = let b = 1 + 2 in
  let c = b * 3 in

  b + c in
let f : Int -> Int = fun x ->
  let y = x + 1 in
  y * a in
test f(1) == 24 end;
let p = (f(2), "s") in let q : Bool = true in
let r = case p
  | (n, _) => if q then n else 0
end in
f(r); (r + a)|},
        {|module M = {
  let one = 1;
  let two : Int = one + 1;
  module N = {
    let three = two + one
  }
} in
let t = (a=M.two, b=M.N.three) in
type T = + A(Int) + B in
let u = A(t.a) in
let g = fun T : u ->
  u in
case u | A(n) => n + t.b | B => 0 end|},
        /* waiting for ever: a hole, an unbound name */
        "let x = 1 / 0 in\nlet y = nope + x in\nlet z = 3 in\ny + z",
      ],
    )
  );

let ids = Id.Map.keys;
let sorted = List.sort(~compare=Id.compare);
let id = testable(Fmt.of_to_string(Id.to_string), Id.equal);
let one_program = QCheck.Gen.int_bound(3);

let in_random_order = (rand, finished: EvaluatorState.incr_eval) => {
  let seen = ref(Id.Set.empty);
  let out = ref([]);
  let rec visit = ((key, entry: IncrEval.entry(_))) =>
    if (!Id.Set.mem(seen^, key)) {
      seen := Id.Set.add(seen^, key);
      IncrEval.visible_ids({
        ...IncrEval.empty,
        entries: Id.Map.singleton(key, entry),
      })
      |> List.filter_map(~f=id =>
           Id.Map.find(finished.entries, id)
           |> Option.map(~f=inner => (id, inner))
         )
      |> List.permute(~random_state=rand)
      |> List.iter(~f=visit);
      out := [(key, entry), ...out^];
    };
  Id.Map.to_alist(finished.entries)
  |> List.permute(~random_state=rand)
  |> List.iter(~f=visit);
  List.rev(out^);
};

/* The finished entries in any order in which an evaluation could give them, an
   entry after those inside it, cut into batches anywhere */
let batches =
    (rand: Random.State.t, finished: EvaluatorState.incr_eval)
    : list(EvaluatorState.incr_eval) =>
  in_random_order(rand, finished)
  |> List.group(~break=(_, _) => Random.State.int(rand, 3) == 0)
  |> List.map(~f=entries =>
       {
         ...IncrEval.empty,
         entries: Id.Map.of_list(entries),
       }
     );

/* The ids that wait, less all that a batch's entries hold: the definition */
let less = (batch: EvaluatorState.incr_eval, waiting: EvalWorklist.t) => {
  let gone = IncrEval.visible_ids(batch) |> Id.Set.of_list;
  Id.Map.filter_keys(waiting, ~f=id => !Id.Set.mem(gone, id));
};

let law = (~name, ~count, prop) =>
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name,
      ~count,
      QCheck.make(
        ~print=
          ((p, seed)) => Printf.sprintf("program %d, seed %d", p, seed),
        QCheck.Gen.(pair(one_program, int_bound(1_000_000))),
      ),
      ((p, seed)) =>
      prop(
        List.nth_exn(Lazy.force(programs), p),
        Random.State.make([|seed|]),
      )
    ),
  );

/* After each batch the ids that wait are those the definition gives */
let check_batches = (all: EvalWorklist.t, batches): unit =>
  List.fold_left(
    batches,
    ~init=(IncrEval.empty_outbox, all, all),
    ~f=((seen, waiting, expected), batch) => {
      let expected = less(batch, expected);
      let batch = IncrEval.outbox_of_completed(batch);
      let waiting =
        EvalWorklist.remove_streamed_ids(~finished=seen, batch, waiting);
      let seen = IncrEval.merge_outbox(batch, seen);
      check(list(id), "the ids that wait", ids(expected), ids(waiting));
      (seen, waiting, expected);
    },
  )
  |> ignore;

/* `start`: which ids wait at first. The worklist is the case that matters;
   every expression of the program asks more of the walk. */
let shuffled_law = (~name, start) =>
  law(
    ~name,
    ~count=60,
    ({ statics, finished, _ }, rand) => {
      check_batches(start(statics.info_map), batches(rand, finished));
      true;
    },
  );

/* The worker's own batches, for slices of a random length; then again after
   an edit, when the first batch is the plan of what is reused. */
let evaluated_law =
  law(
    ~name="an evaluation's batches leave the unfinished ids",
    ~count=60,
    ({ statics, _ }, rand) => {
      let step_budget = 20 + Random.State.int(rand, 400);
      let run = (~prev, term) => {
        let (info_map, elab) =
          Test_Evaluator_Incremental.statics_and_elab(term);
        let eval_info =
          Test_Evaluator_Incremental.eval_info_of_statics(info_map);
        let plan =
          ReusePass.reuse_pass(
            ~prev,
            ~eval_info,
            ~env=Builtins.env_init,
            elab,
          );
        let evaluation =
          Evaluator.start_yielding_evaluation(
            ~prev,
            ~eval_info,
            ~env=Builtins.env_init,
            ~reuse_stream=plan,
            elab,
          );
        let rec go = (batches, evaluation) => {
          let slice = Evaluator.run_yielding_slice(~step_budget, evaluation);
          let batch = Evaluator.drain_streaming_outbox(evaluation).completed;
          switch (slice) {
          | EvaluationYielded(evaluation) =>
            go([batch, ...batches], evaluation)
          | EvaluationCompleted((_, state)) => (
              List.rev([batch, ...batches]),
              state.incr_eval,
            )
          };
        };
        let (batches, incr) = go([plan], evaluation);
        check_batches(
          EvalWorklist.pending_ids(info_map),
          List.filter(~f=batch => !IncrEval.is_empty(batch), batches),
        );
        (Id.Map.length(plan.entries), incr);
      };
      let (_, prev) = run(~prev=IncrEval.empty, statics.term);
      let edited =
        Test_Evaluator_Incremental.replace_int_lit(
          ~from=2,
          ~to_=7,
          statics.term,
        );
      let (reused, _) = run(~prev, edited);
      check(bool, "the plan reuses something", true, reused > 0);
      true;
    },
  );

/* What was drawn before there was an index: every waiting id, by position,
   the first one as active, and with it hidden whatever has its place. */
let drawn_directly =
    (syntax: Editor.CachedSyntax.t, waiting)
    : (list((Id.t, (int, int))), option((Id.t, (int, int)))) => {
  let compare = ((_, (o1, l1)), (_, (o2, l2))) =>
    switch (Util.Point.compare(o1, o2)) {
    | 0 => Util.Point.compare(l1, l2)
    | c => c
    };
  let ranges =
    ids(waiting)
    |> List.filter_map(~f=id =>
         Editor.TermData.extreme_measures(
           id,
           syntax.term_data,
           syntax.measured,
         )
         |> Option.map(~f=range => (id, range))
       )
    |> List.stable_sort(~compare);
  let rows = ((id, (o: Util.Point.t, l: Util.Point.t))) => (
    id,
    (o.row, l.row),
  );
  switch (ranges) {
  | [] => ([], None)
  | [active, ..._] => (
      List.filter(~f=range => compare(range, active) != 0, ranges)
      |> List.map(~f=rows),
      Some(rows(active)),
    )
  };
};

let drawn_law =
  law(
    ~name="what is drawn is the waiting code on the rows shown",
    ~count=60,
    ({ syntax, statics, finished }, rand) => {
      let all = EvalWorklist.pending_ids(statics.info_map);
      let compare_at = waiting => {
        let (inactive, active) = drawn_directly(syntax, waiting);
        let check_rows = (what, visible, shows) => {
          let drawn =
            Web.PendingCode.to_draw(
              ~syntax,
              ~visible,
              ~show_active=true,
              waiting,
            );
          let on_screen = List.filter(~f=((_, rows)) => shows(rows));
          check(
            list(id),
            what,
            on_screen(inactive) |> List.map(~f=fst),
            drawn.inactive,
          );
          check(
            option(id),
            what ++ ", active",
            on_screen(Option.to_list(active))
            |> List.hd
            |> Option.map(~f=fst),
            drawn.active,
          );
        };
        check_rows("all rows", None, _ => true);
        let first = Random.State.int(rand, 40);
        let last = first + Random.State.int(rand, 6);
        check_rows(
          Printf.sprintf("rows %d to %d", first, last),
          Some((first, last)),
          ((from, to_)) =>
          from <= last && first <= to_
        );
      };
      let _ =
        List.fold_left(
          batches(rand, finished),
          ~init=all,
          ~f=(waiting, batch) => {
            let waiting = less(batch, waiting);
            compare_at(waiting);
            waiting;
          },
        );
      /* a new request, or an undo: everything waits again */
      compare_at(all);
      true;
    },
  );

/* The laws say nothing if nothing waits or nothing finishes */
let not_vacuous = () =>
  List.iteri(
    Lazy.force(programs),
    ~f=(i, { syntax, statics, finished }) => {
      let all = EvalWorklist.pending_ids(statics.info_map);
      let at_least = (what, n, count) =>
        check(
          bool,
          Printf.sprintf("program %d: %d %s", i, count, what),
          true,
          count >= n,
        );
      at_least("ids wait", 4, Id.Map.length(all));
      at_least(
        "of them are finished",
        3,
        Id.Map.length(all) - Id.Map.length(less(finished, all)),
      );
      at_least(
        "are drawn",
        3,
        List.length(fst(drawn_directly(syntax, all))),
      );
    },
  );

/* Implicitly cast expressions (EvalInfo.with_elab_ids) share prev_elab between
   the term id and the synthetic Asc id; when both finish in one batch,
   short-circuited subexpressions must still be cleared. */
let cast_short_circuit = () =>
  List.iter(
    [
      "let x : Int = false && (let a = 1 in true) in let y = 2 in y",
      "let x : Int = true || (let a = 1 in false) in let y = 2 in y",
    ],
    ~f=src => {
      let { statics, finished, _ } = load(src);
      let all = EvalWorklist.pending_ids(statics.info_map);
      check_batches(all, [finished]);
      let left =
        EvalWorklist.remove_streamed_ids(
          ~finished=IncrEval.empty_outbox,
          IncrEval.outbox_of_completed(finished),
          all,
        );
      check(
        int,
        "nothing waits after short-circuit cast",
        0,
        Id.Map.length(left),
      );
    },
  );

let tests = (
  "PendingCode",
  [
    test_case("the programs wait and finish", `Quick, not_vacuous),
    test_case(
      "cast-wrapped short-circuit expressions clear their skipped branch",
      `Quick,
      cast_short_circuit,
    ),
    shuffled_law(
      ~name="batches in any order leave the worklist's unfinished ids",
      EvalWorklist.pending_ids,
    ),
    shuffled_law(
      ~name="batches in any order leave the unfinished expressions",
      Id.Map.filter_map(
        ~f=
          fun
          | Info.InfoExp(_) => Some()
          | _ => None,
      ),
    ),
    evaluated_law,
    drawn_law,
  ],
);
