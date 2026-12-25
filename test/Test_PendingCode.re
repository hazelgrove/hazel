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

/* n definitions, each inside the one before, so each many lines long */
let rec nested = n =>
  n == 0
    ? "2"
    : Printf.sprintf("let a%d =\n%s in\na%d + %d", n, nested(n - 1), n, n);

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
        /* `use` and `type` leave no trace of their own in the elaboration */
        {|let a = use Int in 1 + 2 in
let b = type T = Int in
  let c : T = a in
  c + 1 in
let d = 5 in
type U = Int in
use Int in
let e : U = type V = U in use Int in d + 1 in
type W = U in
b + e|},
        /* an edit of the 2 leaves modules to be reused: whole, in a
           definition, one in the other, and at the end of a chain */
        {|let k = 2 in
module M = {
  let one = 1;
  type T = Int;
  module N = {
    let three : T = one + 3
  };
  let four = 4
} in
let x =
  let m = {
    let p = 5;
    let q = p
  } in
  m.q in
let y =
  let r = 6 in
  {
    let s = r
  } in
let z = M.N.three + x in
z + y.s + k|},
        nested(12),
      ],
    )
  );

let ids = Id.Map.keys;
let sorted = List.sort(~compare=Id.compare);
let id = testable(Fmt.of_to_string(Id.to_string), Id.equal);
let one_program = QCheck.Gen.int_bound(6);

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
  let gone = ref(Id.Set.empty);
  let f_exp = (continue, e: Exp.t): Exp.t => {
    gone := List.fold_left(IdTagged.ids(e), ~init=gone^, ~f=Id.Set.add);
    continue(e);
  };
  Id.Map.iter(batch.entries, ~f=entry =>
    ignore(TermBase.Exp.map_term(~f_exp, entry.prev_elab))
  );
  let gone = gone^;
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

/* Without holes and errors, nothing waits when all is finished */
let all_finish = () =>
  List.iter(
    [0, 1, 2, 4, 5, 6],
    ~f=p => {
      let { statics, finished, _ } = List.nth_exn(Lazy.force(programs), p);
      check(
        list(id),
        Printf.sprintf("program %d: what is left", p),
        [],
        ids(less(finished, EvalWorklist.pending_ids(statics.info_map))),
      );
    },
  );

/* A form that only stands before the rest of the program does not make all of it
   wait as one */
let forms_before = () => {
  let rest = "let a = 1 in let b = a in b";
  let waiting = text => {
    let z = Option.value_exn(Editor.Parser.to_zipper(~root=Sort.Exp, text));
    let statics = EditorWork.statics(z);
    EvalWorklist.pending_ids(statics.info_map)
    |> ids
    |> List.filter_map(~f=id =>
         StaticsBase.Map.lookup_exp(id, statics.info_map)
         |> Option.map(~f=({ user_term, _ }: Info.exp) =>
              Exp.show_cls(Exp.cls_of_term(user_term.term))
            )
       )
    |> List.sort(~compare=String.compare);
  };
  List.iter(
    [
      "type T = Int in ",
      "use Int in ",
      "pause 1 in ",
      "hide $e in ",
      "theorem t = 1 == 1 in ",
    ],
    ~f=before =>
    check(list(string), before, waiting(rest), waiting(before ++ rest))
  );
};

/* A module that is reused does not wait for the `let` around it, which ends
   only with the program: the plan of what is reused is enough. */
let reused_module = () => {
  let term = load("let k = 2 in let m = {let a = 1; let b = a} in m.b + k");
  let run = (~prev, term) => {
    let (info_map, elab) = Test_Evaluator_Incremental.statics_and_elab(term);
    let eval_info = Test_Evaluator_Incremental.eval_info_of_statics(info_map);
    let plan =
      ReusePass.reuse_pass(~prev, ~eval_info, ~env=Builtins.env_init, elab);
    let (_, state) =
      Evaluator.evaluate(~prev, ~eval_info, ~env=Builtins.env_init, elab);
    let waiting = EvalWorklist.pending_ids(info_map);
    let modules =
      Id.Map.filter_keys(waiting, ~f=id =>
        switch (Id.Map.find(info_map, id)) {
        | Some(Info.InfoExp({ user_term: { term: Module(_), _ }, _ })) =>
          true
        /* whatever else waits is not a module */
        | _ => false
        }
      );
    let left =
      EvalWorklist.remove_streamed_ids(
        IncrEval.outbox_of_completed(plan),
        modules,
      );
    (Id.Map.length(modules), Id.Map.length(left), state.incr_eval);
  };
  let (before, left, prev) = run(~prev=IncrEval.empty, term.statics.term);
  check(
    pair(int, int),
    "first run: the module waits",
    (1, 1),
    (before, left),
  );
  let (before, left, _) =
    run(
      ~prev,
      Test_Evaluator_Incremental.replace_int_lit(
        ~from=2,
        ~to_=7,
        term.statics.term,
      ),
    );
  check(
    pair(int, int),
    "after an edit it does not",
    (1, 0),
    (before, left),
  );
};

/* Two editors on a page, drawn in turn: each keeps its own index, and so
   places again only what it lost */
let two_editors =
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name="two editors drawn in turn",
      ~count=30,
      QCheck.make(
        ~print=QCheck.Print.(triple(int, int, int)),
        QCheck.Gen.(triple(one_program, one_program, int_bound(1_000_000))),
      ),
      ((p, q, seed)) => {
        QCheck.assume(p != q);
        let rand = Random.State.make([|seed|]);
        let draw = (syntax, waiting) => {
          let drawn =
            Web.PendingCode.to_draw(
              ~syntax,
              ~visible=None,
              ~show_active=true,
              waiting,
            );
          let (inactive, active) = drawn_directly(syntax, waiting);
          check(
            pair(list(id), option(id)),
            "what is drawn",
            (List.map(~f=fst, inactive), Option.map(~f=fst, active)),
            (drawn.inactive, drawn.active),
          );
        };
        let start = p => {
          let { syntax, statics, finished } =
            List.nth_exn(Lazy.force(programs), p);
          let all = EvalWorklist.pending_ids(statics.info_map);
          draw(syntax, all);
          (syntax, all, batches(rand, finished));
        };
        let rec go = ((syntax, waiting, batches), other) =>
          switch (batches) {
          | [] => ()
          | [batch, ...batches] =>
            let left = less(batch, waiting);
            let before = Web.PendingCode.moved^;
            draw(syntax, left);
            check(
              int,
              "placed again",
              Id.Map.length(waiting) - Id.Map.length(left),
              Web.PendingCode.moved^ - before,
            );
            go(other, (syntax, left, batches));
          };
        let first = start(p);
        go(first, start(q));
        true;
      },
    ),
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

/* Renders Page.View.main_view with a pending 100-definition scratchpad and a
   mocked scrollable viewport, then passes the rendered nodes, dispatched
   actions, font metrics, refs controlling scroll_top and DOM mount state, and
   a function that makes the viewport as high as the code to [f]. */
let with_pending_page = f => {
  open Js_of_ocaml;
  let scroll_top = ref(0.);
  let mounted = ref(true);
  let mk_el: Js.Unsafe.any => Js.Unsafe.any =
    Js.Unsafe.eval_string(
      {|(props) => Object.assign(Object.create(globalThis.HTMLElement.prototype), props)|},
    );
  let container =
    mk_el(
      Js.Unsafe.obj([|
        ("nodeType", Js.Unsafe.inject(1)),
        ("tagName", Js.Unsafe.inject(Js.string("DIV"))),
        ("parentNode", Js.Unsafe.inject(Js.null)),
        ("scrollHeight", Js.Unsafe.inject(4000)),
        ("clientHeight", Js.Unsafe.inject(600)),
        (
          "getBoundingClientRect",
          Js.Unsafe.inject(
            Js.wrap_callback(() =>
              Js.Unsafe.obj([|
                ("top", Js.Unsafe.inject(Js.float(40.))),
                ("height", Js.Unsafe.inject(Js.float(600.))),
              |])
            ),
          ),
        ),
      |]),
    );
  let code =
    mk_el(
      Js.Unsafe.obj([|
        ("nodeType", Js.Unsafe.inject(1)),
        ("tagName", Js.Unsafe.inject(Js.string("DIV"))),
        ("parentNode", Js.Unsafe.inject(container)),
        (
          "getBoundingClientRect",
          Js.Unsafe.inject(
            Js.wrap_callback(() =>
              Js.Unsafe.obj([|
                ("top", Js.Unsafe.inject(Js.float(40. -. scroll_top^))),
                ("height", Js.Unsafe.inject(Js.float(4000.))),
              |])
            ),
          ),
        ),
      |]),
    );
  let get_computed_style =
    Js.wrap_callback(_el =>
      Js.Unsafe.obj([|("overflowY", Js.Unsafe.inject(Js.string("auto")))|])
    );
  let query_selector =
    Js.wrap_callback(_sel => mounted^ ? Js.some(code) : Js.null);
  let dispatched = ref([]);
  let inject = a =>
    Virtual_dom.Vdom.Effect.of_sync_fun(
      () => dispatched := [a, ...dispatched^],
      (),
    );
  let z = EditorWork.zipper_of(EditorWork.let_chain(100));
  let font_metrics =
    Web.FontMetrics.{
      row_height: 20.,
      col_width: 10.,
    };
  let base = Web.Page.Model.reset(~font_metrics, ());
  let model = {
    ...base,
    editors:
      Web.Editors.Model.Scratch(
        Web.ScratchMode.Model.{
          current: 0,
          scratchpads: [
            Web.ScratchMode.Scratchpad.mk_code(
              ~name="test",
              ~editor=
                Web.CellEditor.Model.{
                  editor:
                    Web.CodeEditable.Model.mk(
                      Editor.Editor.Model.mk(~root=Sort.Exp, z),
                    )
                    |> Web.CodeEditable.Update.calculate(
                         ~settings=base.globals.settings.core,
                         ~is_edited=true,
                         ~stitch=x => x,
                         ~dynamics=Dynamics.Map.empty,
                         ~is_dynamic_term=false,
                       ),
                  result: {
                    ...Web.EvalResult.Model.init,
                    display:
                      Web.EvalResult.Model.Evaluation(
                        Util.Calc.Calculated(None),
                      ),
                    result:
                      Util.Calc.OldValue(
                        ProgramResult.ResultPending(Evaluating),
                      ),
                    pending_eval_ids:
                      EvalWorklist.pending_ids(
                        EditorWork.statics(z).info_map,
                      ),
                  },
                },
              (),
            ),
          ],
        },
      ),
  };
  FakePage.with_props(
    FakePage.document(),
    [("querySelector", Js.Unsafe.inject(query_selector))],
    () =>
    FakePage.with_props(
      FakePage.window,
      [
        ("getComputedStyle", Js.Unsafe.inject(get_computed_style)),
        ("innerHeight", Js.Unsafe.inject(900)),
      ],
      () => {
        let cursor =
          Web.Editors.Selection.get_cursor_info(
            ~inject=_ => Virtual_dom.Vdom.Effect.Ignore,
            ~selection=model.selection,
            model.editors,
          );
        let nodes =
          Web.Page.View.main_view(
            ~get_log_and=_ => (),
            ~log_model=
              Web.LogSidebar.Model.{
                messages: [],
                is_playing: false,
                current_step: 0,
                total_steps: 0,
                show_details: false,
              },
            ~inject,
            ~cursor,
            model,
          );
        let show_all = () => Js.Unsafe.set(container, "clientHeight", 4000);
        f(
          ~nodes,
          ~dispatched,
          ~font_metrics,
          ~scroll_top,
          ~mounted,
          ~show_all,
        );
      },
    )
  );
};

/* Unmounting .code-container.cull-scope (e.g. when CrashHandling renders the
   crash screen without calling Page.View.main_view) must not make rows_moved
   report a move against the window.innerHeight fallback. */
let rows_moved_unmounted = () =>
  with_pending_page(
    (
      ~nodes as _,
      ~dispatched as _,
      ~font_metrics,
      ~scroll_top as _,
      ~mounted,
      ~show_all as _,
    ) => {
    check(
      bool,
      "unchanged while mounted",
      false,
      Web.Page.View.rows_moved(~font_metrics),
    );
    mounted := false;
    check(
      bool,
      "false when code container is unmounted",
      false,
      Web.Page.View.rows_moved(~font_metrics),
    );
  });

/* When the window grows until nothing is left to scroll, there is no scroll
   container to measure, but there are new rows to draw */
let rows_moved_all_shown = () =>
  with_pending_page(
    (
      ~nodes as _,
      ~dispatched as _,
      ~font_metrics,
      ~scroll_top as _,
      ~mounted as _,
      ~show_all,
    ) => {
    show_all();
    check(
      bool,
      "the rows that came into view are to be drawn",
      true,
      Web.Page.View.rows_moved(~font_metrics),
    );
  });

/* Scrolling #main with default auto-probe Off must still dispatch Redraw when
   waiting-code highlights were culled to rows_drawn and the viewport moved. */
let scroll_redraws_with_autoprobe_off = () =>
  with_pending_page(
    (
      ~nodes,
      ~dispatched,
      ~font_metrics as _,
      ~scroll_top,
      ~mounted as _,
      ~show_all as _,
    ) => {
    let root =
      Virtual_dom.Vdom.Node.div(nodes)
      |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn;
    let main_node =
      Virtual_dom_test_helpers.Node_helpers.select_first_exn(
        root,
        ~selector="#main",
      );
    Virtual_dom_test_helpers.Node_helpers.trigger(
      main_node,
      ~event_name="onscroll",
    );
    check(
      int,
      "no redraw before scrolling past threshold",
      0,
      List.length(dispatched^),
    );
    scroll_top := 500.;
    Virtual_dom_test_helpers.Node_helpers.trigger(
      main_node,
      ~event_name="onscroll",
    );
    check(
      bool,
      "dispatches Globals(Redraw) on scroll",
      true,
      switch (dispatched^) {
      | [Web.Page.Update.Globals(Redraw)] => true
      /* any other action, or number of them, is wrong */
      | _ => false
      },
    );
  });

let tests = (
  "PendingCode",
  [
    test_case("the programs wait and finish", `Quick, not_vacuous),
    test_case("nothing waits when all is finished", `Quick, all_finish),
    test_case(
      "what follows a type, a filter or a theorem waits by itself",
      `Quick,
      forms_before,
    ),
    test_case("a reused module does not wait", `Quick, reused_module),
    two_editors,
    test_case(
      "cast-wrapped short-circuit expressions clear their skipped branch",
      `Quick,
      cast_short_circuit,
    ),
    test_case(
      "rows_moved does not request redraw when code container is unmounted",
      `Quick,
      rows_moved_unmounted,
    ),
    test_case(
      "rows that show once nothing is left to scroll are drawn",
      `Quick,
      rows_moved_all_shown,
    ),
    test_case(
      "scrolling with auto-probe off dispatches Redraw when waiting rows move",
      `Quick,
      scroll_redraws_with_autoprobe_off,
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
          /* only expressions are evaluated */
          | _ => None,
      ),
    ),
    evaluated_law,
    drawn_law,
  ],
);
