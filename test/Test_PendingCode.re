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
      ~eval_info=StandaloneProgram.eval_info(statics.info_map),
      ~env=Builtins.env_init,
      statics.elaborated,
    );
  {
    syntax: EditorWork.syntax(z, statics),
    statics,
    finished: state.incr_eval,
  };
};

let place = ({ syntax, _ }, id): option((Util.Point.t, Util.Point.t)) =>
  Editor.TermData.extreme_measures(id, syntax.term_data, syntax.measured);

/* What waits in the program before any of it is evaluated, as far as it can be
   seen. The tuple that statics makes of a module's exports has another id each
   time, and so waits for ever where the module is reused, but it has no place
   in the text. */
let waiting = (program, info_map): EvalWorklist.t =>
  EvalWorklist.pending_ids(info_map)
  |> Id.Map.filter_keys(~f=id => Option.is_some(place(program, id)));

let ids = Id.Map.keys;
let id = testable(Fmt.of_to_string(Id.to_string), Id.equal);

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

let law = (~stuck=true, name, prop) =>
  QuickAndSlow.law(
    ~quick=60,
    ~count=1500,
    name,
    QCheck.make(
      ~print=((text, seed)) => Printf.sprintf("%s\n(seed %d)", text, seed),
      QCheck.Gen.(
        pair(QCheck_Util.gen_program(~stuck), int_bound(1_000_000))
      ),
    ),
    ((text, seed)) => {
      prop(load(text), Random.State.make([|seed|]));
      true;
    },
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

/* Every expression is taken to wait: this asks more of the walk than the
   worklist does. */
let shuffled_law =
  law(
    "batches in any order leave the unfinished expressions",
    ({ statics, finished, _ }, rand) =>
    check_batches(
      Id.Map.filter_map(
        statics.info_map,
        ~f=
          fun
          | Info.InfoExp(_) => Some()
          /* only expressions are evaluated */
          | _ => None,
      ),
      batches(rand, finished),
    )
  );

/* The worker's own batches, for slices of a random length; then again after
   an edit, when the first batch is the plan of what is reused. */
let evaluated_law =
  law("an evaluation's batches leave the unfinished ids", (program, rand) => {
    let step_budget = 20 + Random.State.int(rand, 400);
    let run = (~prev, term) => {
      let (info_map, elab) = StandaloneProgram.statics_and_elab(term);
      let eval_info = StandaloneProgram.eval_info(info_map);
      let plan =
        ReusePass.reuse_pass(~prev, ~eval_info, ~env=Builtins.env_init, elab);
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
      let (batches, incr) =
        go(
          [plan],
          Evaluator.start_yielding_evaluation(
            ~prev,
            ~eval_info,
            ~env=Builtins.env_init,
            ~reuse_stream=plan,
            elab,
          ),
        );
      check_batches(
        waiting(program, info_map),
        List.filter(~f=batch => !IncrEval.is_empty(batch), batches),
      );
      incr;
    };
    let term = program.statics.term;
    let prev = run(~prev=IncrEval.empty, term);
    ignore(
      run(
        ~prev,
        Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=7, term),
      ),
    );
  });

let all_finish =
  law(
    ~stuck=false,
    "nothing waits when all is finished",
    ({ statics, finished, _ } as program, _) =>
    check(
      list(id),
      "what is left",
      [],
      ids(less(finished, waiting(program, statics.info_map))),
    )
  );

/* What is in a function is evaluated where it is called, so it neither waits
   nor makes anything else wait */
let function_law =
  law("what is in a function does not wait by itself", (program, _) => {
    let emptied =
      TermBase.Exp.map_term(
        ~f_exp=
          (continue, e: Exp.t) =>
            switch (e.term) {
            | Fun(p, body, typ, name) => {
                ...e,
                term:
                  Fun(
                    p,
                    IdTagged.fast_copy(
                      Exp.rep_id(body),
                      Exp.fresh(Undefined),
                    ),
                    typ,
                    name,
                  ),
              }
            /* every other form is kept, and emptied inside */
            | _ => continue(e)
            },
        program.statics.term,
      );
    let waiting = term =>
      ids(waiting(program, fst(StandaloneProgram.statics_and_elab(term))));
    check(
      list(id),
      "waits as with empty functions",
      waiting(emptied),
      waiting(program.statics.term),
    );
  });

let drawn_law =
  law(
    "what is drawn is the waiting code on the rows shown",
    ({ syntax, statics, finished } as program, rand) => {
    let range = id => Option.value_exn(place(program, id));
    let by_range = (a, b) => {
      let ((o1, l1), (o2, l2)) = (range(a), range(b));
      List.compare(
        Int.compare,
        [o1.row, o1.col, l1.row, l1.col],
        [o2.row, o2.col, l2.row, l2.col],
      );
    };
    let check_at = left => {
      let draw = visible =>
        Web.Highlight.pending(~syntax, ~visible, ~show_active=true, left);
      let all = draw(None);
      let drawn = Option.to_list(all.active) @ all.inactive;
      check(
        bool,
        "in the order of the text, from the active one",
        true,
        List.is_sorted(drawn, ~compare=by_range)
        && Bool.equal(Option.is_some(all.active), !List.is_empty(drawn)),
      );
      check(
        list(id),
        "all that waits, once where the active one is",
        ids(left)
        |> List.filter(~f=id =>
             Option.is_some(place(program, id))
             && Option.for_all(all.active, ~f=active =>
                  Id.equal(id, active) || by_range(id, active) != 0
                )
           ),
        List.sort(drawn, ~compare=Id.compare),
      );
      let first = Random.State.int(rand, 20);
      let last = first + Random.State.int(rand, 6);
      let shown = id => {
        let (origin, end_) = range(id);
        List.range(first, last, ~stop=`inclusive)
        |> List.exists(~f=row => origin.row <= row && row <= end_.row);
      };
      let on_screen =
        draw(
          Some({
            first,
            last,
          }),
        );
      check(
        pair(option(id), list(id)),
        Printf.sprintf("rows %d to %d", first, last),
        (
          Option.filter(all.active, ~f=shown),
          List.filter(all.inactive, ~f=shown),
        ),
        (on_screen.active, on_screen.inactive),
      );
    };
    let all = EvalWorklist.pending_ids(statics.info_map);
    check_at(all);
    batches(rand, finished)
    |> List.fold(
         ~init=all,
         ~f=(left, batch) => {
           let left = less(batch, left);
           check_at(left);
           left;
         },
       )
    |> ignore;
  });

/* The laws say nothing if the programs do not have what they are about */
let not_vacuous = () => {
  let rand = Stdlib.Random.State.make([|42|]);
  let programs =
    List.init(100, ~f=_ => QCheck_Util.gen_program(~stuck=true, rand));
  let at_least = (what, n, holds) =>
    check(bool, what, true, List.count(programs, ~f=holds) >= n);
  List.iter(["fun", "module", ": ?", "test", "case", "&&"], ~f=form =>
    at_least(form, 10, String.is_substring(~substring=form))
  );
  at_least(
    "four wait and three of them finish",
    50,
    text => {
      let { statics, finished, _ } as program = load(text);
      let all = waiting(program, statics.info_map);
      let left = Id.Map.length(less(finished, all));
      Id.Map.length(all) >= 4 && Id.Map.length(all) - left >= 3;
    },
  );
};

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
    test_case("the programs have what the laws need", `Quick, not_vacuous),
    test_case(
      "what follows a type, a filter or a theorem waits by itself",
      `Quick,
      forms_before,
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
  ]
  @ shuffled_law
  @ evaluated_law
  @ all_finish
  @ function_law
  @ drawn_law,
);
