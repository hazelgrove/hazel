/* The highlight on code that waits for evaluation: which code still waits as
   results arrive, and what of it is drawn. */

open Alcotest;
open Language;
module Editor = Haz3lcore;

type program = {
  term: Exp.t,
  info_map: StaticsBase.Map.t,
  syntax: Editor.CachedSyntax.t,
};

let load = (text: string): program => {
  let z = EditorWork.zipper_of(text);
  let statics = EditorWork.statics(z);
  {
    term: statics.term,
    info_map: statics.info_map,
    syntax: EditorWork.syntax(z, statics),
  };
};

let place = ({ syntax, _ }, id): option((Util.Point.t, Util.Point.t)) =>
  Editor.TermData.extreme_measures(id, syntax.term_data, syntax.measured);

/* What waits before any of the program is evaluated, as far as it can be seen. */
let waiting = (program, info_map): EvalWorklist.t =>
  EvalWorklist.pending_ids(info_map)
  |> Id.Map.filter_keys(~f=id => Option.is_some(place(program, id)));

let ids = Id.Map.keys;
let id = testable(Fmt.of_to_string(Id.to_string), Id.equal);

/* Functions, and code over several rows, are not in every program, and three
   programs can be without any. */
let law = (~quick=20, ~stuck=true, name, prop) =>
  QuickAndSlow.law(
    ~quick,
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

let eval_in_batches = (~prev=IncrEval.empty, rand, term) =>
  Test_Evaluator_Incremental.eval_in_batches(
    ~step_budget=20 + Random.State.int(rand, 400),
    ~prev,
    term,
  );

/* All ids in the elaborations that a batch finishes */
let held = (batch: EvaluatorState.incr_eval): Id.Set.t => {
  let held = ref(Id.Set.empty);
  let f_exp = (continue, e: Exp.t): Exp.t => {
    held := List.fold(IdTagged.ids(e), ~init=held^, ~f=Id.Set.add);
    continue(e);
  };
  Id.Map.iter(batch.entries, ~f=entry =>
    ignore(TermBase.Exp.map_term(~f_exp, entry.prev_program_term))
  );
  held^;
};

/* In an evaluation, and in the next one after an edit, each batch leaves the
   ids that waited, less all that its entries hold. This definition costs the
   whole program at each batch. */
let batches_law =
  law(
    ~quick=3,
    "each batch leaves what is not finished",
    (program, rand) => {
      let run = (~prev, term) => {
        let (info_map, batches, finished) =
          eval_in_batches(~prev, rand, term);
        let all = waiting(program, info_map);
        let _ =
          List.fold(
            batches,
            ~init=(IncrEval.empty_outbox, all, all),
            ~f=((seen, left, expected), batch) => {
              let gone = held(batch.completed);
              let expected =
                Id.Map.filter_keys(expected, ~f=id => !Id.Set.mem(gone, id));
              let left =
                EvalWorklist.remove_streamed_ids(~finished=seen, batch, left);
              check(list(id), "what waits", ids(expected), ids(left));
              (IncrEval.merge_outbox(batch, seen), left, expected);
            },
          );
        finished;
      };
      let prev = run(~prev=IncrEval.empty, program.term);
      Test_Evaluator_Incremental.replace_int_lit(
        ~from=2,
        ~to_=7,
        program.term,
      )
      |> run(~prev)
      |> ignore;
    },
  );

let all_finish_law =
  law(
    ~quick=13,
    ~stuck=false,
    "nothing waits when all is finished",
    (program, rand) => {
      let (info_map, batches, _) = eval_in_batches(rand, program.term);
      let all = waiting(program, info_map);
      check(bool, "something waits at first", false, Id.Map.is_empty(all));
      let (_, left) =
        List.fold(
          batches,
          ~init=(IncrEval.empty_outbox, all),
          ~f=((seen, left), batch) =>
          (
            IncrEval.merge_outbox(batch, seen),
            EvalWorklist.remove_streamed_ids(~finished=seen, batch, left),
          )
        );
      check(list(id), "what is left", [], ids(left));
    },
  );

/* What is in a function is evaluated where it is called. */
let function_law =
  law("what is in a function does not wait by itself", (program, _) => {
    let f_exp = (continue, e: Exp.t): Exp.t =>
      switch (e.term) {
      | Fun(p, body, typ, name) =>
        let body =
          IdTagged.fast_copy(Exp.rep_id(body), Exp.fresh(EmptyHole));
        {
          ...e,
          term: Fun(p, body, typ, name),
        };
      /* every other form is kept, and what is in it changed */
      | _ => continue(e)
      };
    let waiting = term =>
      ids(waiting(program, fst(StandaloneProgram.statics_and_elab(term))));
    check(
      list(id),
      "waits as with empty functions",
      waiting(TermBase.Exp.map_term(~f_exp, program.term)),
      waiting(program.term),
    );
  });

let drawn_law =
  law("what is drawn is the waiting code on the rows shown", (program, rand) => {
    let left =
      EvalWorklist.pending_ids(program.info_map)
      |> Id.Map.filter(~f=_ => Random.State.bool(rand));
    let draw = visible =>
      Web.Highlight.pending(
        ~syntax=program.syntax,
        ~visible,
        ~show_active=true,
        left,
      );
    let all = draw(None);
    let range = id => {
      let (o, l) = Option.value_exn(place(program, id));
      [o.row, o.col, l.row, l.col];
    };
    let ranges = List.map(~f=range);
    let compare = List.compare(Int.compare);
    check(
      list(list(int)),
      "every place where code waits, in the order of the text",
      ids(left)
      |> List.filter(~f=id => Option.is_some(place(program, id)))
      |> ranges
      |> List.dedup_and_sort(~compare),
      ranges(Option.to_list(all.active) @ all.inactive)
      |> List.remove_consecutive_duplicates(~equal=List.equal(Int.equal)),
    );
    let first = Random.State.int(rand, 20);
    let last = first + Random.State.int(rand, 6);
    let shown = id =>
      switch (range(id)) {
      | [from, _, to_, _] =>
        List.range(first, last, ~stop=`inclusive)
        |> List.exists(~f=row => from <= row && row <= to_)
      | _ => false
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
  });

/* A form that only stands before the rest of the program does not make all of it
   wait as one */
let forms_before = () => {
  let rest = "let a = 1 in let b = a in b";
  let waiting = text => {
    let z = Option.value_exn(Editor.Parser.to_zipper(~root=Sort.Exp, text));
    let { info_map, _ }: Editor.CachedStatics.t = EditorWork.statics(z);
    EvalWorklist.pending_ids(info_map)
    |> ids
    |> List.filter_map(~f=id => StaticsBase.Map.lookup_exp(id, info_map))
    |> List.map(~f=({ user_term, _ }: Info.exp) =>
         Exp.show_cls(Exp.cls_of_term(user_term.term))
       )
    |> List.sort(~compare=String.compare);
  };
  List.iter(
    [
      "type T = Int in ",
      "use Int in ",
      "hide $e in ",
      "theorem t = 1 == 1 in ",
    ],
    ~f=before =>
    check(list(string), before, waiting(rest), waiting(before ++ rest))
  );
};

let calculate =
  Web.Page.Update.calculate(
    ~schedule_action=_ => (),
    ~is_edited=false,
    ~dynamics=false,
  );

/* The same program before and during evaluation, with automatic probes off.
   Test_LivePage gives the two slides different heights. */
let scratch_pages = () => {
  let editor =
    Web.CodeEditable.Model.mk(
      Editor.Editor.Model.mk(~root=Sort.Exp, EditorWork.zipper_of("1")),
    );
  let page = (result: Web.EvalResult.Model.t): Web.Page.Model.t => {
    let scratchpad = name =>
      Web.ScratchMode.Scratchpad.mk_code(
        ~name,
        ~editor=
          Web.CellEditor.Model.{
            editor,
            result,
          },
        (),
      );
    let editors: Web.Editors.Model.t =
      Scratch({
        current: 0,
        scratchpads: [scratchpad("long"), scratchpad("short")],
      });
    {
      globals: Web.Globals.Model.init(),
      editors,
      explain_this: Web.ExplainThisModel.init,
      selection: Web.Editors.Selection.default_selection(editors),
    };
  };
  let idle = calculate(page(Web.EvalResult.Model.init));
  /* the same with code that waits; only a result calculated once keeps it */
  let waits =
    switch (idle.editors) {
    | Scratch({ scratchpads: [{ kind: Code({ editor, _ }), _ }, _], _ }) =>
      /* A first request has no previously reused definitions. Its visible
         waiting list and its full worklist therefore contain the same id. */
      let pending_eval_ids = Id.Map.singleton(Id.mk(), ());
      page({
        ...editor.result,
        pending_eval_ids,
        awaiting_pending_ids: pending_eval_ids,
      });
    /* it is the page made above */
    | _ => fail("another page")
    };
  (idle, waits);
};

let with_screen = f => {
  open Js_of_ocaml;
  /* the code, 200 rows of 20 px, in a box 600 px high */
  let screen =
    Js.Unsafe.eval_string(
      {|(() => {
        const el = (props) => Object.assign(
          Object.create(globalThis.HTMLElement.prototype),
          { nodeType: 1, tagName: 'DIV', parentNode: null }, props);
        const box = el({ scrollHeight: 4000, clientHeight: 600, scrolled: 0,
          getBoundingClientRect: () => ({ top: 40, height: box.clientHeight }) });
        const code = el({ parentNode: box,
          getBoundingClientRect: () => ({ top: 40 - box.scrolled, height: 4000 }) });
        return { box, code };
      })()|},
    );
  let set = (prop, n: int) =>
    Js.Unsafe.set(Js.Unsafe.get(screen, "box"), prop, n);
  let style =
    Js.wrap_callback(_ => Js.Unsafe.eval_string("({overflowY: 'auto'})"));
  let code = Js.wrap_callback(_ => Js.Unsafe.get(screen, "code"));
  FakePage.with_props(
    FakePage.document(), [("querySelector", Js.Unsafe.inject(code))], () =>
    FakePage.with_props(
      FakePage.window, [("getComputedStyle", Js.Unsafe.inject(style))], () =>
      f(set)
    )
  );
};

/* The visible rows are state (globals.live.visible_rows), which the page keeps in
   step with the screen while code waits, though automatic probes are off. */
let rows_followed = () => {
  let font_metrics =
    Web.FontMetrics.{
      row_height: 20.,
      col_width: 10.,
    };
  let (idle, waits) = scratch_pages();
  let with_rows = (rows, page: Web.Page.Model.t) =>
    Web.Page.Model.with_live(
      {
        ...page.globals.live,
        font_metrics,
        visible_rows: rows,
      },
      page,
    );
  let waits = with_rows(None, waits);
  let followed = page =>
    switch (Web.Page.View.follow_rows(page)) {
    | Some(Globals(UpdateVisibleRows(Some({ first, last })))) =>
      Some((first, last))
    | None => None
    /* This screen always scrolls, so no range should be cleared. */
    | Some(_) => fail("another action")
    };
  let rows = option(pair(int, int));
  with_screen(set => {
    check(rows, "nothing waits", None, followed(idle));
    check(rows, "at first", Some((0, 40)), followed(waits));
    let waits =
      with_rows(
        Some({
          first: 0,
          last: 40,
        }),
        waits,
      );
    check(rows, "up to date", None, followed(waits));
    check(
      rows,
      "back at the top, two rows from there",
      Some((0, 40)),
      followed(
        with_rows(
          Some({
            first: 2,
            last: 42,
          }),
          waits,
        ),
      ),
    );
    set("scrolled", 120);
    check(rows, "a row further", None, followed(waits));
    set("scrolled", 500);
    check(rows, "scrolled", Some((20, 60)), followed(waits));
    set("scrolled", 0);
    set("clientHeight", 800);
    check(rows, "a higher window", Some((0, 50)), followed(waits));
    let calculated = page =>
      calculate(page).globals.live.visible_rows
      |> Option.map(~f=({ first, last }: Web.Globals.VisibleRows.t) =>
           (first, last)
         );
    check(
      rows,
      "known from the first view",
      Some((0, 50)),
      calculated(with_rows(None, waits)),
    );
    check(
      rows,
      "none when nothing waits any more",
      None,
      calculated(with_rows(waits.globals.live.visible_rows, idle)),
    );
  });
};

let tests = (
  "PendingCode",
  [
    test_case(
      "what follows a type, a filter or a theorem waits by itself",
      `Quick,
      forms_before,
    ),
    test_case(
      "the visible rows are followed while code waits",
      `Quick,
      rows_followed,
    ),
  ]
  @ batches_law
  @ all_finish_law
  @ function_law
  @ drawn_law,
);
