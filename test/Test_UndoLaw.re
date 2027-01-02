open Haz3lcore;
open Language;
open Web;

/* Undo and redo, on random programs, edits and rows of undos and redos: the
   page restored is the page that was there, kept whole beside the history: the
   slide, program, caret and selection, the types and errors, and the results once
   evaluation is done, including steps and proof verdicts. An undo entry drops much of its page (History.slim) and
   leaves it to be made again.

   The page runs as in the browser (Main.apply): each action is an update and a
   calculate, statics waits for a pause in typing, and the worker answers when
   the case says so, which can be after the next edit or undo. */

/* What the page has asked to be done, first to last. */
let scheduled: ref(list(Page.Update.t)) = ref([]);

/* The page after an action, as Main.apply. */
let act = (m: History.Model.t, action: Page.Update.t): History.Model.t => {
  let schedule_action = a => scheduled := scheduled^ @ [a];
  let updated =
    History.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action,
      action,
      m,
    );
  History.Update.calculate(
    ~schedule_action,
    ~is_edited=updated.is_edit,
    ~dynamics=true,
    updated.model,
  );
};
let rec act_scheduled = (m: History.Model.t): History.Model.t =>
  switch (scheduled^) {
  | [] => m
  | [action, ...rest] =>
    scheduled := rest;
    act_scheduled(act(m, action));
  };
let act = (m, action) => act_scheduled(act(m, action));

let stop_timer = () => {
  open CodeWithStatics.StaticsDebounce;
  Option.iter(timer_id^, ~f=id =>
    Js_of_ocaml.Js.Unsafe.(
      meth_call(FakePage.window, "clearTimeout", [|inject(id)|])
    )
  );
  timer_id := None;
};

/* The pause in typing that statics waits for. */
let pause = (m: History.Model.t): History.Model.t => {
  open CodeWithStatics.StaticsDebounce;
  let waiting = pending();
  stop_timer();
  waiting
    ? {
      force_on_next := true;
      act(m, Refresh);
    }
    : m;
};

/* The worker answers the last request, if it has not. */
let answer = (m: History.Model.t): History.Model.t =>
  switch (WorkerClient.latest_request^) {
  | None => m
  | Some({ request: { request_id, batch }, _ }) =>
    PlayedWorker.receive(Ack({ request_id: request_id }));
    let m = act_scheduled(m);
    PlayedWorker.receive(
      Result({
        request_id,
        response:
          List.map(batch, ~f=((key, value)) =>
            (key, WorkerServer.evaluate_sync(value))
          ),
        eval_time: Time_ns.Span.zero,
      }),
    );
    act_scheduled(m);
  };
/* Until nothing is waited for: the page can ask again when it has an answer,
   as when that moves a probe. */
let settle = (m: History.Model.t): History.Model.t => {
  let rec go = (rounds, m) =>
    if (Option.is_none(WorkerClient.latest_request^)
        && !CodeWithStatics.StaticsDebounce.pending()) {
      m;
    } else if (rounds == 0) {
      failwith("the page keeps asking for evaluations");
    } else {
      go(rounds - 1, answer(pause(m)));
    };
  go(10, m);
};

/* What the browser holds beside the page. */
let forget = () => {
  scheduled := [];
  WorkerClient.cancel();
  stop_timer();
  CodeWithStatics.StaticsDebounce.force_on_next := false;
};
/* Do something with another page than the one the browser goes on with. */
let aside = (f: unit => Page.Model.t): Page.Model.t => {
  open CodeWithStatics.StaticsDebounce;
  let (request, timer, force) = (
    WorkerClient.latest_request^,
    timer_id^,
    force_on_next^,
  );
  let page = f();
  WorkerClient.latest_request := request;
  timer_id := timer;
  force_on_next := force;
  page;
};
let is_waiting = (c: CellEditor.Model.t) =>
  Option.is_some(c.editor.statics.catch_up)
  || EvalResult.Model.eval_is_pending(c.result);
/* A page that was kept, once all is done. If it was still waiting, that is
   what comes of it when nothing else happens, evaluated from scratch. */
let finished = (page: Page.Model.t): Page.Model.t => {
  let waiting = ref(false);
  let from_scratch = (c: CellEditor.Model.t): CellEditor.Model.t =>
    if (is_waiting(c)) {
      waiting := true;
      {
        ...c,
        result: {
          ...EvalResult.Model.init,
          display: c.result.display,
          pending_selection: c.result.pending_selection,
          theorems: c.result.theorems,
        },
      };
    } else {
      c;
    };
  let editors = Editors.Model.map_editors(~cell=from_scratch, page.editors);
  waiting^
    ? aside(() => {
        WorkerClient.latest_request := None;
        CodeWithStatics.StaticsDebounce.force_on_next := true;
        let current = {
          ...page,
          editors,
        };
        settle({
          current,
          undo_stack: [],
          redo_stack: [],
        }).
          current;
      })
    : page;
};

/* --- What is compared --- */

let editors = (page: Page.Model.t): list(Editor.t) => {
  let found = ref([]);
  let note = e => {
    found := [e, ...found^];
    e;
  };
  ignore(Editors.Model.map_editors(~editor=note, page.editors));
  List.rev(found^);
};
let cells = (page: Page.Model.t): list(CellEditor.Model.t) => {
  let found = ref([]);
  let note = c => {
    found := [c, ...found^];
    c;
  };
  /* Only the current slide is calculated. The others may still hold
     placeholders, including after undo. */
  let current = (m: ScratchMode.Model.t): ScratchMode.Model.t => {
    current: 0,
    scratchpads: [List.nth_exn(m.scratchpads, m.current)],
  };
  let shown: Editors.Model.t =
    switch (page.editors) {
    | Scratch(m) => Scratch(current(m))
    | Documentation(m) => Documentation(current(m))
    | Tutorial(_)
    | Exercises(_)
    | Config(_) => page.editors
    };
  ignore(Editors.Model.map_editors(~cell=note, shown));
  List.rev(found^);
};
let statics_of = (c: CodeEditable.Model.t): CachedStatics.t =>
  CachedStatics.up_to_date(c.editor.state.zipper, c.statics);
let shown_editors = (page: Page.Model.t): list(CodeEditable.Model.t) =>
  Page.Update.get_problem_editors(page) |> List.concat_map(~f=snd);

/* The statics of a page that was still waiting for them are those of its
   program. Types, errors and warnings are compared at the terms of the text. Others
   have new ids each time, as what a module stands for and the holes that
   complete a program: of those only the number of errors and warnings. */
let statics_faults = (kept: CodeEditable.Model.t, now: CodeEditable.Model.t) => {
  let syntax = kept.editor.syntax;
  let is_of_program =
    Segment.equal(
      now.editor.syntax.segment,
      Zipper.unselect_and_zip(now.editor.state.zipper),
    );
  let (kept, now) = (statics_of(kept), statics_of(now));
  let same_type = (id, a, b) =>
    Option.equal(phys_equal, a, b)
    || Option.equal(
         Typ.fast_equal,
         Statics.Map.ty_of(id, kept.info_map),
         Statics.Map.ty_of(id, now.info_map),
       );
  let types =
    Id.Map.for_alli(syntax.terms, ~f=(~key as id, ~data as _) =>
      same_type(
        id,
        Id.Map.find(kept.info_map, id),
        Id.Map.find(now.info_map, id),
      )
    );
  let same_places = (what, a, b) => {
    let made_up = id => !Id.Map.mem(syntax.terms, id);
    let (made_a, a) = List.partition_tf(a, ~f=made_up);
    let (made_b, b) = List.partition_tf(b, ~f=made_up);
    let show = (ids, made) =>
      Printf.sprintf(
        "[%s] and %d in no text",
        String.concat(~sep=" ", List.map(ids, ~f=Id.to_string)),
        List.length(made),
      );
    List.equal(Id.equal, a, b) && List.length(made_a) == List.length(made_b)
      ? []
      : [
        Printf.sprintf(
          "%s: %s, not %s",
          what,
          show(b, made_b),
          show(a, made_a),
        ),
      ];
  };
  (is_of_program ? [] : ["the syntax of another program is drawn"])
  @ (types ? [] : ["other types"])
  @ same_places("errors", kept.error_ids, now.error_ids)
  @ same_places("warnings", kept.warning_ids, now.warning_ids);
};

/* Results are compared as those of an incremental evaluation are: SameResults. */
type outcome = {
  /* None: still to come */
  value: option(Result.t(SameResults.run, string)),
  samples: Sample.Map.t,
};
let run_of = (result: Exp.t, tests: TestResults.t): SameResults.run => {
  result,
  tests:
    List.map(tests.test_map, ~f=((id, reports)) =>
      (
        SameResults.{
          key: Id.to_string(id),
          name: () => "test " ++ Id.to_string(id),
        },
        reports,
      )
    ),
};
let outcome_of = (c: CellEditor.Model.t): outcome => {
  value:
    switch (
      Util.Calc.get_value(c.result.result),
      EvalResult.Model.test_results(c.result),
    ) {
    | (ResultOk({ result, _ }), Some(tests)) =>
      Some(Ok(run_of(result, tests)))
    | (ResultOk(_), None) => Some(Error("a result without its tests"))
    | (ResultFail(e), _) => Some(Error(ProgramResult.show_error(e)))
    | (ResultPending(_), _) => None
    },
  /* At the terms that the program has. One that was replaced by an equal one
     leaves its samples: the program is not evaluated again for that. */
  samples:
    EvalResult.Model.probe_results(c.result)
    |> Option.value(~default=Sample.Map.empty)
    |> Id.Map.filter_keys(
         ~f=
           Id.Set.mem(
             Test_Evaluator_Prelude.written_ids(c.editor.statics.elaborated),
           ),
       ),
};
let same_samples = (program: Exp.t, a: Sample.Map.t, b: Sample.Map.t): bool =>
  switch (
    Test_Evaluator_Prelude.check_same_samples(
      "",
      Test_Evaluator_Prelude.written_ids(program),
      a,
      b,
    )
  ) {
  | () => true
  | exception _ => false
  };
let show_samples = (samples: Sample.Map.t): string =>
  Id.Map.to_alist(samples)
  |> List.concat_map(~f=((_, samples)) =>
       List.map(samples, ~f=(s: Sample.t) => SameResults.excerpt(s.value))
     )
  |> String.concat(~sep=", ")
  |> Printf.sprintf("[%s]");
let outcome_faults =
    (program: Exp.t, due: outcome, now: outcome): list(string) => {
  let show =
    fun
    | None => "none"
    | Some(Ok(run: SameResults.run)) => SameResults.excerpt(run.result)
    | Some(Error(e)) => e;
  let value =
    switch (due.value, now.value) {
    | (Some(Ok(scratch)), Some(Ok(run))) =>
      SameResults.difference(~scratch, run)
      |> Option.map(~f=(d: SameResults.difference) =>
           d.what ++ ": " ++ d.detail
         )
    | (Some(Error(a)), Some(Error(b))) when String.equal(a, b) => None
    /* a cell that the page does not evaluate */
    | (None, None) => None
    | (Some(Ok(_)), Some(Error(_)))
    | (Some(Error(_)), Some(Ok(_)) | Some(Error(_)))
    | (Some(_), None)
    | (None, Some(_)) =>
      Some("result: " ++ show(now.value) ++ ", not " ++ show(due.value))
    };
  /* A failed evaluation leaves the samples of the one before. */
  let failed =
    switch (now.value) {
    | Some(Error(_)) => true
    | Some(Ok(_))
    | None => false
    };
  Option.to_list(value)
  @ (
    failed || same_samples(program, due.samples, now.samples)
      ? []
      : [
        Printf.sprintf(
          "samples: %s, not %s",
          show_samples(now.samples),
          show_samples(due.samples),
        ),
      ]
  );
};

let zip_with = (what, f, a, b) =>
  switch (List.map2(a, b, ~f)) {
  | Ok(faults) => List.concat(faults)
  | Unequal_lengths => ["other " ++ what]
  };

/* Undo restores the text Tab would accept, including its absence after dismissal. */
let same_offer = (kept, now) =>
  Option.equal(
    String.equal,
    TyDi.get_unparsed_buffer(kept),
    TyDi.get_unparsed_buffer(now),
  );

let zipper_faults = (kept: Zipper.t, now: Zipper.t): list(string) => {
  let offer = same_offer(kept, now);
  let (kept, now) = (
    Zipper.clear_unparsed_buffer(kept),
    Zipper.clear_unparsed_buffer(now),
  );
  let text = z =>
    Printer.of_segment(
      ~holes="?",
      ~refractors=[],
      Zipper.unselect_and_zip(z),
    );
  let selected = (z: Zipper.t) =>
    Printer.of_segment(~holes="?", ~refractors=[], z.selection.content);
  let differs = (what, same, show) =>
    same
      ? []
      : [Printf.sprintf("%s: `%s`, not `%s`", what, show(now), show(kept))];
  (offer ? [] : ["different inline suggestion"])
  @ differs(
      "selection",
      /* An empty one has a direction, which clearing a suggestion resets. */
      Selection.is_empty(kept.selection)
      && Selection.is_empty(now.selection)
      || Selection.equal(kept.selection, now.selection),
      selected,
    )
  @ differs(
      "program or the place in it",
      Relatives.equal(kept.relatives, now.relatives),
      text,
    )
  @ differs("caret", CaretBase.equal(kept.caret, now.caret), z =>
      CaretBase.show(z.caret)
    );
};

/* What the page shows at once. */
let shown_faults = (~kept: Page.Model.t, now: Page.Model.t): list(string) =>
  (
    String.equal(
      Editors.Model.editor_key(kept.editors),
      Editors.Model.editor_key(now.editors),
    )
      ? [] : ["another slide or mode"]
  )
  @ zip_with(
      "editors",
      (a: Editor.t, b: Editor.t) =>
        zipper_faults(a.state.zipper, b.state.zipper),
      editors(kept),
      editors(now),
    )
  @ (
    Poly.equal(kept.selection, now.selection)
      ? [] : ["another cell is selected"]
  )
  @ zip_with(
      "cells",
      statics_faults,
      shown_editors(kept),
      shown_editors(now),
    );
/* The probes and the pinned call. Not which sample is focused: after what
   calculate takes for an edit, as an undo is, that follows the caret
   (ProbeFocus.align_to_indicated_probe). */
let probes = (c: CellEditor.Model.t): Refractors.t => {
  let refractors = c.editor.editor.state.zipper.refractors;
  {
    ...refractors,
    sample_focus: {
      ...Sample.Focus.init,
      pinned_stack: refractors.sample_focus.pinned_stack,
    },
    pending_probe_cursor: None,
  };
};
let show_probes = (r: Refractors.t): string => {
  let ids = ids => String.concat(~sep=" ", List.map(ids, ~f=Id.to_string));
  Printf.sprintf(
    "placed [%s], in all of [%s] but [%s], which are [%s]",
    ids(List.map(r.manuals, ~f=fst)),
    ids(Id.Map.keys(r.multis.ids)),
    ids(Id.Map.keys(r.multis.suppressed)),
    ids(Id.Map.keys(r.multis.ephemerals)),
  );
};
/* The selected text on each step survives even if the printer assigns fresh ids. */
let rec selections = (s: StepperBase.step_model) => {
  let selected =
    switch (s.editor) {
    | Calculated(e) =>
      Printer.of_segment(~holes="?", e.editor.state.zipper.selection.content)
    | Pending => ""
    };
  [selected, ...Option.value_map(s.next_step, ~default=[], ~f=selections)];
};

let selected_step = (m: History.Model.t) =>
  switch (List.hd_exn(cells(m.current)).result.display) {
  | Stepper(s) => List.hd_exn(selections(s.root))
  | Evaluation(_) => failwith("expected the stepper")
  };

/* Compare the steps the user took and the verdict calculated for them.
   The theorem map also remembers proofs no longer in the program. */
let proofs = (result: EvalResult.Model.t) => {
  let steps = s => (
    Test_Undo.steps_of(s),
    selections(s.root),
    StepperView.Model.get_validity(s),
  );
  let display =
    switch (result.display) {
    | Evaluation(_) => None
    | Stepper(s) => Some(steps(s))
    };
  let thms = result.theorems;
  let visible =
    Util.Calc.get_saved([], thms.thms)
    |> List.map(~f=id =>
         (id, steps(Id.Map.find_exn(thms.thm_map, id).stepper_view))
       );
  (display, visible);
};

/* Compare the selection on the finished value, whose pieces can have new ids. */
let result_selection = (result: EvalResult.Model.t) =>
  switch (result.display) {
  | Evaluation(Calculated(Some((_, editor)))) =>
    let z = editor.editor.state.zipper;
    Selection.is_empty(z.selection)
      ? None : Some(Printer.of_zipper(~caret="|", ~selection_anchor="^", z));
  | Evaluation(_)
  | Stepper(_) => None
  };

/* What it shows when all is done. */
let finished_faults = (~kept: Page.Model.t, now: Page.Model.t): list(string) =>
  shown_faults(~kept, now)
  @ zip_with(
      "cells",
      (a: CellEditor.Model.t, b: CellEditor.Model.t) => {
        let (due, now) = (probes(a), probes(b));
        outcome_faults(b.editor.statics.term, outcome_of(a), outcome_of(b))
        @ (
          Option.equal(
            String.equal,
            result_selection(a.result),
            result_selection(b.result),
          )
            ? [] : ["different evaluation result selection"]
        )
        @ (
          Poly.equal(proofs(a.result), proofs(b.result))
            ? [] : ["different steps, selections or verdict"]
        )
        @ (
          Refractors.equal(due, now)
            ? []
            : [
              "probes " ++ show_probes(now) ++ ", not " ++ show_probes(due),
            ]
        );
      },
      cells(kept),
      cells(now),
    );

/* --- Cases --- */

[@deriving show({ with_path: false })]
type step =
  | Load
  | Edit(Action.t)
  | Slide(int)
  | ChangeMode
  | OpenStepper
  | SelectStep
  | SelectResult(int, int)
  | Forward
  | Prove
  | Pause
  | Wait /* until all is done */
  | Undo
  | Redo;

/* What is waited for after a step, by a part of its seed that does not decide
   what it does. */
let waits = (n: int): list(step) =>
  switch (n / 1000 mod 4) {
  | 0 => [Wait]
  | 1 => [Pause]
  | _ => []
  };
let edits = (ns: list(int)): list(step) =>
  List.concat_map(ns, ~f=n =>
    [Edit(Test_RoundtripFuzz.wide_action_of(n)), ...waits(n)]
  );

/* Edits, and then rows of undos and redos with some more edits after them. A
   row is often longer than the entries that keep their results, and so are the
   first edits, of which one in three or so is an undo step. */
let gen_steps =
    (~most_edits, ~most_rows, programs): QCheck.Gen.t((string, list(step))) => {
  open QCheck.Gen;
  let seeds = (least, most) =>
    QCheck.gen(
      Test_RoundtripFuzz.edit_seeds(~number=int_range(least, most), ()),
    );
  let row = (step, ns) => List.concat_map(ns, ~f=n => [step, ...waits(n)]);
  let+ (program, left, ns) =
    QCheck.gen(
      Test_RoundtripFuzz.edits_of(
        ~number=int_range(5, most_edits),
        programs,
      ),
    )
  and+ rows =
    list_size(
      int_range(1, most_rows),
      triple(seeds(0, 14), seeds(0, 14), seeds(0, 6)),
    );
  (
    programs[program],
    List.init(left, ~f=_ => Edit(Move(Local(Left, ByToken))))
    @ edits(ns)
    @ List.concat_map(rows, ~f=((undos, redos, ns)) =>
        row(Undo, undos) @ row(Redo, redos) @ edits(ns)
      ),
  );
};
let show_steps = ((program, steps)): string =>
  Printf.sprintf(
    "`%s`, after\n%s",
    program,
    String.concat(~sep="\n", List.map(steps, ~f=show_step)),
  );
/* A failing case gets smaller by leaving out any row of steps, longer ones
   first. (QCheck.Shrink.list_spine gives up with most of them left.) */
let fewer_steps = (steps: list(step), try_) => {
  let number = List.length(steps);
  let rec leave_out = length =>
    if (length > 0) {
      for (last in number / length downto 1) {
        let from = (last - 1) * length;
        try_(
          List.filteri(steps, ~f=(i, _) => i < from || i >= from + length),
        );
      };
      leave_out(length / 2);
    };
  leave_out(number / 2);
};
let cases = (~most_edits=40, ~most_rows=3, programs) =>
  QCheck.(
    make(
      ~print=show_steps,
      ~shrink=Shrink.(pair(nil, fewer_steps)),
      gen_steps(~most_edits, ~most_rows, programs),
    )
  );

/* The page and its history, and beside them the same history of whole pages. */
type world = {
  model: History.Model.t,
  undos: list(Page.Model.t),
  redos: list(Page.Model.t),
};

let shares_id = (e: Editor.t): bool =>
  PieceIds.duplicate_ids(Zipper.unselect_and_zip(e.state.zipper)) > 0;
/* The page after a step, and the one kept of that time if the step went
   back or forth to it. */
let step = (w: world, step: step): (world, option(Page.Model.t)) => {
  let record = (~check_slide=false, model: History.Model.t) => {
    let next =
      phys_equal(model.undo_stack, w.model.undo_stack)
        ? {
          ...w,
          model,
        }
        : {
          model,
          undos: [w.model.current, ...w.undos],
          redos: [],
        };
    /* A slide brought back must finish just as it would from scratch,
       even when switching to it made no history entry. */
    (next, check_slide ? Some(model.current) : None);
  };
  let result = a =>
    record(act(w.model, Editors(Scratch(CellAction(ResultAction(a))))));
  switch (step, w.undos, w.redos) {
  | (Load, _, _) => record(act(w.model, Refresh))
  | (Pause, _, _) => record(pause(w.model))
  | (Wait, _, _) => record(settle(w.model))
  | (Slide(i), _, _) =>
    record(~check_slide=true, act(w.model, Test_SaveLeft.slide(i)))
  | (ChangeMode, _, _) =>
    record(
      ~check_slide=true,
      act(w.model, Test_SaveLeft.switch_mode(Documentation)),
    )
  | (OpenStepper, _, _) => result(ToggleStepper)
  | (SelectResult(anchor, focus), _, _) =>
    let (w, _) as next =
      result(
        EvalEditorAction(
          Select(
            PointToPoint((
              {
                row: 0,
                col: anchor,
              },
              {
                row: 0,
                col: focus,
              },
            )),
          ),
        ),
      );
    if (Option.is_none(
          result_selection(List.hd_exn(cells(w.model.current)).result),
        )) {
      failwith("expected a selected result");
    };
    next;
  | (SelectStep, _, _) =>
    let (w, _) as next = result(StepperAction(EditorAction(Select(All))));
    if (String.is_empty(selected_step(w.model))) {
      failwith("expected a selected step");
    };
    next;
  | (Forward, _, _) => result(StepperAction(StepForward(0)))
  | (Prove, _, _) =>
    result(TheoremsAction(TheoremUpdate(0, StepForward(0))))
  | (Edit(a), _, _) =>
    switch (act(w.model, Globals(ActiveEditor(a)))) {
    | model =>
      List.iter(shown_editors(model.current), ~f=c =>
        ignore(statics_of(c))
      );
      record(model);
    | exception (Action.Failure.Exception(_) | Updated.InvalidAction) =>
      scheduled := [];
      (w, None);
    }
  | (Undo, [kept, ...undos], _) => (
      {
        model: act(w.model, Globals(Undo)),
        undos,
        redos: [w.model.current, ...w.redos],
      },
      Some(kept),
    )
  | (Redo, _, [kept, ...redos]) => (
      {
        model: act(w.model, Globals(Redo)),
        redos,
        undos: [w.model.current, ...w.undos],
      },
      Some(kept),
    )
  | (Undo, [], _)
  | (Redo, _, []) => (w, None)
  };
};

let programs =
  Array.append(
    Test_SelectionEdits.programs,
    Test_RoundtripFuzz.label_programs,
  );

/* Whether the law holds of these steps, after the program is pasted. */
let holds = (page: Page.Model.t, (program, steps)): bool => {
  let check = (done_, (w: world, kept)) =>
    Option.iter(
      kept,
      ~f=kept => {
        let faults =
          switch (shown_faults(~kept, w.model.current)) {
          | [] =>
            finished_faults(
              ~kept=finished(kept),
              aside(() => settle(w.model).current),
            )
          | faults => faults
          };
        if (!List.is_empty(faults)) {
          QCheck.Test.fail_reportf(
            "%s:\n%s",
            show_steps((program, List.rev(done_))),
            String.concat(~sep="\n", faults),
          );
        };
      },
    );
  let start = {
    model: {
      current: page,
      undo_stack: [],
      redo_stack: [],
    },
    undos: [],
    redos: [],
  };
  let steps = [
    Load,
    Edit(Select(All)),
    Edit(Paste(program)),
    Wait,
    ...steps,
  ];
  forget();
  Exn.protect(
    ~f=
      () => {
        let _ =
          List.fold(
            steps,
            ~init=(start, []),
            ~f=((w, done_), next) => {
              let (w, kept) = step(w, next);
              let shared =
                List.exists(editors(w.model.current), ~f=shares_id);
              let done_ = [next, ...done_];
              if (shared) {
                QCheck.Test.fail_reportf(
                  "%s:\ntwo pieces have the same id",
                  show_steps((program, List.rev(done_))),
                );
              };
              check(done_, (w, kept));
              (w, done_);
            },
          );
        true;
      },
    ~finally=forget,
  );
};

let page_of = (editors: Editors.Model.t): Page.Model.t => {
  globals: Globals.Model.init(),
  editors,
  explain_this: ExplainThisModel.init,
  selection: Editors.Selection.default_selection(editors),
};
let slides = (~others=[], ()): ScratchMode.Model.t => {
  current: 0,
  scratchpads: [ScratchMode.Scratchpad.blank_code("undo"), ...others],
};
/* The first exercise of a kind, with the editor of its answer selected. */
let exercise = (kind): Page.Model.t => {
  let model =
    ExercisesMode.Model.exercise_of_spec(
      ~settings=CoreSettings.on,
      ~instructor_mode=false,
      Test_SaveLeft.first_spec(kind),
    );
  let page =
    page_of(
      Exercises({
        current: 0,
        exercises: [model],
      }),
    );
  {
    ...page,
    selection: Test_SaveLeft.answer_editor(kind),
  };
};

let law_in = (mode, page) => (
  "undo and redo give back the page that was there: " ++ mode,
  cases(programs),
  case => holds(Lazy.force(page), case),
);
/* The entries of all modes are made in one pass (Editors.Model.map_editors),
   so the quick tests try only Scratch. */
let slow_law = (~count, mode, page) => {
  let (name, cases, holds) = law_in(mode, page);
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Slow,
    QCheck.Test.make(~name, ~count, cases, holds),
  );
};

/* Start at the end of a short program and always try both undo and redo. */
let short_cases = {
  let draw = Test_RoundtripFuzz.edit_seeds(~number=QCheck.Gen.return(4), ());
  QCheck.make(
    ~print=show_steps,
    QCheck.Gen.map(
      ns => ("1 + 2", edits(ns) @ [Undo, Redo]),
      QCheck.gen(draw),
    ),
  );
};

let on_slides = (~other, case) =>
  Test_SaveLeft.with_clean_store(
    () => holds(page_of(Scratch(slides(~others=[other], ()))), case),
    (),
  );

let example = (name, steps) =>
  Alcotest.test_case(name, `Quick, () =>
    ignore(holds(page_of(Scratch(slides())), ("1 + 2", steps)): bool)
  );

/* Start with a reducible expression or theorem so the step is available.
   Edit the other slide long enough to evict the proof caches in older entries. */
let across = {
  open QCheck.Gen;
  let+ proof = bool
  and+ n = int_range(1, 9)
  and+ depth = int_range(1, 12)
  and+ mode = bool;
  let term = string_of_int(n) ++ " + 2";
  let (program, open_) =
    proof
      ? ("theorem t = 1 == 1 in " ++ term, [Prove])
      : (term, [OpenStepper, SelectStep, Forward]);
  let repeat = (count, a) => List.init(count, ~f=_ => a);
  (
    program,
    open_
    @ [
      Edit(Insert("3")),
      Pause,
      Slide(1),
      Wait,
      Slide(0),
      Wait,
      Slide(1),
    ]
    @ repeat(depth, Edit(Insert("4")))
    @ [Pause, Slide(1)]
    @ (mode ? [ChangeMode] : [])
    @ repeat(depth + 4, Undo)
    @ [Slide(1)]
    @ repeat(depth + 4, Redo),
  );
};

/* Cross the result cache boundary with forward, backward, and partial-token
   selections on the evaluated value, both by deep undo and by deep redo. */
let selected_results = {
  open QCheck.Gen;
  let+ n = int_range(100000, 999999)
  and+ depth = int_range(9, 12)
  and+ a = int_range(0, 6)
  and+ delta = int_range(1, 6)
  and+ backward = bool
  and+ by_redo = bool;
  let b = (a + delta) mod 7;
  let (lo, hi) = a < b ? (a, b) : (b, a);
  let (anchor, focus) = backward ? (hi, lo) : (lo, hi);
  let repeat = a => List.init(depth, ~f=_ => a);
  let program =
    depth mod 2 == 0 ? "1 + " ++ Int.to_string(n - 1) : Int.to_string(n);
  let steps =
    by_redo
      ? repeat(Edit(Insert("2")))
        @ [Wait, SelectResult(anchor, focus)]
        @ repeat(Undo)
        @ repeat(Redo)
        /* Leave while the selection awaits its rebuilt value, then return. */
        @ [Undo, Redo]
      : [SelectResult(anchor, focus), ...repeat(Edit(Insert("2")))]
        @ repeat(Undo)
        /* Leave while the selection awaits its rebuilt value, then return. */
        @ [Redo, Undo];
  (program, steps);
};

let tests = (
  "UndoLaw",
  QuickAndSlow.law(
    ~quick=1,
    ~count=12,
    "undo restores the selection on the evaluated result",
    QCheck.make(~print=show_steps, selected_results),
    case =>
    holds(page_of(Scratch(slides())), case)
  )
  @ [
    Alcotest.test_case(
      "nine undos restore the selection without a proof box",
      `Quick,
      () => {
        let initial =
          Test_EditSequence.elaborating({
            current: page_of(Scratch(slides())),
            undo_stack: [],
            redo_stack: [],
          });
        let result = a =>
          Page.Update.Editors(Scratch(CellAction(ResultAction(a))));
        let run = (m, actions) =>
          List.fold(actions, ~init=m, ~f=(m, a) =>
            Test_EditSequence.perform(m, a)
          );
        let before =
          run(
            initial,
            [
              Globals(ActiveEditor(Paste("1 + 2"))),
              result(ToggleStepper),
              result(StepperAction(EditorAction(Select(All)))),
            ],
          );
        Alcotest.check(
          Alcotest.string,
          "selected",
          "1 + 2",
          selected_step(before),
        );
        let after = run(before, List.init(9, ~f=_ => Test_Undo.insert("3")));
        Alcotest.check(
          Alcotest.string,
          "edited",
          "1 + 2333333333",
          Test_Undo.text_of(after),
        );
        let restored = run(after, List.init(9, ~f=_ => Test_Undo.undo));
        Alcotest.check(
          Alcotest.string,
          "undone",
          "1 + 2",
          Test_Undo.text_of(restored),
        );
        Alcotest.check(
          Alcotest.string,
          "restored",
          "1 + 2",
          selected_step(restored),
        );
      },
    ),
    Alcotest.test_case("undo leaves an unchanged slide unsaved", `Quick, () =>
      Test_SaveLeft.with_clean_store(
        () => {
          let other = ScratchMode.Scratchpad.blank_code("other");
          let page = page_of(Scratch(slides(~others=[other], ())));
          let model: History.Model.t = {
            current: page,
            undo_stack: [],
            redo_stack: [],
          };
          let restored =
            Test_SaveLeft.run_all(
              model,
              [Globals(ActiveEditor(Insert("3"))), Globals(Undo)],
            );
          Alcotest.check(
            Alcotest.int,
            "undone",
            1,
            List.length(restored.redo_stack),
          );
          Alcotest.check(
            Alcotest.bool,
            "saved unchanged slide",
            false,
            Option.is_some(
              HazelDB.kv_get(
                ScratchMode.Persist.slide_key("scratch", "other"),
              ),
            ),
          );
        },
        (),
      )
    ),
    example(
      "undo to a page whose evaluation an edit cut short evaluates it",
      [Edit(Insert("3")), Pause, Edit(Insert("4")), Pause, Undo],
    ),
    example(
      "undo during an evaluation does not show its result",
      [Edit(Insert("3")), Pause, Undo],
    ),
    Alcotest.test_case("return during evaluation", `Quick, () =>
      ignore(
        on_slides(
          ~other=ScratchMode.Scratchpad.blank_code("other"),
          ("1", [Edit(Insert("2")), Pause, Slide(1), Wait, Slide(0)]),
        ): bool,
      )
    ),
  ]
  @ {
    let (name, cases, holds) =
      law_in("Scratch", lazy(page_of(Scratch(slides()))));
    QuickAndSlow.law(
      ~quick=1,
      ~count=100,
      ~slow_cases=cases,
      name,
      short_cases,
      holds,
    );
  }
  @ [
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Slow,
      QCheck.Test.make(
        ~count=12,
        ~name="steps and proofs across slides and modes",
        QCheck.make(~print=show_steps, across),
        on_slides(~other=ScratchMode.Scratchpad.dormant_code("other")),
      ),
    ),
    slow_law(
      ~count=20,
      "Documentation",
      lazy(page_of(Documentation(slides()))),
    ),
    slow_law(~count=20, "Tutorial", lazy(OneLessonPage.first())),
    slow_law(~count=5, "code exercise", lazy(exercise(`Code))),
    slow_law(~count=20, "derivation exercise", lazy(exercise(`Derivation))),
    slow_law(~count=5, "theorem exercise", lazy(exercise(`Theorem))),
  ],
);
