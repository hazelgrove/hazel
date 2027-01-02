open Stdlib;
open Alcotest;
open Haz3lcore;
open Language;

/* "Show steps" on a probe sample: the drawer's state, the capture that
   keeps function values for it, and the expression its stepper starts
   from */

let src = {|let f = fun x -> x + 1 in
let y = ^^probe(f(2)) in
y|};

let parsed = () => Test_TailProbe.zipper(src);

let probe_id = (z: Zipper.t): Id.t =>
  switch (z.refractors.manuals) {
  | [(id, _)] => id
  | _ => Alcotest.fail("expected one probe")
  };

let span = (z: Zipper.t): Sample.span_ref => {
  probe_id: probe_id(z),
  stack: [],
  opened: None,
};

let stepping = (ed: Editor.Model.t) => ed.state.zipper.refractors.stepping;

let act = (a: Action.t, ed: Editor.Model.t): Editor.Model.t =>
  switch (
    Editor.Update.update(
      ~settings=CoreSettings.on,
      a,
      CachedStatics.empty,
      Dynamics.Map.empty,
      ed,
    )
  ) {
  | Ok(ed) => ed
  | Error(e) => Alcotest.fail(Action.Failure.show(e))
  };

let calculated = (~tail_probe=false, ed: Editor.Model.t): Editor.Model.t =>
  Editor.Update.calculate(
    ~settings=CoreSettings.on,
    ~autoprobe_mode=Off,
    ~tail_probe,
    ~is_edited=false,
    CachedStatics.init_from_term(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      MakeTerm.from_zip_for_sem(ed.state.zipper, ~root=Exp).term,
    ),
    Dynamics.Map.empty,
    ed,
  );

/* Escape goes to the palette, then the selection, then the drawer. */
let escape = () => {
  open FakePage;
  let z = Test_TailProbe.zipper("^^probe(1 + 2)");
  let opened =
    Editor.Model.mk(z, ~root=Exp) |> act(Probe(ShowSteps(span(z))));
  let selected = act(Select(All), opened);
  let key = Test_ArrowEscape.plain_key("Escape");
  let press = (palette, ed) => {
    let element =
      Js.Unsafe.obj([|("opened", Js.Unsafe.inject(Js.bool(palette)))|]);
    with_props(
      document(),
      [
        ("getElementById", Js.Unsafe.inject(Js.wrap_callback(_ => element))),
      ],
      () =>
      Web.CodeEditable.View.dispatch_key(
        Web.CodeWithStatics.Model.mk(ed),
        key,
      )
    );
  };
  let expect = (label, expected: Web.CodeEditable.View.key_dispatch, received) =>
    check(bool, label, true, Core.Poly.equal(expected, received));
  expect("palette", Ignore, press(true, opened));
  expect(
    "clear selection",
    Action(Perform(Unselect)),
    press(false, selected),
  );
  expect(
    "close steps",
    Action(Perform(Probe(HideSteps))),
    press(false, opened),
  );
};

/* opening and closing are view state: no edit, no undo step */
let show_hide = () => {
  let z = parsed();
  let a = Action.Probe(ShowSteps(span(z)));
  check(bool, "not an edit", false, Action.is_edit(a));
  check(bool, "not an undo step", false, Action.is_historic(a));
  let ed = Editor.Model.mk(z, ~root=Exp) |> act(a);
  check(bool, "open", true, stepping(ed) != None);
  let ed = act(Probe(HideSteps), ed);
  check(bool, "closed", true, stepping(ed) == None);
};

/* a caret move leaves it open; an edit to the program closes it, as does
   losing its probe */
let closes = () => {
  let z = parsed();
  let ed =
    Editor.Model.mk(z, ~root=Exp) |> act(Probe(ShowSteps(span(z))));
  let moved = act(Move(Local(Left, ByChar)), ed);
  check(bool, "open after a move", true, stepping(moved) != None);
  let edited = act(Insert(" "), ed);
  check(bool, "closed by an edit", true, stepping(edited) == None);
  let removed = act(Probe(RemoveAll), ed) |> calculated;
  check(bool, "closed with its probe", true, stepping(removed) == None);
  let tail = Test_TailProbe.zipper("let x = 1 in x + 1");
  let ed = Editor.Model.mk(tail, ~root=Exp) |> calculated(~tail_probe=true);
  let probe_id = Option.get(ed.state.zipper.refractors.tail_target);
  let steps =
    act(
      Probe(
        ShowSteps({
          probe_id,
          stack: [],
          opened: None,
        }),
      ),
      ed,
    );
  let still = calculated(~tail_probe=true, steps);
  check(bool, "open on the program's drawer", true, stepping(still) != None);
  let off = calculated(steps);
  check(bool, "closed with that drawer", true, stepping(off) == None);
};

let term = (z: Zipper.t): Exp.t =>
  MakeTerm.from_zip_for_sem(z, ~root=Exp).term;

/* with the probe ids, as the editor runs it: they are the reuse witness */
let statics = (z: Zipper.t) =>
  Statics.mk(
    ~probe_ids=CachedStatics.probe_ids_of_zipper(z),
    CoreSettings.on,
    Builtins.ctx_init(Some(Int)),
    term(z),
  );

let targets = (~full, z: Zipper.t): Sample.targets => {
  let (info_map, _) = statics(z);
  Web.ProbeSteps.targets(
    full ? Some(span(z)) : None,
    CachedStatics.compute_targets(
      ~term=term(z),
      ~settings=CoreSettings.on,
      ~info_map,
      ~probe_ids=CachedStatics.probe_ids_of_zipper(z),
    ),
  );
};

let eval = (~prev=IncrEval.empty, ~targets, z: Zipper.t) => {
  let (info_map, elab) = statics(z);
  let eval_info = EvalInfo.of_info_map(~probe_all=false, ~targets, info_map);
  let (_, state) =
    Evaluator.evaluate(~prev, ~eval_info, ~env=Builtins.env_init, elab);
  (info_map, state);
};

let samples = (state: EvaluatorState.t): list(Sample.t) =>
  EvaluatorState.get_probes(state) |> Id.Map.to_alist |> List.concat_map(snd);

/* f is in the sample's environment as a value, not elided */
let keeps_f = (state: EvaluatorState.t): bool =>
  List.exists(
    (s: Sample.t) =>
      List.exists(
        (en: Sample.Env.entry) =>
          en.binding.name == "f"
          && (
            switch (en.value) {
            | Val(_) => true
            | Opaque => false
            }
          ),
        s.env,
      ),
    samples(state),
  );

let full_targets = () => {
  let z = parsed();
  let full = (spec: Sample.capture_spec) => spec.full;
  check(
    bool,
    "other probes elide",
    false,
    Id.Map.exists(targets(~full=false, z), ~f=full),
  );
  check(
    bool,
    "the stepping probe keeps values",
    true,
    Id.Map.for_all(targets(~full=true, z), ~f=full),
  );
};

/* an incremental run retakes the stepping probe's samples rather than
   replaying the elided ones; closing it elides them again */
let retakes = z => {
  let plain = targets(~full=false, z);
  let full = targets(~full=true, z);
  let (_, s1) = eval(~targets=plain, z);
  check(bool, "elided", false, keeps_f(s1));
  let start = prev => {
    let (info_map, state) = eval(~prev, ~targets=full, z);
    let exp =
      Web.ProbeSteps.closed_exp(
        ~info_map,
        ~samples=Id.Map.find(EvaluatorState.get_probes(state), _),
        span(z),
      );
    (state, exp);
  };
  let (s2, again) = start(s1.incr_eval);
  let (_, fresh) = start(IncrEval.empty);
  check(bool, "retaken with f", true, keeps_f(s2));
  check(
    bool,
    "the stepper starts as in a fresh run",
    true,
    switch (again, fresh) {
    | (Some(a), Some(b)) => Equality.ignoring_ascriptions.exp(a, b)
    | _ => false
    },
  );
  let (_, s3) = eval(~prev=s2.incr_eval, ~targets=plain, z);
  check(bool, "elided again", false, keeps_f(s3));
};

/* the drawer's stepper over the stepping probe's sample: [calc(prev)]
   is a pass after [prev], or its start */
let stepper = (~settings=Util.Calc.NewValue(CoreSettings.on), z: Zipper.t) => {
  let (info_map, s) = eval(~targets=targets(~full=true, z), z);
  let dynamics = EvaluatorState.get_probes(s);
  prev =>
    switch (
      Web.ProbeSteps.calculate(
        ~settings,
        ~info_map,
        ~samples=Id.Map.find(dynamics, _),
        ~pending=false,
        ~stepping=Some(span(z)),
        prev,
      )
    ) {
    | Some(ps) => ps
    | None => Alcotest.fail("no stepper")
    };
};

/* [a] on the drawer, then the pass after it */
let step = (calc, a, ps) =>
  calc(
    Some(
      Web.ProbeSteps.update(~settings=Web.Settings.Model.init, a, ps).model,
    ),
  );

let history = (on: bool): CoreSettings.t => {
  ...CoreSettings.on,
  evaluation: {
    ...CoreSettings.on.evaluation,
    stepper_history: on,
  },
};

/* the stepper starts from the probed expression closed over its sample's
   values, which evaluates to the sample's value; an elided sample has
   none yet */
let starts = () => {
  let z = parsed();
  let (info_map, s) = eval(~targets=targets(~full=true, z), z);
  switch (
    Web.ProbeSteps.closed_exp(
      ~info_map,
      ~samples=Id.Map.find(EvaluatorState.get_probes(s), _),
      span(z),
    ),
    samples(s),
  ) {
  | (Some(e), [sample]) =>
    let (v, _) = Evaluator.evaluate(~env=Builtins.env_init, e);
    check(bool, "the sample's value", true, Exp.fast_equal(v, sample.value));
  | (None, _) => Alcotest.fail("no closed expression")
  | (_, _) => Alcotest.fail("expected one sample")
  };
  check(
    int,
    "the title bar and the first step",
    2,
    Web.ProbeSteps.rows(~settings=CoreSettings.on, stepper(z, None)),
  );
  let (info_map, s) = eval(~targets=targets(~full=false, z), z);
  check(
    bool,
    "an elided sample waits",
    true,
    Web.ProbeSteps.closed_exp(
      ~info_map,
      ~samples=Id.Map.find(EvaluatorState.get_probes(s), _),
      span(z),
    )
    == None,
  );
};

/* the drawer's rows are its title bar and the steps it shows: with
   history off, just the current one */
let history_rows = () => {
  let calc = stepper(parsed());
  let ps = step(calc, StepForward(0), calc(None));
  check(
    int,
    "history off",
    2,
    Web.ProbeSteps.rows(~settings=history(false), ps),
  );
  check(
    int,
    "history on",
    3,
    Web.ProbeSteps.rows(~settings=history(true), ps),
  );
};

/* Widening or shrinking a step changes only its line breaks.
   The next step and the choice of rule survive both drags. */
let width = () => {
  let calc =
    stepper(
      ~settings=Util.Calc.OldValue(CoreSettings.on),
      Test_TailProbe.zipper("^^probe([1 + 1, 22, 33, 44])"),
    );
  let taken = step(calc, StepForward(0), calc(None));
  let next = (ps: Web.ProbeSteps.t) =>
    Option.get(ps.stepper.root.next_step).expr |> Util.Calc.get_saved_exc;
  let rows = Web.ProbeSteps.rows(~settings=history(true));
  let narrow = step(calc, Resize(7), taken);
  let wide = step(calc, Resize(80), narrow);
  check(
    bool,
    "narrowing reflows the first step",
    true,
    rows(narrow) > rows(taken),
  );
  check(int, "widening restores the rows", rows(taken), rows(wide));
  List.iter(
    ps =>
      check(
        bool,
        "same next expression",
        true,
        Exp.fast_equal(next(taken), next(ps)),
      ),
    [narrow, wide],
  );
};

/* the title bar's undo takes back the step: nothing to take back at the
   start */
let undo = () => {
  let calc = stepper(parsed());
  let start = calc(None);
  check(
    bool,
    "nothing at the start",
    true,
    Web.StepperView.Update.undo(start.stepper) == None,
  );
  let stepped = step(calc, StepForward(0), start);
  let back =
    switch (Web.StepperView.Update.undo(stepped.stepper)) {
    | Some(a) => step(calc, a, stepped)
    | None => Alcotest.fail("no undo after a step")
    };
  check(
    int,
    "back to one step",
    Web.ProbeSteps.rows(~settings=history(true), start),
    Web.ProbeSteps.rows(~settings=history(true), back),
  );
};

/* a pass over the stepper (each click makes one) re-analyzes only what
   changed: the first step's statics survive a second step and a
   selection */
let incremental = () => {
  let calc =
    stepper(~settings=Util.Calc.OldValue(CoreSettings.on), parsed());
  /* the analysis itself: a pass rebuilds the record around it (targets) */
  let first_statics = (ps: Web.ProbeSteps.t) =>
    Util.Calc.get_saved_exc(~print="first step", ps.stepper.root.editor).
      statics.
      info_map;
  let one = step(calc, StepForward(0), calc(None));
  let before = first_statics(one);
  check(
    bool,
    "unchanged inputs reuse the whole stepper",
    true,
    calc(Some(one)) === one,
  );
  let again =
    step(
      calc,
      EditorAction(Select(All)),
      step(calc, NextStep(StepForward(0)), one),
    );
  check(
    bool,
    "the first step's statics kept",
    true,
    before === first_statics(again),
  );
};

/* A run under way may still come to the sample. A finished one without it
   leaves nothing to step. */
let sample_gone = () => {
  let z = parsed();
  let (info_map, _) = statics(z);
  let after = pending =>
    Web.ProbeSteps.calculate(
      ~settings=Util.Calc.OldValue(CoreSettings.on),
      ~info_map,
      ~samples=_ => None,
      ~pending,
      ~stepping=Some(span(z)),
      Some(stepper(z, None)),
    );
  let steps = (ps: option(Web.ProbeSteps.t)) =>
    Option.bind(ps, ps => ps.exp) != None;
  check(bool, "kept while it runs", true, steps(after(true)));
  check(bool, "gone when it is over", false, steps(after(false)));
};

/* while the run that keeps function values is under way, the drawer of
   samples still shows, and keeps its rows */
let waits = () => {
  module Cell = Web.CellEditor;
  let rows = (ce: Cell.Model.t) => ce.editor.editor.syntax.refractor_rows;
  let calc = (~queue_worker, ce) =>
    Cell.Update.calculate(
      ~settings=CoreSettings.on,
      ~drawers=true,
      ~is_edited=true,
      ~statics_mode=Force,
      ~queue_worker,
      ~stitch=x => x,
      ce,
    );
  let z =
    Zipper.update_manuals(
      List.map(((id, _)) =>
        (id, Refractors.mk_entry(~model=ProbeProj.tail_model, Probe))
      ),
      /* Load this long fixture at once, retaining its manual probe. */
      PersistentZipper.parse_text(
        ~source="tall sample",
        ~root=Exp,
        "let f = fun x -> [(a=[x, x], b=[x, x]), (a=[x, x], b=[x, x]), (a=[x, x], b=[x, x])] in\nlet y = ^^probe(f(1234567890123456789012345678901234567890)) in\ny",
      )
      |> Option.get,
    );
  let shown =
    Cell.Model.mk(Editor.Model.mk(z, ~root=Exp)) |> calc(~queue_worker=None);
  let asked =
    Cell.Update.update(
      ~settings=Web.Settings.Model.init,
      MainEditor(Perform(Probe(ShowSteps(span(z))))),
      shown,
    ).
      model;
  let waiting = calc(~queue_worker=Some(_ => 1), asked);
  let has_steps = (ce: Cell.Model.t) =>
    switch (ce.result.probe_steps) {
    | Some({ exp, _ }) => exp != None
    | None => false
    };
  check(bool, "waits", false, has_steps(waiting));
  /* more than the row a stepper that waits would take */
  check(
    bool,
    "a tall drawer",
    true,
    Id.Map.exists(rows(shown), ~f=n => n > 1),
  );
  check(
    bool,
    "keeps them",
    true,
    Id.Map.equal(Int.equal, rows(shown), rows(waiting)),
  );
  check(
    bool,
    "then steps",
    true,
    has_steps(calc(~queue_worker=None, asked)),
  );
};

/* Opening steps during a deferred edit must not latch onto the previous
   program's samples while the checked run is still pending. */
let deferred_edit = () => {
  module Cell = Web.CellEditor;
  let calc = (~statics_mode, ~is_edited, ~queue_worker, ce) =>
    Cell.Update.calculate(
      ~settings=CoreSettings.on,
      ~drawers=true,
      ~tail_probe=true,
      ~is_edited,
      ~statics_mode,
      ~queue_worker,
      ~stitch=x => x,
      ce,
    );
  let update = (a, ce) =>
    Cell.Update.update(~settings=Web.Settings.Model.init, a, ce).model;
  let has_steps = (ce: Cell.Model.t) =>
    switch (ce.result.probe_steps) {
    | Some({ exp, _ }) => exp != None
    | None => false
    };
  let z = AtOnce.zipper("let x = 1¦ in x + 1");
  let settled =
    Cell.Model.mk(Editor.Model.mk(z, ~root=Exp))
    |> calc(~statics_mode=Force, ~is_edited=true, ~queue_worker=None);
  let edited =
    settled
    |> update(MainEditor(Perform(Insert("0"))))
    |> calc(~statics_mode=Defer, ~is_edited=true, ~queue_worker=Some(_ => 1));
  check(
    bool,
    "edit is still deferred",
    true,
    Option.is_some(edited.editor.statics.catch_up),
  );
  let tail =
    Option.get(edited.editor.editor.state.zipper.refractors.tail_target);
  let tail_span: Sample.span_ref = {
    probe_id: tail,
    stack: [],
    opened: None,
  };
  let asked =
    edited
    |> update(MainEditor(Perform(Probe(ShowSteps(tail_span)))))
    |> calc(
         ~statics_mode=Defer,
         ~is_edited=false,
         ~queue_worker=Some(_ => 2),
       );
  check(bool, "waits while edit is unchecked", false, has_steps(asked));
  let pending =
    asked
    |> calc(
         ~statics_mode=Force,
         ~is_edited=false,
         ~queue_worker=Some(_ => 3),
       );
  check(
    bool,
    "still waits while checked run is pending",
    false,
    has_steps(pending),
  );
  let finished =
    asked |> calc(~statics_mode=Force, ~is_edited=false, ~queue_worker=None);
  check(bool, "steps once checked run finishes", true, has_steps(finished));
};

/* the bar names the stepped expression on one line */
let one_line = () => {
  let title = s =>
    AtOnce.zipper(s) |> Zipper.unselect_and_zip |> Web.ProbeSteps.title;
  check(
    string,
    "lines and runs of space fold",
    "case xs | [] => 0 | _ => 1 end",
    title("  case xs\n  | [] => 0\n  | _ =>   1\nend\n"),
  );
  List.iter(
    s => check(string, "literal text in " ++ s, s, title(s)),
    [
      {|"a  b"|},
      {|("a  b", "  c ")|},
      {|(`long  label` = "å  #")|},
      "\"a\tb\"",
      "\"a\n  b\"",
    ],
  );
  let long = String.make(300, 'a');
  check(
    int,
    "capped, with an ellipsis",
    240 + String.length({js|…|js}),
    String.length(title(long)),
  );
};

/* Open the stepper incrementally, but ask the original run for the
   expected samples. Follow the offered actions through every step. */
let reaches = (statics: CachedStatics.t, original: EvaluatorState.t, id) => {
  let targets =
    Web.ProbeSteps.targets(
      Some({
        probe_id: id,
        stack: [],
        opened: None,
      }),
      statics.targets,
    );
  let eval_info =
    EvalInfo.of_info_map(~probe_all=false, ~targets, statics.info_map);
  let (_, state) =
    Evaluator.evaluate(
      ~prev=original.incr_eval,
      ~eval_info,
      ~env=Builtins.env_init,
      statics.elaborated,
    );
  let dynamics = EvaluatorState.get_probes(state);
  let samples = Id.Map.find_exn(EvaluatorState.get_probes(original), id);
  samples != []
  && List.length(samples) == List.length(Id.Map.find_exn(dynamics, id))
  && List.for_all(
       sample => {
         let calc = prev =>
           Web.ProbeSteps.calculate(
             ~settings=Util.Calc.OldValue(CoreSettings.on),
             ~info_map=statics.info_map,
             ~samples=Id.Map.find(dynamics, _),
             ~pending=false,
             ~stepping=Some(Sample.ref_of_sample(sample)),
             prev,
           )
           |> Option.get;
         let rec advance = (fuel, ps: Web.ProbeSteps.t) => {
           let rec last = (wrap, m: Web.StepperBase.step_model) =>
             switch (m.next_step) {
             | Some(n) => last(a => wrap(Web.StepperBase.NextStep(a)), n)
             | None => (wrap(Web.StepperBase.StepForward(0)), m)
             };
           let (action, m) = last(a => a, ps.stepper.root);
           switch (m.step_kind) {
           | MissingStep({
               next_steps: Calculated(AvailableSteps([_, ..._])),
               _,
             })
               when fuel > 0 =>
             advance(fuel - 1, step(calc, action, ps))
           | MissingStep({ next_steps: Calculated(AvailableSteps([])), _ }) =>
             /* The evaluator stores functions as closures, the stepper
                shows their bodies with the environment substituted,
                binders freshened and display ascriptions removed. */
             Equality.ignoring_ascriptions.exp(
               Util.Calc.get_saved_exc(~print="final step", m.expr),
               Substitution.in_exp(Builtins.env_init, sample.value),
             )
           | _ => false
           };
         };
         advance(80, calc(None));
       },
       samples,
     );
};

/* Every program calls f with different arguments. In a quick run choose
   a site where using the first sample twice would change the answer. */
let step_cases = groups => {
  let name =
    fun
    | `Any => "any sample"
    | `Repeated => "several calls"
    | `Different => "different values";
  QCheck.(
    triple(
      Test_RoundtripFuzz.drawer_programs,
      oneof_list(~print=name, groups),
      int_bound(255),
    )
  );
};

let eligible = (group, samples: Sample.Map.t, id) =>
  switch (Id.Map.find(samples, id)) {
  | Some([first, ...rest]) =>
    switch (group) {
    | `Any => true
    | `Repeated => rest != []
    | `Different =>
      List.exists(
        (s: Sample.t) =>
          !Equality.ignoring_ascriptions.exp(first.value, s.value),
        rest,
      )
    }
  | _ => false
  };

/* Replay every sample at the chosen site, using the stepper's actions. */
let calls = ((src, group, k)) => {
  let program = AtOnce.zipper(src);
  let ids = Test_RoundtripFuzz.drawer_sites(program);
  let z = Test_RoundtripFuzz.probes(program, ids);
  let (statics, (_, original)) = Test_TailProbe.run(z);
  let choices =
    List.filter(eligible(group, EvaluatorState.get_probes(original)), ids);
  switch (choices) {
  | [] => fail("no eligible sample in " ++ src)
  | _ =>
    reaches(
      statics,
      original,
      List.nth(choices, k mod List.length(choices)),
    )
  };
};
let tests = (
  "ProbeSteps",
  QuickAndSlow.law(
    ~quick=1,
    ~count=60,
    ~slow_cases=step_cases([`Any, `Repeated, `Different]),
    "stepping reaches the sample",
    step_cases([`Different]),
    calls,
  )
  @ [
    test_case(
      "Escape goes to the innermost selection before steps",
      `Quick,
      escape,
    ),
    test_case(
      "each call steps with its own bindings",
      `Quick,
      () => {
        let z =
          Test_TailProbe.zipper(
            "let f = fun x -> ^^probe(x + 1) in (f(1),f(2))",
          );
        let (statics, (_, original)) = Test_TailProbe.run(z);
        check(
          bool,
          "both samples",
          true,
          reaches(statics, original, probe_id(z)),
        );
      },
    ),
    test_case("show and hide", `Quick, show_hide),
    test_case("edits and probe loss close", `Quick, closes),
    test_case("the stepping probe keeps values", `Quick, full_targets),
    test_case("incremental runs retake", `Quick, () => retakes(parsed())),
    test_case("a cast on the sample", `Quick, () =>
      retakes(
        Test_TailProbe.zipper("let f = fun x -> true in ^^probe(f(0)) + 1"),
      )
    ),
    test_case("a cast on the enclosing expression", `Quick, () =>
      retakes(
        Test_TailProbe.zipper(
          "let f = fun x -> true in (^^probe(f(0)) && true) + 1",
        ),
      )
    ),
    test_case("a cast on an unknown function", `Quick, () =>
      retakes(
        Test_TailProbe.zipper(
          "let f : ? = fun x -> x + 1 in ^^probe(f(0)) + 1",
        ),
      )
    ),
    test_case("a partial application", `Quick, () =>
      retakes(
        Test_TailProbe.zipper(
          "let f = fun (x : Int,y : Int) -> x + y in let g : Int -> Int = ^^probe(f(0,_)) in g(1)",
        ),
      )
    ),
    test_case("the stepper's start", `Quick, starts),
    test_case("rows follow history", `Quick, history_rows),
    test_case("resize a step after stepping the list", `Quick, width),
    test_case("waiting for the sample", `Quick, waits),
    test_case("waiting across a deferred edit", `Quick, deferred_edit),
    test_case("a run without the sample", `Quick, sample_gone),
    test_case("undo", `Quick, undo),
    test_case("one line", `Quick, one_line),
    test_case("passes are incremental", `Quick, incremental),
  ],
);
