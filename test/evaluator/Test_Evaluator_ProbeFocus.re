open Alcotest;
open Language;

/* Sample focus upkeep against real evaluations. A program is loaded under
 * a multi probe on its root (autoprobe's All mode) and evaluated once. */

type editor = {
  z: Haz3lcore.Zipper.t,
  syntax: Haz3lcore.CachedSyntax.t,
  info_map: Statics.Map.t,
  dynamics: Dynamics.Map.t,
};

/* The autoprobe line on a (0-based) row. */
let ephemeral_on_row =
    (z: Haz3lcore.Zipper.t, syntax: Haz3lcore.CachedSyntax.t, row: int): Id.t =>
  switch (
    Id.Map.to_alist(z.refractors.multis.ephemerals)
    |> List.map(~f=fst)
    |> List.filter(~f=id =>
         switch (
           Haz3lcore.TermData.extreme_measures(
             id,
             syntax.term_data,
             syntax.measured,
           )
         ) {
         | Some((_, end_pt)) => end_pt.row == row
         | None => false
         }
       )
  ) {
  | [id] => id
  | ids =>
    fail(
      sprintf(
        "expected one probe on row %d, found %d",
        row,
        List.length(ids),
      ),
    )
  };

/* ~unprobed_rows: lines whose probe is suppressed before evaluating. */
let load =
    (~probe_all=false, ~unprobed_rows: list(int)=[], code: string): editor => {
  let z =
    switch (Haz3lcore.Parser.to_zipper(~root=Exp, code)) {
    | Some(z) => z
    | None => fail("Failed to parse: " ++ code)
    };
  let term = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let settings = {
    ...CoreSettings.on,
    probe_all,
  };
  let statics =
    Haz3lcore.CachedStatics.init_from_term(
      ~settings,
      ~is_dynamic_term=false,
      term,
    );
  let Haz3lcore.CachedStatics.{ info_map, elaborated, _ } = statics;
  let syntax =
    Haz3lcore.CachedSyntax.mk(
      z,
      ~show_implicit_quantifiers=false,
      ~info_map,
      ~dyn_map=Id.Map.empty,
    );
  let seg = Haz3lcore.Zipper.unselect_and_zip(z);
  let root_id = Haz3lcore.Segment.root_id(Haz3lcore.Segment.skel(seg), seg);
  let z =
    Haz3lcore.ProbePerform.add_multi(
      root_id,
      ~drill=false,
      ~set_pending_cursor=false,
      ~syntax,
      ~info_map,
      z,
    );
  let syntax =
    Haz3lcore.CachedSyntax.mk(
      z,
      ~show_implicit_quantifiers=false,
      ~info_map,
      ~dyn_map=Id.Map.empty,
    );
  let hidden = List.map(~f=ephemeral_on_row(z, syntax), unprobed_rows);
  let z =
    z
    |> Haz3lcore.ProbePerform.add_suppression(hidden)
    |> Haz3lcore.ProbePerform.add_ids_from_multi_term(~syntax, ~info_map);
  List.iter(hidden, ~f=id =>
    if (Id.Map.mem(z.refractors.multis.ephemerals, id)) {
      fail("a suppressed probe returned on recalculation");
    }
  );
  let Haz3lcore.CachedStatics.{ targets, _ } =
    Haz3lcore.CachedStatics.with_targets(~settings, z, statics);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_info_map(~probe_all, ~targets, info_map),
      ~env=Builtins.env_init,
      elaborated,
    );
  {
    z,
    syntax,
    info_map,
    dynamics: Sample.Map.finalize(EvaluatorState.get_probes(state)),
  };
};

let probe_on_row = (ed: editor, row: int): Id.t =>
  ephemeral_on_row(ed.z, ed.syntax, row);

let samples_of = (ed: editor, id: Id.t): list(Sample.t) =>
  Dynamics.Map.lookup(id, ed.dynamics) |> Option.value(~default=[]);

let ap_id_of = (ed: editor, id: Id.t): option(Id.t) =>
  Statics.Map.lookup(id, ed.info_map)
  |> Option.bind(~f=Sample.Focus.cur_var_ap);

/* What a row shows in One mode (as ProbeProj selects it): its aligned
 * sample's value, ⍟ when a pin hides every sample, or ⊖. */
let shown = (ed: editor, z: Haz3lcore.Zipper.t, row: int): string => {
  let id = probe_on_row(ed, row);
  let ap_id = ap_id_of(ed, id);
  let sample_focus = z.refractors.sample_focus;
  let samples =
    Sample.Selection.filter_by_pin(
      ~ap_id,
      ~pinned=sample_focus.pinned_stack,
      ~pinned_interval=
        Haz3lcore.ProjectorInfo.pinned_interval(~sample_focus, ed.dynamics),
      samples_of(ed, id),
    );
  switch (Sample.Selection.most_aligned_index(~ap_id, sample_focus, samples)) {
  | Some(i) =>
    Test_Evaluator_Probes.format_sample_value(List.nth_exn(samples, i).value)
  | None => List.is_empty(samples) ? "⍟" : "⊖"
  };
};

/* Click the k-th sample (evaluation order) of a row's probe. */
let click =
    (ed: editor, z: Haz3lcore.Zipper.t, row: int, k: int): Haz3lcore.Zipper.t => {
  let id = probe_on_row(ed, row);
  Haz3lcore.SampleFocusPerform.capture(
    z,
    Sample.capture_of_sample(List.nth_exn(samples_of(ed, id), k)),
    ap_id_of(ed, id),
  );
};

let shows = (ed, z, row, expected) =>
  check(string, sprintf("row %d shows", row), expected, shown(ed, z, row));

/* rows: 0 x, 1 x > 100, 2 100, 3 x < 0, 4 0, 5 x, 7 to 9 the calls */
let clamp = {|let clamp(x: Int): Int =
  if x > 100
  then 100
  else if x < 0
  then 0
  else x
in
clamp(150);
clamp(-45);
clamp(92)|};

/* What the page does to a probe on a row, one step at a time. */
[@deriving show({ with_path: false })]
type step =
  /* The projector's pointerdown sends Focus; then a click on a type probe's
     arrow sends its new model, and one on a value the sample. */
  | Click(int, int)
  /* Pin the selected call, or unpin it. */
  | Pin
  /* Turn a value probe into a type probe, or the reverse. */
  | Switch(int)
  | Type_space;

/* A program with at most one probe a row: a value or type probe where [kinds]
 * says, and with [auto] a value probe of autoprobe on each row it leaves. */
[@deriving show({ with_path: false })]
type probed = {
  code: string,
  kinds: list((int, Haz3lcore.ProjectorCore.Kind.t)),
  auto: bool,
  steps: list(step),
};

let empty_clicks =
  QuickAndSlow.aim(~minimum=1, "clicks on unevaluated branches");
let later = QuickAndSlow.aim(~minimum=15, "clicks beyond the first sample");

/* The focus records the exact invocation clicked, even for equal values. */
let clicked_sample = (sample: Sample.t, focus: Sample.Focus.t) => {
  check(
    bool,
    "focus anchors the clicked invocation",
    true,
    Option.equal(
      Sample.equal_span_ref,
      Some(Sample.ref_of_sample(sample)),
      focus.anchor,
    ),
  );
  check(
    option(pair(int, int)),
    "steps of the clicked invocation",
    Some((sample.step_start, sample.step_end)),
    focus.step_range,
  );
};

/* Take the steps, and check after each that only value probes choose the
 * selected call:
 * - a click on a type probe leaves the sample focus as it was,
 * - a click on a value probe with samples selects a call of that probe,
 * - no step moves the focus to a sample of another kind of probe,
 * - without a value probe nothing is selected,
 * - a selected call shows at a value probe, if one has samples and no pin
 *   holds the call. */
let only_value_probes_select = (ed: editor, { kinds, auto, steps, _ }) => {
  open Haz3lcore;
  let settings = {
    ...CoreSettings.on,
    assist: false,
  };
  let statics = {
    ...CachedStatics.empty,
    info_map: ed.info_map,
  };
  let focus_of = (m: Editor.Model.t) =>
    m.state.zipper.refractors.sample_focus;
  let kind_at = (m: Editor.Model.t, id) =>
    ProbePerform.refractor_kind(id, m.state.zipper);
  let calculate = (~is_edited=false, m: Editor.Model.t) => {
    let dynamics =
      Id.Map.filter_keys(ed.dynamics, ~f=id =>
        Option.is_some(kind_at(m, id))
      );
    Editor.Update.calculate(
      ~settings,
      ~autoprobe_mode=Off,
      ~is_edited,
      statics,
      dynamics,
      m,
    );
  };
  let act = (~is_edited=false, m: Editor.Model.t, a: Action.t) =>
    switch (Editor.Update.update(~settings, a, statics, ed.dynamics, m)) {
    | Ok(m) => calculate(~is_edited, m)
    | Error(e) => failf("%s", Action.Failure.show(e))
    };
  let with_zipper = (m: Editor.Model.t, f) =>
    calculate({
      ...m,
      state: {
        ...m.state,
        zipper: f(m.state.zipper),
      },
    });
  let click = (m: Editor.Model.t, id, k, kind: ProjectorCore.Kind.t) => {
    let idx =
      ProjectorPerform.refractor_list(m.state.zipper)
      |> List.findi(~f=(_, id') => Id.equal(id, id'))
      |> Option.value_exn
      |> fst;
    let before = focus_of(m);
    let m = act(m, Project(Focus(idx, kind, None)));
    switch (kind, samples_of(ed, id)) {
    | (Statics, _) =>
      let m = act(m, Project(SetModel(idx, kind, "Dynamic")));
      if (!Sample.Focus.equal(before, focus_of(m))) {
        fail("a click on a type probe changed the sample focus");
      };
      m;
    | (Probe, []) =>
      QuickAndSlow.reach(empty_clicks);
      if (Option.exists(focus_of(m).anchor, ~f=r => Id.equal(r.probe_id, id))) {
        fail("an unevaluated probe selected a call");
      };
      m;
    | (Probe, samples) =>
      let sample = List.nth_exn(samples, k);
      switch (focus_of(m).anchor) {
      /* Among autoprobe's probes, Focus alone may take one around this. */
      | Some({ probe_id, _ }) when auto || Id.equal(probe_id, id) => ()
      | _ => fail("a click on a value probe selected no call of it")
      };
      let m =
        act(
          m,
          Project(
            SampleFocus(
              Capture(Sample.capture_of_sample(sample), ap_id_of(ed, id)),
            ),
          ),
        );
      if (k > 0) {
        QuickAndSlow.reach(later);
      };
      clicked_sample(sample, focus_of(m));
      m;
    /* This fixture builds only type and value probes. Anything else
       means the setup no longer describes the click being tested. */
    | _ => fail("unexpected projector in probe click")
    };
  };
  let take = (m: Editor.Model.t, step) => {
    let toggle = (toggle, id) =>
      with_zipper(m, toggle(~syntax=m.syntax, id, ed.info_map));
    switch (step) {
    | Click(row, k) =>
      let id = probe_on_row(ed, row);
      switch (kind_at(m, id)) {
      | Some(kind) => click(m, id, k, kind)
      | None => m
      };
    | Pin =>
      switch (focus_of(m).call_stack) {
      | [] => m
      | stack => act(m, Project(SampleFocus(TogglePin(stack))))
      }
    | Switch(row) =>
      let id = probe_on_row(ed, row);
      switch (kind_at(m, id)) {
      | Some(Statics) =>
        toggle(
          (~syntax, id, info_map) =>
            ProbePerform.toggle_manual(~syntax, id, ~info_map),
          id,
        )
      | Some(_) => toggle(ProbePerform.toggle_statics, id)
      | None => m
      };
    | Type_space => act(~is_edited=true, m, Insert(" "))
    };
  };
  let start = {
    let z =
      List.fold(kinds, ~init=ed.z, ~f=(z, (row, kind)) =>
        Zipper.add_manual(probe_on_row(ed, row), kind, z)
      );
    let z =
      auto
        ? z
        : Zipper.update_refractors(z, r =>
            {
              ...r,
              multis: Refractors.init.multis,
            }
          );
    calculate(Editor.Model.mk(z, ~root=Exp));
  };
  List.fold(
    steps,
    ~init=start,
    ~f=(m, step) => {
      let before = focus_of(m);
      let m = take(m, step);
      let after = focus_of(m);
      switch (after.anchor) {
      | Some({ probe_id, _ })
          when
            !Option.equal(Sample.equal_span_ref, before.anchor, after.anchor)
            && !
                 Poly.equal(
                   kind_at(m, probe_id),
                   Some(ProjectorCore.Kind.Probe),
                 ) =>
        failf("%s selected a call no value probe shows", show_step(step))
      | _ => ()
      };
      let value_probe_samples =
        ProjectorPerform.refractor_list(m.state.zipper)
        |> List.filter(~f=id =>
             Poly.equal(kind_at(m, id), Some(ProjectorCore.Kind.Probe))
           )
        |> List.map(~f=samples_of(ed))
        |> List.filter(~f=samples => !List.is_empty(samples));
      if (!List.is_empty(after.call_stack)
          && Option.is_none(after.pinned_stack)
          && !List.is_empty(value_probe_samples)
          && !
               List.exists(value_probe_samples, ~f=samples =>
                 Option.is_some(
                   Sample.Selection.most_aligned_index(
                     ~ap_id=None,
                     after,
                     samples,
                   ),
                 )
               )) {
        failf("%s left a call that no value probe shows", show_step(step));
      };
      let has_value_probe =
        !Id.Map.is_empty(m.state.zipper.refractors.multis.ids)
        || List.exists(m.state.zipper.refractors.manuals, ~f=((_, entry)) =>
             Poly.equal(entry.kind, ProjectorCore.Kind.Probe)
           );
      if (!has_value_probe && !Sample.Focus.equal(after, Sample.Focus.init)) {
        failf(
          "%s left a call selected without a value probe",
          show_step(step),
        );
      };
      m;
    },
  )
  |> ignore;
};

let calls = "let f =\nfun n ->\nn\nin\nf(1)\n+ f(2)";

/* The programs of the law, each with its number of rows and evaluated once. */
let law_programs =
  lazy(
    [
      (calls, [1, 2, 4, 5]),
      (
        "let f(x) =\nif x > 0\nthen x\nelse 0 in\nf(1);\nf(1)",
        [0, 1, 2, 3, 4, 5],
      ),
      (clamp, [0, 1, 2, 3, 4, 5, 7, 8, 9]),
      (
        "let f(x) =\nx + 1 in\nlet g(y) =\nf(y) * 2 in\ng(1);\ng(f(3))",
        [0, 1, 2, 3, 4, 5],
      ),
    ]
    |> List.map(~f=((code, rows)) => (code, (rows, load(code))))
  );
let loaded = code =>
  List.Assoc.find_exn(Lazy.force(law_programs), code, ~equal=String.equal);

let arb_probed = {
  open QCheck.Gen;
  let gen = {
    let* (code, (rows, ed)) = oneof_list(Lazy.force(law_programs));
    let row = oneof_list(rows);
    let click = {
      let* r = row;
      let n = List.length(samples_of(ed, probe_on_row(ed, r)));
      let+ k = int_bound(max(0, n - 1));
      Click(r, k);
    };
    let* kinds =
      List.map(rows, ~f=row =>
        oneof_weighted([
          (1, return([])),
          (2, return([(row, Haz3lcore.ProjectorCore.Kind.Statics)])),
          (1, return([(row, Haz3lcore.ProjectorCore.Kind.Probe)])),
        ])
      )
      |> flatten_list
      |> map(List.concat);
    let+ auto = oneof_weighted([(3, return(false)), (1, return(true))])
    and+ steps =
      list_size(
        int_range(1, 8),
        oneof_weighted([
          (5, click),
          (1, return(Pin)),
          (2, map(r => Switch(r), row)),
          (1, return(Type_space)),
        ]),
      );
    {
      code,
      kinds,
      auto,
      steps,
    };
  };
  let shrink = p =>
    QCheck.Iter.map(
      steps =>
        {
          ...p,
          steps,
        },
      QCheck.Shrink.list(p.steps),
    );
  QCheck.make(~print=show_probed, ~shrink, gen);
};

let only_value_probes_select_law =
  QuickAndSlow.law(
    ~quick=24,
    ~count=400,
    ~aims=[later, empty_clicks],
    "only value probes choose the selected call",
    arb_probed,
    probed => {
      only_value_probes_select(snd(loaded(probed.code)), probed);
      true;
    },
  );

/* Recalculate with the samples available while the worker runs. */
let edit_model =
    (~dynamics, ~autoprobe_mode, m: Haz3lcore.Editor.Model.t, actions) => {
  open Haz3lcore;
  let settings = {
    ...CoreSettings.on,
    assist: false,
  };
  let zipper = Test_Editing.perform(m.state.zipper, actions);
  Editor.Update.calculate(
    ~settings,
    ~autoprobe_mode,
    ~is_edited=true,
    Test_Editing.statics_of(~settings, zipper),
    dynamics,
    {
      ...m,
      state: {
        ...m.state,
        zipper,
      },
      pending_edit: true,
    },
  );
};

let edit_focus = (~dynamics=Id.Map.empty, z, actions) => {
  let m = Haz3lcore.Editor.Model.mk(~root=Exp, z);
  edit_model(~dynamics, ~autoprobe_mode=Off, m, actions).state.zipper.
    refractors.
    sample_focus;
};

/* Replacing the program retires every focused call, even before evaluation. */
let replacement_forgets_calls = () => {
  List.iter(
    Lazy.force(law_programs),
    ~f=((_, (_, ed))) => {
      let z = click(ed, ed.z, 1, 0);
      let stack = z.refractors.sample_focus.call_stack;
      check(bool, "focused before replacement", false, List.is_empty(stack));
      let z = Haz3lcore.SampleFocusPerform.go(z, TogglePin(stack));
      let focus =
        edit_focus(z, [Select(All), Paste("let n = 1 + 2 in\n42")]);
      check(
        bool,
        "no old focus or pin",
        true,
        Sample.Focus.equal(Sample.Focus.init, focus),
      );
    },
  );
};

let cut_second = (start, stop) => {
  let at = col => Util.Point.mk(~row=5, ~col);
  [Haz3lcore.Action.Select(PointToPoint((at(start), at(stop)))), Cut];
};

/* A bare module item contributes the same call frame as an expression. */
let module_call = () => {
  open Haz3lcore;
  let ed = load("{ let f(x) =\nx;\nf(1) }");
  let z = click(ed, ed.z, 1, 0);
  let stack = z.refractors.sample_focus.call_stack;
  let frame = List.hd_exn(stack);
  switch (Id.Map.find(ed.syntax.terms, frame.id)) {
  | Some(Mod({ term: ModExp({ term: Ap(_), _ }), _ })) => ()
  /* Only a bare application stored as a module item exercises this path. */
  | _ => fail("expected the frame ID on the bare module call")
  };
  let z = SampleFocusPerform.go(z, TogglePin(stack));
  let at = col => Util.Point.mk(~row=2, ~col);
  let focus = edit_focus(z, [Select(PointToPoint((at(0), at(4)))), Cut]);
  check(
    bool,
    "deleted module call",
    true,
    Sample.Focus.equal(focus, Sample.Focus.init),
  );
};

/* Reusing a result across edits cannot bring back a deleted call. */
let pending_edits = (~call, ()) => {
  open Haz3lcore;
  let line = "+ " ++ call;
  let ed = load("let f =\nfun n ->\nn\nin\n0\n" ++ line);
  let z = click(ed, ed.z, 2, 0);
  let stack = z.refractors.sample_focus.call_stack;
  check(int, "one selected call", 1, List.length(stack));
  let edit = edit_model(~dynamics=ed.dynamics, ~autoprobe_mode=All);
  let original = Editor.Model.mk(~root=Exp, z);
  let deleted = edit(original, cut_second(0, String.length(line)));
  let focus = (m: Editor.Model.t) =>
    m.state.zipper.refractors.sample_focus.call_stack;
  check(bool, "deletion clears focus", true, List.is_empty(focus(deleted)));
  let body = [
    Action.Move(Point(Util.Point.mk(~row=2, ~col=1), None)),
    Insert(" "),
  ];
  let realign = m => edit(m, body);
  check(
    bool,
    "retained samples can select the surviving call",
    true,
    CallStack.equal(
      stack,
      focus(
        realign(Editor.Model.mk(~root=Exp, SampleFocusPerform.reset(z))),
      ),
    ),
  );
  check(
    bool,
    "old samples cannot recapture the deleted call",
    true,
    List.is_empty(focus(realign(deleted))),
  );
};

/* Cutting only the callee leaves parentheses with the call's former ID. */
let parentheses_are_not_calls = () => {
  open Haz3lcore;
  let ed = snd(loaded(calls));
  let frame =
    List.hd_exn(click(ed, ed.z, 2, 1).refractors.sample_focus.call_stack);
  let id = frame.id;
  let scheduled = FocusEffect.scheduled^;
  let z =
    Exn.protect(
      ~f=
        () =>
          ProbePerform.go(
            ~statics={
              ...CachedStatics.empty,
              info_map: ed.info_map,
            },
            ~syntax=ed.syntax,
            StepInto([], frame),
            ed.z,
          ),
      ~finally=() => FocusEffect.scheduled := scheduled,
    );
  check(
    bool,
    "inside f(2)",
    true,
    CallStack.equal([frame], z.refractors.sample_focus.call_stack),
  );
  let cut = cut_second(2, 3);
  let syntax = CachedSyntax.init(Test_Editing.perform(z, cut));
  switch (Id.Map.find(syntax.terms, id)) {
  | Some(Exp({ term: Parens(_), _ })) => ()
  /* Only Parens at this exact ID distinguishes a changed call from a
     deleted one here. Any other result would invalidate the fixture. */
  | _ => fail("expected the old call ID on (2)")
  };
  let focus = edit_focus(z, cut);
  check(
    bool,
    "no focus or pin on parentheses",
    true,
    Sample.Focus.equal(focus, Sample.Focus.init),
  );
};

/* A surviving call stays focused when the independently pinned call goes. */
let removing_only_the_pin = (~partial, ()) => {
  let ed = snd(loaded(calls));
  let z = click(ed, ed.z, 2, 1);
  let stack = z.refractors.sample_focus.call_stack;
  let z = Haz3lcore.SampleFocusPerform.toggle_pin_call(z, stack);
  let z = click(ed, z, 2, 0);
  let before = z.refractors.sample_focus;
  check(
    bool,
    "different live calls",
    true,
    !List.is_empty(before.call_stack)
    && !CallStack.equal(stack, before.call_stack),
  );
  check(bool, "pin span present", true, Option.is_some(before.pinned_span));
  let id = probe_on_row(ed, 2);
  let dynamics =
    partial
      ? Id.Map.singleton(id, [List.hd_exn(samples_of(ed, id))])
      : Id.Map.empty;
  let focus = edit_focus(~dynamics, z, cut_second(0, 6));
  check(
    bool,
    "first call survives",
    true,
    CallStack.equal(before.call_stack, focus.call_stack),
  );
  check(bool, "pin removed", true, Option.is_none(focus.pinned_stack));
  check(bool, "span removed", true, Option.is_none(focus.pinned_span));
};

/* Frames from other cells and library code are absent from both maps. */
let external_frames_survive = () => {
  open Haz3lcore;
  let ed = snd(loaded(calls));
  let stack = [Test_SampleSelection.frame(Id.mk())];
  let z =
    SampleFocusPerform.update(ed.z, f =>
      {
        ...f,
        call_stack: stack,
      }
    )
    |> SampleFocusPerform.toggle_pin_call(_, stack);
  let focus = edit_focus(z, cut_second(0, 6));
  check(
    bool,
    "external stack and pin",
    true,
    Sample.Focus.equal(z.refractors.sample_focus, focus),
  );
};

/* Removing the outer call must also retire a stack inside it. Mix local
   and external frames at arbitrary depths on either side of the cut. */
let stack_survival = {
  open Haz3lcore;
  let ed = snd(loaded(calls));
  let frame = i =>
    List.hd_exn(click(ed, ed.z, 2, i).refractors.sample_focus.call_stack);
  let kept = frame(0);
  let lost = frame(1);
  let external_frame = Test_SampleSelection.frame(Id.mk());
  let after =
    CachedSyntax.init(Test_Editing.perform(ed.z, cut_second(2, 3)));
  let stacks = {
    QCheck.Gen.(
      list_size(int_range(1, 6), oneof_list([kept, lost, external_frame]))
    );
  };
  let stack = QCheck.make(~print=CallStack.show, stacks);
  let cases = QCheck.pair(stack, stack);
  /* A cut clears each stack exactly when it contains the removed call. */
  let only_surviving_stacks = (browsed, pinned, z: Zipper.t) => {
    let survives = stack =>
      !List.mem(stack, lost, ~equal=CallStack.equal_frame);
    let focus = z.refractors.sample_focus;
    CallStack.equal(focus.call_stack, survives(browsed) ? browsed : [])
    && Option.equal(
         CallStack.equal,
         focus.pinned_stack,
         Option.some_if(survives(pinned), pinned),
       )
    && Bool.equal(Option.is_some(focus.pinned_span), survives(pinned));
  };
  QuickAndSlow.law(
    ~quick=40,
    ~count=400,
    "a cut retires exactly the stacks containing the removed call",
    cases,
    ((browsed, pinned)) => {
      let z =
        SampleFocusPerform.update(ed.z, f =>
          {
            ...f,
            call_stack: browsed,
          }
        )
        |> SampleFocusPerform.toggle_pin_call(_, pinned);
      let survives = only_surviving_stacks(browsed, pinned);
      survives(
        ProbeFocus.after_edit(~before=ed.syntax.terms, ~after=after.terms, z),
      )
      && survives(
           ProbeFocus.after_edit(
             ~sample_terms=ed.syntax.terms,
             ~before=after.terms,
             ~after=after.terms,
             z,
           ),
         );
    },
  );
};
/* Keep a call site fixed while its caller, argument and captured value vary.
   Equal arguments still have different callers. */
let call_program = ((k, args)) =>
  sprintf(
    "let k = %d in\nlet f(x) =\nx + k in\nlet g(y) =\nf(y) in\n%s",
    k,
    List.map(args, ~f=sprintf("g(%d)")) |> String.concat(~sep=";\n"),
  );

let nested_calls = {
  open QCheck.Gen;
  let gen =
    pair(int_range(1, 9), list_size(int_range(2, 5), int_bound(4)));
  QCheck.make(~print=call_program, gen);
};

let samples_on = (ed, row) => samples_of(ed, probe_on_row(ed, row));
let value = Test_Evaluator_Probes.format_sample_value;
let captured = (v: CallStack.elided_value) =>
  switch (v) {
  | Val(e) => value(e)
  | Opaque => fail("an integer was opaque")
  };

/* In source order the parameter gets each argument, and both the body
   and the call give its sum with the captured k. */
let call_values = (ed, k, args) => {
  let row_values = row =>
    List.map(samples_on(ed, row), ~f=(s: Sample.t) => value(s.value));
  let sums = List.map(args, ~f=x => Int.to_string(x + k));
  let inputs = List.map(args, ~f=Int.to_string);
  check(list(string), "parameter", inputs, row_values(1));
  check(list(string), "body", sums, row_values(2));
  check(list(string), "call", sums, row_values(4));
  check(
    list(option(string)),
    "arguments",
    List.map(inputs, ~f=s => Some(s)),
    List.map(samples_on(ed, 4), ~f=(s: Sample.t) =>
      Option.map(s.args, ~f=captured)
    ),
  );
};

/* The menu on x + k has exactly its two bindings for this invocation. */
let body_bindings = (ed, k, args) => {
  let bindings = (s: Sample.t) =>
    List.map(s.env, ~f=(e: Sample.Env.entry) =>
      (e.binding.name, captured(e.value))
    )
    |> List.sort(~compare=Poly.compare);
  check(
    list(list(pair(string, string))),
    "body bindings",
    List.map(args, ~f=x =>
      [("k", Int.to_string(k)), ("x", Int.to_string(x))]
    ),
    List.map(samples_on(ed, 2), ~f=bindings),
  );
};

let step_into = (ed, call: Sample.t) => {
  open Haz3lcore;
  let frame =
    switch (call.frame) {
    | Some(frame) => frame
    | None => fail("Step Into: the call has no frame")
    };
  let scheduled = FocusEffect.scheduled^;
  Exn.protect(
    ~f=
      () =>
        ProbePerform.go(
          ~statics={
            ...CachedStatics.empty,
            info_map: ed.info_map,
          },
          ~syntax=ed.syntax,
          StepInto(call.call_stack, frame),
          ed.z,
        ),
    ~finally=() => FocusEffect.scheduled := scheduled,
  );
};

/* The ith f(y) is inside the ith written g call, even for equal arguments. */
let step_into_body = (ed, k, args) =>
  List.iteri(
    args,
    ~f=(i, x) => {
      let call = List.nth_exn(samples_on(ed, 4), i);
      let z = step_into(ed, call);
      let focus = z.refractors.sample_focus;
      let path = [probe_on_row(ed, 4), probe_on_row(ed, 5 + i)];
      let on_path = stack =>
        List.equal(Id.equal, path, CallStack.ids_of_stack(stack));
      check(
        bool,
        "Step Into pins the chosen invocation",
        true,
        Option.exists(focus.pinned_stack, ~f=on_path),
      );
      check(
        bool,
        "Step Into enters it",
        true,
        on_path(Sample.Focus.effective_stack(focus)),
      );
      shows(ed, z, 1, Int.to_string(x));
      shows(ed, z, 2, Int.to_string(x + k));
    },
  );

let repeated =
  QuickAndSlow.aim(~minimum=15, "programs with repeated arguments");

let nested_call_law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=100,
    ~aims=[repeated],
    "each call shows its argument, result and bindings through Step Into",
    nested_calls,
    ((k, args) as input) => {
      if (List.contains_dup(args, ~compare=Int.compare)) {
        QuickAndSlow.reach(repeated);
      };
      let ed = load(~probe_all=true, call_program(input));
      call_values(ed, k, args);
      body_bindings(ed, k, args);
      step_into_body(ed, k, args);
      true;
    },
  );

/* Pin f(2), then remove that probe while keeping x. */
let removed_pin =
  test_case(
    "Removing a pinned call keeps its body selected (#2985)",
    `Quick,
    () => {
      open Haz3lcore;
      let ed = load("let f(x) =\nx in\nf(1);\nf(2)");
      let body = probe_on_row(ed, 1);
      let site = probe_on_row(ed, 3);
      let z =
        Zipper.update_refractors(ed.z, _ => Refractors.init)
        |> Zipper.add_manual(body, Probe)
        |> Zipper.add_manual(site, Probe);
      let z = click(ed, z, 3, 0);
      let pin = Action.TogglePin(z.refractors.sample_focus.call_stack);
      let pinned = SampleFocusPerform.go(z, pin);
      shows(ed, pinned, 1, "2");
      let remove = z => {
        let z =
          ProbePerform.toggle_manual(
            ~syntax=ed.syntax,
            site,
            ~info_map=ed.info_map,
            z,
          );
        check(
          bool,
          "only the body remains probed",
          true,
          List.equal(
            Id.equal,
            [body],
            List.map(z.refractors.manuals, ~f=fst),
          ),
        );
        z;
      };
      let ed = {
        ...ed,
        dynamics: Id.Map.singleton(body, samples_of(ed, body)),
      };
      shows(ed, remove(SampleFocusPerform.go(pinned, pin)), 1, "2");
      let removed = remove(pinned);
      check(
        bool,
        "pin dropped",
        true,
        Option.is_none(removed.refractors.sample_focus.pinned_stack),
      );
      shows(ed, removed, 1, "2");
      check(
        bool,
        "removed pin has no span",
        true,
        Option.is_none(removed.refractors.sample_focus.pinned_span),
      );
    },
  );

let body_info = (ed, sample_focus, id) => {
  let entry = Id.Map.find_exn(ed.z.refractors.multis.ephemerals, id);
  switch (
    Web.RefractorView.mk_data(
      ~refractors=Id.Map.singleton(id, entry),
      ~syntax=ed.syntax,
      ~indicated=None,
      ~statics=ed.info_map,
      ~dynamics=ed.dynamics,
      ~sample_focus,
      ~editor_active=true,
      (),
    )
  ) {
  | [data] => data.info
  | []
  | [_, _, ..._] => fail("expected a visible probe on the body")
  };
};

/* A pin permits browsing other samples of the pinned call itself.
   The body must keep showing the pinned invocation in both drawers. */
let pinned_table =
  test_case(
    "A pinned body shows the same call as text and as a table",
    `Quick,
    () => {
      open Haz3lcore;
      module D = Test_ProbeDrawer;
      let ed =
        load("let f(x) =\n[(x=x)] in\nlet g(y) =\nf(y) in\ng(1); g(2)");
      let z = click(ed, ed.z, 3, 1);
      let z =
        ProbePerform.go(
          ~statics={
            ...CachedStatics.empty,
            info_map: ed.info_map,
          },
          ~syntax=ed.syntax,
          Pin(z.refractors.sample_focus.call_stack, probe_on_row(ed, 3)),
          z,
        );
      let z = click(ed, z, 3, 0);
      clicked_sample(
        List.hd_exn(samples_on(ed, 3)),
        z.refractors.sample_focus,
      );
      let id = probe_on_row(ed, 1);
      let info = body_info(ed, z.refractors.sample_focus, id);
      let compare_drawers = () => {
        let plain =
          D.drawer(info, D.update(info, ToggleDrawerMode, D.plain));
        check(
          string,
          "pinned body as text",
          "[(x = 2)]",
          D.H.inner_text(plain),
        );
        let rich = D.drawer(info, D.model_of("table"));
        let cells =
          D.H.select(rich, ~selector="td .value")
          |> List.map(~f=D.H.inner_text);
        check(list(string), "pinned cell", ["2"], cells);
      };
      Exn.protect(
        ~f=() => D.in_window(Single, compare_drawers),
        ~finally=() => Hashtbl.remove(ProbeProj.Settings.offset, id),
      );
    },
  );

let tests = (
  "Evaluator.ProbeFocus",
  [
    test_case("deleting a bare module call", `Quick, module_call),
    test_case(
      "editing again before evaluation",
      `Quick,
      pending_edits(~call="f(2)"),
    ),
    test_case(
      "deleting a call with an implied closing parenthesis",
      `Quick,
      pending_edits(~call="f(2"),
    ),
    test_case(
      "a call becomes parentheses",
      `Quick,
      parentheses_are_not_calls,
    ),
    test_case(
      "only the pin disappears",
      `Quick,
      removing_only_the_pin(~partial=false),
    ),
    test_case(
      "a partial result retires both pin fields",
      `Quick,
      removing_only_the_pin(~partial=true),
    ),
    test_case("external frames survive", `Quick, external_frames_survive),
    test_case("replacement forgets calls", `Quick, replacement_forgets_calls),
    test_case(
      "a surviving pin outlives the browsed call",
      `Quick,
      () => {
        let ed = snd(loaded(calls));
        let z = click(ed, ed.z, 2, 0);
        let first = z.refractors.sample_focus.call_stack;
        let z = Haz3lcore.SampleFocusPerform.go(z, TogglePin(first));
        let z = click(ed, z, 2, 1);
        let second = z.refractors.sample_focus.call_stack;
        check(
          bool,
          "different calls",
          false,
          CallStack.equal(first, second),
        );
        let unchanged = edit_focus(z, [Move(End), Insert(" ")]);
        check(
          bool,
          "still focused",
          true,
          CallStack.equal(second, unchanged.call_stack),
        );
        let focus = edit_focus(z, cut_second(0, 6));
        let span = z.refractors.sample_focus.pinned_span;
        check(
          bool,
          "surviving span",
          true,
          Option.is_some(span)
          && Option.equal(Sample.equal_span_ref, span, focus.pinned_span),
        );
        check(
          bool,
          "other call pinned",
          true,
          Option.equal(CallStack.equal, Some(first), focus.pinned_stack),
        );
        check(bool, "cut call gone", true, List.is_empty(focus.call_stack));
      },
    ),
    test_case(
      "Pin enclosing call pins the whole call, probed or not", `Quick, () => {
      /* With the calls probed, the pin's span is clamp(150)'s own sample;
         without, it filters by stack. */
      List.iter(
        ~f=
          unprobed_rows => {
            let ed = load(~unprobed_rows, clamp);
            /* P on the x > 100 sample of clamp(150) */
            let z = click(ed, ed.z, 1, 0);
            let pin =
              switch (
                Haz3lcore.ProbeProj.enclosing_call_pin(
                  List.hd_exn(samples_of(ed, probe_on_row(ed, 1))),
                )
              ) {
              | Some(pin) => pin
              | None => fail("no enclosing call")
              };
            let z = Haz3lcore.SampleFocusPerform.go(z, pin);
            shows(ed, z, 1, "true");
            shows(ed, z, 2, "100");
            /* lines only the other calls reach are hidden by the pin */
            shows(ed, z, 3, "⍟");
            shows(ed, z, 5, "⍟");
          },
        [[], [7, 8, 9]],
      )
    }),
    test_case("Only value probes choose the call: two programs", `Quick, () =>
      List.iter(
        [
          {
            code: calls,
            kinds: [(2, Statics), (4, Probe)],
            auto: false,
            steps: [
              /* nothing selected, then a call, then a pinned one */
              Click(2, 0),
              Click(2, 0),
              Click(4, 0),
              Click(2, 0),
              Pin,
              Click(2, 0),
              /* type probes only */
              Switch(4),
              Type_space,
              Click(4, 0),
            ],
          },
          {
            /* One call reaches row 2, another row 4: when the probe on row 2
               turns into a type probe, the selected call is that of row 4. */

            code: clamp,
            kinds: [(2, Probe), (4, Probe)],
            auto: false,
            steps: [Click(2, 0), Switch(2), Click(2, 0)],
          },
        ],
        ~f=probed =>
        only_value_probes_select(snd(loaded(probed.code)), probed)
      )
    ),
  ]
  @ stack_survival
  @ [removed_pin, pinned_table]
  @ only_value_probes_select_law
  @ nested_call_law,
);
