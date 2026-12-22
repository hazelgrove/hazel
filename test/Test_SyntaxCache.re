open Alcotest;
open Haz3lcore;

/* Editor.Update rebuilds CachedSyntax only when its inputs may have
   changed: a caret move with no completion buffer reuses it outright. */

let settings = Language.CoreSettings.on;

let statics_of = (z: Zipper.t): CachedStatics.t =>
  CachedStatics.init(
    ~settings,
    ~is_dynamic_term=false,
    ~stitch=Fn.id,
    ~root=Exp,
    z,
  );

/* An editor as the app drives it: update then calculate per action,
   statics recomputed only on edits. */
type state = {
  ed: Editor.t,
  statics: CachedStatics.t,
};

let calculate = (~is_edited, statics, ed: Editor.t): Editor.t =>
  Editor.Update.calculate(
    ~settings,
    ~autoprobe_mode=Off,
    ~is_edited,
    statics,
    Language.Dynamics.Map.empty,
    ed,
  );

let init = (~is_edited=false, code: string): state => {
  let z = Test_Editing.perform(Zipper.init(), Test_Editing.mk(code));
  let statics = statics_of(z);
  {
    ed: calculate(~is_edited, statics, Editor.Model.mk(z, ~root=Exp)),
    statics,
  };
};

let act = (a: Action.t, { ed, statics }: state): state => {
  let ed =
    switch (
      Editor.Update.update(
        ~settings,
        a,
        statics,
        Language.Dynamics.Map.empty,
        ed,
      )
    ) {
    | Ok(ed) => ed
    | Error(e) => fail("action failed: " ++ Action.Failure.show(e))
    };
  let is_edited = Action.is_edit(a);
  let statics = is_edited ? statics_of(ed.state.zipper) : statics;
  {
    ed: calculate(~is_edited, statics, ed),
    statics,
  };
};

let print = (seg: Segment.t): string => Printer.of_segment(~holes="?", seg);

let caret_moves = () => {
  let s0 = init("let x = 1 in\nx + 2¦");
  let s1 = act(Move(Local(Left, ByChar)), s0);
  let s2 = act(Move(Vertical(Up, ByChar)), s1);
  check(
    bool,
    "caret moved",
    false,
    String.equal(
      Test_Editing.printer(s2.ed.state.zipper),
      Test_Editing.printer(s0.ed.state.zipper),
    ),
  );
  check(
    bool,
    "horizontal move keeps syntax",
    true,
    phys_equal(s1.ed.syntax, s0.ed.syntax),
  );
  check(
    bool,
    "vertical move keeps syntax",
    true,
    phys_equal(s2.ed.syntax, s0.ed.syntax),
  );
};

let selection = () => {
  let s0 = init("let x = 1 in\nx + 2¦");
  let s1 = act(Select(Resize(Local(Left, ByChar))), s0);
  check(
    bool,
    "measured kept",
    true,
    phys_equal(s1.ed.syntax.measured, s0.ed.syntax.measured),
  );
  check(
    bool,
    "selection ids",
    true,
    !List.is_empty(s1.ed.syntax.selection_ids)
    && List.equal(
         Id.equal,
         s1.ed.syntax.selection_ids,
         Selection.selection_ids(s1.ed.state.zipper.selection),
       ),
  );
};

let buffer_clear = () => {
  /* the post-edit calculate sets the TyDi buffer `ngth` */
  let s0 =
    init(
      ~is_edited=true,
      "let m : (x=Int, length=Int) = (x=1, length=5) in m.le¦",
    );
  check(
    bool,
    "buffer set",
    true,
    Selection.is_buffer(s0.ed.state.zipper.selection),
  );
  let s1 = act(Move(Local(Left, ByChar)), s0);
  check(
    bool,
    "buffer cleared",
    false,
    Selection.is_buffer(s1.ed.state.zipper.selection),
  );
  check(
    string,
    "segment rebuilt without the buffer",
    print(Zipper.unselect_and_zip(s1.ed.state.zipper)),
    print(s1.ed.syntax.segment),
  );
};

/* A syntax projector's model lives in the segment, but SetModel isn't an
   edit. */
let projector_model = () => {
  let s0 =
    act(Project(SetIndicated(Specific(Fold))), init("let x = 1¦ in x"));
  let id =
    switch (s0.ed.syntax.projector_list) {
    | [id] => id
    | _ => fail("expected one projector")
    };
  let model =
    FoldProj.sexp_of_t({
      ...FoldProj.default,
      text: "abc",
    })
    |> Sexplib.Sexp.to_string;
  let s1 = act(Project(SetModel(0, Fold, model)), s0);
  check(
    string,
    "cached model",
    model,
    Id.Map.find_exn(s1.ed.syntax.projectors, id).model,
  );
  check(
    int,
    "shape width",
    3,
    ProjectorCore.Shape.Map.lookup(id, s1.ed.syntax.shape_map).horizontal,
  );
};

/* Inputs outside the segment, which calculate checks itself: each one
   alone refreshes (a new record), equal inputs keep the old one */
let shape_inputs = () => {
  let z = Test_Editing.perform(Zipper.init(), Test_Editing.mk("1 + 2¦"));
  let dyn_map = Language.Dynamics.Map.empty;
  let syntax = CachedSyntax.mk(~info_map=Id.Map.empty, ~dyn_map, z);
  let calc = (~info_map=Id.Map.empty, ~dyn_map=dyn_map, ~elaborated=None, z) =>
    CachedSyntax.calculate(z, info_map, dyn_map, ~elaborated, syntax);
  let kept = (name, s: CachedSyntax.t) =>
    check(bool, name, true, phys_equal(s, syntax));
  let refreshed = (name, s: CachedSyntax.t) =>
    check(bool, name, true, !phys_equal(s, syntax));
  let with_focus = f =>
    Zipper.update_refractors(z, r =>
      {
        ...r,
        sample_focus: f(r.sample_focus),
      }
    );
  let statics = statics_of(z);
  kept("unchanged", calc(z));
  /* ProbeFocus rebuilds the focus record on every Editor.calculate */
  kept(
    "equal focus",
    calc(
      with_focus(f =>
        {
          ...f,
          seq: f.seq,
        }
      ),
    ),
  );
  refreshed("statics", calc(~info_map=statics.info_map, z));
  refreshed("dynamics", calc(~dyn_map=Id.Map.singleton(Id.mk(), []), z));
  refreshed("elaboration", calc(~elaborated=Some(statics.elaborated), z));
  refreshed(
    "manual refractors",
    calc(Zipper.add_manual(Id.mk(), Probe, z)),
  );
  refreshed(
    "ephemeral refractors",
    calc(
      Zipper.update_ephemerals(
        m => Id.Map.set(m, ~key=Id.mk(), ~data=Refractors.mk_entry(Probe)),
        z,
      ),
    ),
  );
  refreshed(
    "sample focus",
    calc(
      with_focus(f =>
        {
          ...f,
          seq: f.seq + 1,
        }
      ),
    ),
  );
  let version = ProbeProj.Settings.version^;
  ProbeProj.Settings.version := version + 1;
  refreshed("probe settings", calc(z));
  ProbeProj.Settings.version := version;
  let z_sel =
    Test_Editing.perform(z, [Select(Resize(Local(Left, ByChar)))]);
  let s = calc(z_sel);
  check(
    bool,
    "refresh keeps the selection current",
    true,
    !List.is_empty(s.selection_ids)
    && List.equal(
         Id.equal,
         s.selection_ids,
         Selection.selection_ids(z_sel.selection),
       ),
  );
};

/* A parsed (LLM) buffer survives a local resize; any other action clears
   it and rebuilds the segment. */
let parsed_buffer = () => {
  let s0 = act(Buffer(Set(LLM("1 + 2"))), init("let x = 1 in x ¦"));
  check(
    bool,
    "parsed buffer set",
    true,
    Selection.non_empty_parsed_buffer(s0.ed.state.zipper.selection),
  );
  let s1 = act(Select(Resize(Local(Right, ByChar))), s0);
  check(
    bool,
    "buffer kept by local resize",
    true,
    Selection.is_buffer(s1.ed.state.zipper.selection),
  );
  let s2 = act(Move(Local(Left, ByChar)), s0);
  check(
    bool,
    "buffer cleared by move",
    false,
    Selection.is_buffer(s2.ed.state.zipper.selection),
  );
  check(
    string,
    "segment rebuilt without the buffer",
    print(Zipper.unselect_and_zip(s2.ed.state.zipper)),
    print(s2.ed.syntax.segment),
  );
};

/* A refractor (Probe) model isn't in the segment: SetModel keeps the
   segment, and calculate picks the new model up from the refractors. */
let refractor_model = () => {
  let s0 = init("let x = 1 in x + 2¦");
  let id =
    switch (Id.Map.min_elt(s0.ed.syntax.terms)) {
    | Some((id, _)) => id
    | None => fail("expected a term")
    };
  let z = Zipper.add_manual(id, Probe, s0.ed.state.zipper);
  let ed = {
    ...s0.ed,
    state: {
      ...s0.ed.state,
      zipper: z,
    },
  };
  let s1 = {
    ...s0,
    ed: calculate(~is_edited=false, s0.statics, ed),
  };
  let model =
    ProbeProj.sexp_of_probe_model({
      ...ProbeProj.init_probe_model,
      drawer_mode: true,
    })
    |> Sexplib.Sexp.to_string;
  let s2 = act(Project(SetModel(0, Probe, model)), s1);
  check(
    bool,
    "segment kept",
    true,
    phys_equal(s2.ed.syntax.segment, s1.ed.syntax.segment),
  );
  /* the segment is kept, but the shapes follow the new model */
  let fresh =
    CachedSyntax.mk(
      ~info_map=s2.statics.info_map,
      ~dyn_map=Language.Dynamics.Map.empty,
      ~elaborated=Some(s2.statics.elaborated),
      s2.ed.state.zipper,
    );
  check(
    bool,
    "model changes the rows",
    false,
    Id.Map.equal(
      Int.equal,
      s1.ed.syntax.refractor_rows,
      fresh.refractor_rows,
    ),
  );
  check(
    bool,
    "rows match a fresh build",
    true,
    Id.Map.equal(
      Int.equal,
      s2.ed.syntax.refractor_rows,
      fresh.refractor_rows,
    ),
  );
};

/* SampleFocus goes through Editor.Update and leaves the syntax alone; the
   following calculate refreshes the shapes for the new focus. (Not run
   through Editor.Update.calculate: ProbeFocus resets a focus that
   matches no sample.) */
let sample_focus = () => {
  let s0 = init("let x = 1 in x + 2¦");
  let capture: Language.Sample.Capture.t = {
    probe_id: Id.mk(),
    time: 1.,
    seq: 7,
    call_stack: [],
    step_start: 0,
    step_end: 1,
  };
  let updated =
    switch (
      Editor.Update.update(
        ~settings,
        Project(SampleFocus(Capture(capture, None))),
        s0.statics,
        Language.Dynamics.Map.empty,
        s0.ed,
      )
    ) {
    | Ok(ed) => ed
    | Error(e) => fail("action failed: " ++ Action.Failure.show(e))
    };
  check(
    int,
    "focus set",
    7,
    updated.state.zipper.refractors.sample_focus.seq,
  );
  check(
    bool,
    "syntax kept by update",
    true,
    phys_equal(updated.syntax, s0.ed.syntax),
  );
  let s1 =
    CachedSyntax.calculate(
      updated.state.zipper,
      s0.statics.info_map,
      Language.Dynamics.Map.empty,
      ~elaborated=Some(s0.statics.elaborated),
      updated.syntax,
    );
  check(int, "shapes follow the focus", 7, s1.shape_sample_focus.seq);
  check(
    bool,
    "segment kept",
    true,
    phys_equal(s1.segment, s0.ed.syntax.segment),
  );
};

let measurement_equal =
    (a: Measured.measurement, b: Measured.measurement): bool =>
  Util.Point.equal(a.origin, b.origin) && Util.Point.equal(a.last, b.last);

let shards_equal = (a: Measured.Shards.t, b: Measured.Shards.t): bool =>
  List.equal(
    ((i1, m1), (i2, m2)) =>
      Int.equal(i1, i2) && measurement_equal(m1, m2),
    a,
    b,
  );

let row_shape_equal = (a: Measured.Rows.shape, b: Measured.Rows.shape): bool =>
  Int.equal(a.content_start, b.content_start)
  && Int.equal(a.content_end, b.content_end)
  && Int.equal(a.max_col, b.max_col);

let measured_equal = (a: Measured.t, b: Measured.t): bool =>
  Id.Map.equal(shards_equal, a.tiles, b.tiles)
  && Id.Map.equal(measurement_equal, a.grout, b.grout)
  && Id.Map.equal(measurement_equal, a.secondary, b.secondary)
  && Id.Map.equal(measurement_equal, a.projectors, b.projectors)
  && Measured.Rows.equal(row_shape_equal, a.rows, b.rows)
  && List.equal(List.equal(Piece.equal), a.piece_rows, b.piece_rows);

let check_matches_fresh = (label: string, s: state) => {
  let fresh =
    CachedSyntax.mk(
      ~info_map=s.statics.info_map,
      ~dyn_map=Language.Dynamics.Map.empty,
      ~elaborated=Some(s.statics.elaborated),
      s.ed.state.zipper,
    );
  check(
    bool,
    label ++ ": segment matches mk",
    true,
    Segment.equal(s.ed.syntax.segment, fresh.segment),
  );
  check(
    bool,
    label ++ ": measured matches mk",
    true,
    measured_equal(s.ed.syntax.measured, fresh.measured),
  );
  check(
    bool,
    label ++ ": selection_ids match mk",
    true,
    List.equal(Id.equal, s.ed.syntax.selection_ids, fresh.selection_ids),
  );
  check(
    bool,
    label ++ ": refractor_rows match mk",
    true,
    Id.Map.equal(Int.equal, s.ed.syntax.refractor_rows, fresh.refractor_rows),
  );
};

/* Core invariant: every non-edit action leaves CachedSyntax agreeing with a
   fresh CachedSyntax.mk (segment, measured map, selection_ids, refractor_rows),
   while keeping the cached segment whenever no buffer was cleared and no
   syntax projector model changed. */
let non_edit_invariant = () => {
  let run_steps = (program: string, s0: state, steps) => {
    let _ =
      List.fold_left(
        steps,
        ~init=s0,
        ~f=(s, (name, a: Action.t, keeps_segment)) => {
          let label = program ++ " / " ++ name;
          check(bool, label ++ ": is_edit=false", false, Action.is_edit(a));
          let s' = act(a, s);
          check(
            bool,
            label ++ (keeps_segment ? ": segment kept" : ": segment rebuilt"),
            keeps_segment,
            phys_equal(s'.ed.syntax.segment, s.ed.syntax.segment),
          );
          check_matches_fresh(label, s');
          s';
        },
      );
    ();
  };

  /* 1. Multi-line program with a binding, an empty hole, and a type error */
  let plain = init("let x = 1 +  in\nx + true¦");
  let tile_id =
    switch (Id.Map.min_elt(plain.ed.syntax.measured.tiles)) {
    | Some((id, _)) => id
    | None => fail("expected a tile")
    };
  let term_id =
    switch (Id.Map.min_elt(plain.ed.syntax.terms)) {
    | Some((id, _)) => id
    | None => fail("expected a term")
    };
  run_steps(
    "multiline",
    plain,
    [
      ("Copy", Copy, true),
      ("Move(Local Left ByChar)", Move(Local(Left, ByChar)), true),
      ("Move(Local Left ByToken)", Move(Local(Left, ByToken)), true),
      ("Move(Local Right BySmart)", Move(Local(Right, BySmart)), true),
      ("Move(Vertical Up ByChar)", Move(Vertical(Up, ByChar)), true),
      ("Move(Vertical Down ByToken)", Move(Vertical(Down, ByToken)), true),
      ("Move(Line Left)", Move(Line(Left)), true),
      ("Move(Line Right)", Move(Line(Right)), true),
      ("Move(Start)", Move(Start), true),
      ("Move(End)", Move(End), true),
      (
        "Move(Point)",
        Move(Point(Util.Point.mk(~row=1, ~col=1), None)),
        true,
      ),
      (
        "Move(Goal BindingSiteOfIndicatedVar)",
        Move(Goal(BindingSiteOfIndicatedVar)),
        true,
      ),
      ("Move(Goal Hole Right)", Move(Goal(Hole(Right))), true),
      ("Move(Goal NextProblem Left)", Move(Goal(NextProblem(Left))), true),
      ("Move(Goal TileId)", Move(Goal(TileId(tile_id))), true),
      (
        "Select(Resize Local Right ByChar)",
        Select(Resize(Local(Right, ByChar))),
        true,
      ),
      (
        "Select(Resize Local Right ByToken)",
        Select(Resize(Local(Right, ByToken))),
        true,
      ),
      (
        "Select(Resize Local Left BySmart)",
        Select(Resize(Local(Left, BySmart))),
        true,
      ),
      (
        "Select(Resize Vertical Down ByChar)",
        Select(Resize(Vertical(Down, ByChar))),
        true,
      ),
      ("Select(Resize Line Right)", Select(Resize(Line(Right))), true),
      ("Select(Resize Start)", Select(Resize(Start)), true),
      ("Select(Resize End)", Select(Resize(End)), true),
      (
        "Select(Resize Point)",
        Select(
          Resize(Point(Util.Point.mk(~row=0, ~col=4), Some(ByChar))),
        ),
        true,
      ),
      ("Select(ToggleFocus)", Select(ToggleFocus), true),
      ("Select(SetFocus Right)", Select(SetFocus(Right)), true),
      ("Unselect(Some Left)", Unselect(Some(Left)), true),
      ("Select(All)", Select(All), true),
      ("Unselect(Some Right)", Unselect(Some(Right)), true),
      (
        "Select(PointToPoint)",
        Select(
          PointToPoint((
            Util.Point.mk(~row=0, ~col=4),
            Util.Point.mk(~row=1, ~col=1),
          )),
        ),
        true,
      ),
      ("Unselect(None)", Unselect(None), true),
      ("Select(Tile Current)", Select(Tile(Current)), true),
      ("Select(Term Current)", Select(Term(Current)), true),
      ("Unselect before Smart", Unselect(None), true),
      ("Select(Smart 2)", Select(Smart(2)), true),
      ("Select(Smart 3)", Select(Smart(3)), true),
      ("Select(Tile Id)", Select(Tile(Id(tile_id, Left))), true),
      ("Select(Term Id)", Select(Term(Id(term_id, Right))), true),
      ("Unselect(None)", Unselect(None), true),
    ],
  );

  /* 2. Program with both a syntax projector (Fold) and a refractor (Probe) */
  let with_fold =
    act(
      Project(SetIndicated(Specific(Fold))),
      init("let x = 1¦ in\nx + 2"),
    );
  let probe_target =
    switch (Id.Map.min_elt(with_fold.ed.syntax.terms)) {
    | Some((id, _)) => id
    | None => fail("expected a term")
    };
  let z_probe =
    Zipper.add_manual(probe_target, Probe, with_fold.ed.state.zipper);
  let projected = {
    ...with_fold,
    ed:
      calculate(
        ~is_edited=false,
        with_fold.statics,
        {
          ...with_fold.ed,
          state: {
            ...with_fold.ed.state,
            zipper: z_probe,
          },
        },
      ),
  };
  let capture: Language.Sample.Capture.t = {
    probe_id: probe_target,
    time: 1.,
    seq: 3,
    call_stack: [],
    step_start: 0,
    step_end: 1,
  };
  let probe_model =
    ProbeProj.sexp_of_probe_model({
      ...ProbeProj.init_probe_model,
      drawer_mode: true,
    })
    |> Sexplib.Sexp.to_string;
  let fold_model =
    FoldProj.sexp_of_t({
      ...FoldProj.default,
      text: "folded",
    })
    |> Sexplib.Sexp.to_string;
  run_steps(
    "projected",
    projected,
    [
      ("Project(Focus None)", Project(Focus(0, Fold, None)), true),
      (
        "Project(Focus Some Left)",
        Project(Focus(0, Fold, Some(Left))),
        true,
      ),
      ("Project(Escape Left)", Project(Escape(0, Left)), true),
      ("Project(Escape Right)", Project(Escape(0, Right)), true),
      (
        "Project(EscapeToLineEnd Fold)",
        Project(EscapeToLineEnd(0, Fold)),
        true,
      ),
      (
        "Project(EscapeToLineEnd Probe)",
        Project(EscapeToLineEnd(0, Probe)),
        true,
      ),
      (
        "Project(SampleFocus Capture)",
        Project(SampleFocus(Capture(capture, None))),
        true,
      ),
      (
        "Project(SampleFocus TogglePin)",
        Project(SampleFocus(TogglePin([], Some(capture)))),
        true,
      ),
      (
        "Project(SampleFocus SetIndex)",
        Project(SampleFocus(SetIndex(0))),
        true,
      ),
      ("Project(SampleFocus Reset)", Project(SampleFocus(Reset)), true),
      (
        "Project(SetModel Probe)",
        Project(SetModel(0, Probe, probe_model)),
        true,
      ),
      (
        "Project(SetModel Fold)",
        Project(SetModel(0, Fold, fold_model)),
        false,
      ),
      ("Move after SetModel", Move(Local(Left, ByChar)), true),
      ("Select(All)", Select(All), true),
      ("Copy", Copy, true),
      ("Unselect(None)", Unselect(None), true),
    ],
  );

  /* 3. Program with an active TyDi completion buffer */
  let buffered =
    init(
      ~is_edited=true,
      "let m : (x=Int, length=Int) = (x=1, length=5) in m.le¦",
    );
  check(
    bool,
    "tydi buffer set",
    true,
    Selection.is_buffer(buffered.ed.state.zipper.selection),
  );
  run_steps(
    "tydi-buffer",
    buffered,
    [
      ("Move clears buffer", Move(Local(Left, ByChar)), false),
      ("Select after clear", Select(Resize(Local(Left, ByChar))), true),
      ("Copy after clear", Copy, true),
      ("Unselect after clear", Unselect(None), true),
    ],
  );
};

let tests = (
  "SyntaxCache",
  [
    test_case("caret moves keep the syntax", `Quick, caret_moves),
    test_case("selection keeps the measured", `Quick, selection),
    test_case("clearing a buffer rebuilds", `Quick, buffer_clear),
    test_case("syntax projector model rebuilds", `Quick, projector_model),
    test_case("calculate checks non-segment inputs", `Quick, shape_inputs),
    test_case("parsed buffer survives a local resize", `Quick, parsed_buffer),
    test_case("refractor model keeps the segment", `Quick, refractor_model),
    test_case("sample focus updates shapes", `Quick, sample_focus),
    test_case(
      "non-edit actions agree with fresh mk",
      `Quick,
      non_edit_invariant,
    ),
  ],
);
