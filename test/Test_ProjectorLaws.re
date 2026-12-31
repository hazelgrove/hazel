open Haz3lcore;
open Language;

let fail = (law, source) =>
  QCheck.Test.fail_reportf("%s in %s", law, source);

let project = (kind, source) => {
  let original = AtOnce.zipper(source);
  let selected = Test_Editing.perform(original, [Select(All)]);
  switch (
    Test_Editing.perform_one(
      Project(SetIndicated(Specific(kind))),
      selected,
    )
  ) {
  | Ok(z) =>
    switch (Zipper.zip(z)) {
    | [Projector(p)] when ProjectorKind.equal(p.kind, kind) => (
        original,
        z,
        p,
      )
    | _ => fail("places the requested projector", source)
    }
  | Error(_) => fail("accepts its operand", source)
  };
};

/* A wrapper contains exactly the selected pieces, including their IDs. */
let keeps_the_operand = (original, p: Base.projector) =>
  Base.equal_segment(Zipper.zip(original), Piece.unparenthesize(p.syntax));

/* Taking the view off restores the original pieces and their order. */
let gives_the_program_back = (original, z) => {
  let restored =
    Test_Editing.perform(z, [Select(All), Project(RemoveIndicated)]);
  Base.equal_segment(Zipper.zip(original), Zipper.zip(restored));
};

/* Opening a fold changes its visible state and closing it restores the model. */
let fold_opens_and_closes = (p: Base.projector, info) => {
  let (module P) = ProjectorInit.to_module(Fold);
  let expanded = model =>
    FoldProj.t_of_sexp(Sexplib.Sexp.of_string(model)).expanded;
  let opened = P.update(p.model, info, "Toggle");
  !expanded(p.model)
  && expanded(opened)
  && String.equal(P.update(opened, info, "Toggle"), p.model);
};

let view_info = (z, p) => {
  let statics =
    CachedStatics.init(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      ~stitch=Fun.id,
      ~root=Exp,
      z,
    );
  ProjectorInfo.mk_info(
    ~show_implicit_quantifiers=false,
    p,
    ~sample_focus=Sample.Focus.init,
    ~statics=statics.info_map,
    ~dynamics=Dynamics.Map.empty,
    ~elaborated=Some(statics.elaborated),
  );
};

let draw = (~parent, p: Base.projector, info) => {
  let (module P) = ProjectorInit.to_module(p.kind);
  P.view({
    info,
    model: p.model,
    local: _ => Ui_effect.Ignore,
    parent,
    view_typ: ProjectorStubs.view_typ,
    view_seg: ProjectorStubs.view_seg,
    status: {
      ...Test_CheckboxProj.status,
      kind: p.kind,
    },
    core_settings: CoreSettings.on,
  });
};

/* An accepted operand can be sized and drawn, with no error banner. */
let draws_the_operand = (p: Base.projector, info) => {
  let (module P) = ProjectorInit.to_module(p.kind);
  let view = draw(~parent=_ => Ui_effect.Ignore, p, info);
  P.placeholder(p.model, info).horizontal > 0
  && Option.is_none(P.error(p.model, info))
  && !view.error;
};

/* Neither half of a stale CSV callback may write to a different kind. */
let rejects_csv_writes = z => {
  let apply = Test_Editing.perform_from(z);
  let refused = a =>
    switch (apply(Project(a))) {
    | Error(Cant_project) => true
    | _ => false
    };
  refused(SetModel(0, Csv, "NoFile"))
  && refused(SetSyntax(0, Csv, Zipper.zip(AtOnce.zipper("[]"))));
};

let checked = QuickAndSlow.aim("projectors drawn and removed");

let check = ((kind, source)) => {
  let (original, z, p) = project(kind, source);
  let info = view_info(z, p);
  if (!keeps_the_operand(original, p)) {
    fail("keeps_the_operand", source);
  };
  if (!draws_the_operand(p, info)) {
    fail("draws_the_operand", source);
  };
  if (ProjectorKind.equal(kind, Fold) && !fold_opens_and_closes(p, info)) {
    fail("fold_opens_and_closes", source);
  };
  if (!rejects_csv_writes(z)) {
    fail("rejects_csv_writes", source);
  };
  if (!gives_the_program_back(original, z)) {
    fail("gives_the_program_back", source);
  };
  QuickAndSlow.reach(checked);
};

let inputs = ((n, e)) => [
  (ProjectorKind.Fold, "(" ++ QCheck_Util.show_core_exp(e) ++ ")"),
  ...Test_SelectionEdits.projector_inputs(n),
];

/* The browser has already changed the value when it sends input, including
   on paste, when there may have been no keydown. */
let input = (id, node, text) => {
  open Js_of_ocaml;
  let area =
    Js.Unsafe.obj([|
      ("id", Js.Unsafe.inject(Js.string(Id.cls(id)))),
      ("tagName", Js.Unsafe.inject(Js.string("TEXTAREA"))),
      ("value", Js.Unsafe.inject(Js.string("ab"))),
      ("selectionStart", Js.Unsafe.inject(0)),
      ("selectionEnd", Js.Unsafe.inject(2)),
      ("selectionDirection", Js.Unsafe.inject(Js.string("backward"))),
    |]);
  FakePage.with_props(
    FakePage.document(),
    [("activeElement", Js.Unsafe.inject(area))],
    () => {
      FocusEffect.before_textarea_input(id);
      Js.Unsafe.set(area, "value", Js.string(text));
      Js.Unsafe.set(area, "selectionEnd", 0);
      Js.Unsafe.set(area, "selectionDirection", Js.string("none"));
      Virtual_dom_test_helpers.Node_helpers.User_actions.input_text(
        node,
        ~text,
      );
      (
        Js.to_string(Js.Unsafe.get(area, "value")),
        Js.Unsafe.get(area, "selectionEnd"): int,
        Js.to_string(Js.Unsafe.get(area, "selectionDirection")),
      );
    },
  );
};

let edit_area = (z, seg) => {
  let edited =
    Test_Editing.perform(z, [Project(SetSyntax(0, TextArea, seg))]);
  switch (Zipper.zip(edited)) {
  | [Projector(p)] when draws_the_operand(p, view_info(edited, p)) => ()
  | _ => Alcotest.fail("lost the text area")
  };
  PersistentZipper.to_string(edited);
};

let native_edit = (text, expected) => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let (_, z, p) = project(TextArea, {|"ab"|});
  let sent = ref([]);
  let parent = action => {
    switch (action) {
    | ProjectorBase.SetSyntax(seg) => sent := [seg, ...sent^]
    | _ => Alcotest.fail("expected a text edit")
    };
    Ui_effect.Ignore;
  };
  let view = draw(~parent, p, view_info(z, p));
  let node =
    H.select_first_exn(
      H.unsafe_convert_exn(view.inline),
      ~selector="textarea",
    );
  let (shown, finish, direction) = input(p.id, node, text);
  let focus = FocusEffect.input_focus^;
  FocusEffect.input_focus := None;
  let results = List.map(sent^, ~f=edit_area(z));
  Alcotest.(check(list(string)))("text edits sent", expected, results);
  Alcotest.(check(string))(
    "native value",
    List.is_empty(expected) ? "ab" : text,
    shown,
  );
  if (List.is_empty(expected)) {
    Alcotest.(check(pair(int, string)))(
      "restored selection",
      (2, "backward"),
      (finish, direction),
    );
  };
  Alcotest.(check(bool))(
    "undo snapshot only for an edit",
    !List.is_empty(expected),
    Option.is_some(focus),
  );
};

/* Simulate an edit that invalidates only the slider under an open fold. */
let revalidate = () => {
  let original = Test_ProjectorEdits.parse("^^probe(^^fold(^^slider(1)))");
  let only = (seg: Base.segment) =>
    switch (seg) {
    | [Projector(p)] => p
    | _ => Alcotest.fail("expected one projector")
    };
  let outer = only(Zipper.zip(original));
  let slider = only(Piece.unparenthesize(outer.syntax));
  let syntax = Segment.parenthesize(Zipper.zip(AtOnce.zipper("true")));
  let invalid =
    Base.Projector({
      ...slider,
      syntax,
    });
  let (module P) = ProjectorInit.to_module(Fold);
  let model = P.update(outer.model, view_info(original, outer), "Toggle");
  let edited =
    Base.Projector({
      ...outer,
      model,
      syntax: Segment.parenthesize([invalid]),
    });
  let (z, seg, changed) =
    ProjectorPerform.revalidate_projectors_in_segment(original, [edited]);
  let after = only(seg);
  Alcotest.(check(bool))("stripped the invalid slider", true, changed);
  Alcotest.(check(string))(
    "retained the boolean",
    "true",
    Printer.of_segment(Piece.unparenthesize(after.syntax)),
  );
  Alcotest.(check(Test_ProjectorEdits.projector_id))(
    "fold keeps its ID",
    outer.id,
    after.id,
  );
  Alcotest.(check(string))("fold stays open", model, after.model);
  Alcotest.(check(list(Test_ProjectorEdits.projector_id)))(
    "probe still on the fold",
    [after.id],
    ProjectorPerform.refractor_list(z),
  );
};

/* Safe text survives input. A quote or literal backslash-n must leave
   both the program and the pre-input selection unchanged. */
let native_input_preserves_text = n => {
  let suffix = Int.to_string(n);
  native_edit("中\\n" ++ suffix, []);
  native_edit(suffix ++ "\"", []);
  native_edit("中\n" ++ suffix, ["^^text(\"中\\n" ++ suffix ++ "\")"]);
  true;
};

let tests = (
  "Projector laws",
  [
    Alcotest.test_case(
      "revalidation keeps the enclosing fold and probe",
      `Quick,
      revalidate,
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=30,
      "native textarea input round trips or restores the selection",
      QCheck.int_bound(10000),
      native_input_preserves_text,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=40,
      ~aims=[checked],
      "projection draws the operand, rejects stale CSV edits and gives the program back",
      QCheck.pair(
        QCheck.int_bound(100),
        QCheck_Util.arb_exp(~minimal_idents=false, 4),
      ),
      draw => {
        List.iter(inputs(draw), ~f=check);
        true;
      },
    ),
);
