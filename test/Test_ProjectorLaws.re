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
    /* Any other piece count or piece kind fails this assertion. */
    | _ => fail("places the requested projector", source)
    }
  | Error(_) => fail("accepts its operand", source)
  };
};

/* A wrapper contains exactly the selected pieces, including their IDs. */
let keeps_the_operand = (original, p: Base.projector) =>
  Poly.equal(Zipper.zip(original), Piece.unparenthesize(p.syntax));

/* Taking the view off restores the original pieces and their order. */
let gives_the_program_back = (original, z) => {
  let restored =
    Test_Editing.perform(z, [Select(All), Project(RemoveIndicated)]);
  Poly.equal(Zipper.zip(original), Zipper.zip(restored));
};

/* The same printed operand with a fresh tile ID is a replacement. */
let replaced_operand = () => {
  let (original, z, p) = project(Fold, "1");
  let replacement = Zipper.zip(AtOnce.zipper("1"));
  let syntax =
    switch (p.syntax) {
    | Tile(wrapper) =>
      Base.Tile({
        ...wrapper,
        children: [replacement],
      })
    | Projector(_)
    | Grout(_)
    | Secondary(_) => Alcotest.fail("expected storage parentheses")
    };
  let changed = {
    ...p,
    syntax,
  };
  let edited = ProjectorPerform.update(_ => changed, p.id, z);
  Alcotest.(check(bool))(
    "wrapped operand",
    false,
    keeps_the_operand(original, changed),
  );
  Alcotest.(check(bool))(
    "after removal",
    false,
    gives_the_program_back(original, edited),
  );
  Alcotest.(check(bool))(
    "untouched neighbor",
    false,
    Test_SelectionEdits.projector_is_kept(p, edited),
  );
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

let model_at = (z, kind) => {
  let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  ProjectorPerform.model_at(
    ~projector_list=parsed.projector_list,
    ~projectors=parsed.projectors,
    z,
    kind,
    0,
  );
};

/* A callback for another kind cannot change syntax or model, or read
   the current model for undo. */
let rejects_foreign_edits = (z, kind, model, source) => {
  let apply = Test_Editing.perform_from(z);
  let refused = a =>
    switch (apply(Project(a))) {
    | Error(err) => Action.Failure.equal(err, Cant_project)
    | Ok(_) => false
    };
  refused(SetSyntax(0, kind, Zipper.zip(AtOnce.zipper(source))))
  && refused(SetModel(0, kind, model))
  && Option.is_none(model_at(z, kind));
};

/* A CSV callback can read and replace its own model and write its rows. */
let matching_csv_edits = () => {
  let (_, z, p) = project(Csv, "[]");
  let (module P) = ProjectorInit.to_module(Csv);
  let loaded =
    P.update(
      p.model,
      view_info(z, p),
      "(SetFile (filename a.csv)(content x))",
    );
  let rows = AtOnce.zipper("[(x=1,y=2)]");
  let edited =
    Test_Editing.perform(
      z,
      [
        Project(SetModel(0, Csv, loaded)),
        Project(SetSyntax(0, Csv, Zipper.zip(rows))),
      ],
    );
  Alcotest.(check(option(string)))(
    "initial model",
    Some("NoFile"),
    model_at(z, Csv),
  );
  Alcotest.(check(bool))(
    "file loaded",
    true,
    !String.equal(p.model, loaded),
  );
  Alcotest.(check(option(string)))(
    "new model",
    Some(loaded),
    model_at(edited, Csv),
  );
  switch (Zipper.zip(edited)) {
  | [Projector(after)] =>
    Alcotest.(check(bool))(
      "rows retained",
      true,
      keeps_the_operand(rows, after),
    )
  /* Any other piece count or piece kind fails this assertion. */
  | _ => Alcotest.fail("lost the CSV projector")
  };
};

/* A stale probe callback cannot turn a type display into a value probe. */
let stale_probe = () => {
  let z = Test_ProjectorEdits.parse("^^statics(1)");
  Alcotest.(check(bool))(
    "type display present",
    true,
    Option.is_some(model_at(z, Statics)),
  );
  Alcotest.(check(bool))(
    "rejects stale probe",
    true,
    rejects_foreign_edits(z, Probe, Refractors.mk_entry(Probe).model, "2"),
  );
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
  let (foreign_kind, foreign_model, foreign_source) =
    ProjectorKind.equal(kind, Csv)
      ? (ProjectorKind.Checkbox, "()", "true") : (Csv, "NoFile", "[]");
  if (!rejects_foreign_edits(z, foreign_kind, foreign_model, foreign_source)) {
    fail("rejects_foreign_edits", source);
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

module H = Virtual_dom_test_helpers.Node_helpers;
module Js = Js_of_ocaml.Js;

let with_area = (z, p: Base.projector, ~send, text, range, f) => {
  let parent = action => {
    switch (action) {
    | ProjectorBase.SetSyntax(seg) => send(seg)
    | SampleFocus(_)
    | Probe(_)
    | Remove
    | Escape(_)
    | EscapeToLineEnd(_)
    | JoinTextLines(_)
    | FocusById(_) => Alcotest.fail("expected a text edit")
    };
    Ui_effect.Ignore;
  };
  let view = draw(~parent, p, view_info(z, p));
  let node =
    H.select_first_exn(
      H.unsafe_convert_exn(view.inline),
      ~selector="textarea",
    );
  let (start, finish, direction) = range;
  let area =
    Js.Unsafe.obj([|
      ("id", Js.Unsafe.inject(Js.string(Id.cls(p.id)))),
      ("tagName", Js.Unsafe.inject(Js.string("TEXTAREA"))),
      ("value", Js.Unsafe.inject(Js.string(text))),
      ("selectionStart", Js.Unsafe.inject(start)),
      ("selectionEnd", Js.Unsafe.inject(finish)),
      ("selectionDirection", Js.Unsafe.inject(Js.string(direction))),
    |]);
  FakePage.with_props(
    FakePage.document(), [("activeElement", Js.Unsafe.inject(area))], () =>
    f(node, area)
  );
};

let selection = area => (
  Js.Unsafe.get(area, "selectionStart"): int,
  Js.Unsafe.get(area, "selectionEnd"): int,
  Js.to_string(Js.Unsafe.get(area, "selectionDirection")),
);

let value = area => Js.to_string(Js.Unsafe.get(area, "value"));

/* Replace the current native selection between the registered handlers.
   Each event starts with the ASCII text left by the preceding one. */
let input = (node, area, inserted) => {
  H.trigger(node, ~event_name="onbeforeinput");
  let (start, finish, _) = selection(area);
  let before = value(area);
  let text =
    String.prefix(before, start)
    ++ inserted
    ++ String.drop_prefix(before, finish);
  let caret = start + Util.HazelString.utf16_length(inserted);
  Js.Unsafe.set(area, "value", Js.string(text));
  Js.Unsafe.set(area, "selectionStart", caret);
  Js.Unsafe.set(area, "selectionEnd", caret);
  Js.Unsafe.set(area, "selectionDirection", Js.string("none"));
  H.User_actions.input_text(node, ~text);
};

let edit_area = (z, seg) => {
  let edited =
    Test_Editing.perform(z, [Project(SetSyntax(0, TextArea, seg))]);
  switch (Zipper.zip(edited)) {
  | [Projector(p)] when draws_the_operand(p, view_info(edited, p)) => ()
  /* Any other piece count or piece kind fails this assertion. */
  | _ => Alcotest.fail("lost the text area")
  };
  PersistentZipper.to_string(edited);
};

let native_edit = (prefix, text, expected) => {
  let before = prefix ++ "ab";
  let range = (String.length(prefix), String.length(before), "backward");
  let (_, z, p) = project(TextArea, Token.string_quote(before));
  let sent = ref([]);
  let send = seg => sent := [seg, ...sent^];
  let (shown, after) =
    with_area(
      z,
      p,
      ~send,
      before,
      range,
      (node, area) => {
        input(node, area, text);
        (value(area), selection(area));
      },
    );
  let focus = FocusEffect.capture();
  let results = List.map(sent^, ~f=edit_area(z));
  Alcotest.(check(list(string)))("text edits sent", expected, results);
  let refused = List.is_empty(expected);
  Alcotest.(check(string))(
    "native value",
    refused ? before : prefix ++ text,
    shown,
  );
  if (refused) {
    Alcotest.(check(triple(int, int, string)))(
      "restored selection",
      range,
      after,
    );
  };
  let (start, finish, direction) = range;
  let expected_focus =
    refused
      ? None
      : Some(
          FocusEffect.TextAreaFocus(Id.cls(p.id), start, finish, direction),
        );
  Alcotest.(
    check(
      option(
        testable(Fmt.of_to_string(FocusEffect.show_snapshot), Poly.equal),
      ),
    )
  )(
    "selection saved for undo",
    expected_focus,
    focus,
  );
};

let empty_textarea = () => {
  open Test_Undo;
  let initial = apply(mk_model(), edit(Select(All)));
  let m = apply(initial, edit(Paste({|""|})));
  let m = apply(m, edit(Select(All)));
  apply(m, edit(Project(SetIndicated(Specific(TextArea)))))
  |> Web.History.Update.calculate(
       ~schedule_action=_ => (),
       ~is_edited=true,
       ~dynamics=false,
     );
};

/* A refused paste between keystrokes on one render leaves both accepted
   edits in the program and adds no step to undo. */
let before_redraw = rejected => {
  open Test_Undo;
  let page = ref(empty_textarea());
  let z = zipper(page^);
  let p =
    switch (Zipper.zip(z)) {
    | [Projector(p)] when ProjectorKind.equal(p.kind, TextArea) => p
    /* Any other piece count or piece kind fails this assertion. */
    | _ => Alcotest.fail("expected an empty text area")
    };
  let send = seg =>
    page := apply(page^, edit(Project(SetSyntax(0, TextArea, seg))));
  let steps = undo_len(page^);
  with_area(
    z,
    p,
    ~send,
    "",
    (0, 0, "none"),
    (node, area) => {
      List.iter(["a", rejected, "b"], ~f=input(node, area));
      Alcotest.(check(string))(
        "native value before redraw",
        "ab",
        value(area),
      );
    },
  );
  Alcotest.(check(string))(
    "both edits survive",
    {|^^text("ab")|},
    text_of(page^),
  );
  Alcotest.(check(int))("only two edits", steps + 2, undo_len(page^));
  let undone = apply(page^, undo);
  FocusEffect.scheduled := None;
  Alcotest.(check(string))("undo b", {|^^text("a")|}, text_of(undone));
};

/* Simulate an edit that invalidates only the slider under an open fold. */
let revalidate = () => {
  let original = Test_ProjectorEdits.parse("^^probe(^^fold(^^slider(1)))");
  let only = (seg: Base.segment) =>
    switch (seg) {
    | [Projector(p)] => p
    /* Any other piece count or piece kind fails this assertion. */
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
  let prefix = "x" ++ Int.to_string(n mod 100);
  native_edit(prefix, "中\\n" ++ suffix, []);
  native_edit("", suffix ++ "\"", []);
  native_edit(
    prefix,
    "中\n" ++ suffix,
    ["^^text(\"" ++ prefix ++ "中\\n" ++ suffix ++ "\")"],
  );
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
    Alcotest.test_case(
      "a fresh copy of 1 changes the operand of ^^fold(1)",
      `Quick,
      replaced_operand,
    ),
    Alcotest.test_case(
      "CSV accepts its own writes and lookups",
      `Quick,
      matching_csv_edits,
    ),
    Alcotest.test_case(
      "a delayed probe cannot edit a type display",
      `Quick,
      stale_probe,
    ),
    Alcotest.test_case(
      "refusing a quote between keystrokes before redraw", `Quick, () =>
      before_redraw("\"")
    ),
    Alcotest.test_case(
      "refusing literal backslash-n between keystrokes before redraw",
      `Quick,
      () =>
      before_redraw("\\n")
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
