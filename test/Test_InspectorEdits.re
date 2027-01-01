/* After edits, each problem has a row in either layout. Every caret
   gets a bar and an explanation. A marked term
   has a visible error. When statics has no entry we can still name
   the visible syntax. This uses the read-only cursor, without quiver. */

open Haz3lcore;
open Language;
module H = Virtual_dom_test_helpers.Node_helpers;
module Fuzz = Test_RoundtripFuzz;

let globals = Test_ExplainThis.globals;

/* Missing static information does not turn a piece into whitespace. */
let names_syntax = (piece: option(Piece.t), text) => {
  let says = substring => String.is_substring(text, ~substring);
  switch (piece) {
  | None
  | Some(Secondary(_)) => says("Whitespace or Comment")
  | Some(Grout(g)) =>
    says(Poly.(g.shape == Convex) ? "Empty hole" : "Missing operator")
  | Some(Projector(p)) => says(ProjectorCore.Kind.name(p.kind))
  | Some(Tile(t)) => says(Tile.token(t, Tile.l_shard(t)))
  };
};

/* The error at an inspected term has a visible, nonempty diagnostic. */
let bar_answers = cursor => {
  let bar =
    Web.CursorInspector.view(~globals, cursor) |> H.unsafe_convert_exn;
  let contains = selector =>
    H.select(bar, ~selector)
    |> List.exists(~f=node =>
         !String.is_empty(String.strip(H.inner_text(node)))
       );
  switch (cursor.inspected) {
  | None =>
    contains("#cursor-inspector.no-info")
    && names_syntax(cursor.indicated_piece, H.inner_text(bar))
  | Some(info) when Info.is_error(info) =>
    contains("#cursor-inspector.error > .status.error")
  | Some(_) => contains("#cursor-inspector > .ci-header")
  };
};

/* The rendered explanation gives the syntax class at the caret and has content. */
let explains_subject = (cursor: Web.Cursor.cursor(_)) => {
  let view =
    Web.ExplainThis.view(
      ~globals,
      ~inject=_ => Ui_effect.Ignore,
      ~explainThisModel=Web.ExplainThisModel.init,
      {
        cursor: cursor.info,
        indicated: cursor.indicated_piece,
        projector: Web.Cursor.indicated_projector(cursor),
        deduction: None,
      },
    )
    |> H.unsafe_convert_exn;
  let title =
    H.select_first_exn(view, ~selector=".syntactic-form > .section-title")
    |> H.inner_text;
  let section =
    H.inner_text(H.select_first_exn(view, ~selector=".syntactic-form"));
  let has_body =
    !String.equal(section, title ++ " No docs available")
    && !String.equal(section, title);
  switch (Web.Cursor.indicated_projector(cursor), cursor.info) {
  | (Some({ kind, _ }), _) when !ProjectorKind.is_refractor(kind) =>
    String.equal(title, ProjectorKind.label(kind)) && has_body
  | (_, None) =>
    names_syntax(cursor.indicated_piece, title)
    && (
      switch (cursor.indicated_piece) {
      | None
      | Some(Secondary(_)) => true
      | Some(Grout(_) | Projector(_) | Tile(_)) => has_body
      }
    )
  | (_, Some(info)) =>
    String.equal(title, Info.cls_label(Info.pre_labeled_info(info)))
    && has_body
  };
};

let carets = QuickAndSlow.aim(~minimum=1, "carets");
let unchecked = QuickAndSlow.aim("pieces without static info");
let selections = QuickAndSlow.aim("selections");
let incomplete = QuickAndSlow.aim("unfinished programs");
let backspaces = QuickAndSlow.aim("Backspace actions");
let deletes = QuickAndSlow.aim("Delete actions");
let probes = QuickAndSlow.aim("probe actions");

/* At a visible piece, the cursor uses the static entry for its id, if any. */
let at_piece = (map, cursor: Web.Cursor.cursor(_)) =>
  switch (cursor.indicated_piece) {
  | None => true
  | Some(piece) =>
    Option.equal(
      (l, r) => Id.equal(Info.id_of(l), Info.id_of(r)),
      cursor.info,
      Id.Map.find(map, Piece.id(piece)),
    )
  };

let inspect = (~statics, ~editor: Editor.Model.t, z) => {
  QuickAndSlow.reach(carets);
  let model =
    Web.CodeWithStatics.Model.mk(
      ~statics,
      {
        ...editor,
        state: {
          ...editor.state,
          zipper: z,
        },
      },
    );
  let cursor =
    Web.CodeWithStatics.Model.get_cursor_info(model)
    |> Web.Cursor.map_opt(_ => None);
  let require = (name, holds) =>
    if (!holds) {
      QCheck.Test.fail_reportf("%s at caret %d", name, carets.reached);
    };

  if (Option.is_none(cursor.info) && Option.is_some(cursor.indicated_piece)) {
    QuickAndSlow.reach(unchecked);
  };
  require("at_piece", at_piece(statics.info_map, cursor));
  require("bar_answers", bar_answers(cursor));
  require("explains_subject", explains_subject(cursor));
};

let problems = QuickAndSlow.aim(~minimum=1, "distinct problems");

/* Every distinct problem in the raw list contributes one count and one
   click to the same site in both layouts, even under a fold. */
let problem_rows = (~statics, ~syntax) => {
  open ProblemCollection;
  let ctx = make_problem_context(~statics, ~syntax, ~display_warnings=true);
  let keys =
    collect_all_problems(ctx)
    |> List.map(~f=(p: problem) => (p.id, p.category))
    |> List.dedup_and_sort(~compare=Poly.compare);
  let expected =
    List.map(
      keys,
      ~f=((id, _)) => {
        QuickAndSlow.reach(problems);
        Option.value(ctx.nearest_measured_id(id), ~default=id);
      },
    );
  let collection =
    Test_ProblemCollection.single_source({
      statics,
      syntax,
    });
  let sorted = List.sort(~compare=Id.compare);
  let matches = flat =>
    List.equal(
      Id.equal,
      sorted(expected),
      sorted(Test_ProblemCollection.jumps(collection, flat)),
    );
  List.for_all(
    all_of_problem_category,
    ~f=cat => {
      let count = List.Assoc.find(collection.counts, cat, ~equal=Poly.equal);
      Option.value(count, ~default=0)
      == List.count(keys, ~f=((_, c)) => Poly.equal(c, cat));
    },
  )
  && matches(false)
  && matches(true);
};

let inspect_all = z => {
  let editor = Editor.Model.mk(~root=Exp, z);
  let statics = Test_ProblemCollection.statics_of_editor(editor);
  let syntax = Test_ProblemCollection.with_elaboration(statics, editor);
  if (!problem_rows(~statics, ~syntax)) {
    QCheck.Test.fail_report("problem_rows");
  };
  let inspect =
    inspect(
      ~editor={
        ...editor,
        syntax,
      },
      ~statics,
    );
  if (!List.is_empty(z.selection.content)) {
    QuickAndSlow.reach(selections);
    inspect(z);
  };
  if (!Segment.deep_tile_complete(Zipper.unselect_and_zip(z))) {
    QuickAndSlow.reach(incomplete);
  };
  let rec walk = z => {
    inspect(z);
    Option.iter(Move.by_char(Right, z), ~f=walk);
  };
  walk(Move.to_start(Move.unselect_at_focus(z)));
};

/* Include the edit's selection before walking the whole text. */
let after_edits = case => {
  let (actions, z) =
    Fuzz.edited(
      Fuzz.label_programs,
      ~edit=n => [Fuzz.wide_action_of(n)],
      case,
    );
  List.iter(actions, ~f=action =>
    switch (action) {
    | Action.Destruct(Local(Left, _)) => QuickAndSlow.reach(backspaces)
    | Destruct(Local(Right, _)) => QuickAndSlow.reach(deletes)
    | Probe(_) => QuickAndSlow.reach(probes)
    /* Only delete and probe actions are counted as aims here. */
    | _ => ()
    }
  );
  inspect_all(z);
  true;
};
let edits = {
  let shrink = ((start, left, ns), yield) =>
    QCheck.Shrink.list(ns, ns => yield((start, left, ns)));
  QCheck.set_shrink(shrink, Fuzz.edits_of(Fuzz.label_programs));
};

let tests = (
  "InspectorEdits",
  [
    Alcotest.test_case(
      "closing a label before its equals still inspects x",
      `Quick,
      () => {
        let (_, z) = Fuzz.edit_program("fun(x=)", ~left=3, [Insert(")")]);
        let id =
          Test_HighlightProjector.tile("x", Zipper.unselect_and_zip(z))
          |> Option.value_exn
          |> Haz3lcore.Piece.id;
        let editor = Editor.Model.mk(~root=Exp, z);
        let statics = Test_ProblemCollection.statics_of_editor(editor);
        let at_x = Move.jump_to_side_of_id(Left, z, id) |> Option.value_exn;
        let inspected =
          Indicated.presented_ci(at_x, statics.info_map) |> Option.value_exn;
        Alcotest.(check(bool))(
          "x",
          true,
          Id.equal(Info.id_of(inspected), id),
        );
      },
    ),
    Alcotest.test_case("missing operator inside an open call", `Quick, () =>
      inspect_all(AtOnce.zipper("f(x\ny"))
    ),
    Alcotest.test_case("empty", `Slow, () => inspect_all(Zipper.init())),
    Alcotest.test_case("trailing", `Slow, () =>
      inspect_all(Option.value_exn(Parser.to_zipper(~root=Exp, "1 + ")))
    ),
    Alcotest.test_case("fold", `Slow, () =>
      Fuzz.apply_all_exn(
        "fold a selected hole",
        [
          Insert("{"),
          Insert("?"),
          Select(Resize(Local(Left, ByChar))),
          Project(SetIndicated(Specific(Fold))),
        ],
      )
      |> inspect_all
    ),
  ]
  @ QuickAndSlow.law(
      ~count=40,
      ~parts=4,
      ~aims=[
        carets,
        problems,
        unchecked,
        selections,
        incomplete,
        backspaces,
        deletes,
        probes,
      ],
      "edits keep every problem and give an answer at every caret",
      edits,
      after_edits,
    ),
);
