open Alcotest;
open Haz3lcore;
open Language;
module Fuzz = Test_RoundtripFuzz;

/* What the explainer says, and what it asks to color, with the caret on or
   around a projector. A projector draws in the place of its syntax, so with
   the caret on one that covers its code the explainer describes the projector,
   and the terms inside have no place on screen to color. */

let globals = Web.Globals.Model.init(~settings=Web.Settings.Model.init, ());

type editor = {
  z: Zipper.t,
  info_map: Statics.Map.t,
  syntax: CachedSyntax.t,
};

let editor_of = (z: Zipper.t): editor => {
  let statics =
    CachedStatics.init(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      ~stitch=Fun.id,
      ~root=Exp,
      z,
    );
  {
    z,
    info_map: statics.info_map,
    syntax:
      CachedSyntax.mk(
        ~info_map=statics.info_map,
        ~dyn_map=Dynamics.Map.empty,
        ~show_implicit_quantifiers=false,
        z,
      ),
  };
};

let parse = (source: string): Zipper.t =>
  PersistentZipper.parse_text(~source="highlight test", ~root=Exp, source)
  |> Option.value_exn;

let caret_at = (side: Util.Direction.t, z: Zipper.t, p: Piece.t): Zipper.t =>
  Option.value_exn(Move.jump_to_side_of_id(side, z, Piece.id(p)));

let cursor_of =
    ({ info_map, _ }: editor, z: Zipper.t)
    : Web.Cursor.cursor(Web.Editors.Update.t) => {
  ...Web.Cursor.empty,
  info: Indicated.ci_of(z, info_map),
  inspected: Indicated.presented_ci(z, info_map),
  entry_value: Indicated.entry_value(z, info_map),
  indicated_piece:
    Indicated.for_decoration(z)
    |> Option.map(~f=({ piece, _ }: Indicated.piece) => piece),
};

/* As the sidebar asks, with the caret of `z` */
let decide = (e: editor, z: Zipper.t): Web.ExplainThis.decision => {
  let cursor = cursor_of(e, z);
  Web.ExplainThis.decide(
    ~docs=Web.ExplainThisModel.init,
    ~indicated=Web.Cursor.indicated_id(cursor),
    ~projector=Web.Cursor.indicated_projector(cursor),
    cursor.info,
  );
};

let asked = (decision): list(Id.t) =>
  Id.Map.keys(fst(Web.ExplainThis.color_map_of(~globals, decision)));

let is_colored =
    (~term="", ~projector_rows=?, { syntax, _ }: editor, id: Id.t): bool => {
  let nodes =
    Web.Highlight.color(
      ~syntax,
      ~font_metrics=Web.FontMetrics.init,
      ["highlight"],
      id,
    );
  if (String.is_prefix(term, ~prefix="^^")) {
    module H = Virtual_dom_test_helpers.Node_helpers;
    let view = H.unsafe_convert_exn(Virtual_dom.Vdom.Node.span(nodes));
    let selector =
      ".projector-highlight.highlight"
      ++ (
        switch (projector_rows) {
        | None => ""
        | Some(n) => sprintf("[viewBox$=' %d']", n)
        }
      );
    !List.is_empty(H.select(view, ~selector));
  } else {
    !List.is_empty(nodes);
  };
};

/* The pieces of terms that are on screen, and the projectors among them */
let rec shown = (segment: Segment.t): list(Piece.t) =>
  List.concat_map(segment, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) => [p, ...List.concat_map(t.children, ~f=shown)]
    | Projector(_)
    | Grout(_) => [p]
    | Secondary(_) => []
    }
  );
let projectors = (segment: Segment.t): list(Base.projector) =>
  List.filter_map(shown(segment), ~f=(p: Piece.t) =>
    switch (p) {
    | Projector(pr) => Some(pr)
    | Tile(_)
    | Grout(_)
    | Secondary(_) => None
    }
  );
let code_of = (pr: Base.projector): option(Any.t) =>
  MakeTerm.for_projection(Piece.unparenthesize(pr.syntax));

/* === Fixed programs: the terms asked to be colored, and whether they are === */

let shown_projector = (segment: Segment.t): option(Piece.t) =>
  List.hd(projectors(segment)) |> Option.map(~f=pr => Piece.Projector(pr));

/* The first tile that is written with `token` */
let tile = (token: string, segment: Segment.t): option(Piece.t) =>
  List.find(shown(segment), ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) => String.equal(Tile.token(t, 0), token)
    | Projector(_)
    | Grout(_)
    | Secondary(_) => false
    }
  );

let tile_id = (token, segment) =>
  Option.map(tile(token, segment), ~f=Piece.id);

let explain = (~caret_on=shown_projector, ~projector_rows=?, source: string) => {
  let e = editor_of(parse(source));
  let p = Option.value_exn(caret_on(e.syntax.segment));
  decide(e, caret_at(Left, e.z, p))
  |> asked
  |> List.map(~f=id => {
       let term = Test_ExplainThis.canonical_id(e.info_map, id);
       (term, is_colored(~term, ~projector_rows?, e, id));
     })
  |> List.sort(~compare=Poly.compare);
};

let case = (name, ~caret_on=?, ~projector_rows=?, source, expected) =>
  test_case(name, `Quick, () =>
    check(
      list(pair(string, bool)),
      source,
      expected,
      explain(~caret_on?, ~projector_rows?, source),
    )
  );

let hidden = List.map(~f=term => (term, false));
let colored = List.map(~f=term => (term, true));

let fixed = [
  case("fold", "let x = ^^fold(1 + 2) in x", []),
  case("nested fold", "let x = ^^fold(^^fold(1 + 2) + 3) in x", []),
  case("fold over holes", "^^fold(? + ?)", []),
  case("pattern under a fold", "^^fold(fun (a, b) -> a)", []),
  case("type under a fold", "^^fold(type T = Int in 1)", []),
  case("livelit", "^^livelit(^slider(50))", []),
  case("probe under a fold", "^^fold(^^probe(1) + 2)", []),
  case(
    "parentheses around a fold",
    ~caret_on=tile("("),
    "(^^fold(1 + 2))",
    [],
  ),
  /* A probe leaves its syntax on screen */
  case("probe", ~caret_on=tile("+"), "^^probe(1 + 2)", colored(["1", "2"])),
  /* A fold is colored like any other term */
  case(
    "fold seen from outside",
    ~caret_on=tile("let"),
    "let x = ^^fold(1 + 2) in x",
    colored(["^^fold(1 + 2)", "x", "x"]),
  ),
  case(
    "folded pattern seen from outside",
    ~caret_on=tile("fun"),
    "fun ^^fold((a, b)) -> 1",
    colored(["1", "^^fold((a, b))"]),
  ),
  case(
    "definition of a folded pattern",
    ~caret_on=tile("let"),
    "let ^^fold((a, b)) = ? in 1",
    colored(["1", "?", "^^fold((a, b))"]),
  ),
  case(
    "invalid pattern",
    ~caret_on=tile("fun"),
    "fun 1x -> 1",
    colored(["1", "1x"]),
  ),
  /* The form around a folded type pattern still asks: see Highlight.color */
  case(
    "folded type pattern seen from outside",
    ~caret_on=tile("typfun"),
    "typfun ^^fold((a, b)) -> 1",
    colored(["1"]) @ hidden(["a", "b"]),
  ),
];

/* === Every kind on every sort of term that can have it === */

let covering =
  List.filter(ProjectorKind.all, ~f=k => !ProjectorKind.is_refractor(k));

/* The refractors, and what puts them on a term */
let toggles: list((ProjectorKind.t, Action.probe)) = [
  (Probe, ToggleManual),
  (Statics, ToggleStatics),
];

/* A kind, the sort of a term that can have it, a program with one, and the
   first token of its tile, and distinctive words in its explanation */
let places: list((ProjectorKind.t, string, string, string, string)) = [
  (Fold, "Exp", "fun (a, b) -> a", "fun", "hides a function, which runs"),
  (
    Fold,
    "Pat",
    "fun (a, b) -> a",
    "(",
    "hides a pattern, which is still part",
  ),
  (Fold, "Typ", "let x : Int = ? in x", "Int", "hides a type, which"),
  (
    Fold,
    "TPat",
    "type T(a, b) = Int in ?",
    "(",
    "hides a type pattern, which",
  ),
  (Fold, "Mod", "{ let x = 1 }", "let", "hides a module item, which"),
  (
    Fold,
    "Sig",
    "type S = { let x : Int } in ?",
    "let",
    "hides a signature item,",
  ),
  (Fold, "MPat", "module M = ? in ?", "M", "hides a module name, which"),
  (Fold, "Drv", "of_alfa_exp 1 end", "1", "hides a derivation-mode term,"),
  (Checkbox, "Exp", "true", "true", "A checkbox for a boolean literal"),
  (Slider, "Exp", "1", "1", "A slider for a number literal"),
  (SliderF, "Exp", "1.5", "1.5", "A slider for a floating-point literal"),
  (
    Card,
    "Exp",
    "(Spades, Jack)",
    "(",
    "stands for a tuple of its suit and rank",
  ),
  (
    Card,
    "Pat",
    "fun (Spades, _) -> 1",
    "(",
    "stands for a pattern of a suit and",
  ),
  (Livelit, "Exp", "^slider(50)", "(", "A livelit is a live GUI widget"),
  (TextArea, "Exp", "\"a\"", "\"a\"", "A text box for a string literal"),
  (Table, "Exp", "[(a=1)]", "[", "A table for a list of labeled tuples"),
  (Csv, "Exp", "[]", "[]", "An import of a CSV file"),
  (
    Keybinding,
    "Exp",
    "Unbound",
    "Unbound",
    "A recorder for a keyboard shortcut",
  ),
  (Color, "Exp", "Oklch(1.0, 0.1, 0.2)", "(", "A color picker"),
];

let sort_name = (code: option(Any.t)): string =>
  switch (code) {
  | Some(Exp(_)) => "Exp"
  | Some(Pat(_)) => "Pat"
  | Some(Typ(_)) => "Typ"
  | Some(TPat(_)) => "TPat"
  | Some(Mod(_)) => "Mod"
  | Some(Sig(_)) => "Sig"
  | Some(MPat(_)) => "MPat"
  | Some(Drv(_)) => "Drv"
  | Some(Rul(_)) => "Rul"
  | Some(Hyp(_)) => "Hyp"
  | Some(Label(_)) => "Label"
  | Some(Any(_))
  | None => "none"
  };

/* Puts a projector on the term at `p`, if it can go there. An application has
   the caret behind its parentheses, as before them it is on the function. */
let project = (kind: ProjectorKind.t, z: Zipper.t, p: Piece.t) =>
  List.find_map(
    [Util.Direction.Left, Right],
    ~f=side => {
      let z =
        Fuzz.apply(
          caret_at(side, z, p),
          Project(SetIndicated(Specific(kind))),
        );
      List.hd(projectors(Zipper.unselect_and_zip(z)))
      |> Option.map(~f=pr => (z, pr));
    },
  );

/* The projector is explained, and nothing is asked to be colored */
let check_explained = (kind, (z, pr: Base.projector)) => {
  let at = EditingPrelude.print_seg([Projector(pr)]);
  let decision = decide(editor_of(z), caret_at(Left, z, Projector(pr)));
  switch (decision) {
  | Projected(of_, text) =>
    check(string, at, ProjectorKind.show(kind), ProjectorKind.show(of_));
    check(bool, at ++ " has a text", false, String.is_empty(text));
  | NoDoc
  | Prose(_)
  | Markdown(_)
  | DrvSyntax(_)
  | Doc(_) => fail(at ++ ": the projector is not explained")
  };
  check(int, at ++ " asks for colors", 0, List.length(asked(decision)));
};

let every_kind =
  test_case("every projector kind has a place or a toggle", `Quick, () => {
    check(
      list(string),
      "each kind has a place or a toggle",
      List.map(ProjectorKind.all, ~f=ProjectorKind.show)
      |> List.sort(~compare=String.compare),
      List.map(places, ~f=((kind, _, _, _, _)) => kind)
      @ List.map(toggles, ~f=fst)
      |> List.map(~f=ProjectorKind.show)
      |> List.dedup_and_sort(~compare=String.compare),
    )
  });

/* === What the sidebar and the cursor inspector show === */

/* Render the panel through Sidebar so the test exercises its cursor wiring. */
let sidebar = (e: editor, z: Zipper.t): string => {
  open Web;
  let settings =
    Test_SidebarDefaults.with_state(
      Scratch,
      Test_SidebarDefaults.state(LanguageDocumentation, true),
      globals.settings,
    );
  let cell = CellEditor.Model.mk(Editor.Model.mk(~root=Exp, z));
  let pad = ScratchMode.Scratchpad.mk_code(~name="Test", ~editor=cell, ());
  let editors: Editors.Model.t =
    Scratch({
      current: 0,
      scratchpads: [pad],
    });
  Sidebar.view(
    ~globals={
      ...globals,
      settings,
    },
    ~cursor={
      ...cursor_of(e, z),
      editor: Some(cell.editor.editor),
    },
    ~explain_this_inject=_ => Ui_effect.Ignore,
    ~explainThisModel=ExplainThisModel.init,
    ~log_model=Test_EditSequence.empty_log_model,
    ~log_count=0,
    ~editors_inject=_ => Ui_effect.Ignore,
    ~editors,
    ~selection=Editors.Selection.default_selection(editors),
    ~editor=cell.editor,
    ~problem_collection=
      ProblemCollection.make(
        ~display_warnings=
          Language.CoreSettings.showing_warnings(settings.core),
        [],
      ),
    ~signal=_ => Ui_effect.Ignore,
    ~tutorial_reference=None,
  )
  |> Test_ExplainThis.words_of;
};

let inspector = (~globals=globals, cursor): string =>
  Web.CursorInspector.view(~globals, cursor) |> Test_ExplainThis.words_of;

let check_shows = (what: string, shown: string, part: string) =>
  check(
    bool,
    what ++ " shows `" ++ part ++ "`: " ++ shown,
    true,
    String.is_substring(shown, ~substring=part),
  );

/* Each placement names the code it covers in the rendered sidebar. */
let sidebar_text = ((kind, sort, source, token, text)) =>
  test_case(
    ProjectorKind.show(kind) ++ " on " ++ sort ++ " at " ++ token,
    `Quick,
    () => {
      let z = parse(source);
      let p = Option.value_exn(tile(token, Zipper.unselect_and_zip(z)));
      switch (project(kind, z, p)) {
      | None => fail(source ++ ": no " ++ ProjectorKind.show(kind))
      | Some((z, pr) as projected) =>
        check(string, source, sort, sort_name(code_of(pr)));
        check_explained(kind, projected);
        let shown =
          sidebar(editor_of(z), caret_at(Left, z, Projector(pr)));
        check_shows(source, shown, ProjectorKind.label(kind));
        check_shows(source, shown, text);
      };
    },
  );

/* The caret on the first of these pieces: the sidebar's text */
let sidebar_at =
    (~pinned: option(ProjectorKind.t)=?, source: string, find, text: string) =>
  test_case(
    source,
    `Quick,
    () => {
      let e = editor_of(parse(source));
      let p = Option.value_exn(find(e.syntax.segment));
      Option.iter(pinned, ~f=kind =>
        check(
          option(string),
          "refractor pinned to the indicated hole",
          Some(ProjectorKind.show(kind)),
          Option.map(
            Refractors.kind_at(Piece.id(p), e.z.refractors),
            ~f=ProjectorKind.show,
          ),
        )
      );
      check_shows(source, sidebar(e, caret_at(Left, e.z, p)), text);
    },
  );

/* The caret is on the parentheses, so the term says what is folded */
let in_parentheses = [
  sidebar_at("(^^fold(1 + 2))", tile("("), "hides an expression, which"),
  sidebar_at(
    "fun (^^fold((a, b))) -> 1",
    tile("("),
    "hides a pattern, which",
  ),
  sidebar_at(
    "let x : (^^fold(Int)) = ? in x",
    tile("("),
    "hides a type, which",
  ),
];

/* A refractor pins the hole and leaves it visible. */
let pinned_hole = segment => List.find(shown(segment), ~f=Piece.is_grout);
let refractor_on_hole = [
  sidebar_at(~pinned=Probe, "^^probe()", pinned_hole, "Expression hole"),
  sidebar_at(~pinned=Statics, "^^statics()", pinned_hole, "Expression hole"),
  sidebar_at(
    ~pinned=Probe,
    "let ^^probe() = 1 in 2",
    pinned_hole,
    "Expressions are not matched against",
  ),
];

let check_inspector = (hole, (source, label)) => {
  let e = editor_of(parse(source));
  let p = Option.value_exn(shown_projector(e.syntax.segment));
  let z = caret_at(Left, e.z, p);
  let cursor = cursor_of(e, z);
  check_shows(source, inspector(cursor), label);
  /* Supply the error at the view boundary. Invalid projector invocations
     can be rejected before they ever reach the editor. */
  let error = "projector failed";
  let syntax = {
    ...e.syntax,
    projector_errors:
      Id.Map.set(
        e.syntax.projector_errors,
        ~key=Piece.id(p),
        ~data={ message: error },
      ),
  };
  let cursor = {
    ...cursor,
    folded_error_ids: [Piece.id(p)],
    editor:
      Some({
        ...Editor.Model.mk(z, ~root=Exp),
        syntax,
      }),
  };
  check_shows(source, inspector(cursor), error);
  check_shows(source, inspector(cursor), "(+1 hidden error)");
  let globals = {
    ...globals,
    settings: {
      ...globals.settings,
      quiver: true,
    },
  };
  let at_hole = {
    ...cursor,
    implied_hole: Lazy.from_val(Some(hole)),
  };
  check(
    string,
    "only the implied hole at " ++ source,
    inspector(
      ~globals,
      {
        ...Web.Cursor.empty,
        inspected: Some(hole),
      },
    ),
    inspector(~globals, at_hole),
  );
  let ordinary = inspector(~globals, cursor);
  check(
    string,
    "read-only " ++ source,
    ordinary,
    inspector(
      ~globals,
      {
        ...at_hole,
        editor_read_only: true,
      },
    ),
  );
  let off = {
    ...globals,
    settings: {
      ...globals.settings,
      quiver: false,
    },
  };
  check(
    string,
    "quiver off " ++ source,
    ordinary,
    inspector(~globals=off, at_hole),
  );
};

let inspector_label =
  test_case(
    "the cursor inspector's label",
    `Quick,
    () => {
      let hole_z = Test_ImpliedHole.zipper("if¦");
      let hole =
        ImpliedHole.at_caret(
          ~statics=Test_ImpliedHole.checked(hole_z),
          hole_z,
        )
        |> Option.value_exn;
      List.iter(
        [
          ("^^fold(1 + 2)", "Projector (Fold)"),
          ("fun ^^card((Spades, _)) -> 1", "Projector (Card)"),
          ("let x : ^^fold(Int) = ? in x", "Projector (Fold)"),
          ("type ^^fold(T(a, b)) = Int in ?", "Projector (Fold)"),
        ],
        ~f=check_inspector(hole),
      );
      let e = editor_of(parse("1 + 2"));
      let p = Option.value_exn(tile("+", e.syntax.segment));
      check(
        bool,
        "no projector",
        false,
        String.is_substring(
          inspector(cursor_of(e, caret_at(Left, e.z, p))),
          ~substring="Projector",
        ),
      );
    },
  );

/* No other sort can have a kind than `places` says */
let everywhere =
  test_case("every kind on every term of these programs", `Slow, () =>
    List.iter(
      covering,
      ~f=kind => {
        let sorts_of = f =>
          List.concat_map(places, ~f)
          |> List.dedup_and_sort(~compare=String.compare);
        let found =
          sorts_of(((_, _, source, _, _)) => {
            let z = parse(source);
            shown(Zipper.unselect_and_zip(z))
            |> List.filter_map(~f=project(kind, z))
            |> List.map(~f=((_, pr) as projected) => {
                 check_explained(kind, projected);
                 sort_name(code_of(pr));
               });
          });
        let listed =
          sorts_of(((k, sort, _, _, _)) =>
            ProjectorKind.equal(k, kind) ? [sort] : []
          );
        check(list(string), ProjectorKind.show(kind), listed, found);
      },
    )
  );

/* What is said of a term, and what is colored for it */
let said = (decision: Web.ExplainThis.decision): (string, list(Id.t)) => (
  switch (decision) {
  | NoDoc => "nothing"
  | Prose(text)
  | Markdown(text)
  | DrvSyntax(_, text) => text
  | Doc({ explanation, _ }) => explanation
  | Projected(kind, _) => ProjectorKind.label(kind)
  },
  asked(decision),
);

/* The code under a refractor stays on screen: it is explained as without it */
let every_refractor = ((kind, toggle)) =>
  test_case("caret on every " ++ ProjectorKind.name(kind), `Quick, () =>
    List.iter(
      ["fun (a, b) -> a", "[1 + 2, 3]"],
      ~f=source => {
        let z = parse(source);
        let before = editor_of(z);
        shown(before.syntax.segment)
        |> List.iter(~f=p => {
             let z = caret_at(Left, z, p);
             let after = Fuzz.apply(z, Probe(toggle));
             check(
               bool,
               "a refractor on " ++ EditingPrelude.print_seg([p]),
               true,
               !List.is_empty(after.refractors.manuals),
             );
             check(
               bool,
               "the same is said of " ++ EditingPrelude.print_seg([p]),
               true,
               Poly.equal(
                 said(decide(before, z)),
                 said(decide(editor_of(after), after)),
               ),
             );
           });
      },
    )
  );

/* === Random programs === */

/* Each kind occurs in one, on top of the folds that the edits add */
let programs = [|
  "let (a, b) = (^^check(true), ^^slider(4)) in ^^fold(fun (x, y) -> x)(a)",
  "let ^^fold((a, b)) : ^^fold((Int, Int)) = ? in ^^sliderf(1.5) +. 2.0",
  "case ^^card((Spades, Jack)) | ^^card((Spades, _)) => ^^text(\"a\") | x => ? end",
  "let t = ^^table([(a=1, b=2)]) in let c = ^^csv([]) in t",
  "(^^keybinding(Unbound), ^^color(Oklch(1.0, 0.1, 0.2)), ^^livelit(^slider(50)))",
  "type T(a, b) = (a, b) in let f : poly a -> a -> a = typfun a -> fun x : a -> x in f",
  "let m = { let x = 1; type T = Int; let y = x } in m.y",
  "type ^^fold(P(a, b)) = a in typfun ^^fold((a, b)) -> fun x : a -> x",
  "module M : { let x : Int } = { let x = ^^probe(1) } in M.x",
  "of_alfa_exp 1 end",
  "fun ^^fold((a, b)) -> ^^statics(1)",
|];

/* Any edit of the editor's laws, and often a fold */
let edit = {
  open QCheck.Gen;
  let fold =
    map(
      d =>
        [
          Action.Unselect,
          Move(Local(d, ByToken)),
          Project(SetIndicated(Specific(Fold))),
        ],
      oneof_list(EditorKeys.directions),
    );
  oneof_weighted([(1, fold), (2, EditorKeys.burst)]);
};

/* A covering projector gets its own explanation. Visible code with info gets a document. */
let explanation_fault = (e, z, decision: Web.ExplainThis.decision) =>
  switch (Web.Cursor.indicated_projector(cursor_of(e, z)), decision) {
  | (Some(pr), _) when !ProjectorKind.is_refractor(pr.kind) =>
    switch (decision) {
    | Projected(kind, text)
        when ProjectorKind.equal(kind, pr.kind) && !String.is_empty(text) =>
      None
    | _ => Some("missing or wrong projector explanation")
    }
  | (_, NoDoc) when Option.is_some(Indicated.ci_of(z, e.info_map)) =>
    Some("no explanation")
  | _ => None
  };

/* Hidden terms receive no color. Only a folded type pattern can still have links. */
let hidden_highlight = (e, on_screen, within, id) => {
  let mem = List.mem(~equal=Id.equal);
  let colored = is_colored(e, id);
  let holders = List.filter(within, ~f=((_, ids)) => mem(ids, id));
  let in_tpat =
    List.exists(holders, ~f=((pr, _)) =>
      switch (code_of(pr)) {
      | Some(TPat(_)) => true
      | _ => false
      }
    );
  !mem(on_screen, id) && !List.is_empty(holders) && (colored || !in_tpat);
};

let faults = (e: editor): option((Piece.t, string)) => {
  let pieces = shown(e.syntax.segment);
  let on_screen = List.map(pieces, ~f=Piece.id);
  let within =
    List.map(projectors(e.syntax.segment), ~f=(pr: Base.projector) =>
      (pr, Segment.IDs.all_piece(pr.syntax))
    );
  List.find_map(
    pieces,
    ~f=p => {
      let z = caret_at(Left, e.z, p);
      let decision = decide(e, z);
      switch (explanation_fault(e, z, decision)) {
      | Some(what) => Some((p, what))
      | None
          when
            List.exists(
              asked(decision),
              ~f=hidden_highlight(e, on_screen, within),
            ) =>
        Some((p, "a hidden term is to be colored"))
      | None => None
      };
    },
  );
};

/* Check every starting program before edits can remove a projector or
   its enclosing form. A short random run need not draw every program. */
let unedited =
  Array.to_list(programs)
  |> List.map(~f=source =>
       test_case("before edits: " ++ source, `Quick, () =>
         switch (faults(editor_of(parse(source)))) {
         | None => ()
         | Some((p, what)) =>
           failf("at `%s`: %s", EditingPrelude.print_seg([p]), what)
         }
       )
     );

let random =
  QuickAndSlow.law(
    ~quick=2,
    ~count=400,
    "every term is explained, and nothing hidden is colored",
    Fuzz.edits_of(~edits=EditorKeys.walk(~min=1, ~max=8, edit), programs),
    ((start, _, _) as case) => {
      let (actions, z) = Fuzz.edited(programs, case);
      let e = editor_of(Zipper.unselect(z));
      switch (faults(e)) {
      | None => true
      | Some((p, what)) =>
        QCheck.Test.fail_reportf(
          "%s, after %s, is `%s`; at `%s`: %s",
          programs[start],
          Fuzz.show_actions(actions),
          EditingPrelude.print_seg(e.syntax.segment),
          EditingPrelude.print_seg([p]),
          what,
        )
      };
    },
  );

/* A table gets a single overlay whether the explanation names the table
   or a term enclosing it. Text beside it keeps its own backing. */
let table_color = (~enclosed) => {
  let table = "^^table([(a=1, b=2), (a=3, b=4)])";
  let body = enclosed ? "(" ++ table ++ ")" : table;
  let e = editor_of(parse("let t = " ++ body ++ " in t"));
  let syntax = e.syntax;
  let p = Option.value_exn(tile("let", syntax.segment));
  let decision = decide(e, caret_at(Left, e.z, p));
  let map = fst(Web.ExplainThis.color_map_of(~globals, decision));
  let id =
    Option.value_exn(
      enclosed ? tile("(", syntax.segment) : shown_projector(syntax.segment),
    )
    |> Piece.id;
  let clss = "highlight-code-" ++ Id.Map.find_exn(map, id);
  let nodes =
    Web.Highlight.color(
      ~syntax,
      ~font_metrics=Web.FontMetrics.init,
      [clss],
      id,
    );
  module H = Virtual_dom_test_helpers.Node_helpers;
  let view = Virtual_dom.Vdom.Node.div(nodes) |> H.unsafe_convert_exn;
  check(
    int,
    "one whole table",
    1,
    List.length(H.select(view, ~selector=".projector-highlight." ++ clss)),
  );
  check(
    bool,
    "surrounding text has its own backing",
    enclosed,
    List.length(nodes) > 1,
  );
};

let tests = (
  "HighlightProjector",
  fixed
  @ [
    every_kind,
    everywhere,
    inspector_label,
    test_case("a table", `Quick, () => table_color(~enclosed=false)),
    test_case("a table inside parentheses", `Quick, () =>
      table_color(~enclosed=true)
    ),
  ]
  @ List.map(places, ~f=sidebar_text)
  @ [
    case(
      "a card's tint includes its deferred row",
      ~caret_on=tile("let"),
      ~projector_rows=2,
      "let c = ^^card((Spades, Jack)) in c",
      colored(["^^card((Spades, Jack))", "c", "c"]),
    ),
    case(
      "table seen from outside",
      ~caret_on=tile("let"),
      "let t = ^^table([(a=1, b=2), (a=3, b=4)]) in t",
      colored(["^^table([(a=1, b=2), (a=3, b=4)])", "t", "t"]),
    ),
    sidebar_at(
      "^^fold(1 + 2)",
      shown_projector,
      "hides an expression, which runs as usual.",
    ),
    sidebar_at(
      "^^fold(1)",
      shown_projector,
      "Remove the fold to see and edit it.",
    ),
    sidebar_at(
      "type ^^fold(T) = Int in ?",
      shown_projector,
      "hides a type pattern",
    ),
    sidebar_at(
      "^^livelit(^slider(50))",
      shown_projector,
      "A livelit is a live GUI widget",
    ),
  ]
  @ in_parentheses
  @ refractor_on_hole
  @ List.map(toggles, ~f=every_refractor)
  @ random
  @ unedited,
);
