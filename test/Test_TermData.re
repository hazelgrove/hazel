open Alcotest;
open Poly;

module TermData = Haz3lcore.TermData;
module Measured = Haz3lcore.Measured;
module Id = Haz3lcore.Id;

let editor_of_src = Test_ProblemCollection.editor_of_src;

let syntax_from_string = s => editor_of_src(s).syntax;

let root_piece_finds_grout = () => {
  let syntax = syntax_from_string("1 +");
  let holes = Haz3lcore.Segment.holes(syntax.segment);
  check(bool, "parse produced at least one hole/grout", true, holes != []);
  List.iter(
    ~f=
      (g: Haz3lcore.Grout.t) => {
        check(
          bool,
          "root_piece returns Some for grout id",
          true,
          TermData.root_piece(g.id, syntax.term_data) != None,
        );
        check(
          bool,
          "root_tile returns None for grout id",
          true,
          TermData.root_tile(g.id, syntax.term_data) == None,
        );
      },
    holes,
  );
};

let root_piece_finds_tile = () => {
  let syntax = syntax_from_string("let x = 1 in x");
  let tile_ids =
    List.filter_map(
      ~f=
        (p: Haz3lcore.Piece.t) =>
          switch (p) {
          | Tile(t) => Some(t.id)
          | _ => None
          },
      syntax.segment,
    );
  check(bool, "found tiles", true, tile_ids != []);
  List.iter(
    ~f=
      id => {
        check(
          bool,
          "root_piece returns Some for tile id",
          true,
          TermData.root_piece(id, syntax.term_data) != None,
        );
        check(
          bool,
          "root_tile returns Some for tile id",
          true,
          TermData.root_tile(id, syntax.term_data) != None,
        );
      },
    tile_ids,
  );
};

/* The id of the term rooted at the tile labelled [label]. */
let term_id_of_label =
    (label: list(string), syntax: Haz3lcore.CachedSyntax.t): Haz3lcore.Id.t =>
  switch (
    Haz3lcore.Id.Map.to_alist(syntax.term_data)
    |> List.filter_map(~f=((id, d: TermData.data)) =>
         switch (d.root_piece) {
         | Tile(t) when Haz3lcore.Tile.label(t) == label => Some(id)
         | Tile(_)
         | Grout(_)
         | Projector(_)
         | Secondary(_) => None
         }
       )
  ) {
  | [id] => id
  | ids =>
    fail(
      Printf.sprintf(
        "expected one term labelled %s, found %d",
        String.concat(~sep=" ", label),
        List.length(ids),
      ),
    )
  };

let extreme_measures_of = (id, syntax: Haz3lcore.CachedSyntax.t) =>
  TermData.extreme_measures(id, syntax.term_data, syntax.measured);

/* A term inside a fold has term data but no measurements: None, while the
   term the fold sits in is measured. */
let extreme_measures_inside_fold = () => {
  let syntax = syntax_from_string("let a = ^^fold(1 + 2) in a");
  check(
    bool,
    "the let around the fold is measured",
    true,
    extreme_measures_of(
      term_id_of_label(["let", "=", "in"], syntax),
      syntax,
    )
    != None,
  );
  check(
    bool,
    "the sum inside the fold is not measured",
    true,
    extreme_measures_of(term_id_of_label(["+"], syntax), syntax) == None,
  );
};

/* In exercise mode an editor's statics come from the stitched program, so
   they carry ids of terms in other editors: those give None, the same ids
   are measured in the editor that contains them. */
let extreme_measures_spliced_statics_id = () => {
  let impl = editor_of_src("let f = y in f");
  let tests = editor_of_src("test f == 1 end");
  let term_of = (ed: Haz3lcore.Editor.t) =>
    Haz3lcore.MakeTerm.from_zip_for_sem(ed.state.zipper, ~root=Exp).term;
  let stitched = Web.EditorUtil.append_exp(term_of(impl), term_of(tests));
  let tests_statics =
    Haz3lcore.CachedStatics.init(
      ~settings=Language.CoreSettings.on,
      ~is_dynamic_term=false,
      ~stitch=_ => stitched,
      ~root=Exp,
      tests.state.zipper,
    );
  check(
    bool,
    "the stitched statics report the impl's error",
    true,
    tests_statics.error_ids != [],
  );
  List.iter(
    tests_statics.error_ids,
    ~f=id => {
      check(
        bool,
        "measured in the impl editor",
        true,
        extreme_measures_of(id, impl.syntax) != None,
      );
      check(
        bool,
        "not measured in the tests editor",
        true,
        extreme_measures_of(id, tests.syntax) == None,
      );
    },
  );
};

let sum_endpoints = () => {
  let syntax = syntax_from_string("1 + 2");
  let id = term_id_of_label(["+"], syntax);
  let (left, right) =
    TermData.extreme_ids(id, syntax.term_data) |> Option.value_exn;
  (syntax, id, left, right);
};

let extreme_measures_one_missing = () => {
  let (syntax, id, left, right) = sum_endpoints();
  let measured = syntax.measured;
  List.iter(
    [left, right],
    ~f=missing => {
      let partial = {
        ...measured,
        tiles: Id.Map.remove(measured.tiles, missing),
      };
      check(
        bool,
        "either missing endpoint gives None",
        true,
        TermData.extreme_measures(id, syntax.term_data, partial) == None,
      );
    },
  );
};

let extreme_measures_missing_and_inconsistent = () => {
  let (syntax, id, left, right) = sum_endpoints();
  let measured = syntax.measured;
  List.iter(
    [(left, right), (right, left)],
    ~f=((missing, broken)) => {
      let partial = {
        ...measured,
        tiles:
          Id.Map.remove(measured.tiles, missing)
          |> Id.Map.set(~key=broken, ~data=[]),
      };
      check(
        bool,
        "no partial span",
        true,
        TermData.extreme_measures(id, syntax.term_data, partial) == None,
      );
      check(
        bool,
        "empty shard list gives no span",
        true,
        Measured.find_opt_by_id(broken, partial) == None,
      );
    },
  );
};

let multi_shard_span = () => {
  let syntax = syntax_from_string("let x = 1 in x");
  let id = term_id_of_label(["let", "=", "in"], syntax);
  let tile = TermData.root_tile(id, syntax.term_data) |> Option.value_exn;
  let reversed =
    List.rev_map(tile.shards, ~f=i =>
      Haz3lcore.Piece.Tile(Haz3lcore.Tile.shard_of(tile, i))
    );
  let reordered = Measured.of_segment(reversed, Id.Map.empty, Id.Map.empty);
  check(
    list(int),
    "stored in shard order",
    tile.shards,
    List.map(Measured.find_shards(tile, reordered), ~f=fst),
  );
  let measured = syntax.measured;
  let coords = (m: Measured.measurement) => (
    (m.origin.row, m.origin.col),
    (m.last.row, m.last.col),
  );
  let check_span = name =>
    check(
      option(pair(pair(int, int), pair(int, int))),
      name,
      Some(((0, 0), (0, 12))),
    );
  check_span(
    "tile span",
    Option.map(Measured.find_p_opt(Tile(tile), measured), ~f=coords),
  );
  check_span(
    "id span",
    Option.map(Measured.find_opt_by_id(id, measured), ~f=coords),
  );
};

let duplicate_shard_raises = () => {
  let syntax = syntax_from_string("let x = 1 in x");
  let id = term_id_of_label(["let", "=", "in"], syntax);
  let tile = TermData.root_tile(id, syntax.term_data) |> Option.value_exn;
  let i = Haz3lcore.Tile.r_shard(tile);
  let shard = Haz3lcore.Piece.Tile(Haz3lcore.Tile.shard_of(tile, i));
  check_raises(
    "reject a repeated final shard",
    Failure(
      "Measured.add_s: duplicate shard index "
      ++ Int.to_string(i)
      ++ " for tile "
      ++ Id.to_string(id),
    ),
    () =>
    Measured.of_segment([shard, shard], Id.Map.empty, Id.Map.empty) |> ignore
  );
};

/* A whole tile spans from its first delimiter through its last. */
let whole_span =
    (measured: Measured.t, tile: Haz3lcore.Tile.t, shards: Measured.Shards.t) => {
  let span: Measured.measurement = {
    origin: snd(List.hd_exn(shards)).origin,
    last: snd(List.last_exn(shards)).last,
  };
  let piece = Haz3lcore.Piece.Tile(tile);
  List.map(shards, ~f=fst) == tile.shards
  && Measured.find_p(piece, measured) == span
  && Measured.find_p_opt(piece, measured) == Some(span)
  && Measured.find_opt_by_id(tile.id, measured) == Some(span)
  || QCheck.Test.fail_report("whole_span");
};

/* Losing one delimiter hides the tile but leaves the others at their original coordinates. */
let missing_shard =
    (measured: Measured.t, tile: Haz3lcore.Tile.t, shards, lost) => {
  let kept = List.filter(shards, ~f=((i, _)) => i != lost);
  let partial = {
    ...measured,
    tiles: Id.Map.set(measured.tiles, ~key=tile.id, ~data=kept),
  };
  let piece = Haz3lcore.Piece.Tile(tile);
  check_raises(
    "missing_shard: required lookup",
    Failure(
      "find_t: inconsistent shard info between tile and map, id: "
      ++ Id.to_string(tile.id),
    ),
    () =>
    ignore(Measured.find_p(piece, partial))
  );
  Measured.find_p_opt(piece, partial) == None
  && Measured.find_shards_opt(tile, partial) == None
  && List.for_all(
       shards,
       ~f=((i, span)) => {
         let one = Haz3lcore.Tile.shard_of(tile, i);
         Measured.find_p_opt(Tile(one), partial)
         == (i == lost ? None : Some(span));
       },
     )
  || QCheck.Test.fail_reportf(
       "missing_shard: %d in %s",
       lost,
       String.concat(~sep=" ", Haz3lcore.Tile.label(tile)),
     );
};

let shard_law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=150,
    "removing one measurement hides just the spans that need it",
    QCheck_Util.arb_exp_full(~size=2, ~fuel=2, ()),
    exp => {
      let text = "let x = " ++ ReadBack.defensive_print(exp) ++ " in x";
      let seg = Test_Highlight.parse(text);
      let tiles = EditingPrelude.find_tiles(_ => true, seg);
      let measured = Measured.of_segment(seg, Id.Map.empty, Id.Map.empty);
      (
        List.exists(tiles, ~f=t => List.length(t.shards) >= 3)
        || QCheck.Test.fail_report("whole_span: no multi-delimiter tile")
      )
      && List.for_all(
           tiles,
           ~f=tile => {
             let shards = Id.Map.find_exn(measured.tiles, tile.id);
             whole_span(measured, tile, shards)
             && List.for_all(
                  tile.shards,
                  ~f=missing_shard(measured, tile, shards),
                );
           },
         );
    },
  );

/* A present tile missing its last shard cannot supply a drawing span. */
let incomplete_span = () => {
  let syntax = syntax_from_string("let x = 1 in x");
  let id = term_id_of_label(["let", "=", "in"], syntax);
  let tile = TermData.root_tile(id, syntax.term_data) |> Option.value_exn;
  let shards = Measured.find_shards(tile, syntax.measured);
  let measured = {
    ...syntax.measured,
    tiles:
      Id.Map.set(
        syntax.measured.tiles,
        ~key=id,
        ~data=[List.hd_exn(shards)],
      ),
  };
  check(
    bool,
    "complete tile draws",
    true,
    TermData.extreme_measures(id, syntax.term_data, syntax.measured) != None,
  );
  check(
    bool,
    "drawing skips the incomplete tile",
    true,
    TermData.extreme_measures(id, syntax.term_data, measured) == None,
  );
  check(
    int,
    "no partial tile highlight",
    0,
    Web.Highlight.rows_of_segment(
      ~measured,
      ~shape_map=syntax.shape_map,
      ~shape_init=Some(Convex),
      [Tile(tile)],
    )
    |> List.length,
  );
};

let damaged_let = (~middle=false, ()) => {
  let editor = editor_of_src("let x = 1 in x");
  let z = Test_Editing.perform(editor.state.zipper, [Select(All)]);
  let id = term_id_of_label(["let", "=", "in"], editor.syntax);
  let measured = editor.syntax.measured;
  let shards = Id.Map.find_exn(measured.tiles, id);
  let kept =
    middle
      ? List.filter(shards, ~f=((i, _)) => i != 1) : [List.hd_exn(shards)];
  (
    z,
    measured,
    {
      ...measured,
      tiles: Id.Map.set(measured.tiles, ~key=id, ~data=kept),
    },
  );
};

let missing_middle = () => {
  let (z, measured, partial) = damaged_let(~middle=true, ());
  let selection = z.selection.content;
  let piece = List.hd_exn(selection);
  let hit = measured =>
    Web.CodeEditable.View.click_in_selection(
      ~selection,
      ~measured,
      {
        row: 0,
        col: 1,
      },
    );
  check(bool, "intact hit", true, hit(measured));
  check(bool, "no hit in a hidden tile", false, hit(partial));
  check(
    bool,
    "no selection span",
    true,
    Measured.find_p_opt(piece, partial) == None,
  );
  check(
    bool,
    "no proof overlay",
    true,
    Web.MissingStep.View.get_segment_bounds(~measured=partial, selection)
    == None,
  );
  check(
    int,
    "no selection backing",
    0,
    Web.Highlight.selection_rows(
      ~measured=partial,
      ~shape_map=Id.Map.empty,
      z,
    )
    |> List.length,
  );
};

let selection_bounds = () => {
  let (z, measured, partial) = damaged_let();
  let draw = measured =>
    Web.Highlight.selection_rows(~measured, ~shape_map=Id.Map.empty, z)
    |> List.length;
  check(int, "complete selection", 1, draw(measured));
  check(int, "no partial backing", 0, draw(partial));
  check(
    bool,
    "no partial hit",
    false,
    Web.CodeEditable.View.click_in_selection(
      ~selection=z.selection.content,
      ~measured=partial,
      {
        row: 0,
        col: 13,
      },
    ),
  );
};

let overlay_bounds = () => {
  let (z, measured, partial) = damaged_let();
  let bounds = measured =>
    Web.MissingStep.View.get_segment_bounds(~measured, z.selection.content);
  check(
    bool,
    "complete overlay",
    true,
    bounds(measured) == Some((0, 14, 0, 1)),
  );
  check(bool, "incomplete overlay", true, bounds(partial) == None);
  check(
    bool,
    "missing overlay",
    true,
    Web.MissingStep.View.get_segment_bounds(
      ~measured=Measured.empty,
      syntax_from_string("1").segment,
    )
    == None,
  );
};

let click_in_selection_measurements = () => {
  let (syntax, _, first, last) = sum_endpoints();
  let selection = syntax.segment;
  let measured = syntax.measured;
  let hit = (~selection=selection, measured, col) =>
    Web.CodeEditable.View.click_in_selection(
      ~selection,
      ~measured,
      {
        row: 0,
        col,
      },
    );
  check(bool, "empty", false, hit(~selection=[], measured, 0));
  check(bool, "inside", true, hit(measured, 2));
  check(bool, "last column", true, hit(measured, 5));
  check(bool, "outside", false, hit(measured, 20));
  List.iter(
    [[first], [last], [first, last]],
    ~f=missing => {
      let tiles = List.fold(missing, ~init=measured.tiles, ~f=Id.Map.remove);
      check(
        bool,
        "unmeasured selection",
        false,
        hit(
          {
            ...measured,
            tiles,
          },
          2,
        ),
      );
    },
  );
  let tiles = Id.Map.set(measured.tiles, ~key=first, ~data=[]);
  check(
    bool,
    "inconsistent selection",
    false,
    hit(
      {
        ...measured,
        tiles,
      },
      2,
    ),
  );
};

let missing_lookup_error_messages = () => {
  let syntax = syntax_from_string("1 + 2");
  let id = term_id_of_label(["+"], syntax);
  let tile = TermData.root_tile(id, syntax.term_data) |> Option.value_exn;
  let piece = Haz3lcore.Piece.Tile(tile);
  check_raises(
    "omitted msg has no double space in find_p",
    Failure("find_p: id: " ++ Id.to_string(id)),
    () =>
    Measured.find_p(piece, Measured.empty) |> ignore
  );
  check_raises(
    "non-empty msg is separated by one space in find_p",
    Failure("find_p: ctx id: " ++ Id.to_string(id)),
    () =>
    Measured.find_p(~msg="ctx", piece, Measured.empty) |> ignore
  );
  check_raises(
    "omitted msg has no double space in find_shards",
    Failure("find_shards: id: " ++ Id.to_string(id)),
    () =>
    Measured.find_shards(tile, Measured.empty) |> ignore
  );
};

let find_p_opt_all_piece_kinds = () => {
  let syntax = syntax_from_string("1 + + ^^fold(2)");
  let measured = syntax.measured;
  let pieces = syntax.segment;
  let kinds =
    List.mapi(
      pieces,
      ~f=(col, piece) => {
        let actual = Measured.find_p_opt(piece, measured) |> Option.value_exn;
        check(
          pair(pair(int, int), pair(int, int)),
          "each token, space, grout and fold occupies one column",
          ((0, col), (0, col + 1)),
          (
            (actual.origin.row, actual.origin.col),
            (actual.last.row, actual.last.col),
          ),
        );
        check(
          bool,
          "missing span",
          true,
          Measured.find_p_opt(piece, Measured.empty) == None,
        );
        switch (piece) {
        | Secondary(w) =>
          check(
            bool,
            "secondary",
            true,
            actual == Measured.find_w(w, measured),
          );
          check_raises(
            "missing secondary",
            Failure("find_w: id: " ++ Id.to_string(w.id)),
            () =>
            Measured.find_w(w, Measured.empty) |> ignore
          );
          "secondary";
        | Grout(g) =>
          check(bool, "grout", true, actual == Measured.find_g(g, measured));
          check_raises(
            "missing grout",
            Failure("find_g: id: " ++ Id.to_string(g.id)),
            () =>
            Measured.find_g(g, Measured.empty) |> ignore
          );
          "grout";
        | Tile(_) => "tile"
        | Projector(_) => "projector"
        };
      },
    );
  check(
    list(string),
    "fixture covers every kind",
    ["grout", "projector", "secondary", "tile"],
    List.dedup_and_sort(kinds, ~compare=String.compare),
  );
};

/* A derivation display must give every printed occurrence a span. */
let measurable_display = (name, segment) => {
  let measured = Measured.of_segment(segment, Id.Map.empty, Id.Map.empty);
  check(
    bool,
    name,
    true,
    !List.is_empty(segment)
    && Test_AbbreviateCuts.distinct_ids(segment)
    && MeasuredOnce.measured_once(~measured, segment)
    && List.for_all(segment, ~f=p =>
         Option.is_some(Measured.find_p_opt(p, measured))
       ),
  );
};

/* Check the side conditions the deduction view actually displays. */
let rule_displays = () => {
  Language.(
    List.iter(Rule.all, ~f=rule =>
      List.iter(RuleSpec.of_spec(rule).tests, ~f=(test: RuleSpec.test) =>
        switch (test.term) {
        | Ignore(_) => ()
        /* Every non-Ignore formula is printed by DrvExplainThis. */
        | _ =>
          measurable_display(
            Rule.show(rule),
            Haz3lcore.ExpToSegment.drv_formula_to_segment(test, Jdmt),
          )
        }
      )
    )
  );
};

let context_display = () => {
  open Web.DrvDoc;
  let ctx = Language.Drv.Exp.fresh(Cons(SymbolMap.a, SymbolMap.gamma));
  measurable_display("context cons", fst(exp_form(ctx)));
};

let tests = (
  "TermData",
  [
    test_case(
      "rule side conditions have measurable spans",
      `Quick,
      rule_displays,
    ),
    test_case(
      "context documentation has measurable spans",
      `Quick,
      context_display,
    ),
    test_case("missing middle shard", `Quick, missing_middle),
    test_case("selection needs whole endpoints", `Quick, selection_bounds),
    test_case("overlay needs whole endpoints", `Quick, overlay_bounds),
    test_case("root_piece finds grout", `Quick, root_piece_finds_grout),
    test_case("root_piece finds tile", `Quick, root_piece_finds_tile),
    test_case(
      "extreme_measures is None inside a fold",
      `Quick,
      extreme_measures_inside_fold,
    ),
    test_case(
      "extreme_measures is None for another editor's spliced statics id",
      `Quick,
      extreme_measures_spliced_statics_id,
    ),
    test_case(
      "extreme_measures with one missing endpoint",
      `Quick,
      extreme_measures_one_missing,
    ),
    test_case(
      "extreme_measures with missing and inconsistent endpoints",
      `Quick,
      extreme_measures_missing_and_inconsistent,
    ),
    test_case("multi-shard span coordinates", `Quick, multi_shard_span),
    test_case("duplicate shard index raises", `Quick, duplicate_shard_raises),
    test_case(
      "drawing skips inconsistent shards and required lookup reports them",
      `Quick,
      incomplete_span,
    ),
    test_case(
      "click_in_selection handles missing pieces and inconsistent shards",
      `Quick,
      click_in_selection_measurements,
    ),
    test_case(
      "missing lookup failure messages avoid double spaces",
      `Quick,
      missing_lookup_error_messages,
    ),
    test_case(
      "find_p_opt and raising lookups cover all piece kinds",
      `Quick,
      find_p_opt_all_piece_kinds,
    ),
    ...shard_law,
  ],
);
