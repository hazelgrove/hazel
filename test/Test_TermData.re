open Alcotest;
open Poly;

module TermData = Haz3lcore.TermData;

let syntax_from_string = (s: string): Haz3lcore.CachedSyntax.t =>
  switch (Haz3lcore.Parser.to_zipper(~root=Exp, s)) {
  | None => fail("Failed to parse: " ++ s)
  | Some(z) =>
    let editor = Haz3lcore.Editor.Model.mk(z, ~root=Exp);
    editor.syntax;
  };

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

let editor_of_src = (src: string): Haz3lcore.Editor.t =>
  switch (Haz3lcore.Parser.to_zipper(~root=Exp, src)) {
  | Some(z) => Haz3lcore.Editor.Model.mk(z, ~root=Exp)
  | None => fail("Failed to parse: " ++ src)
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

/* A tile whose measured shards lack one of its end shards is a bug, not a
   missing measurement: it raises rather than giving None. */
let extreme_measures_inconsistent_shards_raises = () => {
  let syntax = syntax_from_string("let x = 1 in x");
  let let_id = term_id_of_label(["let", "=", "in"], syntax);
  let measured = {
    ...syntax.measured,
    tiles:
      Haz3lcore.Id.Map.change(syntax.measured.tiles, let_id, ~f=shards =>
        Option.map(shards, ~f=shards => [List.hd_exn(shards)])
      ),
  };
  switch (TermData.extreme_measures(let_id, syntax.term_data, measured)) {
  | exception (Failure(msg)) =>
    check(
      bool,
      "fails on the inconsistent tile: " ++ msg,
      true,
      String.is_prefix(msg, ~prefix="find_t: inconsistent shard info"),
    )
  | Some(_)
  | None => fail("expected extreme_measures to raise")
  };
};

let tests = (
  "TermData",
  [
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
      "extreme_measures raises on inconsistent shards",
      `Quick,
      extreme_measures_inconsistent_shards_raises,
    ),
  ],
);
