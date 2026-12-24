open Alcotest;
open Poly;

module TermData = Haz3lcore.TermData;
module Measured = Haz3lcore.Measured;
module Id = Haz3lcore.Id;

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
      check_raises(
        "a missing endpoint cannot mask an inconsistent shard",
        Failure(
          "find_t: inconsistent shard info between tile and map, id: "
          ++ Id.to_string(broken),
        ),
        () =>
        TermData.extreme_measures(id, syntax.term_data, partial) |> ignore
      );
    },
  );
};

let multi_shard_span = () => {
  let syntax = syntax_from_string("let x = 1 in x");
  let id = term_id_of_label(["let", "=", "in"], syntax);
  let tile = TermData.root_tile(id, syntax.term_data) |> Option.value_exn;
  let shards = Measured.find_shards(tile, syntax.measured);
  let measured =
    List.fold_left(List.rev(shards), ~init=Measured.empty, ~f=(map, (i, m)) =>
      Measured.add_s(id, i, m, map)
    );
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
    Option.map(Measured.find_t_opt(tile, measured), ~f=coords),
  );
  check_span(
    "id span",
    Option.map(Measured.find_opt_by_id(id, measured), ~f=coords),
  );
};

let duplicate_shard_raises = () => {
  let syntax = syntax_from_string("let x = 1 in x");
  let id = term_id_of_label(["let", "=", "in"], syntax);
  let (i, m) = Id.Map.find_exn(syntax.measured.tiles, id) |> List.last_exn;
  check_raises(
    "reject a repeated final shard",
    Failure(
      "Measured.add_s: duplicate shard index "
      ++ Int.to_string(i)
      ++ " for tile "
      ++ Id.to_string(id),
    ),
    () =>
    Measured.add_s(id, i, m, syntax.measured) |> ignore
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

let click_in_selection_measurements = () => {
  let syntax = syntax_from_string("1 + 2");
  let selection = syntax.segment;
  let measured = syntax.measured;
  let first_id = Haz3lcore.Piece.id(List.hd_exn(selection));
  check(
    bool,
    "empty selection is false",
    false,
    Web.CodeEditable.View.click_in_selection(
      ~selection=[],
      ~measured,
      {
        row: 0,
        col: 0,
      },
    ),
  );
  check(
    bool,
    "click inside selection is true",
    true,
    Web.CodeEditable.View.click_in_selection(
      ~selection,
      ~measured,
      {
        row: 0,
        col: 2,
      },
    ),
  );
  check(
    bool,
    "click outside selection is false",
    false,
    Web.CodeEditable.View.click_in_selection(
      ~selection,
      ~measured,
      {
        row: 0,
        col: 20,
      },
    ),
  );
  let missing_first = {
    ...measured,
    tiles: Id.Map.remove(measured.tiles, first_id),
  };
  let last_id = Haz3lcore.Piece.id(List.last_exn(selection));
  let missing_last = {
    ...measured,
    tiles: Id.Map.remove(measured.tiles, last_id),
  };
  let missing_both = {
    ...measured,
    tiles:
      Id.Map.remove(measured.tiles, first_id) |> Id.Map.remove(_, last_id),
  };
  List.iter(
    [
      ("first", missing_first),
      ("last", missing_last),
      ("both", missing_both),
    ],
    ~f=((label, partial)) =>
    check(
      bool,
      "unmeasured " ++ label ++ " selection piece returns false",
      false,
      Web.CodeEditable.View.click_in_selection(
        ~selection,
        ~measured=partial,
        {
          row: 0,
          col: 2,
        },
      ),
    )
  );
  let broken_first = {
    ...measured,
    tiles: Id.Map.set(measured.tiles, ~key=first_id, ~data=[]),
  };
  check_raises(
    "inconsistent shard raises instead of returning false",
    Failure(
      "find_t: inconsistent shard info between tile and map, id: "
      ++ Id.to_string(first_id),
    ),
    () =>
    Web.CodeEditable.View.click_in_selection(
      ~selection,
      ~measured=broken_first,
      {
        row: 0,
        col: 2,
      },
    )
    |> ignore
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
  let secondary =
    List.find_map(pieces, ~f=p =>
      switch (p) {
      | Haz3lcore.Piece.Secondary(w) => Some(w)
      | Tile(_)
      | Grout(_)
      | Projector(_) => None
      }
    )
    |> Option.value_exn;
  let grout =
    List.find_map(pieces, ~f=p =>
      switch (p) {
      | Haz3lcore.Piece.Grout(g) => Some(g)
      | Tile(_)
      | Secondary(_)
      | Projector(_) => None
      }
    )
    |> Option.value_exn;
  let tile =
    List.find_map(pieces, ~f=p =>
      switch (p) {
      | Haz3lcore.Piece.Tile(t) => Some(t)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => None
      }
    )
    |> Option.value_exn;
  let projector =
    List.find_map(pieces, ~f=p =>
      switch (p) {
      | Haz3lcore.Piece.Projector(pr) => Some(pr)
      | Tile(_)
      | Grout(_)
      | Secondary(_) => None
      }
    )
    |> Option.value_exn;
  let check_piece = (label, piece) => {
    check(
      bool,
      label ++ " is found in measured map",
      true,
      Measured.find_p_opt(piece, measured)
      == Some(Measured.find_p(piece, measured)),
    );
    check(
      bool,
      label ++ " is absent from empty map",
      true,
      Measured.find_p_opt(piece, Measured.empty) == None,
    );
  };
  check_piece("secondary", Secondary(secondary));
  check_piece("grout", Grout(grout));
  check_piece("tile", Tile(tile));
  check_piece("projector", Projector(projector));
  check(
    bool,
    "find_w agrees with find_p_opt",
    true,
    Some(Measured.find_w(secondary, measured))
    == Measured.find_p_opt(Secondary(secondary), measured),
  );
  check(
    bool,
    "find_g agrees with find_p_opt",
    true,
    Some(Measured.find_g(grout, measured))
    == Measured.find_p_opt(Grout(grout), measured),
  );
  check_raises(
    "find_w raises on missing secondary",
    Failure("find_w: id: " ++ Id.to_string(secondary.id)),
    () =>
    Measured.find_w(secondary, Measured.empty) |> ignore
  );
  check_raises(
    "find_g raises on missing grout",
    Failure("find_g: id: " ++ Id.to_string(grout.id)),
    () =>
    Measured.find_g(grout, Measured.empty) |> ignore
  );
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
      "extreme_measures raises on inconsistent shards",
      `Quick,
      extreme_measures_inconsistent_shards_raises,
    ),
    test_case(
      "click_in_selection handles missing pieces and raises on inconsistent shards",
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
  ],
);
