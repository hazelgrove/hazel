open Alcotest;
open Haz3lcore;
open Util.OptUtil.Syntax;

/* Move.jump_to_side_of_id builds the zipper the walk would reach when the
   piece is reached through tiles alone. It must be the same zipper, ids
   and all, as Move.jump_to_side_of_id_by_walking. */

let resolve = path =>
  List.find(
    [path, Filename.concat("../../..", path)],
    ~f=Stdlib.Sys.file_exists,
  )
  |> Option.value(~default=path);

let read_file = path => {
  let ic = Stdlib.open_in_bin(path);
  let s = Stdlib.really_input_string(ic, Stdlib.in_channel_length(ic));
  Stdlib.close_in(ic);
  s;
};

let slides = (~limit=Int.max_value, dir) => {
  let dir = resolve(dir);
  Stdlib.Sys.readdir(dir)
  |> Array.to_list
  |> List.filter(~f=f => Filename.check_suffix(f, ".hz"))
  |> List.sort(~compare=String.compare)
  |> List.filteri(~f=(i, _) => i < limit)
  |> List.map(~f=f => (f, read_file(Filename.concat(dir, f))));
};

/* Every piece id, in document order, including inside projectors (whose
   targets the direct path leaves to the walk). */
let rec ids = (seg: Segment.t): list(Id.t) =>
  List.concat_map(
    ~f=
      (p: Piece.t) =>
        [
          Piece.id(p),
          ...switch (p) {
             | Tile(t) => List.concat_map(t.children, ~f=ids)
             | Projector(pr) => ids([pr.syntax])
             | Grout(_)
             | Secondary(_) => []
             },
        ],
    seg,
  );

let rec nth_right = (n, z) =>
  n <= 0
    ? z
    : (
      switch (Zipper.move(Right, z)) {
      | Some(z) => nth_right(n - 1, z)
      | None => z
      }
    );

let agree = (name, text) =>
  switch (PersistentZipper.parse_text(~source=name, ~root=Exp, text)) {
  | None => fail(name ++ ": failed to parse")
  | Some(z0) =>
    let all = ids(Zipper.zip(z0));
    let n = List.length(all);
    /* ~15 targets a slide: each is checked against a full walk, which is
       the test's whole cost. */
    let step = max(1, n / 15);
    let targets = List.filteri(all, ~f=(i, _) => i mod step == 0);
    /* Two starting carets: the top, and part way down. */
    let starts = [z0, nth_right(n / 3, z0)];
    let checked = ref(0);
    let direct = ref(0);
    List.iter(
      ~f=
        z =>
          List.iter(
            ~f=
              id =>
                List.iter(
                  ~f=
                    (d: Util.Direction.t) => {
                      incr(checked);
                      switch (Move.jump_to_side_of_id_direct(d, z, id)) {
                      | None => ()
                      | Some(_) as fast =>
                        incr(direct);
                        let walked =
                          Move.jump_to_side_of_id_by_walking(d, z, id);
                        if (!Poly.equal(fast, walked)) {
                          fail(
                            sprintf(
                              "%s: %s side of %s differs",
                              name,
                              switch (d) {
                              | Left => "left"
                              | Right => "right"
                              },
                              Id.to_string(id),
                            ),
                          );
                        };
                      };
                    },
                  [Util.Direction.Left, Right],
                ),
            targets,
          ),
      starts,
    );
    (checked^, direct^);
  };

/* Sums the (checked, direct) counts of each slide. */
let over_slides = (f, slides) =>
  List.fold(
    slides,
    ~init=(0, 0),
    ~f=((c, d), (name, text)) => {
      let (c', d') = f(name, text);
      (c + c', d + d');
    },
  );

let slides_agree = (~limit=?, dir, ()) => {
  let (checked, direct) = over_slides(agree, slides(~limit?, dir));
  check(bool, "some targets", true, checked > 0);
  /* The control: most jumps took the direct path, so the comparison is of
     it and not only of the walk against itself. */
  check(bool, "direct path taken", true, direct * 2 > checked);
};

/* Single-token tiles are shards of their own, in document order. */
let rec single_shards = (seg: Segment.t): list((Id.t, int)) =>
  List.concat_map(
    ~f=
      (p: Piece.t) =>
        switch (p) {
        | Tile(t) =>
          (
            switch (t.shards) {
            | [idx] => [(t.id, idx)]
            | _ => []
            }
          )
          @ List.concat_map(t.children, ~f=single_shards)
        | Projector(pr) => single_shards([pr.syntax])
        | Grout(_)
        | Secondary(_) => []
        },
    seg,
  );

/* Move.jump_to_shard (collapsing a char-level selection) places the caret
   the same way; it must match Move.jump_to_shard_by_walking. */
let shards_agree = (name, text) =>
  switch (PersistentZipper.parse_text(~source=name, ~root=Exp, text)) {
  | None => fail(name ++ ": failed to parse")
  | Some(z0) =>
    let all = single_shards(Zipper.zip(z0));
    let n = List.length(all);
    let step = max(1, n / 15);
    let targets = List.filteri(all, ~f=(i, _) => i mod step == 0);
    let starts = [z0, nth_right(n / 3, z0)];
    let checked = ref(0);
    let direct = ref(0);
    List.iter(
      ~f=
        z =>
          List.iter(
            ~f=
              ((id, idx)) => {
                incr(checked);
                switch (Move.jump_to_shard_direct(z, id, idx)) {
                | None => ()
                | Some(_) as fast =>
                  incr(direct);
                  if (!
                        Poly.equal(
                          fast,
                          Move.jump_to_shard_by_walking(z, id, idx),
                        )) {
                    fail(
                      sprintf(
                        "%s: shard %d of %s differs",
                        name,
                        idx,
                        Id.to_string(id),
                      ),
                    );
                  };
                };
              },
            targets,
          ),
      starts,
    );
    (checked^, direct^);
  };

let slides_shards_agree = (dir, ()) => {
  let (checked, direct) = over_slides(shards_agree, slides(dir));
  check(bool, "some targets", true, checked > 0);
  check(bool, "direct path taken", true, direct * 2 > checked);
};

/* Select.shard_range selects a term's sibling run directly. From the end
   of the program the walk reaches every term's left extreme, so there the
   two must agree. */
let ranges_agree = (name, text) =>
  switch (PersistentZipper.parse_text(~source=name, ~root=Exp, text)) {
  | None => fail(name ++ ": failed to parse")
  | Some(z0) =>
    let term_data = MakeTerm.from_zip_for_sem(z0, ~root=Exp).term_data;
    let all =
      Id.Map.to_alist(term_data)
      |> List.filter_map(~f=((id, _)) =>
           TermData.extremes_shards(id, term_data)
         );
    let step = max(1, List.length(all) / 15);
    let targets = List.filteri(all, ~f=(i, _) => i mod step == 0);
    let z = Zipper.caret_to_end(z0);
    let z_start = Zipper.caret_to_start(z0);
    let direct =
      List.count(targets, ~f=((l, r)) => {
        /* the range is to the right of the caret: only the direct path
           finds it, and it must be what the walk finds from the end */
        switch (Select.shard_range_direct(l, r, z_start)) {
        | None => false
        | Some(_) as from_start =>
          if (!Poly.equal(from_start, Select.shard_range_by_walking(l, r, z))) {
            fail(
              sprintf(
                "%s: range from %s differs",
                name,
                Id.to_string(Piece.id(l)),
              ),
            );
          };
          true;
        }
      });
    (List.length(targets), direct);
  };

let slides_ranges_agree = (dir, ()) => {
  let (checked, direct) = over_slides(ranges_agree, slides(dir));
  check(bool, "some targets", true, checked > 0);
  /* whether a range goes direct doesn't depend on the caret, so this asks
     that over half the targets go direct */
  check(bool, "direct path taken", true, direct * 2 > checked);
};

/* The direct paths apply to single-token tiles outside projectors; a fast
   path that always fell back to the walk would fail here. */
let direct_paths_apply = () => {
  let text = "let f = fun x -> (x + [1, (2)]) in f(3)";
  switch (PersistentZipper.parse_text(~source="direct", ~root=Exp, text)) {
  | None => fail("failed to parse")
  | Some(z0) =>
    let shards = single_shards(Zipper.zip(z0));
    check(bool, "some single-token tiles", true, List.length(shards) > 3);
    List.iter(
      shards,
      ~f=((id, idx)) => {
        check(
          bool,
          "jump_to_side_of_id_direct applies",
          true,
          Option.is_some(Move.jump_to_side_of_id_direct(Left, z0, id)),
        );
        check(
          bool,
          "jump_to_shard_direct applies",
          true,
          Option.is_some(Move.jump_to_shard_direct(z0, id, idx)),
        );
      },
    );
    let term_data = MakeTerm.from_zip_for_sem(z0, ~root=Exp).term_data;
    let single_tile_ranges =
      Id.Map.to_alist(term_data)
      |> List.filter_map(~f=((id, _)) =>
           switch (TermData.extreme_ids(id, term_data)) {
           | Some((lid, rid)) when Id.equal(lid, rid) =>
             TermData.extremes_shards(id, term_data)
           | _ => None
           }
         );
    check(
      bool,
      "some single-tile terms",
      true,
      List.length(single_tile_ranges) > 3,
    );
    List.iter(single_tile_ranges, ~f=((l, r)) =>
      check(
        bool,
        "shard_range_direct applies",
        true,
        Option.is_some(Select.shard_range_direct(l, r, z0)),
      )
    );
  };
};

/* A term bounded by a single tile: Select.tile is shard_range's direct
   result from every caret. The walk fallback selects it whole too, from
   every caret at or right of the tile's left edge (inside it included):
   the walk first finds the tile with the caret at its left edge, and then
   finds it from every later caret. */
let single_tile_terms = () => {
  let text = "let f = fun x -> (x + [1, (2)]) in f(3)";
  switch (PersistentZipper.parse_text(~source="single", ~root=Exp, text)) {
  | None => fail("failed to parse")
  | Some(z0) =>
    let term_data = MakeTerm.from_zip_for_sem(z0, ~root=Exp).term_data;
    let targets =
      Id.Map.to_alist(term_data)
      |> List.filter_map(~f=((id, _)) =>
           switch (TermData.extreme_ids(id, term_data)) {
           | Some((lid, rid)) when Id.equal(lid, rid) =>
             Option.map(TermData.extremes_shards(id, term_data), ~f=lr =>
               (lid, lr)
             )
           | _ => None
           }
         );
    let rec carets = (acc, z) =>
      switch (Move.local(ByToken, Right, z)) {
      | Some(z') => carets([z', ...acc], z')
      | None => List.rev(acc)
      };
    let z_start = Zipper.caret_to_start(z0);
    List.iter(
      targets,
      ~f=((lid, (l, r))) => {
        let found = ref(false);
        List.iter(
          carets([z_start], z_start),
          ~f=z => {
            let whole = Select.tile(lid, z);
            if (Option.is_none(whole)) {
              fail("Select.tile missed the tile");
            };
            if (!Poly.equal(Select.shard_range(l, r, z), whole)) {
              fail("direct range differs from Select.tile");
            };
            switch (Select.shard_range_by_walking(l, r, z)) {
            | None when found^ => fail("walk lost the tile further right")
            | None => ()
            | Some(_) as w =>
              if (! found^) {
                switch (snd(z.relatives.siblings)) {
                | [p, ..._] when Id.equal(Piece.id(p), lid) => ()
                | _ =>
                  fail("walk first found the tile away from its left edge")
                };
              };
              found := true;
              if (!Poly.equal(w, whole)) {
                fail("walked range differs from Select.tile");
              };
            };
          },
        );
        check(bool, "the walk finds it from the end", true, found^);
      },
    );
    check(bool, "some targets", true, List.length(targets) > 3);
  };
};

/* Repositioning the caret keeps the editor's refractors: a jump that
   rebuilt the zipper from the program alone would drop this probe. */
let jump_keeps_refractors = () =>
  switch (
    PersistentZipper.parse_text(
      ~source="refractors",
      ~root=Exp,
      "let f = fun x -> x + 1 in f(3)",
    )
  ) {
  | None => fail("failed to parse")
  | Some(z0) =>
    let targets = ids(Zipper.zip(z0));
    let z =
      Zipper.add_manual(List.nth_exn(targets, 0), Probe, z0)
      |> Zipper.caret_to_end;
    check(
      bool,
      "the probe is set",
      false,
      Poly.equal(z.refractors, Zipper.Refractor.init),
    );
    List.iter(
      targets,
      ~f=id => {
        switch (Zipper.unzip_to_id(~side=Left, id, z)) {
        | Some(placed) =>
          check(
            bool,
            "unzip_to_id keeps refractors",
            true,
            Poly.equal(placed.refractors, z.refractors),
          )
        | None => fail("unzip_to_id missed a piece outside projectors")
        };
        switch (Move.jump_to_side_of_id(Right, z, id)) {
        | Some(moved) =>
          check(
            bool,
            "jump_to_side_of_id keeps refractors",
            true,
            Poly.equal(moved.refractors, z.refractors),
          )
        | None => fail("jump_to_side_of_id missed a piece")
        };
      },
    );
  };

/* Selecting a comma selects the parens around its tuple: Comma's select
   role rounds up to a TupleContainer parent. This fails if Parens were
   Plain. */
let comma_selects_parens = () =>
  switch (
    PersistentZipper.parse_text(~source="comma", ~root=Exp, "f((1, 2))")
  ) {
  | None => fail("failed to parse")
  | Some(z0) =>
    let rec find = (f, seg: Segment.t): option(Tile.t) =>
      List.find_map(seg, ~f=(p: Piece.t) =>
        switch (p) {
        | Tile(t) when f(t.form) => Some(t)
        | Tile(t) => List.find_map(t.children, ~f=find(f))
        | Grout(_)
        | Secondary(_)
        | Projector(_) => None
        }
      );
    let tile = form =>
      switch (find(Poly.equal(Form.Compound(form)), Zipper.zip(z0))) {
      | Some(t) => t
      | None => fail("missing " ++ Form.show_family(form))
      };
    let comma = tile(Comma);
    let parens = tile(Parens);
    /* The caret beside the comma that indicates it. */
    let indicating =
      List.filter_map(
        [Util.Direction.Left, Right],
        ~f=d => {
          let* z = Move.jump_to_side_of_id(d, z0, comma.id);
          let* {piece, _} = Indicated.for_decoration(z);
          Id.equal(Piece.id(piece), comma.id) ? Some(z) : None;
        },
      );
    check(
      bool,
      "a caret indicates the comma",
      true,
      !List.is_empty(indicating),
    );
    List.iter(indicating, ~f=z =>
      check(
        bool,
        "the comma's term is the parens",
        true,
        Poly.equal(Select.current_term_id(z), Some(parens.id)),
      )
    );
  };

let tests = (
  "Move.JumpToId",
  [
    test_case(
      "a comma's term is the parens around its tuple",
      `Quick,
      comma_selects_parens,
    ),
    test_case(
      "direct paths apply to single-token tiles",
      `Quick,
      direct_paths_apply,
    ),
    test_case(
      "jumps keep the editor's refractors",
      `Quick,
      jump_keeps_refractors,
    ),
    test_case(
      "single-tile terms: Select.tile is the range",
      `Quick,
      single_tile_terms,
    ),
    test_case(
      "reference slides: direct jump is the walk",
      `Slow,
      slides_agree("hazel-programs/docs/reference"),
    ),
    test_case(
      "B2T2 slides (first five): direct jump is the walk",
      `Slow,
      slides_agree(~limit=5, "hazel-programs/docs/b2t2"),
    ),
    test_case(
      "reference slides: direct shard jump is the walk",
      `Slow,
      slides_shards_agree("hazel-programs/docs/reference"),
    ),
    test_case(
      "reference slides: direct term range is the walk",
      `Slow,
      slides_ranges_agree("hazel-programs/docs/reference"),
    ),
  ],
);
