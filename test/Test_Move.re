open Alcotest;
open Haz3lcore;

/* Move.jump_to_side_of_id_direct builds the zipper the walk would reach
   when the piece is reached through tiles alone. Wherever it returns Some,
   it must be the same zipper, ids and all, as
   Move.jump_to_side_of_id_by_walking. Each comparison below returns
   (checked, direct): calls made, and how many the direct path handled, so
   a direct path that always returned None would fail the control. */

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
    let hits = ref(0);
    List.iter(
      ~f=
        z =>
          List.iter(
            ~f=
              id =>
                List.iter(
                  ~f=
                    (d: Util.Direction.t) => {
                      let direct = Move.jump_to_side_of_id_direct(d, z, id);
                      let fast = Move.jump_to_side_of_id(d, z, id);
                      let walked =
                        Move.jump_to_side_of_id_by_walking(d, z, id);
                      incr(checked);
                      if (Option.is_some(direct)) {
                        incr(hits);
                      };
                      if (Option.is_some(direct)
                          && !Poly.equal(direct, walked)
                          || !Poly.equal(fast, walked)) {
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
                    },
                  [Util.Direction.Left, Right],
                ),
            targets,
          ),
      starts,
    );
    (checked^, hits^);
  };

/* The control: most calls took the direct path, so the comparison is of it
   and not only of the walk against itself. */
let direct_path_taken = ((checked, hits)) => {
  check(bool, "some targets", true, checked > 0);
  check(bool, "direct path taken", true, hits * 2 > checked);
};

let sum =
  List.fold(~init=(0, 0), ~f=((c, h), (c', h')) => (c + c', h + h'));

let slides_agree = (~limit=?, dir, ()) =>
  slides(~limit?, dir)
  |> List.map(~f=((name, text)) => agree(name, text))
  |> sum
  |> direct_path_taken;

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

/* Move.jump_to_shard_direct (collapsing a char-level selection) places the
   caret the same way; it must match Move.jump_to_shard_by_walking. */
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
    let hits = ref(0);
    List.iter(
      ~f=
        z =>
          List.iter(
            ~f=
              ((id, idx)) => {
                let direct = Move.jump_to_shard_direct(z, id, idx);
                let walked = Move.jump_to_shard_by_walking(z, id, idx);
                incr(checked);
                if (Option.is_some(direct)) {
                  incr(hits);
                };
                if (Option.is_some(direct)
                    && !Poly.equal(direct, walked)
                    || !Poly.equal(Move.jump_to_shard(z, id, idx), walked)) {
                  fail(
                    sprintf(
                      "%s: shard %d of %s differs",
                      name,
                      idx,
                      Id.to_string(id),
                    ),
                  );
                };
              },
            targets,
          ),
      starts,
    );
    (checked^, hits^);
  };

let slides_shards_agree = (dir, ()) =>
  slides(dir)
  |> List.map(~f=((name, text)) => shards_agree(name, text))
  |> sum
  |> direct_path_taken;

/* Select.shard_range_direct selects a term's sibling run directly. From
   the end of the program the walk reaches every term's left extreme, so
   there the two must agree. */
let ranges_agree = (name, text) =>
  switch (PersistentZipper.parse_text(~source=name, ~root=Exp, text)) {
  | None => fail(name ++ ": failed to parse")
  | Some(z0) =>
    let term_data = MakeTerm.from_zip_for_sem(z0, ~root=Exp).term_data;
    let all =
      Id.Map.bindings(term_data)
      |> List.filter_map(~f=((id, _)) =>
           TermData.extremes_shards(id, term_data)
         );
    let step = max(1, List.length(all) / 15);
    let targets = List.filteri(all, ~f=(i, _) => i mod step == 0);
    let z = Zipper.caret_to_end(z0);
    let z_start = Zipper.caret_to_start(z0);
    let checked = ref(0);
    let hits = ref(0);
    List.iter(
      ~f=
        ((l, r)) => {
          let walked = Select.shard_range_by_walking(l, r, z);
          let from_start = Select.shard_range_direct(l, r, z_start);
          let from_end = Select.shard_range_direct(l, r, z);
          checked := checked^ + 2;
          hits :=
            hits^ + List.count([from_start, from_end], ~f=Option.is_some);
          /* the range is to the right of the caret: only the direct path
             finds it, and it must be what the walk finds from the end */
          if (Option.is_some(from_start)
              && Option.is_some(walked)
              && !Poly.equal(from_start, walked)) {
            fail(
              sprintf(
                "%s: range right of caret from %s differs",
                name,
                Id.to_string(Piece.id(l)),
              ),
            );
          };
          if (Option.is_some(from_end)
              && !Poly.equal(from_end, walked)
              || !Poly.equal(Select.shard_range(l, r, z), walked)) {
            fail(
              sprintf(
                "%s: range from %s differs",
                name,
                Id.to_string(Piece.id(l)),
              ),
            );
          };
        },
      targets,
    );
    (checked^, hits^);
  };

let slides_ranges_agree = (dir, ()) =>
  slides(dir)
  |> List.map(~f=((name, text)) => ranges_agree(name, text))
  |> sum
  |> direct_path_taken;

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
      Id.Map.bindings(term_data)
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

/* Zipper.caret_to_id places the caret where unzip_to_id does on the
   zipped program, but keeps the editor's refractors (probes, ephemeral
   replace), which unzip_to_id resets to Refractor.init. */
let caret_to_id_keeps_refractors = () => {
  let text = "let f = fun x -> (x + [1, (2)]) in f(3)";
  switch (PersistentZipper.parse_text(~source="refr", ~root=Exp, text)) {
  | None => fail("failed to parse")
  | Some(z0) =>
    let all = ids(Zipper.zip(z0));
    let z =
      Zipper.update_refractors(nth_right(2, z0), r =>
        {
          ...r,
          pending_probe_cursor: Some(all),
        }
      );
    check(
      bool,
      "refractors are not init",
      false,
      Poly.equal(z.refractors, Zipper.Refractor.init),
    );
    List.iter(all, ~f=id =>
      List.iter(
        [Util.Direction.Left, Right],
        ~f=side => {
          let fresh = Zipper.unzip_to_id(~side, id, Zipper.zip(z));
          switch (Zipper.caret_to_id(~side, id, z), fresh) {
          | (Some(placed), Some(fresh)) =>
            if (!Poly.equal(placed.refractors, z.refractors)) {
              fail("caret_to_id dropped the refractors");
            };
            if (!Poly.equal(placed.relatives, fresh.relatives)) {
              fail("caret_to_id placed the caret elsewhere");
            };
          | (None, None) => ()
          | _ => fail("caret_to_id and unzip_to_id disagree on finding it")
          };
        },
      )
    );
  };
};

let tests = (
  "Move.JumpToId",
  [
    test_case(
      "caret_to_id keeps the refractors",
      `Quick,
      caret_to_id_keeps_refractors,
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
