open Alcotest;
open Haz3lcore;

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
    List.iter(
      ~f=
        z =>
          List.iter(
            ~f=
              id =>
                List.iter(
                  ~f=
                    (d: Util.Direction.t) => {
                      let fast = Move.jump_to_side_of_id(d, z, id);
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
                    },
                  [Util.Direction.Left, Right],
                ),
            targets,
          ),
      starts,
    );
    List.length(targets);
  };

let slides_agree = (~limit=?, dir, ()) => {
  let before = Move.direct_jumps^;
  let checked =
    slides(~limit?, dir)
    |> List.fold(~init=0, ~f=(acc, (name, text)) => acc + agree(name, text));
  check(bool, "some targets", true, checked > 0);
  /* The control: most jumps took the direct path, so the comparison is of
     it and not only of the walk against itself. */
  check(
    bool,
    "direct path taken",
    true,
    Move.direct_jumps^ - before > checked,
  );
};

/* Move.to_point jumps to the first piece on a goal row more than
   Move.far_rows away before walking along it. It must land where the
   character walk alone does: rows in a deep body, a comment-only row and a
   closing-shard row (no piece starts there, so it walks), both ways. */
let far_program = {
  let body =
    List.init(70, ~f=i => sprintf("  let a%d = %d + x in\n", i, i))
    |> String.concat;
  "let f = fun x ->\n"
  ++ body
  ++ "  x\nin\n# a comment #\nlet g = (1,\n2) in\nf(g)";
};

let to_point_is_walk = () =>
  switch (PersistentZipper.parse_text(~source="far", ~root=Exp, far_program)) {
  | None => fail("far: failed to parse")
  | Some(z0) =>
    let measured = CachedSyntax.init(z0).measured;
    let at = (row, col): Measured.Point.t => {
      row,
      col,
    };
    let row_of = (z: Zipper.t) => Zipper.Caret.point(measured, z).row;
    let top = Move.to_start(z0);
    let bottom = Move.to_end(z0);
    let last = row_of(bottom);
    check(bool, "program is far", true, last > Move.far_rows + 20);
    let seg = Zipper.unselect_and_zip(z0);
    let starts_on = row =>
      Option.is_some(Move.piece_starting_on_row(~measured, ~row, seg));
    /* the control: a body row takes the jump; the comment row and the
       closing-shard row (`in`, after the body) do not */
    check(bool, "body row has a piece", true, starts_on(60));
    check(bool, "comment row has none", false, starts_on(last - 3));
    check(bool, "closing row has none", false, starts_on(last - 4));
    /* the jump lands on the goal row itself: `let g = (1,` starts a tile
       whose right side is on the row below */
    let jumped_row = row =>
      Move.jump_to_row(~measured, ~row, top) |> Option.map(~f=row_of);
    check(
      option(int),
      "jump to a split row",
      Some(last - 2),
      jumped_row(last - 2),
    );
    check(option(int), "jump to a body row", Some(60), jumped_row(60));
    check(
      option(int),
      "no jump to a comment row",
      None,
      jumped_row(last - 3),
    );
    let before = Move.direct_jumps^;
    List.iter(
      ~f=
        ((start, goal: Measured.Point.t)) => {
          let walked =
            Zipper.do_towards_point(
              ~measured,
              Move.local(ByChar),
              goal,
              start,
            )
            |> Option.value(~default=start);
          let fast = Move.to_point(~measured, ~goal, start);
          if (!Poly.equal(fast, Some(walked))) {
            fail(
              sprintf(
                "to_point to %d:%d from row %d differs from the walk",
                goal.row,
                goal.col,
                row_of(start),
              ),
            );
          };
        },
      [
        (top, at(60, 9)),
        (top, at(60, 0)),
        (top, at(60, 200)),
        (top, at(last - 1, 5)),
        (top, at(last - 2, 4)),
        (top, at(last - 3, 4)),
        (top, at(last - 4, 1)),
        (top, at(last, 1)),
        (bottom, at(3, 12)),
        (bottom, at(1, 2)),
        (bottom, at(0, 6)),
        (bottom, at(20, 200)),
      ],
    );
    /* far goals took the direct jump, not only the walk */
    check(bool, "direct jump taken", true, Move.direct_jumps^ > before);
  };

let tests = (
  "Move.JumpToId",
  [
    test_case(
      "to_point: a far jump lands where the walk does",
      `Quick,
      to_point_is_walk,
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
  ],
);
