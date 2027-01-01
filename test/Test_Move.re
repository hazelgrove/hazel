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

let slides = (~limit=Int.max_value, dir) => {
  let dir = resolve(dir);
  Stdlib.Sys.readdir(dir)
  |> Array.to_list
  |> List.filter(~f=f => Filename.check_suffix(f, ".hz"))
  |> List.sort(~compare=String.compare)
  |> List.filteri(~f=(i, _) => i < limit)
  |> List.map(~f=f => (f, In_channel.read_all(Filename.concat(dir, f))));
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
    |> List.sum((module Int), ~f=((name, text)) => agree(name, text));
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

let tests = (
  "Move.JumpToId",
  [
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

let clicks = {
  open QCheck.Gen;
  let lists = {
    let* sep = oneof_list([", ", ",\n", ", , ", ", ?, "]);
    let+ n = int_range(1, 16);
    EditorWork.items(~sep, "let xs = [", "] in\nxs", n);
  };
  let* text = Test_EditSequence.source(~slide=lists, ());
  let* select = bool;
  let* first = Test_EditSequence.point(text);
  let+ second = Test_EditSequence.point(text);
  (text, select, first, second);
};

/* Each click leaves exactly the zipper reached by walking character by character. */
let clicks_agree = ((text, select, first, second)) => {
  let z = Parser.to_zipper(~root=Exp, text) |> Option.value_exn;
  let measured = CachedSyntax.init(z).measured;
  let z =
    select ? Select.local(ByToken, Left, z) |> Option.value(~default=z) : z;
  let agrees = (z, goal) => {
    let walked =
      Zipper.do_towards_point(~measured, Move.local(ByChar), goal, z)
      |> Option.value(~default=z);
    let clicked = Move.to_point(~measured, ~goal, z) |> Option.value_exn;
    if (!Poly.equal(walked, clicked)) {
      failf("click at %s differs from the walk", Util.Point.show(goal));
    };
    clicked;
  };
  ignore(agrees(agrees(z, first), second));
  true;
};

let show_clicks = ((text, select, first, second)) =>
  sprintf(
    "%S%s at %s then %s",
    text,
    select ? " after selecting left" : "",
    Util.Point.show(first),
    Util.Point.show(second),
  );

let point_tests = (
  "Move.ToPoint",
  QuickAndSlow.law(
    ~quick=12,
    ~count=300,
    "clicks agree with the character walk",
    QCheck.make(~print=show_clicks, clicks),
    clicks_agree,
  ),
);
