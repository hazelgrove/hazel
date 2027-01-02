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

/* --- To the start and the end --- */

/* Move.to_extreme and Select.to_extreme build what walking a token at a time
   reaches. The walks, as Move(Start), Move(End) and Select(Resize(Start | End))
   were: */

let walk = Test_SelectionEdits.walk;

let by_walking: list((Action.t, Zipper.t => Zipper.t)) = [
  (Move(Start), z => walk(Move.local(ByToken, Left), Zipper.unselect(z))),
  (Move(End), z => walk(Move.local(ByToken, Right), Zipper.unselect(z))),
  (Select(Resize(Start)), walk(Select.local(ByToken, Left))),
  (Select(Resize(End)), walk(Select.local(ByToken, Right))),
];

let programs =
  Array.append(
    Test_SelectionEdits.programs,
    [|
      "a",
      "",
      "# only a comment #",
      "\n  let x = 1 in\n  x  \n",
      "\"one string\"",
      "(((abc, def)))",
      "fun (abc, def) -> case abc | def => ghi end",
    |],
  );

/* Carets inside tokens and selections of every kind, made last. */
let select_actions = (n: int): list(Action.t) => {
  let d: Util.Direction.t = n mod 2 == 0 ? Left : Right;
  let k = n / 2;
  let times = (a: Action.t) =>
    List.init(1 + k / 8 mod (k mod 3 == 0 ? 30 : 4), ~f=_ => a);
  switch (k mod 8) {
  | 0 => times(Move(Local(d, ByToken)))
  | 1 => times(Move(Local(d, ByChar)))
  | 2 => times(Select(Resize(Local(d, ByToken))))
  | 3
  | 4 => times(Select(Resize(Local(d, ByChar))))
  | 5 => times(Select(Resize(Local(d, BySmart))))
  | 6 => [Select(All)]
  | _ => [Select(Resize(Util.Direction.equal(d, Left) ? Start : End))]
  };
};

/* Direct Move(Start | End) and Select(Resize(Start | End)) must reach the
   same zipper as walking a token at a time. Only action dispatch updates
   the pending comment inverse, which the local token walk never sees. */
let extreme_matches_walk = (z: Zipper.t): option(string) => {
  let perform =
    Test_Editing.perform_from(~settings=Test_RoundtripFuzz.settings, z);
  List.find_map(
    by_walking,
    ~f=((action, walked)) => {
      let direct =
        switch (perform(action)) {
        | Ok(result) => result
        | Error(err) =>
          QCheck.Test.fail_reportf(
            "extreme_matches_walk: %s failed: %s",
            Action.show(action),
            Action.Failure.show(err),
          )
        };
      let expected = walked(z);
      if (Poly.equal(
            direct,
            {
              ...expected,
              reversal: direct.reversal,
            },
          )) {
        None;
      } else {
        Some(
          Printf.sprintf(
            "extreme_matches_walk (%s): `%s`\n direct: %s\n walked: %s",
            Action.show(action),
            Test_Editing.printer(z),
            Zipper.show(direct),
            Zipper.show(expected),
          ),
        );
      };
    },
  );
};

let ends_where_walking_does =
  QuickAndSlow.law(
    ~quick=10,
    ~count=600,
    "to the start or the end as walking there does",
    QCheck.(
      triple(
        int_bound(Array.length(programs) - 1),
        EditorKeys.walk(~min=0, ~max=8, EditorKeys.burst),
        list_size(Gen.int_range(0, 5), int_bound(1000000)),
      )
      |> set_print(((start, edits, selects)) =>
           Printf.sprintf(
             "program %d, edits [%s], selects [%s]",
             start,
             String.concat(~sep="; ", List.map(~f=Action.show, edits)),
             String.concat(~sep="; ", List.map(~f=string_of_int, selects)),
           )
         )
    ),
    ((start, edits, selects)) => {
      let z =
        String.equal(programs[start], "")
          ? Zipper.init()
          : Option.value_exn(Parser.to_zipper(~root=Exp, programs[start]));
      let actions = edits @ List.concat_map(~f=select_actions, selects);
      let z = List.fold_left(~f=Test_RoundtripFuzz.apply, ~init=z, actions);
      switch (extreme_matches_walk(z)) {
      | None => true
      | Some(msg) => QCheck.Test.fail_report(msg)
      };
    },
  );

/* An inner focus on a closing shard must not leave a missing delimiter. */
let check_closing_shard = (name, actions) => {
  let z =
    Test_Editing.parse_text(name)
    |> Zipper.caret_to_start
    |> Test_Editing.perform(_, actions);
  check(bool, "inner focus", true, !Poly.equal(z.caret, Outer));
  List.iter(
    [
      (Action.Start, Util.Direction.Left, Move.to_start),
      (End, Right, Move.to_end),
    ],
    ~f=((action, d, jump)) => {
      let step = Move.local(ByToken, d);
      let direct = Test_Editing.perform(z, [Move(action)]);
      check(
        bool,
        name ++ " action agrees with walking",
        true,
        Poly.equal(direct, walk(step, Zipper.unselect(z))),
      );
      check(
        bool,
        name ++ " no missing shard",
        false,
        Zipper.equal_caret(direct.caret, Outer)
        && Option.is_some(Zipper.missing_shards_hd(direct)),
      );
      check(
        bool,
        name ++ " direct jump agrees with walking",
        true,
        Poly.equal(jump(z), walk(step, z)),
      );
    },
  );
};

let inner_end_reassembles = () => {
  check_closing_shard(
    "test 1 end",
    List.init(8, ~f=_ => Action.Select(Resize(Local(Right, ByChar)))),
  );
  check_closing_shard(
    "case x | 1 => 2 end",
    List.init(16, ~f=_ => Action.Move(Local(Right, ByChar)))
    @ [Action.Select(Resize(Local(Right, ByChar)))],
  );
  check_closing_shard(
    "(test 1 end) + 1",
    [Action.Move(Local(Right, ByChar))]
    @ List.init(8, ~f=_ => Action.Select(Resize(Local(Right, ByChar)))),
  );
  /* Inner-anchored selections keep the anchor shard disassembled when
     extending to the start or end (seed 11 caught this on `else`). */
  List.iter(
    [
      "if x then 1 e¦l§se 2",
      "if x then 1 e§l¦se 2",
      "a§b¦c + 1",
      "a¦b§c + 1",
      "ab§c 1¦ + 2",
    ],
    ~f=src => {
      let z = Test_Editing.parse_zipper(src);
      switch (extreme_matches_walk(z)) {
      | None => ()
      | Some(msg) => fail(msg)
      };
    },
  );
};

/* Extending or reversing a range anchored inside a nested token must
   reach the same zipper as walking, even across a complete tile. */
let inner_anchor_matches_walk = () => {
  let start = Test_Editing.parse_with_caret("(1, 2) + (a¦bc) + (3, 4)");
  check(bool, "inside the name", true, !Poly.equal(start.caret, Outer));
  List.iter(
    [Util.Direction.Left, Right],
    ~f=d => {
      let resize = Action.Select(Resize(Local(d, ByToken)));
      List.iter(
        [[resize], [resize, resize]],
        ~f=actions => {
          let z = Test_Editing.perform(start, actions);
          check(bool, "outer focus", true, Poly.equal(z.caret, Outer));
          check(
            bool,
            "fixed anchor",
            true,
            Poly.equal(z.selection.anchor_caret, start.caret),
          );
          switch (extreme_matches_walk(z)) {
          | None => ()
          | Some(msg) => fail(msg)
          };
        },
      );
    },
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
    ...ends_where_walking_does
       @ [
         test_case(
           "extend and reverse from an inner anchor across tiles",
           `Quick,
           inner_anchor_matches_walk,
         ),
         test_case(
           "to_start/to_end reassemble closing shard after Inner selection",
           `Quick,
           inner_end_reassembles,
         ),
       ],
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
