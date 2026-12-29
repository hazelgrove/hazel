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

let walk = Zipper.do_to_extreme;

/* A caret inside a token is found again after unselecting by going to the
   start and stepping to it. */
let unselect_by_walking = (z: Zipper.t): Zipper.t =>
  if (Selection.is_empty(z.selection)) {
    z;
  } else {
    let locator =
      Move.inner_locator_of_piece(Selection.focus_piece(z.selection));
    let target_caret = z.caret;
    let z = Zipper.directional_unselect(z.selection.focus, z);
    switch (locator, target_caret) {
    | (Some(Shard(id, shard)), Inner(_)) =>
      let at_target = ((_, r): Zipper.neighbors) =>
        switch (r) {
        | Some(Piece.Tile({ shards: [s], _ } as t)) =>
          Id.equal(t.id, id) && s == shard
        | _ => false
        };
      let start = walk(Move.local(ByToken, Left), z);
      let found =
        at_target(Zipper.generalized_neighbors(start))
          ? Some(start)
          : Zipper.do_until(Move.local(ByToken, Right), at_target, start);
      Zipper.Caret.set(target_caret, Option.value(found, ~default=z));
    | _ => Move.canonicalize_inner_unselect(~locator, ~target_caret, z)
    };
  };

let by_walking: list((Action.t, Zipper.t => Zipper.t)) = [
  (
    Move(Start),
    z => walk(Move.local(ByToken, Left), unselect_by_walking(z)),
  ),
  (
    Move(End),
    z => walk(Move.local(ByToken, Right), unselect_by_walking(z)),
  ),
  (Select(Resize(Start)), walk(Select.local(Left))),
  (Select(Resize(End)), walk(Select.local(Right))),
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
   exact same zipper as walking a token at a time. */
let extreme_matches_walk = (z: Zipper.t): option(string) =>
  List.find_map(
    by_walking,
    ~f=((action, walked)) => {
      let direct = Test_RoundtripFuzz.apply(z, action);
      let expected = walked(z);
      if (Poly.equal(direct, expected)) {
        None;
      } else {
        let show_z = (z: Zipper.t) =>
          Zipper.show({
            ...z,
            refractors: Refractors.init,
          });
        Some(
          Printf.sprintf(
            "extreme_matches_walk (%s): `%s`\n direct: %s\n walked: %s",
            Action.show(action),
            Test_Editing.printer(z),
            show_z(direct),
            show_z(expected),
          ),
        );
      };
    },
  );

let ends_where_walking_does =
  QuickAndSlow.law(
    ~quick=30,
    ~count=600,
    "to the start or the end as walking there does",
    QCheck.(
      triple(
        int_bound(Array.length(programs) - 1),
        list_size(Gen.int_range(0, 8), int_bound(1000000)),
        list_size(Gen.int_range(0, 5), int_bound(1000000)),
      )
      |> set_print(((start, edits, selects)) =>
           Printf.sprintf(
             "program %d, edits [%s], selects [%s]",
             start,
             String.concat(~sep="; ", List.map(~f=string_of_int, edits)),
             String.concat(~sep="; ", List.map(~f=string_of_int, selects)),
           )
         )
    ),
    ((start, edits, selects)) => {
      let z =
        String.equal(programs[start], "")
          ? Zipper.init()
          : Option.value_exn(Parser.to_zipper(~root=Exp, programs[start]));
      let actions =
        List.map(~f=Test_RoundtripFuzz.wide_action_of, edits)
        @ List.concat_map(~f=select_actions, selects);
      let z = List.fold_left(~f=Test_RoundtripFuzz.apply, ~init=z, actions);
      switch (extreme_matches_walk(z)) {
      | None => true
      | Some(msg) => QCheck.Test.fail_report(msg)
      };
    },
  );

let inner_end_reassembles = () => {
  let apply = Test_RoundtripFuzz.apply;
  let from_start = (prog, actions) => {
    let z0 =
      Option.value_exn(Parser.to_zipper(~root=Exp, prog))
      |> Zipper.caret_to_start;
    List.fold_left(~init=z0, ~f=apply, actions);
  };
  let check_case = (name, z) => {
    let direct_start = apply(z, Move(Start));
    let walked_start =
      walk(Move.local(ByToken, Left), unselect_by_walking(z));
    check(
      bool,
      name ++ ": Move(Start) matches walk",
      true,
      Poly.equal(direct_start, walked_start),
    );
    check(
      bool,
      name ++ ": Move(Start) has no bogus missing shard",
      false,
      Zipper.can_put_down(direct_start),
    );
    let direct_end = apply(z, Move(End));
    let walked_end =
      walk(Move.local(ByToken, Right), unselect_by_walking(z));
    check(
      bool,
      name ++ ": Move(End) matches walk",
      true,
      Poly.equal(direct_end, walked_end),
    );
    check(
      bool,
      name ++ ": Move(End) has no bogus missing shard",
      false,
      Zipper.can_put_down(direct_end),
    );
    check(
      bool,
      name ++ ": Move.to_start matches walk",
      true,
      Poly.equal(Move.to_start(z), walk(Move.local(ByToken, Left), z)),
    );
    check(
      bool,
      name ++ ": Move.to_end matches walk",
      true,
      Poly.equal(Move.to_end(z), walk(Move.local(ByToken, Right), z)),
    );
  };
  check_case(
    "test 1 end",
    from_start(
      "test 1 end",
      List.init(8, ~f=_ => Action.Select(Resize(Local(Right, ByChar)))),
    ),
  );
  check_case(
    "case x | 1 => 2 end",
    from_start(
      "case x | 1 => 2 end",
      List.init(16, ~f=_ => Action.Move(Local(Right, ByChar)))
      @ [Action.Select(Resize(Local(Right, ByChar)))],
    ),
  );
  check_case(
    "(test 1 end) + 1",
    from_start(
      "(test 1 end) + 1",
      [Action.Move(Local(Right, ByChar))]
      @ List.init(8, ~f=_ => Action.Select(Resize(Local(Right, ByChar)))),
    ),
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
           "to_start/to_end reassemble closing shard after Inner selection",
           `Quick,
           inner_end_reassembles,
         ),
       ],
  ],
);
