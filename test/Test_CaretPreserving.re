open Alcotest;
open Haz3lcore;
open Util;
open Language;

/* CaretPreserving.transform must round-trip caret AND selection under
   an identity transform — including selections that abut the buffer
   end, where there is no right neighbor to track (formatting used to
   drop the selection and park the caret at buffer start). */

let roundtrip = (~name, init) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = Test_Editing.mk_zipper(init);
      let z = CaretPreserving.transform(z, Fn.id);
      check(string, name, init, Test_Editing.printer(z));
    },
  );

/* --- transform finds the place the walk would --- */

/* transform_by_walking is transform as it was before #3287's long lists
   showed it to be quadratic: it puts the caret back by moving there a token at
   a time, and grows the selection the same way. It says what transform must
   do, and the law below checks that they give the same zipper, ids and all. */

let rec move_to_start = (z: Zipper.t): Zipper.t =>
  switch (Move.local(ByToken, Left, z)) {
  | Some(z) => move_to_start(z)
  | None => z
  };

/* The last spot with a predecessor on its left. */
let move_to_predecessor =
    (z: Zipper.t, predecessor_ids: Id.Map.t(unit)): option(Zipper.t) => {
  let rec go = (z: Zipper.t, best: option(Zipper.t)): option(Zipper.t) => {
    let is_pred =
      z.relatives.siblings
      |> fst
      |> List.last
      |> Option.exists(~f=p => Id.Map.mem(predecessor_ids, Piece.id(p)));
    let best = is_pred ? Some(z) : best;
    switch (Move.local(ByToken, Right, z)) {
    | Some(z) => go(z, best)
    | None => best
    };
  };
  go(move_to_start(z), None);
};

/* A spot with the target ancestor in the ancestor stack, at the child index
   wanted, or else the highest one below it. */
let move_to_id_anc = (z: Zipper.t, (id, shard, child_idx)): option(Zipper.t) => {
  let child_of = (z: Zipper.t): option(int) =>
    List.find(z.relatives.ancestors, ~f=((a, _)) =>
      Id.equal(a.id, id)
      && Option.equal(Int.equal, List.hd(fst(a.shards)), shard)
    )
    |> Option.map(~f=((a: Ancestor.t, _)) => List.length(fst(a.children)));
  let rec go = (z: Zipper.t, best: option((int, Zipper.t))) => {
    let next = best =>
      switch (Move.local(ByToken, Right, z)) {
      | Some(z) => go(z, best)
      | None => Option.map(~f=snd, best)
      };
    switch (child_of(z)) {
    | Some(child) when child == child_idx => Some(z)
    | Some(child)
        when
          child < child_idx && Option.for_all(best, ~f=((c, _)) => child > c) =>
      next(Some((child, z)))
    | _ => next(best)
    };
  };
  go(move_to_start(z), None);
};

let move_to_id = (saved: CaretPreserving.saved, z: Zipper.t) => {
  let is_target = p => Id.equal(Piece.id(p), saved.id_init);
  let rec go = (z: Zipper.t): option(Zipper.t) => {
    let (found, needs_adjust) =
      switch (z.relatives.siblings) {
      | (_, [p, ..._]) when Direction.equal(saved.d_init, Right) => (
          is_target(p),
          false,
        )
      | ([_, ..._] as l, _) when Direction.equal(saved.d_init, Left) => (
          is_target(List.last_exn(l)),
          false,
        )
      | (_, [p, ..._]) when Zipper.equal_caret(saved.caret_init, Outer) => (
          is_target(p),
          true,
        )
      | _ => (false, false)
      };
    found
      ? needs_adjust ? Move.local(ByToken, Left, z) : Some(z)
      : Option.bind(Move.local(ByToken, Right, z), ~f=go);
  };
  go(z);
};

let reposition_by_walking =
    (saved: CaretPreserving.saved, z: Zipper.t): (Zipper.t, bool) =>
  switch (move_to_id(saved, z)) {
  | Some(z) => (
      {
        ...z,
        caret: saved.caret_init,
      },
      true,
    )
  | None =>
    let z =
      switch (move_to_predecessor(z, saved.predecessor_ids)) {
      | Some(z) => z
      | None =>
        List.find_map(saved.ancestor_ids, ~f=move_to_id_anc(z))
        |> Option.value(~default=z)
      };
    (z, false);
  };

/* Grow from the cursor's edge toward the far endpoint. */
let restore_selection_by_walking =
    (z: Zipper.t, anchor_info: CaretPreserving.selection_anchor_info)
    : Zipper.t => {
  let { focus, first, last, cursor_edge }: CaretPreserving.selection_anchor_info = anchor_info;
  let (grow_direction, target) =
    switch (cursor_edge) {
    | Right => (Direction.Left, first)
    | Left => (Direction.Right, last)
    };
  let edge_piece = (z: Zipper.t): option(Piece.t) =>
    switch (grow_direction) {
    | Left => List.hd(z.selection.content)
    | Right => List.last(z.selection.content)
    };
  let rec grow_to_target = (z: Zipper.t): Zipper.t =>
    switch (Zipper.select(grow_direction, z)) {
    | None => Zipper.unselect(z)
    | Some(z) =>
      switch (edge_piece(z)) {
      | Some(p) when CaretPreserving.piece_matches(p, target) =>
        Zipper.set_focus(z, focus)
      | _ => grow_to_target(z)
      }
    };
  grow_to_target(Zipper.set_focus(z, grow_direction));
};

let transform_by_walking = (z: Zipper.t, f: Segment.t => Segment.t): Zipper.t => {
  let saved = CaretPreserving.save_cursor(z);
  let new_seg = f(Zipper.unselect_and_zip(z));
  let (z, found_exact) =
    reposition_by_walking(
      saved,
      {
        ...Zipper.unzip(~direction=Left, new_seg),
        refractors: z.refractors,
      },
    );
  switch (saved.selection) {
  | Some(anchor_info) when found_exact =>
    restore_selection_by_walking(z, anchor_info)
  | _ => z
  };
};

let programs = [|
  "let x = 1 in x + 2",
  "[1, 2, 3, 4, 5]",
  "(a=1, b=(2, \"three\"), c=[])",
  "let f : Int -> Int =\n  fun x ->\n    x + 1\nin\n# call it #\nf(2)",
  "case xs\n| [] => 0\n| x::_ => x # first #\nend",
  "type T = + A(Int) + B in\nlet t : T = A(1) in t",
  "if a then (b, c) else [d(e)(f)]",
  "{ let a = 1; let b = a; .b }",
  "let = in ( + [ , ]",
  "((((1))))",
  "1 # one #\n# two\n  lines #\n+ 2",
  "test 1 == 1 end; test true end; 0",
|];

let apply = (z: Zipper.t, a: Action.t): Zipper.t =>
  switch (
    Perform.go(
      ~settings=Language.CoreSettings.on,
      ~statics=CachedStatics.empty,
      ~syntax=CachedSyntax.init(z),
      ~root=Exp,
      a,
      {
        zipper: z,
        col_target: None,
      },
    )
  ) {
  | Ok(z) => z
  | Error(_) => z
  };

let chars = [|
  "a",
  "1",
  " ",
  "\n",
  "(",
  ")",
  "[",
  "]",
  ",",
  "+",
  "=",
  "#",
  "\"",
|];

/* An edit, a fold, a probe or a comment, somewhere in the program. */
let edit = (n: int): list(Action.t) => {
  let k = n / 16;
  let d: Direction.t = k mod 2 == 0 ? Left : Right;
  switch (n mod 16) {
  | 0
  | 1
  | 2 => [Move(Local(d, ByToken))]
  | 3 => List.init(1 + k mod 9, ~f=_ => Action.Move(Local(d, ByToken)))
  | 4 => [Move(Local(d, ByChar))]
  | 5
  | 6 => [Insert(chars[k mod Array.length(chars)])]
  | 7 => [Destruct(Local(d, ByChar))]
  | 8 => [Destruct(Local(d, ByToken))]
  | 9 => [Project(SetIndicated(Specific(Fold)))]
  | 10 => [Probe(ToggleManual)]
  | 11 => [Insert("#"), Insert("c")]
  | 12 => [Move(Start)]
  | _ => [Move(Local(d, ByToken)), Move(Local(d, ByChar))]
  };
};

/* A selection made last, so that nothing undoes it. */
let selection = (n: int): list(Action.t) => {
  let k = n / 6;
  let d: Direction.t = k mod 2 == 0 ? Left : Right;
  let grow = (chunk: Action.chunkiness) =>
    /* Mostly short, some across much of the program. */
    List.init(1 + k / 2 mod (k / 2 mod 4 == 0 ? 40 : 7), ~f=_ =>
      Action.Select(Resize(Local(d, chunk)))
    );
  switch (n mod 6) {
  | 0
  | 1 => grow(ByToken)
  | 2 => grow(ByChar)
  | 3 => [Select(All)]
  | _ => []
  };
};

/* A segment with each piece, at any depth, replaced by what [f] gives for it
   and its number in the program. */
let rec rewrite =
        (f: (int, Piece.t) => Segment.t, count: ref(int), seg: Segment.t)
        : Segment.t =>
  List.concat_map(
    ~f=
      (p: Piece.t) => {
        incr(count);
        let i = count^;
        let p: Piece.t =
          switch (p) {
          | Tile(t) =>
            Tile({
              ...t,
              children: List.map(~f=rewrite(f, count), t.children),
            })
          | Grout(_)
          | Secondary(_)
          | Projector(_) => p
          };
        f(i, p);
      },
    seg,
  );

/* The made-up changes. */
let rearrange = (which: int, k: int, seg: Segment.t): Segment.t => {
  let drop = (p: (int, Piece.t) => bool) =>
    rewrite((i, piece) => p(i, piece) ? [] : [piece], ref(0), seg);
  switch (which) {
  /* some pieces go */
  | 3 => drop((i, _) => (i * 7 + k) mod 5 == 0)
  /* most pieces go */
  | 4 => drop((i, _) => (i * 7 + k) mod 5 != 0)
  /* all up to some point goes */
  | 5 => drop((i, _) => i <= k mod 40)
  /* tiles lose their last child and shard */
  | 6 =>
    rewrite(
      (i, piece) =>
        switch (piece) {
        | Tile(t) when (i + k) mod 2 == 0 && List.length(t.children) > 0 => [
            Tile({
              ...t,
              shards: List.drop_last_exn(t.shards),
              children: List.drop_last_exn(t.children),
            }),
          ]
        | _ => [piece]
        },
      ref(0),
      seg,
    )
  /* neighbors swap */
  | _ =>
    let rec swap = (i, s: Segment.t): Segment.t =>
      switch (s) {
      | [a, b, ...rest] when (i + k) mod 3 == 0 => [
          b,
          a,
          ...swap(i + 1, rest),
        ]
      | [a, ...rest] => [a, ...swap(i + 1, rest)]
      | [] => []
      };
    swap(0, seg);
  };
};

/* A change to make to a program: a format's own, or one that deletes or moves
   pieces. Deleting the piece the caret was by, or all those before it, sends
   the caret down each of its fallbacks. The latter get their grout put right,
   as an action's segment has: walking through a tile that lacks some adds it
   (Segment.reassemble). */
let change = (n: int, seg: Segment.t): Segment.t => {
  let k = n / 8;
  let grouted = Segment.regrout(Nib.Shape.(concave(), concave()));
  switch (n mod 8) {
  | 0 => seg
  | 1 => SpaceNormalize.go(~canonicalize=true, seg)
  | 2 => seg |> SpaceNormalize.go |> PrettySegment.prettify
  | _ => grouted(rearrange(n mod 8, k, seg))
  };
};

let finds_the_walks_place =
  QCheck.Test.make(
    ~name="transform puts the caret where walking there does",
    ~count=600,
    QCheck.(
      quad(
        int_bound(Array.length(programs) - 1),
        list_size(Gen.int_range(0, 8), int_bound(1000000)),
        int_bound(1000000),
        list_size(Gen.return(8), int_bound(1000000)),
      )
      |> set_print(((start, edits, select, changes)) =>
           Printf.sprintf(
             "program %d, edits [%s], selection %d, changes [%s]",
             start,
             String.concat(~sep="; ", List.map(~f=string_of_int, edits)),
             select,
             String.concat(~sep="; ", List.map(~f=string_of_int, changes)),
           )
         )
    ),
    ((start, edits, select, changes)) => {
      let z = Option.value_exn(Parser.to_zipper(~root=Exp, programs[start]));
      let actions = List.concat_map(~f=edit, edits) @ selection(select);
      let z = List.fold_left(~f=apply, ~init=z, actions);
      List.for_all(
        ~f=
          n => {
            /* Once, so that both get the same new ids. */
            let changed = lazy(change(n, Zipper.unselect_and_zip(z)));
            let f = _ => Lazy.force(changed);
            let direct = CaretPreserving.transform(z, f);
            let walked = transform_by_walking(z, f);
            Poly.equal(direct, walked)
            || QCheck.Test.fail_reportf(
                 "change %d of `%s`:\n direct `%s`\n walked `%s`",
                 n,
                 Test_Editing.printer(z),
                 Test_Editing.printer(direct),
                 Test_Editing.printer(walked),
               );
          },
        changes,
      );
    },
  );

/* --- Select All --- */

/* Select.all builds its selection outright. It must be the zipper that moving
   to the start and selecting to the end gives, a token at a time, from the
   same place with nothing selected. (With something selected there,
   Move.to_start stays put if the caret is already at the start, and growing
   then only shrank the selection to its anchor and went on from there.) */
let selects_what_walking_does =
  QCheck.Test.make(
    ~name="Select All selects what walking does",
    ~count=300,
    QCheck.(
      triple(
        int_bound(Array.length(programs) - 1),
        list_size(Gen.int_range(0, 8), int_bound(1000000)),
        int_bound(1000000),
      )
      |> set_print(((start, edits, select)) =>
           Printf.sprintf(
             "program %d, edits [%s], selection %d",
             start,
             String.concat(~sep="; ", List.map(~f=string_of_int, edits)),
             select,
           )
         )
    ),
    ((start, edits, select)) => {
      let z = Option.value_exn(Parser.to_zipper(~root=Exp, programs[start]));
      let actions = List.concat_map(~f=edit, edits) @ selection(select);
      let z = List.fold_left(~f=apply, ~init=z, actions);
      let direct = Select.all(z);
      let walked =
        Zipper.unselect(z)
        |> Zipper.do_to_extreme(Move.local(ByToken, Left))
        |> Zipper.do_to_extreme(Select.local(Right));
      Poly.equal(direct, walked)
      || QCheck.Test.fail_reportf(
           "`%s`:\n direct `%s`\n walked `%s`",
           Test_Editing.printer(z),
           Test_Editing.printer(direct),
           Test_Editing.printer(walked),
         );
    },
  );

let selects_all = (~name, init) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = Select.all(Test_Editing.mk_zipper(init));
      check(string, name, "§1 + 2¦", Test_Editing.printer(z));
    },
  );

let tests = [
  (
    "CaretPreserving: identity round-trips",
    [
      roundtrip(~name="caret only", "1 + ¦2"),
      roundtrip(~name="token selected at EOF, focus left", "1 + ¦2§"),
      roundtrip(~name="token selected at EOF, focus right", "1 + §2¦"),
      roundtrip(~name="char selected at EOF", "ab¦c§"),
      roundtrip(~name="selection mid-buffer", "1 ¦+§ 2"),
      roundtrip(~name="selection at buffer start", "¦1§ + 2"),
      roundtrip(~name="whole buffer selected", "§1 + 2¦"),
    ],
  ),
  (
    "CaretPreserving: agrees with walking",
    [
      QCheck_alcotest.to_alcotest(~speed_level=`Quick, finds_the_walks_place),
    ],
  ),
  (
    "Select All",
    [
      selects_all(~name="caret in the middle", "1 ¦+ 2"),
      selects_all(~name="selection in the middle", "1 §+¦ 2"),
      selects_all(~name="backwards selection from the start", "¦1 + §2"),
      test_case(
        "a selection inside the last delimiter",
        `Quick,
        () => {
          let z =
            List.fold_left(
              ~f=apply,
              ~init=
                Option.value_exn(
                  Parser.to_zipper(~root=Exp, "case x | y => 1 end"),
                ),
              [
                Action.Move(Local(Left, ByToken)),
                Select(Resize(Local(Right, ByChar))),
              ],
            );
          check(
            int,
            "one whole tile",
            1,
            List.length(Select.all(z).selection.content),
          );
        },
      ),
      QCheck_alcotest.to_alcotest(
        ~speed_level=`Quick,
        selects_what_walking_does,
      ),
    ],
  ),
];
