open Alcotest;
open Haz3lcore;
open Util;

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

/* transform reads the caret's place off one pass over the new segment;
   transform_by_walking gets there a token at a time. They must give the same
   zipper, ids and all. */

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

let chars = [|"a", "1", " ", "\n", "(", ")", "[", "]", ",", "+", "=", "#", "\""|];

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
  let grouted =
    Segment.regrout(Nib.Shape.(concave(), concave()));
  switch (n mod 8) {
  | 0 => seg
  | 1 => SpaceNormalize.go(~canonicalize=true, seg)
  | 2 => seg |> SpaceNormalize.go |> PrettySegment.prettify
  | _ => grouted(rearrange(n mod 8, k, seg))
  };
}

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
      let z =
        Option.value_exn(Parser.to_zipper(~root=Exp, programs[start]));
      let actions = List.concat_map(~f=edit, edits) @ selection(select);
      let z = List.fold_left(~f=apply, ~init=z, actions);
      List.for_all(
        ~f=
          n => {
            /* Once, so that both get the same new ids. */
            let changed =
              lazy(change(n, Zipper.unselect_and_zip(z)));
            let f = _ => Lazy.force(changed);
            let direct = CaretPreserving.transform(z, f);
            let walked = CaretPreserving.transform_by_walking(z, f);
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
      QCheck_alcotest.to_alcotest(
        ~speed_level=`Quick,
        finds_the_walks_place,
      ),
    ],
  ),
];
