/* A delimiter taken out of a form can leave another form of the grammar: a
   signature's `type T = Int` without its `=` is `type T`, which hides T. Edited
   to such a text, a program is what the text is when read whole. */
open Alcotest;
open Haz3lcore;

let read = (text: string): Segment.t => CorpusUtil.seg_of(~root=Exp, text);

/* The tiles, without the holes and spaces between them */
let rec tiles = (seg: Segment.t): Segment.t =>
  List.filter_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      Some(
        Piece.Tile({
          ...t,
          children: List.map(t.children, ~f=tiles),
        }),
      )
    | Projector(_) => Some(p)
    | Grout(_)
    | Secondary(_) => None
    }
  );

let at = (col: int, z: Zipper.t): Zipper.t =>
  Test_ModuleCompletion.perform(
    ~root=Exp,
    z,
    Move(
      Point(
        {
          row: 0,
          col,
        },
        None,
      ),
    ),
  );

let perform = Test_ModuleCompletion.perform(~root=Exp);

/* [text] with the characters from [i] until [j] deleted one by one */
let cut = (text, i, j): Zipper.t =>
  Fn.apply_n_times(
    ~n=j - i,
    z => perform(z, Destruct(Local(Left, ByChar))),
    at(j, Zipper.unzip(read(text))),
  );

let typed = (keys: string, z: Zipper.t): Zipper.t =>
  String.fold(keys, ~init=z, ~f=(z, c) =>
    perform(z, Insert(String.make(1, c)))
  );

/* [text] without its first [cut] is as read, and has its tiles again once
   [cut] is typed or pasted where it was. */
let tests = (
  "FormWithoutDelimiter",
  List.map(
    [
      (
        "the `=` of a type",
        "type S = { type T = Int; let x : T } in 1",
        "= Int",
      ),
      ("the name with it", "type S = { type T = Int } in 1", "T ="),
      (
        "with parameters",
        "type S = { type T(a, b) = (b, a); let x : T } in 1",
        "= (b, a)",
      ),
      (
        "in a signature in a signature",
        "type S = { module M : { type U = Int }; let y : M.U } in 1",
        "= Int",
      ),
      (
        "of a module's own signature",
        "module A : { type T = Int; let x : T } = { type T = Int; let x = 1 } in A.x + 1",
        "= Int",
      ),
    ],
    ~f=((name, text, cut_)) =>
    test_case(
      name,
      `Quick,
      () => {
        let i = String.substr_index_exn(text, ~pattern=cut_);
        let j = i + String.length(cut_);
        let after = String.prefix(text, i) ++ String.drop_prefix(text, j);
        let is_read = (text, z) => {
          let seg = Zipper.unselect_and_zip(z);
          check(
            EditingPrelude.segment,
            "the tiles of " ++ text,
            tiles(read(text)),
            tiles(seg),
          );
          check(
            int,
            "the unfinished forms of " ++ text,
            0,
            List.length(Segment.incomplete_tiles_deep(seg)),
          );
        };
        let z = cut(text, i, j);
        is_read(after, z);
        is_read(text, typed(cut_, z));
        is_read(text, perform(z, Paste(cut_)));
      },
    )
  ),
);
