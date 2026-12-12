/* ZipperBase.MapPiece keeps the pieces it does not change as the same
   objects. A projector update away from the caret maps over the whole
   zipper (ProjectorPerform.update, through fast_local_seg's general case);
   rebuilding every tile it passed made the whole program new objects, both
   a full copy and a new program to every layer downstream that keys on
   piece identity (Segment.ptr_eq). */
open Alcotest;
open Haz3lcore;

let segment_of = (text: string): Segment.t =>
  switch (PersistentZipper.parse_text(~source="t", ~root=Exp, text)) {
  | Some(z) => Zipper.unselect_and_zip(z)
  | None => fail("did not parse")
  };

/* The last tile, depth-first: deep inside the last item. */
let rec last_tile = (seg: Segment.t): option(Tile.t) =>
  List.fold(seg, ~init=None, ~f=(acc, p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      switch (
        List.fold(t.children, ~init=None, ~f=(a, c) =>
          switch (last_tile(c)) {
          | Some(t) => Some(t)
          | None => a
          }
        )
      ) {
      | Some(inner) => Some(inner)
      | None => Some(t)
      }
    | Grout(_)
    | Projector(_)
    | Secondary(_) => acc
    }
  );

/* Replace the piece with this id by a copy: a new object, same content. */
let replace_by_copy = (id: Id.t, p: Piece.t): Segment.t =>
  switch (p) {
  | Tile(t) when Id.equal(t.id, id) => [
      Tile({
        ...t,
        id: t.id,
      }),
    ]
  | p => [p]
  };

/* The first tile satisfying pred, depth-first, innermost first. */
let rec find_tile = (pred: Tile.t => bool, seg: Segment.t): option(Tile.t) =>
  List.find_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      switch (List.find_map(t.children, ~f=find_tile(pred))) {
      | Some(inner) => Some(inner)
      | None => pred(t) ? Some(t) : None
      }
    | Grout(_)
    | Projector(_)
    | Secondary(_) => None
    }
  );

let program = "let a = 1 in\nlet b = (2 + 3) * a in\nlet c = [a, b] in\nc";

let bench_enabled =
  Option.equal(String.equal, Sys.getenv("HAZEL_BENCH"), Some("1"));

let tests = (
  "MapPieceIdentity",
  [
    test_case(
      "an update that changes nothing returns the segment",
      `Quick,
      () => {
        let seg = segment_of(program);
        check(
          bool,
          "same object",
          true,
          phys_equal(ZipperBase.MapPiece.of_segment(p => [p], seg), seg),
        );
      },
    ),
    test_case(
      "one tile changed: only the piece holding it changes",
      `Quick,
      () => {
        let seg = segment_of(program);
        let target =
          switch (last_tile(seg)) {
          | Some(t) => t.id
          | None => fail("no tile")
          };
        let out =
          ZipperBase.MapPiece.of_segment(replace_by_copy(target), seg);
        check(bool, "the segment changed", false, phys_equal(out, seg));
        /* Exactly the top-level piece holding the target changed; every
           piece before and after it is the same object. */
        let holds_target = (p: Piece.t) =>
          Option.is_some(
            find_tile((t: Tile.t) => Id.equal(t.id, target), [p]),
          );
        let changed =
          switch (List.findi(seg, ~f=(_, p) => holds_target(p))) {
          | Some((i, _)) => i
          | None => fail("no top-level piece holds the target")
          };
        List.iteri(List.zip_exn(out, seg), ~f=(i, (a, b)) =>
          check(
            bool,
            Printf.sprintf(
              "top-level piece %d kept iff not the changed one",
              i,
            ),
            i != changed,
            phys_equal(a, b),
          )
        );
      },
    ),
    test_case(
      "an updater that deletes a piece",
      `Quick,
      () => {
        let seg = segment_of(program);
        let target =
          switch (last_tile(seg)) {
          | Some(t) => t.id
          | None => fail("no tile")
          };
        let out =
          ZipperBase.MapPiece.of_segment(
            (p: Piece.t) =>
              switch (p) {
              | Tile(t) when Id.equal(t.id, target) => []
              | Tile(_)
              | Grout(_)
              | Projector(_)
              | Secondary(_) => [p]
              },
            seg,
          );
        check(bool, "the segment changed", false, phys_equal(out, seg));
        check(
          bool,
          "the first piece is the same object",
          true,
          phys_equal(List.hd_exn(out), List.hd_exn(seg)),
        );
        check(
          bool,
          "the target is gone",
          true,
          switch (last_tile(out)) {
          | Some(t) => !Id.equal(t.id, target)
          | None => true
          },
        );
      },
    ),
    test_case(
      "an updater that expands a piece to several",
      `Quick,
      () => {
        let seg = segment_of(program);
        let first = List.hd_exn(seg);
        let out =
          ZipperBase.MapPiece.of_segment(
            p => phys_equal(p, first) ? [p, p] : [p],
            seg,
          );
        check(bool, "the segment changed", false, phys_equal(out, seg));
        check(
          int,
          "one more piece",
          List.length(seg) + 1,
          List.length(out),
        );
        check(
          bool,
          "both copies are the original piece",
          true,
          phys_equal(List.nth_exn(out, 0), first)
          && phys_equal(List.nth_exn(out, 1), first),
        );
        check(
          bool,
          "the rest is kept",
          true,
          phys_equal(List.nth_exn(out, 2), List.nth_exn(seg, 1)),
        );
      },
    ),
    test_case(
      "a change in a tile's second child keeps the first child",
      `Quick,
      () => {
        let seg = segment_of("if a + 1 then b + 2 else 3");
        let two_kids = (t: Tile.t) => List.length(t.children) >= 2;
        let if_tile =
          switch (find_tile(two_kids, seg)) {
          | Some(t) => t
          | None => fail("no tile with two children")
          };
        let second = List.nth_exn(if_tile.children, 1);
        let target =
          switch (last_tile(second)) {
          | Some(t) => t.id
          | None => fail("no tile in second child")
          };
        let out =
          ZipperBase.MapPiece.of_segment(replace_by_copy(target), seg);
        check(bool, "the segment changed", false, phys_equal(out, seg));
        let if_tile' =
          switch (find_tile(two_kids, out)) {
          | Some(t) => t
          | None => fail("no tile with two children in the output")
          };
        check(
          bool,
          "the first child is the same object",
          true,
          phys_equal(
            List.nth_exn(if_tile'.children, 0),
            List.nth_exn(if_tile.children, 0),
          ),
        );
        check(
          bool,
          "the second child changed",
          false,
          phys_equal(
            List.nth_exn(if_tile'.children, 1),
            List.nth_exn(if_tile.children, 1),
          ),
        );
      },
    ),
    test_case(
      "go over a zipper: no change keeps the siblings, a change does not",
      `Quick,
      () => {
        let z =
          switch (
            PersistentZipper.parse_text(~source="t", ~root=Exp, program)
          ) {
          | Some(z) => z
          | None => fail("did not parse")
          };
        let z' = ZipperBase.MapPiece.go(p => [p], z);
        check(
          bool,
          "left siblings are the same object",
          true,
          phys_equal(fst(z'.relatives.siblings), fst(z.relatives.siblings)),
        );
        check(
          bool,
          "right siblings are the same object",
          true,
          phys_equal(snd(z'.relatives.siblings), snd(z.relatives.siblings)),
        );
        let target =
          switch (last_tile(Zipper.unselect_and_zip(z))) {
          | Some(t) => t.id
          | None => fail("no tile")
          };
        let z'' = ZipperBase.MapPiece.go(replace_by_copy(target), z);
        check(
          bool,
          "a change shows up in the siblings",
          false,
          phys_equal(fst(z''.relatives.siblings), fst(z.relatives.siblings))
          && phys_equal(
               snd(z''.relatives.siblings),
               snd(z.relatives.siblings),
             ),
        );
      },
    ),
    test_case(
      "go with the caret inside a tile and no change returns the zipper",
      `Quick,
      () => {
        let z =
          switch (
            PersistentZipper.parse_text(~source="t", ~root=Exp, program)
          ) {
          | Some(z) => z
          | None => fail("did not parse")
          };
        let seg = Zipper.unselect_and_zip(z);
        let inner =
          switch (find_tile(t => List.length(t.children) >= 1, seg)) {
          | Some(t) =>
            switch (last_tile(List.hd_exn(t.children))) {
            | Some(inner) => inner.id
            | None => fail("no tile in the first child")
            }
          | None => fail("no tile with children")
          };
        let z =
          switch (Move.jump_to_side_of_id(Left, z, inner)) {
          | Some(z) => z
          | None => fail("could not move the caret")
          };
        check(
          bool,
          "the caret is inside a tile",
          false,
          List.is_empty(z.relatives.ancestors),
        );
        check(
          bool,
          "same zipper",
          true,
          phys_equal(ZipperBase.MapPiece.go(p => [p], z), z),
        );
      },
    ),
    test_case(
      "fast_local_seg on the left neighbour touches only that piece",
      `Quick,
      () => {
        let seg = segment_of(program);
        let k = List.length(seg) / 2;
        let (l, r) = Siblings.unzip(k, seg);
        check(
          bool,
          "siblings on both sides",
          true,
          !List.is_empty(l) && !List.is_empty(r),
        );
        let z =
          switch (
            PersistentZipper.parse_text(~source="t", ~root=Exp, program)
          ) {
          | Some(z) => z
          | None => fail("did not parse")
          };
        let z = {
          ...z,
          relatives: {
            ancestors: [],
            siblings: (l, r),
          },
        };
        let last = List.last_exn(l);
        let calls = ref(0);
        let f = p => {
          incr(calls);
          phys_equal(p, last)
            ? [Piece.Secondary(Secondary.mk_space(Id.mk()))] : [p];
        };
        let z' = ZipperBase.MapPiece.fast_local_seg(f, Piece.id(last), z);
        check(int, "the updater ran once", 1, calls^);
        let (l', r') = z'.relatives.siblings;
        check(
          bool,
          "right siblings are the same object",
          true,
          phys_equal(r', r),
        );
        check(
          bool,
          "left siblings before it are the same objects",
          true,
          List.for_all2_exn(
            List.drop_last_exn(l'),
            List.drop_last_exn(l),
            ~f=phys_equal,
          ),
        );
        check(
          bool,
          "the left neighbour changed",
          false,
          phys_equal(List.last_exn(l'), last),
        );
      },
    ),
  ]
  @ (
    bench_enabled
      ? [
        test_case(
          "BENCH: one tile changed in 2,000 lets",
          `Slow,
          () => {
            let text =
              String.concat(
                ~sep="",
                List.init(2000, ~f=i =>
                  Printf.sprintf("let x%d = %d in\n", i, i)
                ),
              )
              ++ "0";
            let seg = segment_of(text);
            let target =
              switch (last_tile(seg)) {
              | Some(t) => t.id
              | None => fail("no tile")
              };
            let t0 = Stdlib.Sys.time();
            for (_ in 1 to 50) {
              ignore(
                ZipperBase.MapPiece.of_segment(replace_by_copy(target), seg),
              );
            };
            Printf.printf(
              "BENCH MapPiece one change in 2000 lets: %.2f ms per update\n",
              (Stdlib.Sys.time() -. t0) *. 1000. /. 50.,
            );
          },
        ),
      ]
      : []
  ),
);
