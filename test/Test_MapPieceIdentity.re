/* ZipperBase.MapPiece (and Segment.map_deep) keep the pieces they do not
   change as the same objects, so layers keyed on piece identity
   (Segment.ptr_eq) see only what changed. */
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
  | Tile(_)
  | Grout(_)
  | Projector(_)
  | Secondary(_) => [p]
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

/* A zipper over a flat segment with the caret between l and r, and a
   projector inserted at index at of l @ r. */
let zipper_with_projector =
    (~at: int, ~split: int): (ZipperBase.t, Id.t, Segment.t) => {
  let z =
    switch (PersistentZipper.parse_text(~source="t", ~root=Exp, "1")) {
    | Some(z) => z
    | None => fail("did not parse")
    };
  let pieces = segment_of("10 + 20 + 30 + 40");
  let pr =
    ProjectorCore.mk(ProjectorCore.Kind.Fold, List.hd_exn(pieces), "");
  let all =
    List.take(pieces, at) @ [Piece.Projector(pr)] @ List.drop(pieces, at);
  let z = {
    ...z,
    relatives: {
      ancestors: [],
      siblings: (List.take(all, split), List.drop(all, split)),
    },
  };
  (z, pr.id, all);
};

/* ProjectorPerform.update on the projector at `at`: every other piece is
   kept, only the projector changes. */
let check_projector_update = (~at: int, ~split: int) => {
  let (z, id, all) = zipper_with_projector(~at, ~split);
  let z' =
    ProjectorPerform.update(
      pr =>
        {
          ...pr,
          model: "changed",
        },
      id,
      z,
    );
  let (l', r') = z'.relatives.siblings;
  let out = l' @ r';
  check(int, "same length", List.length(all), List.length(out));
  List.iteri(List.zip_exn(out, all), ~f=(i, (a, b)) =>
    switch (a) {
    | Projector(pr) when Id.equal(pr.id, id) =>
      check(string, "the projector is updated", "changed", pr.model)
    | Projector(_)
    | Tile(_)
    | Grout(_)
    | Secondary(_) =>
      check(
        bool,
        Printf.sprintf("piece %d is the same object", i),
        true,
        phys_equal(a, b),
      )
    }
  );
};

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
      "go with an identity updater returns the zipper itself",
      `Quick,
      () => {
        let z =
          switch (
            PersistentZipper.parse_text(~source="t", ~root=Exp, program)
          ) {
          | Some(z) => z
          | None => fail("did not parse")
          };
        check(
          bool,
          "same object",
          true,
          phys_equal(ZipperBase.MapPiece.go(p => [p], z), z),
        );
      },
    ),
    test_case(
      "go with an identity updater, caret inside a tile, returns the zipper",
      `Quick,
      () => {
        let z =
          switch (
            PersistentZipper.parse_text(~source="t", ~root=Exp, "f(1 + 2)")
          ) {
          | Some(z) => z
          | None => fail("did not parse")
          };
        /* The caret starts at the top; step right into the parentheses. */
        let rec step_in = (n, z: Zipper.t) =>
          !List.is_empty(z.relatives.ancestors) || n == 0
            ? z
            : (
              switch (Zipper.move(Right, z)) {
              | Some(z) => step_in(n - 1, z)
              | None => z
              }
            );
        let z = step_in(4, z);
        check(
          bool,
          "the caret is inside a tile",
          false,
          List.is_empty(z.relatives.ancestors),
        );
        check(
          bool,
          "same object",
          true,
          phys_equal(ZipperBase.MapPiece.go(p => [p], z), z),
        );
      },
    ),
    test_case(
      "ProjectorPerform.update on the left neighbour keeps the right siblings",
      `Quick,
      () => {
        let (z, id, _) = zipper_with_projector(~at=4, ~split=5);
        let z' =
          ProjectorPerform.update(
            pr =>
              {
                ...pr,
                model: "changed",
              },
            id,
            z,
          );
        check(
          bool,
          "right siblings are the same list",
          true,
          phys_equal(snd(z'.relatives.siblings), snd(z.relatives.siblings)),
        );
      },
    ),
    test_case(
      "ProjectorPerform.update away from the caret keeps every other piece",
      `Quick,
      () =>
      check_projector_update(~at=1, ~split=5)
    ),
    test_case(
      "ProjectorPerform.update on the left neighbour keeps every other piece",
      `Quick,
      () =>
      check_projector_update(~at=4, ~split=5)
    ),
    test_case(
      "ProjectorPerform.update on the right neighbour keeps every other piece",
      `Quick,
      () =>
      check_projector_update(~at=5, ~split=5)
    ),
    test_case(
      "Segment.map_deep with an identity transform returns the segment",
      `Quick,
      () => {
        let seg = segment_of(program);
        check(
          bool,
          "same object",
          true,
          phys_equal(Segment.map_deep(s => s, seg), seg),
        );
      },
    ),
    test_case(
      "Segment.map_deep changing one inner tile keeps everything else",
      `Quick,
      () => {
        let seg = segment_of(program);
        let find = (lbl, seg) =>
          switch (
            find_tile(
              t => List.equal(String.equal, Tile.label(t), lbl),
              seg,
            )
          ) {
          | Some(t) => t
          | None => fail("no tile " ++ String.concat(~sep=" ", lbl))
          };
        /* The `2` inside `(2 + 3)`, in the second let's definition. */
        let two = find(["2"], seg);
        let three = find(["3"], seg);
        /* A transform that copies the `2` tile wherever it sits; it
           returns a fresh list for every segment. */
        let out =
          Segment.map_deep(
            s => List.concat_map(s, ~f=replace_by_copy(two.id)),
            seg,
          );
        check(bool, "the segment changed", false, phys_equal(out, seg));
        let holds_two = (p: Piece.t) =>
          Option.is_some(
            find_tile((t: Tile.t) => Id.equal(t.id, two.id), [p]),
          );
        let changed =
          switch (List.findi(seg, ~f=(_, p) => holds_two(p))) {
          | Some((i, _)) => i
          | None => fail("no top-level piece holds the 2")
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
        check(
          bool,
          "the 2 is a new object",
          false,
          phys_equal(find(["2"], out), two),
        );
        check(
          bool,
          "its sibling 3 is the same object",
          true,
          phys_equal(find(["3"], out), three),
        );
        let let_b = find(["let", "=", "in"], [List.nth_exn(seg, changed)]);
        let let_b' =
          find(["let", "=", "in"], [List.nth_exn(out, changed)]);
        check(
          bool,
          "the let's pattern child is the same object",
          true,
          phys_equal(
            List.nth_exn(let_b'.children, 0),
            List.nth_exn(let_b.children, 0),
          ),
        );
        check(
          bool,
          "the let's definition child changed",
          false,
          phys_equal(
            List.nth_exn(let_b'.children, 1),
            List.nth_exn(let_b.children, 1),
          ),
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
