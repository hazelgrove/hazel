open Alcotest;
open Haz3lcore;

let tests = (
  "SegmentEndHole",
  [
    test_case(
      "trailing open delimiter needs a convex grout hole; closed expression does not",
      `Quick,
      () => {
        let seg_of = (~root=Language.Sort.Exp, src) =>
          Option.value_exn(Parser.to_zipper(~root, src))
          |> Zipper.unselect_and_zip;
        let needs_hole = seg =>
          Option.is_some(Segment.end_hole(~id=Util.Id.mk, seg));
        let drop_last = seg => List.take(seg, List.length(seg) - 1);
        check(
          bool,
          "closed exp needs no hole",
          false,
          needs_hole(seg_of("1 + 2")),
        );
        check(
          bool,
          "let ... in slice without body needs hole",
          true,
          needs_hole(drop_last(seg_of("let x = 1 in 2"))),
        );
        check(
          bool,
          "infix op slice without rhs needs hole",
          true,
          needs_hole(drop_last(seg_of("1 + 2"))),
        );
        check(bool, "empty segment needs hole", true, needs_hole([]));
        check(
          bool,
          "closed module member needs no hole",
          false,
          needs_hole(seg_of(~root=Language.Sort.Mod, "let x = 1")),
        );
      },
    ),
  ],
);
