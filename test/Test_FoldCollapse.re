/* Merging neighbouring folds. */

open Alcotest;
open Haz3lcore;
open Language;
open Poly;

let parse = (src: string): Zipper.t =>
  switch (Parser.to_zipper(~root=Exp, src)) {
  | Some(z) => z
  | None => fail("could not parse " ++ src)
  };

let printed = (z: Zipper.t): string =>
  z
  |> Zipper.unselect_and_zip
  |> Printer.of_segment(
       ~holes="_",
       ~projector_to_segment=_ => [Piece.mk_grout(Convex)],
       _,
     )
  |> String.filter(~f=c => c != '\n');

let term = (z: Zipper.t): Exp.t =>
  MakeTerm.from_zip_for_sem(z, ~root=Exp).term;

let program = (z: Zipper.t): Exp.t =>
  term(
    Zipper.unzip(fst(FoldSpan.unfold_all(Zipper.unselect_and_zip(z)))),
  );

let nested = (z: Zipper.t): bool => {
  let rec within = (~folded: bool, seg: Segment.t): bool =>
    List.exists(seg, ~f=p =>
      switch (p) {
      | Piece.Projector({ kind: Fold, _ } as pr) =>
        folded || within(~folded=true, FoldRegion.contents(pr))
      | Projector(pr) => within(~folded, FoldRegion.contents(pr))
      | Tile(t) => List.exists(t.children, ~f=within(~folded))
      | Grout(_)
      | Secondary(_) => false
      }
    );
  within(~folded=false, Zipper.unselect_and_zip(z));
};

let collapses = (name, src, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = parse(src);
      let folded = FoldCollapse.go(z);
      check(string, "shown", expected, printed(folded));
      check(
        bool,
        "same program",
        true,
        Exp.fast_equal(program(z), program(folded)),
      );
      check(bool, "no fold inside a fold", false, nested(folded));
      let again = FoldCollapse.go(folded);
      check(string, "stable", expected, printed(again));
      let syntax = CachedSyntax.init(folded);
      List.iter(
        FoldRegion.flatten(Zipper.unselect_and_zip(folded)).regions, ~f=pr =>
        check(
          bool,
          "the folded term has a place on screen",
          true,
          Option.is_some(
            Option.bind(FoldRegion.head(pr), ~f=id =>
              TermData.extreme_measures(id, syntax.term_data, syntax.measured)
            ),
          ),
        )
      );
    },
  );

let tests = (
  "FoldCollapse",
  [
    collapses("let", "let ^^fold(x) = ^^fold(1) in 3", "_ 3"),
    collapses("let tuple", "let ^^fold((x, y)) = ^^fold((1, 2)) in 3", "_ 3"),
    collapses(
      "open definition stays",
      "let x = ^^fold(1) in 3",
      "let x = _ in 3",
    ),
    collapses(
      "consecutive lets",
      "let ^^fold(x) = ^^fold(1) in let ^^fold(y) = ^^fold(2) in 3",
      "_ 3",
    ),
    collapses(
      "a run of definitions and items",
      "let ^^fold(x) = ^^fold(1) in\n\ntype ^^fold(T) = ^^fold(Int) in\n^^fold(2);\nlet ^^fold(y) = ^^fold(2) in 3",
      "_ 3",
    ),
    collapses(
      "runs around an open definition",
      "let ^^fold(x) = ^^fold(1) in let ^^fold(y) = ^^fold(2) in let z = 3 in let ^^fold(a) = ^^fold(1) in let ^^fold(b) = ^^fold(2) in z",
      "_ let z = 3 in _ z",
    ),
    collapses("type", "type ^^fold(T) = ^^fold(Int) in 3", "_ 3"),
    collapses("sequence", "^^fold(1); 2", "_ 2"),
    collapses("sequence of two", "^^fold(1); ^^fold(2); 3", "_ 3"),
    collapses("sequence tail stays", "1; ^^fold(2)", "1; _"),
    collapses(
      "function body keeps its semicolon",
      "fun x -> ^^fold(1); 3",
      "fun x -> _; 3",
    ),
    collapses(
      "last arms",
      "case 1 | 1 => 2 | ^^fold(2) => ^^fold(3) | ^^fold(3) => ^^fold(4) end",
      "case 1 | 1 => 2 _ end",
    ),
    collapses(
      "first arm",
      "case 1 | ^^fold(1) => ^^fold(2) | 2 => 3 end",
      "case 1 _ | 2 => 3 end",
    ),
    collapses(
      "arms around an open one",
      "case 1 | ^^fold(1) => ^^fold(2) | 2 => 3 | ^^fold(3) => ^^fold(4) end",
      "case 1 _ | 2 => 3 _ end",
    ),
    collapses(
      "nested",
      "let f = fun z -> let ^^fold(x) = ^^fold(1) in z in f(2)",
      "let f = fun z -> _ z in f(2)",
    ),
    collapses("tuple items", "(1, 2, ^^fold(3), ^^fold(4))", "(1, 2, _)"),
    collapses(
      "items around a shown one",
      "f(^^fold(1), ^^fold(2), 3, ^^fold(4), ^^fold(5))",
      "f(_, 3, _)",
    ),
    collapses("one folded item stays", "(1, ^^fold(2), 3)", "(1, _, 3)"),
    collapses(
      "constructors",
      "type T = A + ^^fold(B) + ^^fold(C) in 1",
      "type T = A + _ in 1",
    ),
  ],
);
