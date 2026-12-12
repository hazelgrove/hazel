/* Splice terms are transparent wrappers, like Parens and Projector. These
 * tests check that helpers which look through Projector also look through
 * Splice, and that splices stay Exp-only: content of any other sort parses
 * with no Splice term around it. */
open Alcotest;
open Language;
open Haz3lcore;

module F = IdTagged.FreshGrammar;

let exp_splice = (e: Exp.t): Exp.t => (Splice(e): Exp.term) |> Exp.temp;

let tests = (
  "SpliceWrappers",
  [
    test_case(
      "Exp.strip_projectors removes a splice",
      `Quick,
      () => {
        let stripped = Exp.strip_projectors(exp_splice(F.Exp.int(3)));
        check(
          bool,
          "no splice left",
          true,
          switch (Exp.term_of(stripped)) {
          | Atom(Int(_)) => true
          | _ => false
          },
        );
      },
    ),
    test_case("HazelJson.exp_to_yojson looks through a splice", `Quick, () =>
      switch (HazelJson.JsonADT.yojson_to_exp(`Int(3))) {
      | Ok(exp) =>
        check(
          result(testable(Yojson.Safe.pp, Yojson.Safe.equal), string),
          "spliced JSON value",
          Ok(`Int(3)),
          HazelJson.JsonADT.exp_to_yojson(exp_splice(exp)),
        )
      | Error(msg) => fail("yojson_to_exp failed: " ++ msg)
      }
    ),
    test_case(
      "a splice in pattern position parses as its bare pattern",
      `Quick,
      () => {
        let seg =
          switch (Parser.to_segment("let x = 1 in x", ~root=Sort.Exp)) {
          | Some(seg) => seg
          | None => fail("parse failed")
          };
        let splice_pattern = (p: Piece.t): Piece.t =>
          switch (p) {
          | Tile({children: [pat, ...rest], _} as t) =>
            Tile({
              ...t,
              children: [[Piece.mk_splice(pat)], ...rest],
            })
          | p => p
          };
        let seg = List.map(splice_pattern, seg);
        check(
          bool,
          "pattern is the bare var",
          true,
          switch (
            Exp.term_of(
              MakeTerm.from_zip_for_sem(Zipper.unzip(seg), ~root=Sort.Exp).
                term,
            )
          ) {
          | Let({term: Var("x"), _}, _, _) => true
          | _ => false
          },
        );
      },
    ),
  ],
);
