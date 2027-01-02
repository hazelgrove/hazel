/* Which written terms the card projector reads as a card */
open Alcotest;
open Haz3lcore;

let card: testable(CardTypes.card) =
  testable(Fmt.of_to_string(CardTypes.show_card), CardTypes.equal_card);

let exp_card = (code: string): option(CardTypes.card) =>
  switch (Parser.to_term(code, ~root=Exp)) {
  | Some(e) => CardSyntax.exp_to_card(e)
  | None => fail("failed to parse " ++ code)
  };

let pat_card = (code: string): option(CardTypes.card) =>
  switch (Parser.to_term("fun " ++ code ++ " -> ?", ~root=Exp)) {
  | Some({ term: Fun(p, _, _, _), _ }) => CardSyntax.pat_to_card(p)
  | Some(_)
  | None => fail("failed to parse a function on " ++ code)
  };

let tests = (
  "CardSyntax",
  [
    test_case(
      "A pair of suit and rank is a card",
      `Quick,
      () => {
        check(
          option(card),
          "expression",
          Some((Hearts, Two)),
          exp_card("(Hearts, Two)"),
        );
        check(
          option(card),
          "pattern",
          Some((Hearts, UnknownR)),
          pat_card("(Hearts, _)"),
        );
      },
    ),
    test_case(
      "A labeled pair is not a card",
      `Quick,
      () => {
        check(
          option(card),
          "expression",
          None,
          exp_card("(s=Hearts, r=Two)"),
        );
        check(option(card), "pattern", None, pat_card("(s=Hearts, r=_)"));
      },
    ),
  ],
);
