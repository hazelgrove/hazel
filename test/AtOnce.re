open Haz3lcore;

/* The term of a program, read at once, as a paste or a slide is, and not typed
   one character after another (Parser.to_term), which takes most of the time of
   a test that is about types or evaluation: quadratic in the length of the text.
   Both read alike (Test_FastParse, Test_FastParseCorpus, Test_MenhirFuzz), but
   for a `?` that is a type pattern, as in `poly ? -> Int`: read at once it is a
   hole left open. What cannot be read at once, as one with a syntax error, is
   typed. */
let exp = (text: string): Language.Exp.t =>
  switch (
    FastParse.parsed_of_text(
      ~materialize=Triggers.invoked_projector,
      ~collect_refractors=true,
      ~root=Exp,
      text,
    )
  ) {
  | Ok({ segment, _ }) =>
    /* Regrouted, as a program that is loaded is: one that wants an operand at
       its end (`x.`) is read with a hole for it, which is then left out. */
    let z =
      Zipper.unzip(~direction=Left, segment)
      |> Zipper.remold_regrout(Left, ~root=Exp);
    MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  | Error(_) =>
    switch (Parser.to_term(text, ~root=Exp)) {
    | Some(exp) => exp
    | None => Alcotest.fail("Failed to parse expression: " ++ text)
    }
  };
