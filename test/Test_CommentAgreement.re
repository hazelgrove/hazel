open Haz3lcore;
open Test_MenhirFuzz;

/* All of these are in the grammar. Agreement by giving up would miss
   precisely the error that made loading fall back to simulated typing. */
let same_meaning = ((text, code)) => {
  let expected = Option.value_exn(menhir_parse(code));
  let check = (which, parsed) =>
    Option.exists(parsed, ~f=equal_terms(expected))
    || QCheck.Test.fail_reportf(
         "%s %s %S",
         which,
         Option.is_none(parsed) ? "did not read" : "changed the term of",
         text,
       );
  let term = seg => MakeTerm.go(seg).term;
  check("editor", make_term_parse(text))
  && check(
       "editor cut at each possible blank",
       Option.map(
         Parser.to_segment(text, ~min_segment_size=1, ~root=Exp),
         ~f=term,
       ),
     )
  && check("Menhir", menhir_parse(text))
  && check("fast", Option.map(FastParse.of_text(~root=Exp, text), ~f=term));
};

/* Ask for the actual piece boundaries, including whitespace and holes. */
let rec pieces = seg =>
  List.concat_map(seg, ~f=p =>
    switch (Piece.token_of(p), p) {
    | (Some(t), _) => [t]
    | (None, Tile(t)) => pieces(Tile.disassemble(t))
    | (None, Grout(_) | Secondary(_) | Projector(_)) => []
    }
  );

let same_pieces = ((text, _)) => {
  let typed = Option.value_exn(Parser.to_segment(text, ~root=Exp));
  let woven = Option.value_exn(FastParse.of_text(text, ~root=Exp));
  List.equal(String.equal, pieces(typed), pieces(woven))
  && String.equal(Test_FastParse.print_seg(typed), text)
  && String.equal(Test_FastParse.print_seg(woven), text)
  && String.equal(
       MarkerParse.seg_to_text(typed),
       MarkerParse.seg_to_text(woven),
     )
  || QCheck.Test.fail_reportf("token boundaries or spelling in %S", text);
};

/* A known boundary must give back each token, even in an incomplete term. */
let boundaries = () =>
  List.iter(
    [
      ["#(a"],
      ["1", " ", "#(", "\n", "+", "2"],
      ["1", " ", "#(a)#", " ", "+", "?"],
      ["1", " ", "# a # b", "\n", "+", "2"],
      ["#( a #( b", "\n", ")", "#"],
      ["#( a #( b\n)#)#"],
      ["#( \"#(\" )#", "\n", "2"],
      ["#( # note )#", " ", "2", "\n", ")", "#"],
      ["f", "(", "x", ")", "#note"],
      ["\"#\"", " ", "#text"],
    ],
    ~f=want => {
      let source = String.concat(want);
      let typed = Option.value_exn(Parser.to_segment(source, ~root=Exp));
      Alcotest.(check(list(string)))(source, want, pieces(typed));
      let code = List.filter(want, ~f=t => !Token.is_secondary(t));
      Alcotest.(check(list(string)))(
        source,
        code,
        Test_ParserAgreement.tokens_of(source),
      );
    },
  );

let tests = (
  "Parser Agreement: Comments",
  [Alcotest.test_case("Local recovery and raw nesting", `Quick, boundaries)]
  @ QuickAndSlow.law(
      ~quick=10,
      ~count=100,
      "All readers preserve the code and comment tokens",
      CommentExamples.arb,
      input =>
      same_meaning(input) && same_pieces(input)
    ),
);
