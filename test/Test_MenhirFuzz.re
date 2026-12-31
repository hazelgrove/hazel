open Haz3lcore;
open Language;

/* Text-space equivalence: the existing Menhir/MakeTerm property tests the
   canonical-print image of term space; agent chunks live in TEXT space,
   where formatting varies. Print a generated term, rewrite each whitespace
   run (outside string literals) with a random alternative, and require the
   two parsers to still agree. */

let make_term_parse = (s: string): option(Exp.t) =>
  Parser.to_zipper(s, ~root=Exp)
  |> Option.map(~f=z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term);

let menhir_parse = (s: string): option(Exp.t) =>
  Option.bind(FastParse.lex_with_gaps(s), ~f=FastParse.term_of_lexed);

let equal_terms =
  Equality.(
    equality({
      ...syntactic_settings,
      ignore_parens: true,
      ignore_projectors: true,
    }).
      exp
  );

let fuzzed = size => {
  open QCheck;
  let gen = {
    open Gen;
    /* Printing a generated term puts parentheses back around tuples.
       Also draw the bare commas that the editor saves. */
    let bare_tuple = {
      let field =
        map(
          QCheck_Util.show_core_typ,
          QCheck_Util.arb_typ(~minimal_idents=false, 2).gen,
        );
      let* (prefix, suffix) =
        oneof_list([
          ("type T = ", " in 1"),
          ("use ", " in 1"),
          ("module M = {type T = ", "} in 1"),
          ("module M : {type T = ", "} = {} in 1"),
        ]);
      let entry = {
        let* label =
          option(MenhirParser.AST.gen_ident(~minimal_idents=true));
        let+ ty = field;
        switch (label) {
        | Some(l) => l ++ "=" ++ ty
        | None => ty
        };
      };
      let+ entries = list_size(int_range(2, 5), entry);
      prefix ++ String.concat(~sep=", ", entries) ++ suffix;
    };
    let printed =
      map(
        QCheck_Util.show_core_exp,
        QCheck_Util.arb_exp(~minimal_idents=false, size).gen,
      );
    let* text = oneof_weighted([(9, printed), (1, bare_tuple)]);
    let+ choices = array_size(int_bound(24), int_bound(5));
    (text, choices);
  };
  make(~print=((txt, _)) => txt, gen);
};

let arb_fuzzed = fuzzed(7);

/* The grammar reads a printed program, with any blanks and comments between its
   tokens, as the program that the editor makes of it. It may not give up:
   programs are saved as they are printed. */
let parses_the_printed_program = text => {
  let fail = what => QCheck.Test.fail_reportf("%s:\n%s", what, text);
  switch (make_term_parse(text), menhir_parse(text)) {
  | (Some(editor), Some(grammar)) =>
    equal_terms(editor, grammar) || fail("The two read different programs")
  | (Some(_), None) => fail("The grammar doesn't read what the editor reads")
  | (None, _) => fail("The editor doesn't read")
  };
};

let tests = (
  "MenhirFuzz",
  QuickAndSlow.law(
    ~quick=6,
    ~slow_cases=arb_fuzzed,
    ~count=1000,
    "Menhir reads a printed program as the editor does",
    fuzzed(4),
    ((text, choices)) =>
    parses_the_printed_program(QCheck_Util.fuzz_whitespace(choices, text))
  ),
);
