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

let arb_fuzzed_full = (~fuel=?, ~size=?, ()) => {
  open QCheck;
  let gen = {
    open Gen;
    let* core_exp = QCheck_Util.arb_exp_full(~fuel?, ~size?, ()).gen;
    let+ choices = array_size(int_bound(24), int_bound(5));
    let clean = Exp.map_term(~f_exp=QCheck_Util.strip_error_hole, core_exp);
    (QCheck_Util.show_core_exp(clean), choices);
  };
  make(~print=((txt, _)) => txt, gen);
};

let arb_fuzzed = arb_fuzzed_full(~fuel=2, ~size=5, ());

/* The grammar reads a printed program, with any blanks and comments between its
   tokens, as the program that the editor makes of it. If Menhir gives up, it
   must be for a reason it leaves to the editor
   (QCheck_Util.without_reasons_to_give_up), and without those reasons both
   parsers must read the fuzzed text alike. */
let rec parses_the_printed_program = (~fallback=?, text) => {
  let fail = what => QCheck.Test.fail_reportf("%s:\n%s", what, text);
  switch (make_term_parse(text), menhir_parse(text)) {
  | (Some(editor), Some(grammar)) =>
    equal_terms(editor, grammar) || fail("The two read different programs")
  | (Some(_), None) =>
    switch (fallback) {
    | Some(f) => parses_the_printed_program(f())
    | None => fail("The grammar doesn't read what the editor reads")
    }
  | (None, _) => fail("The editor doesn't read")
  };
};

let arb_menhir_fuzzed = (~fuel=?, ~size=?, ()) => {
  open QCheck;
  let gen = {
    open Gen;
    let* core_exp = QCheck_Util.arb_exp_full(~fuel?, ~size?, ()).gen;
    let+ choices = array_size(int_bound(24), int_bound(5));
    let clean = Exp.map_term(~f_exp=QCheck_Util.strip_error_hole, core_exp);
    (clean, choices);
  };
  make(
    ~print=
      ((exp, choices)) =>
        QCheck_Util.fuzz_whitespace(choices, QCheck_Util.show_core_exp(exp)),
    gen,
  );
};

let tests = {
  let left_to_editor = QuickAndSlow.aim("left to the editor");
  (
    "MenhirFuzz",
    QuickAndSlow.law(
      ~quick=10,
      ~count=1000,
      ~slow_cases=arb_menhir_fuzzed(),
      ~aims=[left_to_editor],
      "Menhir reads a printed program as the editor does",
      arb_menhir_fuzzed(~fuel=2, ~size=5, ()),
      ((core_exp, choices)) => {
        let text =
          QCheck_Util.fuzz_whitespace(
            choices,
            QCheck_Util.show_core_exp(core_exp),
          );
        let fallback = () => {
          QuickAndSlow.reach(left_to_editor);
          QCheck_Util.fuzz_whitespace(
            choices,
            QCheck_Util.show_core_exp(
              QCheck_Util.without_reasons_to_give_up(core_exp),
            ),
          );
        };
        parses_the_printed_program(~fallback, text);
      },
    ),
  );
};
