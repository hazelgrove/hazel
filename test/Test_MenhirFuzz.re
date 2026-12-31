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
  switch (FastParse.parse_program(s)) {
  | ast =>
    Some(
      Grammar.map_exp_annotation(
        _ => IdTagged.IdTag.fresh(),
        MenhirParser.Conversion.Exp.of_menhir_ast(ast),
      ),
    )
  | exception _ => None
  };

let equal_terms =
  Equality.(
    equality({
      ...syntactic_settings,
      ignore_parens: true,
      ignore_projectors: true,
    }).
      exp
  );

/* Conversion supplies the terms we print. If it maps >=. to >., no
   such print can ask the parser about >=. Draw spellings directly too. */
let operator_texts =
  List.map(Operators.all_of_op_bin, ~f=FormId.bin_op_to_string)
  |> Token.sort_uniq
  |> List.map(~f=op => "x " ++ op ++ " y");

let arb_fuzzed = {
  open QCheck;
  let gen = {
    open Gen;
    let printed =
      map(
        QCheck_Util.show_core_exp,
        QCheck_Util.arb_exp(~minimal_idents=false, 7).gen,
      );
    let* text =
      oneof_weighted([(4, printed), (1, oneof_list(operator_texts))]);
    let+ choices = array_size(int_bound(24), int_bound(5));
    (text, choices);
  };
  make(~print=((txt, _)) => txt, gen);
};

/* The grammar reads a print or an operator expression, with gaps between its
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

let operators = QuickAndSlow.aim(~minimum=150, "simple binary expressions");

let tests = (
  "MenhirFuzz",
  QuickAndSlow.law(
    ~quick=10,
    ~count=1250,
    ~aims=[operators],
    "Menhir reads prints and binary expressions as the editor does",
    arb_fuzzed,
    ((text, choices)) => {
      if (List.mem(operator_texts, text, ~equal=String.equal)) {
        QuickAndSlow.reach(operators);
      };
      parses_the_printed_program(QCheck_Util.fuzz_whitespace(choices, text));
    },
  ),
);
