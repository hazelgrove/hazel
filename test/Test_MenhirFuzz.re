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
  switch (MenhirParser.Interface.parse_program(s)) {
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

let arb_fuzzed = {
  open QCheck;
  let gen = {
    open Gen;
    let* core_exp = QCheck_Util.arb_exp(~minimal_idents=false, 6).gen;
    let+ choices = array_size(int_bound(24), int_bound(5));
    (QCheck_Util.show_core_exp(core_exp), choices);
  };
  make(~print=((txt, _)) => txt, gen);
};

/* Spaced anyhow, a printed program is read by the editor, and Menhir reads it
   as the same program. */
let readers_agree_however_spaced = ((txt, choices)) => {
  let fuzzed = QCheck_Util.fuzz_whitespace(choices, txt);
  let fail = what => QCheck.Test.fail_reportf("%s:\n%s", what, fuzzed);
  switch (make_term_parse(fuzzed), menhir_parse(fuzzed)) {
  | (Some(mk), Some(mh)) =>
    equal_terms(mk, mh) || fail("The two read different programs")
  | (Some(_), None) => fail("Menhir doesn't read what the editor reads")
  | (None, _) => fail("The editor doesn't read")
  };
};

let qcheck_fuzz_test =
  QCheck.Test.make(
    ~name="Menhir and MakeTerm agree on whitespace-fuzzed text",
    ~count=300,
    arb_fuzzed,
    readers_agree_however_spaced,
  );

let tests = ("MenhirFuzz", [QCheck_alcotest.to_alcotest(qcheck_fuzz_test)]);
