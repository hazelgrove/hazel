open Haz3lcore;
open Language;

/* Text-space equivalence: the existing Menhir/MakeTerm property tests the
   canonical-print image of term space; agent chunks live in TEXT space,
   where formatting varies. Print a generated term, rewrite each whitespace
   run (outside string literals) with a random alternative, and require the
   two parsers to still agree. */

let print_core = (exp: Exp.t): string =>
  exp
  |> ExpToSegment.exp_to_segment(
       ~settings=ExpToSegment.Settings.editable(~inline=true),
       _,
     )
  |> Printer.of_segment(~holes="?", ~refractors=[]);

/* Replace the i-th whitespace run according to choices[i mod len]:
   0 → single space, 1 → double space, 2 → newline, 3 → newline+indent,
   4 → space, newline, space. String literals and quoted labels are left
   untouched (tracking the open quote, with backslash escapes). */
let fuzz_whitespace = (choices: array(int), s: string): string => {
  let buf = Core.Buffer.create(String.length(s) + 32);
  let n = String.length(s);
  let n_choices = Array.length(choices);
  let is_quote = c => Char.equal(c, '"') || Char.equal(c, '`');
  let rec go = (i: int, run_idx: int, quote: option(char)) =>
    if (i >= n) {
      ();
    } else {
      let c = s.[i];
      if (Option.is_some(quote)) {
        Core.Buffer.add_char(buf, c);
        switch (c) {
        | '\\' when i + 1 < n =>
          Core.Buffer.add_char(buf, s.[i + 1]);
          go(i + 2, run_idx, quote);
        | c when Option.equal(Char.equal, quote, Some(c)) =>
          go(i + 1, run_idx, None)
        | _ => go(i + 1, run_idx, quote)
        };
      } else if (Char.equal(c, ' ')
                 || Char.equal(c, '\n')
                 || Char.equal(c, '\t')) {
        /* consume the whole run */
        let j = ref(i);
        while (j^ < n
               && (
                 Char.equal(s.[j^], ' ')
                 || Char.equal(s.[j^], '\n')
                 || Char.equal(s.[j^], '\t')
               )) {
          incr(j);
        };
        let replacement =
          switch (n_choices == 0 ? 0 : choices[run_idx mod n_choices]) {
          | 0 => " "
          | 1 => "  "
          | 2 => "\n"
          | 3 => "\n  "
          | _ => " \n "
          };
        Core.Buffer.add_string(buf, replacement);
        go(j^, run_idx + 1, None);
      } else {
        Core.Buffer.add_char(buf, c);
        go(i + 1, run_idx, is_quote(c) ? Some(c) : None);
      };
    };
  go(0, 0, None);
  Core.Buffer.contents(buf);
};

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
    let+ choices = array_size(int_bound(24), int_bound(4));
    (print_core(core_exp), choices);
  };
  make(~print=((txt, _)) => txt, gen);
};

let qcheck_fuzz_test =
  QCheck.Test.make(
    ~name="Menhir and MakeTerm agree on whitespace-fuzzed text",
    ~count=300,
    arb_fuzzed,
    ((txt, choices)) => {
      let fuzzed = fuzz_whitespace(choices, txt);
      switch (make_term_parse(fuzzed), menhir_parse(fuzzed)) {
      | (Some(mk), Some(mh)) => equal_terms(mk, mh)
      | (Some(_), None) => false /* menhir must accept what the editor accepts here */
      | (None, _) => QCheck.assume_fail() /* printer artifact; not this test's business */
      };
    },
  );

let tests = ("MenhirFuzz", [QCheck_alcotest.to_alcotest(qcheck_fuzz_test)]);
