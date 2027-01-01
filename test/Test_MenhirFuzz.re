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

let equal_terms = QCheck_Util.same_reading;

open QCheck;

let bare_tuple = {
  open Gen;
  /* Printing a generated term puts parentheses back around tuples.
     Also draw the bare commas that the editor saves. */
  let field = QCheck_Util.arb_typ_full(~fuel=2, ~size=2, ()).gen;
  let* (prefix, suffix) =
    oneof_list([
      ("type T = ", " in 1"),
      ("use ", " in 1"),
      ("module M = {type T = ", "} in 1"),
      ("module M : {type T = ", "} = {} in 1"),
    ]);
  let entry = {
    let* label = option(oneof_list(["x", "y"]));
    let+ ty = field;
    (label, ty);
  };
  let+ entries = list_size(int_range(2, 5), entry);
  `Bare((prefix, entries, suffix));
};

/* Print the same tree twice if Menhir gives up. Remove just the unsupported
   syntax on the second print, keeping even a bare tuple's commas. */
let source = (~fallback=false, input) =>
  switch (input) {
  | `Printed(exp) =>
    QCheck_Util.show_core_exp(
      fallback ? QCheck_Util.without_reasons_to_give_up(exp) : exp,
    )
  | `Bare(prefix, entries, suffix) =>
    let field = ((label, ty)) => {
      let name = Option.value_map(label, ~default="", ~f=l => l ++ "=");
      name
      ++ QCheck_Util.show_core_typ(
           fallback ? QCheck_Util.printable_field(ty) : ty,
         );
    };
    prefix ++ String.concat(~sep=", ", List.map(entries, ~f=field)) ++ suffix;
  };

let arb_menhir_fuzzed = (~fuel=?, ~size=?, ()) => {
  let printed =
    Gen.map(
      exp =>
        `Printed(
          Exp.map_term(
            ~f_exp=QCheck_Util.strip_error_hole,
            QCheck_Util.for_printing(exp),
          ),
        ),
      QCheck_Util.arb_exp_full(~fuel?, ~size?, ()).gen,
    );
  let inputs = Gen.oneof_weighted([(9, printed), (1, bare_tuple)]);
  pair(make(inputs), make(Gen.(array_size(int_bound(24), int_bound(5)))))
  |> set_print(((input, choices)) =>
       QCheck_Util.fuzz_whitespace(choices, source(input))
     );
};

let arb_fuzzed_full = (~fuel=?, ~size=?, ()) =>
  QCheck.map(
    ((exp, choices)) => (source(exp), choices),
    arb_menhir_fuzzed(~fuel?, ~size?, ()),
  )
  |> QCheck.set_print(((txt, choices)) =>
       QCheck_Util.fuzz_whitespace(choices, txt)
     );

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

let tests = {
  let left_to_editor = QuickAndSlow.aim("left to the editor");
  (
    "MenhirFuzz",
    QuickAndSlow.law(
      ~quick=5,
      ~count=1000,
      ~slow_cases=arb_menhir_fuzzed(),
      ~aims=[left_to_editor],
      "Menhir reads a printed program as the editor does",
      arb_menhir_fuzzed(~fuel=2, ~size=5, ()),
      ((input, choices)) => {
        let print = fallback =>
          QCheck_Util.fuzz_whitespace(choices, source(~fallback, input));
        let fallback = () => {
          QuickAndSlow.reach(left_to_editor);
          print(true);
        };
        parses_the_printed_program(~fallback, print(false));
      },
    ),
  );
};
