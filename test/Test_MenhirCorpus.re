open Alcotest;
open Haz3lcore;
open Language;

/* Corpus differential ratchet: every .hz program in the repo must parse
   identically through the Menhir parser and the editor parser. A divergence
   is NOT a flake — either fix it or add the file to known_gaps with a
   reason; the goal is an empty list. Cases are `Slow: the editor parse
   dominates and the menhir side is negligible.

   Compare loading, typing as a file and typing as a paste. Both typing
   paths set settled pieces aside. Test_ParserPieces checks them against
   settling the whole text after every key, on generated programs.

   Run from the repository root or test directory. A missing corpus fails
   the test. */

/* The docs/B2T2 slide corpus shares Test_FastParseCorpus's ledger:
   those .hz files exercise grammar the menhir parser lacks yet (they
   load via the typing-parser fallback; fidelity is pinned by
   DocSlides.ReparseBackuptext). */
let known_gaps: list((string, string)) =
  [
    (
      "tuples.hz",
      "deliberate error exhibit (1=\"hello\"): MakeTerm reads a MultiHole, menhir a labeled tuple",
    ),
    /* The two Properties slides containing `[()]`; nrows is clean. */
    (
      "table-api-properties-header.hz",
      "editor tokenizer quirk: [()] reads as [] via MakeTerm (file as editor bug)",
    ),
    (
      "table-api-properties-ncols.hz",
      "editor tokenizer quirk: [()] reads as [] via MakeTerm (file as editor bug)",
    ),
  ]
  @ List.map(
      ~f=name => (name, "menhir grammar gap (Test_FastParseCorpus ledger)"),
      Test_FastParseCorpus.known_gaps,
    );

let corpus_roots = [
  "hazel-programs",
  "../hazel-programs",
  "../../hazel-programs",
];

/* Menhir erases projector wrappers. Keep ordinary parentheses significant. */
let equal_terms =
  Equality.(
    equality({
      ...syntactic_settings,
      ignore_projectors: true,
    }).
      exp
  );

/* On disk the invocation marks its argument without grouping it.
   Typing instead adds a pair around a compound argument. */
let read_as_file = text =>
  Parser.to_zipper(~loading=true, ~root=Exp, text)
  |> Option.map(~f=z =>
       MakeTerm.go(Zipper.unselect_and_zip(~erase_buffer=true, z)).term
     );

/* Menhir must agree with file-mode typing, including explicit parentheses.
   Only then can its typed weave account for an extra invocation pair. */
let typed_as_file = (text, typed, file) => {
  let agrees_as_typed = () =>
    switch (
      FastParse.parsed_of_text(
        ~materialize=Triggers.invoked_projector,
        ~collect_refractors=true,
        ~root=Exp,
        text,
      )
    ) {
    | Ok({ segment, refractors: [_, ..._] }) =>
      equal_terms(typed, MakeTerm.go(segment).term)
    | Ok({ refractors: [], _ })
    | Error(_) => false
    };
  Option.exists(read_as_file(text), ~f=equal_terms(file))
  && (equal_terms(typed, file) || agrees_as_typed());
};

let check_file = (path: string): unit => {
  let txt = In_channel.read_all(path) |> ParsedCorpus.normalize;
  let mh =
    switch (MenhirParser.Interface.parse_program(txt)) {
    | ast =>
      Ok(
        Grammar.map_exp_annotation(
          _ => IdTagged.IdTag.fresh(),
          MenhirParser.Conversion.Exp.of_menhir_ast(ast),
        ),
      )
    | exception e => Error(Exn.to_string(e))
    };
  let gap =
    List.Assoc.find(known_gaps, path |> Filename.basename, ~equal=Poly.equal);
  let typed = () => Parser.to_segment(~root=Exp, txt);
  switch (mh, gap) {
  | (_, Some(_reason)) => ()
  | (Ok(mh), None) =>
    let loaded =
      PersistentZipper.parse_text(~source=path, ~root=Exp, txt)
      |> Option.value_exn;
    check(
      bool,
      "menhir == loaded: " ++ path,
      true,
      equal_terms(MakeTerm.from_zip_for_sem(loaded, ~root=Exp).term, mh),
    );
    switch (typed()) {
    | None => fail("typing rejects " ++ path)
    | Some(seg) =>
      check(
        bool,
        "menhir == maketerm: " ++ path,
        true,
        typed_as_file(txt, MakeTerm.go(seg).term, mh),
      )
    };
  | (Error(err), None) =>
    if (Option.is_some(read_as_file(txt)) || Option.is_some(typed())) {
      fail("menhir rejects " ++ path ++ ": " ++ err);
    }
  };
};

/* Only the invocation pair may differ between typing and reading a file. */
let probe_parentheses =
  test_case(
    "a probe keeps explicit parentheses",
    `Quick,
    () => {
      let text = "^^probe(1 + 2)";
      let typed = Parser.to_term(text, ~root=Exp) |> Option.value_exn;
      let agrees = file => typed_as_file(text, typed, AtOnce.exp(file));
      check(bool, "invocation pair", true, agrees("1 + 2"));
      check(bool, "extra pair inside", false, agrees("1 + (2)"));
      check(bool, "different operand", false, agrees("1 + 3"));
    },
  );

let tests = (
  "MenhirCorpus",
  [probe_parentheses]
  @ {
    let files =
      corpus_roots
      |> List.concat_map(~f=ParsedCorpus.find_hz)
      |> List.dedup_and_sort(~compare=Poly.compare);
    switch (files) {
    | [] => [
        test_case("corpus unavailable", `Quick, () =>
          fail("no .hz file under hazel-programs")
        ),
      ]
    | files =>
      List.map(
        ~f=
          path =>
            test_case("differential: " ++ path, `Slow, () =>
              check_file(path)
            ),
        files,
      )
    };
  },
);
