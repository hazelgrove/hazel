open Alcotest;
open Haz3lcore;
open Language;

/* Corpus differential ratchet: every .hz program in the repo must parse
   identically through the Menhir parser and the editor parser. A divergence
   is NOT a flake — either fix it or add the file to known_gaps with a
   reason; the goal is an empty list. Cases are `Slow: the editor parse
   dominates and the menhir side is negligible.

   Parses via `Parser.to_segment`, not `Parser.to_zipper`. to_zipper is the
   definitional editor parse — it replays what the editor does per keystroke —
   and to_segment is an optimization over it, so this pins menhir against the
   optimized path. They agree corpus-wide today; asserting that invariant costs
   about as much as using to_zipper here would, so it belongs in a periodic run
   rather than per-PR.

   Runs when the corpus is reachable (repo root or test dir cwd, as with
   `bash test/run_node.sh test MenhirCorpus`); skips silently otherwise
   (sandboxed dune runtest). */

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

/* A typed invocation can retain its pair. Compare the resulting tree
   first, then require exact parentheses from the same typing parser
   in file mode, where only the invocation's own pair is omitted. */
let typed_as_file = (text, typed, file) =>
  equal_terms(typed, file)
  || String.is_substring(text, ~substring="^^")
  && Test_MenhirFuzz.equal_terms(typed, file)
  && Option.exists(
       Parser.read_segment(~root=Exp, ~loading=true, text), ~f=((seg, _)) =>
       equal_terms(MakeTerm.go(seg).term, file)
     );

let check_file = (path: string): unit => {
  /* Normalize as the load path does, rather than String.trim: that is the
     form the editor ever sees, and it lets ParsedCorpus share the parse with
     DocSlides.ReparseBackuptext, which checks the same programs. */
  let txt = In_channel.read_all(path) |> ParsedCorpus.normalize;
  let mk =
    ParsedCorpus.to_segment(~root=Exp, txt)
    |> Option.map(~f=seg => MakeTerm.go(seg).term);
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
  switch (mk, mh, gap) {
  | (_, _, Some(_reason)) => () /* known gap: tolerated, tracked above */
  | (Some(mk), Ok(mh), None) =>
    check(
      bool,
      "menhir == maketerm: " ++ path,
      true,
      typed_as_file(txt, mk, mh),
    );
    let loaded =
      PersistentZipper.parse_text(~source=path, ~root=Exp, txt)
      |> Option.value_exn;
    check(
      bool,
      "menhir == loaded: " ++ path,
      true,
      equal_terms(MakeTerm.from_zip_for_sem(loaded, ~root=Exp).term, mh),
    );
  | (Some(_), Error(err), None) =>
    fail("menhir rejects " ++ path ++ ": " ++ err)
  | (None, _, None) => () /* editor parser rejects it too; out of scope */
  };
};

let tests = (
  "MenhirCorpus",
  {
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
