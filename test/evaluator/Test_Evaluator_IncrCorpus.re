open Alcotest;
open Haz3lcore;

/* Incremental evaluation against evaluation from scratch, over every
   program in the slide corpus: each program's first few int literals are
   edited in place, one at a time, ids kept (as a text edit keeps them), and
   the edited program evaluated both ways must agree. Programs that do not
   evaluate to a value within the step limit, or have no int literal, are
   skipped; enough must be compared for the test to mean something.

   The required checks run `perf_incr --compare` (docs/performance.md, "Stale
   results"): the same comparison (SameResults) after one edit, of the last
   literal. This takes more edits, and also compares probe samples. */

let edits_per_program = 3;
let min_compared = 120;

let tests = (
  "Evaluator.IncrCorpus",
  [
    test_case(
      "incremental eval agrees with fresh eval after literal edits, over the slide corpus",
      `Slow,
      () => {
        let files =
          ["hazel-programs", "../hazel-programs"]
          |> List.concat_map(~f=ParsedCorpus.find_hz)
          |> List.dedup_and_sort(~compare=String.compare);
        let compared = ref(0);
        List.iter(
          files,
          ~f=path => {
            let src =
              In_channel.read_all(path)
              |> Util.StringUtil.trim_leading
              |> Util.StringUtil.strip_final_newline;
            switch (FastParse.of_text(~root=Exp, src)) {
            | None => ()
            | Some(seg) =>
              let exp = MakeTerm.go(seg).term;
              for (literal_index in 0 to edits_per_program - 1) {
                Test_Evaluator_Properties.check_incremental_against_fresh_after_edit(
                  ~step_limit=200000,
                  ~compared,
                  ~literal_index,
                  ~msg=
                    Printf.sprintf(
                      "%s, literal %d: incremental and fresh agree",
                      Filename.basename(path),
                      literal_index,
                    ),
                  ~require_comparison=false,
                  exp,
                );
              };
            };
          },
        );
        Printf.eprintf(
          "compared %d literal edits across %d programs\n%!",
          compared^,
          List.length(files),
        );
        check(
          bool,
          Printf.sprintf(
            "at least %d edits compared (got %d)",
            min_compared,
            compared^,
          ),
          true,
          compared^ >= min_compared,
        );
      },
    ),
  ],
);
