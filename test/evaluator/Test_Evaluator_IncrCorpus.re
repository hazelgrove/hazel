open Alcotest;
open Language;
open Haz3lcore;

/* Incremental evaluation against evaluation from scratch, over every
   program in the slide corpus: after each of a few random edits (ProgramEdits),
   the edited program evaluated both ways must agree. Programs that do not
   evaluate to a value within the step limit are skipped, and edits that
   change nothing; enough must be compared for the test to mean something.

   The required checks run `perf_incr --compare` (docs/performance.md, "Stale
   results"): the same comparison (SameResults) after one edit, of the last
   literal. This takes more edits, and also compares probe samples. */

let edits_per_program = 3;
let min_compared = 120;

let tests = (
  "Evaluator.IncrCorpus",
  [
    test_case(
      "incremental eval agrees with fresh eval after random edits, over the slide corpus",
      `Slow,
      () => {
        let files =
          ["hazel-programs", "../hazel-programs"]
          |> List.concat_map(~f=ParsedCorpus.find_hz)
          |> List.dedup_and_sort(~compare=String.compare);
        let compared = ref(0);
        /* As QCheck_alcotest does: run_node.sh sets it. */
        let seed =
          Sys.getenv("QCHECK_SEED")
          |> Option.bind(~f=Int.of_string_opt)
          |> Option.value(~default=42);
        let st = Stdlib.Random.State.make([|seed|]);
        /* Keep the edit sequence reproducible across changes to probing. */
        let probes = Stdlib.Random.State.make([|seed, 1|]);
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
              for (_ in 1 to edits_per_program) {
                let edit = ProgramEdits.gen(st);
                let edited = ProgramEdits.apply(edit, exp);
                /* Many programs have no place for some edits. */
                if (!Exp.fast_equal_with_annotations(exp, edited)) {
                  /* Probe the same places across the edit. Probing every
                     node in the larger corpus programs is too expensive. */
                  let probing = ProgramEdits.gen_probing(probes);
                  let few = exp => {
                    ...ProgramEdits.probes_of(exp, probing),
                    all: false,
                  };
                  Test_Evaluator_Properties.check_incremental_against_fresh(
                    ~probes_before=few(exp),
                    ~probes_after=few(edited),
                    ~same=
                      Alcotest.equal(
                        Test_Evaluator_IncrTypes.testable_as_shown,
                      ),
                    ~step_limit=200000,
                    ~compared,
                    ~msg=
                      Printf.sprintf(
                        "%s, %s: incremental and fresh agree",
                        Filename.basename(path),
                        ProgramEdits.show(edit),
                      ),
                    ~require_comparison=false,
                    exp,
                    edited,
                  );
                };
              };
            };
          },
        );
        Printf.eprintf(
          "compared %d edits across %d programs\n%!",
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
