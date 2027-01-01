open Alcotest;
open Language;
open Haz3lcore;

/* Incremental evaluation against evaluation from scratch, over every
   program in the slide corpus: after random edits and after incrementing
   each of the last three integers, both runs must agree. Programs that do not
   finish from scratch within the step limit are skipped, as are edits
   that change nothing. Each kind of edit has its own minimum count.

   The required checks run `perf_incr --compare` (docs/performance.md, "Stale
   results"): the same comparison (SameResults) after one edit, of the last
   literal. This takes more edits, and also compares probe samples. */

let edits_per_program = 3;
let min_compared = 120;

/* FastParse also accepts fragments. Complete missing operands as the
   editor does before passing a slide to the evaluator. */
let read_slide = src =>
  FastParse.of_text(~root=Exp, src)
  |> Option.map(~f=seg =>
       MakeTerm.from_zip_for_sem(Zipper.unzip(seg), ~root=Exp).term
     );

let compare_edit =
    (
      compared,
      path,
      exp,
      ~probes=Test_Evaluator_Prelude.no_probes,
      name,
      edited,
    ) =>
  Test_Evaluator_Properties.check_incremental_against_fresh(
    ~probes_before=probes,
    ~probes_after=probes,
    ~same=Alcotest.equal(Test_Evaluator_IncrTypes.testable_as_shown),
    ~step_limit=200000,
    ~compared,
    ~msg=
      Printf.sprintf(
        "%s, %s: incremental and fresh agree",
        Filename.basename(path),
        name,
      ),
    ~require_comparison=false,
    exp,
    edited,
  );

let check_count = (kind, files, compared) => {
  Printf.eprintf(
    "compared %d %s edits across %d programs\n%!",
    compared^,
    kind,
    List.length(files),
  );
  check(
    bool,
    Printf.sprintf(
      "at least %d %s edits compared (got %d)",
      min_compared,
      kind,
      compared^,
    ),
    true,
    compared^ >= min_compared,
  );
};

let tests = (
  "Evaluator.IncrCorpus",
  [
    test_case(
      "incremental eval agrees with fresh eval after random and integer edits, over the slide corpus",
      `Slow,
      () => {
        let files =
          ["hazel-programs", "../hazel-programs"]
          |> List.concat_map(~f=ParsedCorpus.find_hz)
          |> List.dedup_and_sort(~compare=String.compare);
        let random = ref(0);
        let integers = ref(0);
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
            let src = In_channel.read_all(path) |> ParsedCorpus.normalize;
            switch (read_slide(src)) {
            | None => ()
            | Some(exp) =>
              for (i in 1 to edits_per_program) {
                let edit = ProgramEdits.gen(st);
                let edited = ProgramEdits.apply(edit, exp);
                /* Many programs have no place for some edits. */
                if (!Exp.fast_equal_with_annotations(exp, edited)) {
                  /* Probe the same places across the edit. Probing every
                     node in the larger corpus programs is too expensive. */
                  let probing = ProgramEdits.gen_probing(probes);
                  let few = {
                    ...ProgramEdits.probes_of(exp, probing),
                    all: false,
                  };
                  compare_edit(
                    random,
                    path,
                    exp,
                    ~probes=few,
                    ProgramEdits.show(edit),
                    edited,
                  );
                };
                /* Start each edit at the original slide. Count from the
                   last integer and wrap on shorter slides. */
                Option.iter(
                  ProgramEdits.increment_integer(- i, exp), ~f=edited =>
                  compare_edit(
                    integers,
                    path,
                    exp,
                    Printf.sprintf("integer %d from the end", i),
                    edited,
                  )
                );
              }
            };
          },
        );
        check_count("random", files, random);
        check_count("integer", files, integers);
      },
    ),
    test_case(
      "Integer edits distinguish repeated values and wrap",
      `Quick,
      () => {
        let exp = Option.value_exn(read_slide("(0, 0)"));
        let edits =
          List.init(3, ~f=i =>
            ProgramEdits.increment_integer((-1) - i, exp) |> Option.value_exn
          );
        check(
          list(Test_Evaluator_Prelude.testable_core_exp),
          "last, previous, last",
          List.map(["(0, 1)", "(1, 0)", "(0, 1)"], ~f=AtOnce.exp),
          edits,
        );
      },
    ),
    test_case(
      "a slide ending in a semicolon has a hole for its last expression",
      `Quick,
      () =>
      switch (read_slide("0;")) {
      | Some({
          term: Seq({ term: Atom(Int(_)), _ }, { term: EmptyHole, _ }),
          _,
        }) =>
        ()
      | _ => fail("expected a sequence of an integer and a hole")
      }
    ),
  ],
);
