/* MakeTerm must scale linearly in the size of a program (#2588).

   Each test times the same kind of program at two sizes, n and 4n, in this
   process, and fails if the larger costs more than `max_ratio` times the
   smaller. A ratio, not a time, so a slow or busy machine slows both runs
   alike. Linear work costs about 4x (4.0-4.7x measured here); quadratic
   work up to 16x, less where linear work still dominates at these sizes:
   before the fix, 14x for the list literal and 9-10x for the let chain.
   Each limit sits between the two. Each size takes the best of a few runs,
   and every run is on a freshly parsed program so that no memo table along
   the way has seen it.

   The programs are the shapes that were quadratic:
   - a long list literal: a chain of commas in one segment (Skel.mk popped
     the whole chain for every comma; root pieces were looked up by
     List.nth; completion appended to its accumulator per piece);
   - a long let chain: a skeleton as deep as the program is long (secondary
     collection called Skel.range at every node). */

open Alcotest;
open Haz3lcore;

let list_literal = (n: int): string =>
  "let xs = ["
  ++ String.concat(~sep=", ", List.init(n, ~f=i => string_of_int(i + 1)))
  ++ "] in 0";

let let_chain = (n: int): string =>
  String.concat(
    List.init(n, ~f=i =>
      i == 0
        ? "let x0 = 0 in\n"
        : Printf.sprintf("let x%d = x%d + 1 in\n", i, i - 1)
    ),
  )
  ++ Printf.sprintf("x%d + 0", n - 1);

let fresh_zipper = (text: string): Zipper.t =>
  switch (FastParse.of_text(~root=Exp, text)) {
  | Some(seg) =>
    Zipper.unzip(~direction=Right, seg)
    |> Zipper.remold_regrout(Left, ~root=Exp)
  | None => fail("cannot parse a generated program")
  };

/* Best of `reps` runs of f on fresh inputs, in milliseconds. */
let best_ms = (~reps: int, mk_input: unit => 'a, f: 'a => unit): float => {
  let best = ref(Float.infinity);
  for (_ in 1 to reps) {
    let input = mk_input();
    let t0 = Stdlib.Sys.time();
    f(input);
    best := Float.min(best^, (Stdlib.Sys.time() -. t0) *. 1000.);
  };
  best^;
};

let check_linear =
    (
      name: string,
      ~n: int,
      ~reps: int,
      ~max_ratio: float,
      mk_input: int => 'a,
      f: 'a => unit,
    )
    : unit => {
  /* warm up, so that the first timed run is not charged for it */
  f(mk_input(n / 4));
  let small = best_ms(~reps, () => mk_input(n), f);
  let large = best_ms(~reps, () => mk_input(4 * n), f);
  let ratio = large /. Float.max(small, 0.1);
  Printf.printf(
    "SCALING %s: n=%d %.1fms, n=%d %.1fms, ratio %.1f (max %.1f)\n",
    name,
    n,
    small,
    4 * n,
    large,
    ratio,
    max_ratio,
  );
  if (Float.(ratio > max_ratio)) {
    failf(
      "%s: 4x the program took %.1fx the time (%.1fms vs %.1fms), over %.1fx: superlinear, likely quadratic (see #2588)",
      name,
      ratio,
      large,
      small,
      max_ratio,
    );
  };
};

let from_zip_for_sem = (z: Zipper.t): unit =>
  ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp): MakeTerm.t);

let tests = (
  "MakeTermScaling",
  [
    test_case("list literal: MakeTerm.from_zip_for_sem", `Quick, () =>
      check_linear(
        "list literal",
        ~n=400,
        ~reps=3,
        ~max_ratio=9.0,
        n => fresh_zipper(list_literal(n)),
        from_zip_for_sem,
      )
    ),
    test_case("let chain: secondary collection", `Quick, () =>
      check_linear(
        "let chain",
        ~n=800,
        ~reps=2,
        ~max_ratio=7.0,
        n =>
          switch (FastParse.of_text(~root=Exp, let_chain(n))) {
          | Some(seg) => seg
          | None => fail("cannot parse a generated program")
          },
        seg => ignore(Segment.SecondaryCollection.collect(seg)),
      )
    ),
    /* the fixes above change how pieces are found, not which: a large
       program still comes out whole */
    test_case(
      "list literal: every element survives",
      `Quick,
      () => {
        let n = 1000;
        switch (
          MakeTerm.from_zip_for_sem(
            fresh_zipper(list_literal(n)),
            ~root=Exp,
          ).
            term
        ) {
        | {term: Let(_, {term: ListLit(xs), _}, _), _} =>
          check(int, "elements", n, List.length(xs))
        | _ => fail("not a let of a list literal")
        };
      },
    ),
  ],
);
