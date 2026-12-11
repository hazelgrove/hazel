open Alcotest;
open Language;
open Test_ProofMap.Harness;

/* A fact named `name : kind` is a law of that kind when its statement has
 * the kind's shape. An `assoc` law lets a focus select a run of a chain
 * of its operator, citing the law. */

let name_marks = (src: string): list(Mark.t) =>
  Id.Map.fold(
    (_, info: Info.t, marks) =>
      switch (info) {
      | InfoHypPat({marks: [_, ..._] as found, _}) => found @ marks
      | _ => marks
      },
    Test_Statics_Prelude.statics(Test_Statics_Prelude.parse_exp(src)),
    [],
  );

let f_def = "let f = fun (x: Int, y: Int) -> x + y in ";

let assoc_statement = "forall a: Int -> forall b: Int -> forall c: Int -> f(f(a, b), c) == f(a, f(b, c))";

let test_a_law_of_its_kind_is_unmarked = () =>
  List.iter(
    ~f=
      ((statement, why)) =>
        check(
          int,
          why,
          0,
          List.length(
            name_marks(
              f_def
              ++ "theorem f_assoc : assoc = "
              ++ statement
              ++ " proof ? in 0",
            ),
          ),
        ),
    [
      (assoc_statement, "f(f(a, b), c) == f(a, f(b, c))"),
      (
        "forall a: Int -> forall b: Int -> forall c: Int -> f(a, f(b, c)) == f(f(a, b), c)",
        "either way round",
      ),
    ],
  );

let test_a_bad_declaration_is_marked = () =>
  List.iter(
    ~f=
      ((theorem, expected, why)) =>
        check(
          bool,
          why,
          true,
          List.exists(
            name_marks(f_def ++ theorem ++ " proof ? in 0"),
            ~f=expected,
          ),
        ),
    [
      (
        "theorem t : comm = " ++ assoc_statement,
        fun
        | Mark.UnknownLawKind("comm") => true
        | _ => false,
        "an unknown kind",
      ),
      (
        "theorem t : assoc = forall a: Int -> forall b: Int -> f(a, b) == f(b, a)",
        fun
        | Mark.NotALaw(Assoc, NotAssociativity) => true
        | _ => false,
        "a statement without the kind's shape",
      ),
      (
        "theorem t : assoc = forall a: Int -> forall b: Int -> forall c: Int -> f(f(a, b), c) == f(a, f(c, b))",
        fun
        | Mark.NotALaw(Assoc, NotAssociativity) => true
        | _ => false,
        "operands out of order",
      ),
      (
        "theorem t : assoc = forall a: Int -> forall b: Int -> forall c: Int -> a > 0 ==> f(f(a, b), c) == f(a, f(b, c))",
        fun
        | Mark.NotALaw(Assoc, HasPremises) => true
        | _ => false,
        "an assoc law has no premises",
      ),
    ],
  );

let focus = (pm: ProofMap.t, proof: Proof.t): ProofMap.entry => {
  let first =
    switch (proof.term) {
    | Seq(first, _) => first
    | _ => proof
    };
  switch (ProofMap.lookup(Proof.rep_id(first), pm)) {
  | Some(entry) => entry
  | None => Alcotest.fail("no entry for the focus\n" ++ dump(pm, proof))
  };
};

let outgoing = (entry: ProofMap.entry): string =>
  switch (entry.outgoing) {
  | Some(e) => print_exp(e)
  | None => Alcotest.fail("no outgoing goal")
  };

let with_law = (~proof="rewrite refl end", theorem) =>
  f_def
  ++ "theorem f_assoc : assoc = "
  ++ assoc_statement
  ++ " proof "
  ++ proof
  ++ " in "
  ++ theorem;

let test_a_declared_law_makes_runs = () => {
  let (pm, proof) =
    run_named(
      "t",
      with_law(
        "theorem t = f(f(1, 2), 3) == 6 proof at f(2, 3) do step end; ? in t",
      ),
    );
  check(
    string,
    "`f(2, 3)` is a run of `f(f(1, 2), 3)`",
    "f(1, x + y) == 6",
    outgoing(focus(pm, proof))
    |> String.substr_replace_all(~pattern="2 + 3", ~with_="x + y"),
  );
};

let test_without_a_law_there_is_no_run = () => {
  let (pm, proof) =
    run_named(
      "t",
      f_def
      ++ "theorem f_assoc = "
      ++ assoc_statement
      ++ " proof ? in theorem t = f(f(1, 2), 3) == 6 proof at f(2, 3) do step end in t",
    );
  check(
    bool,
    "the same statement, not declared a law",
    true,
    has_mark_kind(
      pm,
      proof,
      fun
      | PatternNotFound(_) => true
      | _ => false,
    ),
  );
};

let test_an_unfinished_law_is_cited = () => {
  let (pm, proof) =
    run_named(
      "t",
      with_law(
        ~proof="?",
        "theorem t = f(f(1, 2), 3) == 6 proof at f(2, 3) do step end; ? in t",
      ),
    );
  check(
    bool,
    "the focus rests on the law's statement",
    true,
    List.exists(focus(pm, proof).obligations, ~f=(o: Obligation.t) =>
      Poly.equal(o.kind, Citation)
    ),
  );
};

let test_a_run_incurs_its_parts_conditions = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = forall x: Int -> forall z: Int -> 1 + 2 + x / z == 3 + x / z proof at 1 + 2 do step end; ? in t",
    );
  check(
    int,
    "no condition when the run is closed arithmetic",
    0,
    List.length(focus(pm, proof).obligations),
  );
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = forall x: Int -> forall z: Int -> 1 + x / z + 2 == x / z + 3 proof at x / z + 2 do ? end; ? in t",
    );
  check(
    bool,
    "the divisor of a regrouped part",
    true,
    List.exists(focus(pm, proof).obligations, ~f=(o: Obligation.t) =>
      Poly.equal(o.kind, Definedness)
    ),
  );
};

let test_a_hypothesis_law_makes_runs = () => {
  let (pm, proof) =
    run_named(
      "t",
      f_def
      ++ "theorem t = ("
      ++ assoc_statement
      ++ ") ==> f(f(1, 2), 3) == 6 proof assume h : assoc = "
      ++ assoc_statement
      ++ " => at f(2, 3) do step end; ? in t",
    );
  let rec body = (p: Proof.t) =>
    switch (p.term) {
    | Assume(_, _, inner) => inner
    | Seq(first, _) => body(first)
    | _ => Alcotest.fail("no assume")
    };
  check(
    bool,
    "an assumed law is used in its scope",
    false,
    has_mark_kind(
      pm,
      body(proof),
      fun
      | PatternNotFound(_) => true
      | _ => false,
    ),
  );
};

let test_a_kind_round_trips = () => {
  let printed = (src: string) =>
    print_exp(Test_Statics_Prelude.parse_exp(src));
  let once =
    printed(
      "theorem t : assoc = forall a -> forall b -> forall c -> a + b + c == a + (b + c) proof ? in t",
    );
  check(
    string,
    "parsed and printed",
    "theorem t:assoc = forall a -> forall b -> forall c -> a + b + c == a + (b + c) proof ? in t",
    once,
  );
  check(string, "and parsed again", once, printed(once));
};

let tests = (
  "Evaluator.Laws",
  [
    test_case(
      "a law of its kind is unmarked",
      `Quick,
      test_a_law_of_its_kind_is_unmarked,
    ),
    test_case(
      "a bad declaration is marked",
      `Quick,
      test_a_bad_declaration_is_marked,
    ),
    test_case(
      "a declared law makes runs",
      `Quick,
      test_a_declared_law_makes_runs,
    ),
    test_case(
      "without a law there is no run",
      `Quick,
      test_without_a_law_there_is_no_run,
    ),
    test_case(
      "an unfinished law is cited",
      `Quick,
      test_an_unfinished_law_is_cited,
    ),
    test_case(
      "a run incurs its parts' conditions",
      `Quick,
      test_a_run_incurs_its_parts_conditions,
    ),
    test_case(
      "a hypothesis law makes runs",
      `Quick,
      test_a_hypothesis_law_makes_runs,
    ),
    test_case("a kind round-trips", `Quick, test_a_kind_round_trips),
  ],
);
