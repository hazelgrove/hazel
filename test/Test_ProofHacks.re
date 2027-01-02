/* Tests for the proof helpers in ProofRule and ProofHacks that look through
   Parens and Projector wrappers. */

open Alcotest;

let parse_exp = (s: string) => {
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  };
};

/* Every subterm `t` of `exp` is found again from the index `exp_idx` gives
   it: nth_exp(t, exp_idx(t, exp), exp) is the subterm with t's id. */
let every_subterm_is_found_again = (exp: Language.Exp.t): bool => {
  open Language;
  let subterms = ref([]);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (cont, e) => {
          subterms := [e, ...subterms^];
          cont(e);
        },
      exp,
    );
  List.for_all(
    ~f=
      e =>
        switch (ProofHacks.nth_exp(e, ProofHacks.exp_idx(e, exp), exp)) {
        | Some(found) => Id.equal(Exp.rep_id(found), Exp.rep_id(e))
        | None => false
        },
    subterms^,
  );
};

let qcheck_nth_exp_inverts_exp_idx =
  QCheck.Test.make(
    ~name="nth_exp finds the term exp_idx counted to",
    ~count=1000,
    QCheck_Util.arb_exp(~minimal_idents=true, 30),
    every_subterm_is_found_again,
  );

let find_subterm_stops_early = () => {
  open Language;
  let (root, ascribed, inner_x) = {
    open IdTagged.FreshGrammar;
    let inner_x = Exp.var("x");
    let ascribed = Exp.asc(inner_x, Typ.int());
    (Exp.tuple([ascribed, Exp.var("x"), Exp.var("x")]), ascribed, inner_x);
  };
  let visits = ref(0);
  let found =
    Exp.find_subterm(
      ~f=
        e => {
          incr(visits);
          Id.equal(Exp.rep_id(e), Exp.rep_id(ascribed));
        },
      root,
    );
  check(
    option(testable(Id.pp, Id.equal)),
    "finds outer match",
    Some(Exp.rep_id(ascribed)),
    Option.map(found, ~f=Exp.rep_id),
  );
  check(int, "stops before child and later siblings", 2, visits^);
  visits := 0;
  let found_inner =
    Exp.find_subterm(
      ~f=
        e => {
          incr(visits);
          Id.equal(Exp.rep_id(e), Exp.rep_id(inner_x));
        },
      root,
    );
  check(
    option(testable(Id.pp, Id.equal)),
    "descends when outer does not match",
    Some(Exp.rep_id(inner_x)),
    Option.map(found_inner, ~f=Exp.rep_id),
  );
  check(int, "stops before later siblings", 3, visits^);
};

/* Reference full-tree scan: exp_idx and nth_exp must give the same pre-order
   indices and match count as walking the entire term. */
let exp_idx_and_nth_exp_match_full_scan = () => {
  open Language;
  let root = parse_exp("((x : Int) : ?) + (x : Int) + x");
  let needle = IdTagged.FreshGrammar.Exp.var("x");
  let occs = ref([]);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (cont, e) => {
          if (Equality.ignoring_ascriptions.exp(e, needle)) {
            occs := [e, ...occs^];
          };
          cont(e);
        },
      root,
    );
  let occs = List.rev(occs^);
  let id_t = testable(Id.pp, Id.equal);
  List.iteri(
    occs,
    ~f=(i, occ) => {
      check(
        int,
        "0-based pre-order exp_idx",
        i,
        ProofHacks.exp_idx(occ, root),
      );
      check(
        option(id_t),
        "nth_exp returns the same node",
        Some(Exp.rep_id(occ)),
        Option.map(ProofHacks.nth_exp(needle, i, root), ~f=Exp.rep_id),
      );
    },
  );
  check(
    option(id_t),
    "negative index returns None",
    None,
    Option.map(ProofHacks.nth_exp(needle, -1, root), ~f=Exp.rep_id),
  );
  check(
    option(id_t),
    "past-the-end index returns None",
    None,
    Option.map(
      ProofHacks.nth_exp(needle, List.length(occs), root),
      ~f=Exp.rep_id,
    ),
  );
  let missing_msg =
    switch (ProofHacks.exp_idx(needle, root)) {
    | idx => failf("expected exp_idx to raise for a fresh id, got %d", idx)
    | exception (Failure(msg)) => msg
    };
  check(
    string,
    "not-found reports the exact match count",
    Printf.sprintf(
      "exp_idx: e1 not found in e2 (found %d matches)",
      List.length(occs),
    ),
    missing_msg,
  );
};

let tests = (
  "ProofHacks",
  [
    test_case(
      "find_subterm stops at the first matching subterm",
      `Quick,
      find_subterm_stops_early,
    ),
    test_case(
      "exp_idx and nth_exp agree with a full pre-order scan",
      `Quick,
      exp_idx_and_nth_exp_match_full_scan,
    ),
    test_case("A saved index leads back to its own term", `Quick, () =>
      List.iter(
        ~f=
          src =>
            check(
              Alcotest.bool,
              src,
              true,
              every_subterm_is_found_again(parse_exp(src)),
            ),
        [
          "x + x + x",
          "(x : Int) + x",
          "((x : Int) : ?) + (x : Int)",
          "(x) + ((x))",
          "^^fold(x) + x",
          "f(x : Int)(x)",
          "fun x -> (fun x -> x)(x)",
        ],
      )
    ),
    QCheck_alcotest.to_alcotest(qcheck_nth_exp_inverts_exp_idx),
    test_case("Parenthesized forall body is an equality rule", `Quick, () =>
      List.iter(
        ~f=
          src =>
            check(
              Alcotest.bool,
              src,
              true,
              switch (Language.ProofRule.exp_to_rule(parse_exp(src))) {
              | { conclusion: Equality(_), _ } => true
              | { conclusion: Other(_), _ } => false
              },
            ),
        [
          "forall n -> n + 0 == n",
          "forall n -> (n + 0 == n)",
          "(forall n -> (n + 0 == n))",
          "^^fold(forall n -> ^^fold(n + 0 == n))",
        ],
      )
    ),
    test_case("exp_to_pat keeps every pattern-like form", `Quick, () =>
      List.iter(
        ~f=
          ((src, lossless)) => {
            /* The same text read as a pattern: the parameter of a lambda */
            let pat =
              switch (parse_exp("fun " ++ src ++ " -> ?").term) {
              | Fun(p, _, _, _) => p
              | _ => fail("expected a lambda for: " ++ src)
              };
            let converted = Language.ProofHacks.exp_to_pat(parse_exp(src));
            check(
              Alcotest.bool,
              src
              ++ " gives "
              ++ Language.Pat.show(converted)
              ++ " not "
              ++ Language.Pat.show(pat),
              true,
              Language.Pat.fast_equal(converted, pat),
            );
            let roundtripped =
              pat
              |> Language.ProofHacks.pat_to_exp
              |> Language.ProofHacks.exp_to_pat;
            /* Wild becomes true in pat_to_exp. Only those fixtures
               lose information on the way back to an expression. */
            if (lossless) {
              check(
                Alcotest.bool,
                src ++ " round-trips through pat_to_exp |> exp_to_pat",
                true,
                Language.Pat.fast_equal(roundtripped, pat),
              );
            };
          },
        [
          ("_", false),
          ("(a=x, _)", false),
          ("^^fold(x)", true),
          ("Some((x, _))", false),
          ("Nat.Z", true),
          ("Nat.S(n)", true),
          ("A.B.S(n)", true),
          ("Nat.S(next_value)", true),
        ],
      )
    ),
    test_case(
      "replace_exp reaches where function sugar does not rebind a variable",
      `Quick,
      () => {
        let program = parse_exp("fun n -> let g(n) = n in (n, g)");
        let body = {
          let (m, _) =
            Language.Statics.mk(
              Language.CoreSettings.on,
              Language.Builtins.ctx_init(Some(Int)),
              program,
            );
          switch (program.term) {
          | Fun(_, body, _, _) =>
            let uses = name =>
              Language.CoCtx.singleton(
                name,
                Util.Id.invalid,
                Language.Typ.temp(Unknown(Internal)),
              );
            Language.ProofHacks.replace_exp(
              m,
              parse_exp("n"),
              uses("n"),
              parse_exp("k"),
              uses("k"),
              [],
              body,
            );
          | _ => fail("expected a function")
          };
        };
        check(
          Alcotest.bool,
          "n becomes k in the body alone",
          true,
          Option.equal(
            Language.Equality.semantic.exp,
            body,
            Some(parse_exp("let g(m) = m in (k, g)")),
          ),
        );
      },
    ),
    test_case(
      "replace_exp stops at shadowed or capturing imports",
      `Quick,
      () => {
        let uses = name =>
          Language.CoCtx.singleton(
            name,
            Util.Id.invalid,
            Language.Typ.temp(Unknown(Internal)),
          );
        let run = (~blacklist=[], src) => {
          let exp = parse_exp(src);
          let (m, _) =
            Language.Statics.mk(
              Language.CoreSettings.on,
              Language.Builtins.ctx_init(Some(Int)),
              exp,
            );
          Language.ProofHacks.replace_exp(
            m,
            parse_exp("x"),
            uses("x"),
            parse_exp("k"),
            uses("k"),
            blacklist,
            exp,
          );
        };
        check(
          Alcotest.bool,
          "shadowed import leaves body unchanged",
          true,
          Option.equal(
            Language.Equality.semantic.exp,
            run("import M.(x) in x"),
            Some(parse_exp("import M.(x) in x")),
          ),
        );
        check(
          Alcotest.bool,
          "capturing import leaves body unchanged",
          true,
          Option.equal(
            Language.Equality.semantic.exp,
            run("import M.(k) in x"),
            Some(parse_exp("import M.(k) in x")),
          ),
        );
        check(
          Alcotest.bool,
          "non-conflicting import rewrites receiver and body",
          true,
          Option.equal(
            Language.Equality.semantic.exp,
            run("import f(x).(y) in x"),
            Some(parse_exp("import f(k).(y) in k")),
          ),
        );
        check(
          Alcotest.bool,
          "shadowed import rejects body that still uses a blacklisted variable",
          true,
          Option.is_none(run(~blacklist=["b"], "import M.(x) in b")),
        );
        check(
          Alcotest.bool,
          "import that also binds the blacklisted variable allows body",
          true,
          Option.equal(
            Language.Equality.semantic.exp,
            run(~blacklist=["b"], "import M.(x, b) in b"),
            Some(parse_exp("import M.(x, b) in b")),
          ),
        );
      },
    ),
    test_case("Folded sub-pattern yields one inductive hypothesis", `Quick, () =>
      List.iter(
        ~f=
          pat_src => {
            let src =
              "case (? : (rec t -> +Z+S(t))) | "
              ++ pat_src
              ++ " => 0 | _ => 1 end";
            let exp = parse_exp(src);
            let (m, _) =
              Language.Statics.mk(
                Language.CoreSettings.on,
                Language.Builtins.ctx_init(Some(Int)),
                exp,
              );
            let pat =
              switch (exp.term) {
              | Match(_, [(p, _), ..._]) => p
              | _ => fail("expected a case expression: " ++ src)
              };
            let t =
              switch (
                Language.Statics.Map.ty_of(Language.Pat.rep_id(pat), m)
              ) {
              | Some(t) => t
              | None => fail("no type for pattern: " ++ src)
              };
            check(
              Alcotest.int,
              pat_src,
              1,
              List.length(
                Language.ProofHacks.get_inductive_hypotheses(m, t, pat),
              ),
            );
          },
        ["S(n)", "S((n))", "S(^^fold(n))"],
      )
    ),
    test_case(
      "Tuple pattern binds under labels that agree or may yet agree",
      `Quick,
      () =>
      List.iter(
        ~f=
          ((src, expected)) => {
            let pat =
              switch (parse_exp("fun (" ++ src ++ ") -> ?").term) {
              | Fun(p, _, _, _) => p
              | _ => fail("expected a lambda for: " ++ src)
              };
            /* Some(whether x is bound at Int), or None for no context */
            let x_is_int =
              Language.ProofHacks.dhpat_extend_ctx(
                pat,
                Language.Typ.temp(Unknown(Internal)),
                Language.Ctx.empty,
              )
              |> Option.map(~f=ctx =>
                   switch (Language.Ctx.lookup_var(ctx, "x")) {
                   | Some(entry) =>
                     Language.Typ.equal(
                       entry.typ,
                       Language.Typ.temp(Atom(Int)),
                     )
                   | None => false
                   }
                 );
            check(option(bool), src, expected, x_is_int);
          },
        [
          ("(a=x, b=y) : (a=Int, b=Int)", Some(true)),
          ("(?=x, b=y) : (a=Int, b=Int)", Some(true)),
          ("(x, b=y) : (a=Int, b=Int)", Some(true)),
          ("(c=x, b=y) : (a=Int, b=Int)", None),
          ("(_=x, b=y) : (a=Int, b=Int)", None),
          ("(_=x, b=y) : (Int, b=Int)", Some(true)),
          ("(a=x, b=y) : (Int, b=Int)", None),
          ("(a=x, b=y) : (?=Int, b=Int)", Some(true)),
        ],
      )
    ),
  ],
);
