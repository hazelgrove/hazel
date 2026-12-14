open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Poly;

/* Tests for the big-step proof checking phase. Each test parses a
 * program containing a theorem, evaluates it through the big-step
 * evaluator, and inspects the resulting EvaluatorState.proof_map for
 * the mark we expect on the proof term just inside the theorem. */

/* The harness the proof tests share: run a program, find a theorem's
 * proof, and check the proof map, printing every proof node's goals and
 * marks on failure. */
module Harness = {
  let statics_and_elab = (exp: Exp.t): (Statics.Map.t, Exp.t) =>
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Operators.default_mode)),
      exp,
    );

  let eval_with_proof =
      (exp: Exp.t): (EvaluatorState.t, Statics.Map.t, Exp.t) => {
    let (statics, elab) = statics_and_elab(exp);
    let (_, state) =
      Evaluator.evaluate(~statics, ~env=Builtins.env_init, elab);
    (state, statics, elab);
  };

  /* Find a Theorem's proof sub-term in the elaborated expression. We use
   * map_term's stash side-channel to capture the first Theorem proof we
   * encounter; test programs only contain one. */
  let find_theorem_proof = (e: Exp.t): option(Proof.t) => {
    let found = ref(None);
    let f_exp = (continue, e: Exp.t): Exp.t => {
      switch (e.term) {
      | Theorem(_, _, proof, _) when found^ == None =>
        found := Some(proof);
        e;
      | _ => continue(e)
      };
    };
    let _ = TermBase.Exp.map_term(~f_exp, e);
    found^;
  };

  let proof_of = (elab: Exp.t): Proof.t =>
    switch (find_theorem_proof(elab)) {
    | Some(p) => p
    | None => Alcotest.fail("no theorem found in elaborated expression")
    };

  let proof_entry = (state: EvaluatorState.t, elab: Exp.t): ProofMap.entry =>
    switch (
      ProofMap.lookup(
        Proof.rep_id(proof_of(elab)),
        EvaluatorState.get_proof_map(state),
      )
    ) {
    | Some(entry) => entry
    | None => Alcotest.fail("no proof-map entry for theorem proof")
    };

  let elaborated_exp = (src: string): Exp.t => {
    let (_, elab) = statics_and_elab(parse_exp(src));
    elab;
  };

  let check_exp = (msg: string, expected: string, actual: Exp.t) =>
    Alcotest.check(
      Alcotest.bool,
      msg,
      true,
      Exp.fast_equal(elaborated_exp(expected), actual),
    );

  let require_exp = (msg: string, exp: option(Exp.t)): Exp.t =>
    switch (exp) {
    | Some(exp) => exp
    | None => Alcotest.fail(msg)
    };

  /* Find the proof of the theorem bound to `name`, for programs with
   * several theorems (e.g. a guarded lemma and its use site). */
  let rec pat_var_name = (p: Pat.t): option(string) =>
    switch (p.term) {
    | Var(x) => Some(x)
    | Parens(p)
    | Projector(_, p)
    | Asc(p, _) => pat_var_name(p)
    | _ => None
    };

  let find_theorem_proof_named = (name: string, e: Exp.t): option(Proof.t) => {
    let found = ref(None);
    let f_exp = (continue, e: Exp.t): Exp.t => {
      switch (e.term) {
      | Theorem(p, _, proof, _) when pat_var_name(p) == Some(name) =>
        if (found^ == None) {
          found := Some(proof);
        };
        continue(e);
      | _ => continue(e)
      };
    };
    let _ = TermBase.Exp.map_term(~f_exp, e);
    found^;
  };

  let proof_of_named = (name: string, elab: Exp.t): Proof.t =>
    switch (find_theorem_proof_named(name, elab)) {
    | Some(p) => p
    | None => Alcotest.fail("no theorem named " ++ name)
    };

  let print_exp = (e: Exp.t): string =>
    e
    |> Haz3lcore.ExpToSegment.exp_to_segment(
         ~settings=Haz3lcore.ExpToSegment.Settings.editable(~inline=true),
       )
    |> Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[]);

  /* Walk the inner proof recursively and collect the first proof sub-term
   * whose mark list is non-empty. Used to locate whichever sub-step the
   * checker reported a mark against. */
  let rec find_marked_sub =
          (pm: ProofMap.t, proof: Proof.t)
          : option((Id.t, list(ProofMark.t))) => {
    let id = Proof.rep_id(proof);
    let marks = ProofMap.marks_of(id, pm);
    if (marks != []) {
      Some((id, marks));
    } else {
      switch (proof.term) {
      | Seq(p1, p2) =>
        switch (find_marked_sub(pm, p1)) {
        | Some(_) as s => s
        | None => find_marked_sub(pm, p2)
        }
      | Parens(body)
      | Forall(_, body)
      | Assume(_, _, body)
      | Alias(_, _, body)
      | Generalize(_, body)
      | Revert(_, _, body) => find_marked_sub(pm, body)
      | Have(_, _, sub, body) =>
        switch (find_marked_sub(pm, sub)) {
        | Some(_) as s => s
        | None => find_marked_sub(pm, body)
        }
      | Cases(_, cases)
      | Induction(_, cases) =>
        let rec scan = (
          fun
          | [] => None
          | [(_p, body), ...rest] =>
            switch (find_marked_sub(pm, body)) {
            | Some(_) as s => s
            | None => scan(rest)
            }
        );
        scan(cases);
      | EmptyHole
      | Invalid(_)
      | MultiHole(_)
      | AxiomStep(_)
      | AlgebriteStep(_)
      | EvalStep => None
      | Focus({body, _}) => find_marked_sub(pm, body)
      };
    };
  };

  let has_mark_kind =
      (pm: ProofMap.t, proof: Proof.t, pred: ProofMark.t => bool): bool =>
    switch (find_marked_sub(pm, proof)) {
    | Some((_, marks)) => List.exists(~f=pred, marks)
    | None => false
    };

  /* A lemma that does what `refl` does, for citing where the citation
   * should need its instantiation standard: the built-in `refl` holds at
   * every term, so it doesn't. */
  let refl_lemma = {|theorem same = forall y -> (y == y) == true proof at y == y do rewrite refl end end; rewrite refl end in |};

  /* Runs `src`, returning the proof map and its first theorem's proof. */
  let run = (src: string): (ProofMap.t, Proof.t) => {
    let (state, _, elab) = src |> parse_exp |> eval_with_proof;
    (EvaluatorState.get_proof_map(state), proof_of(elab));
  };

  let run_named = (name: string, src: string): (ProofMap.t, Proof.t) => {
    let (state, _, elab) = src |> parse_exp |> eval_with_proof;
    (EvaluatorState.get_proof_map(state), proof_of_named(name, elab));
  };

  /* `e` as the stepper shows it at the step `id`. */
  let shown = (pm: ProofMap.t, id: Id.t, e: Exp.t): Exp.t =>
    switch (ProofMap.lookup(id, pm)) {
    | Some({ctx, _}) => Shown.exp(Shown.fold(SemanticCtx.get_env(ctx), e))
    | None => e
    };

  /* The obligations recorded in `proof`, each goal as the stepper shows
   * it. */
  let shown_obligations = (pm: ProofMap.t, proof: Proof.t) =>
    ProofMap.obligations_of_proof(pm, proof)
    |> List.map(~f=(ob: Obligation.t) =>
         {
           ...ob,
           goal: shown(pm, ob.origin, ob.goal),
         }
       );

  /* `run`, with the obligations recorded in the proof. */
  let obligations = (src: string): (ProofMap.t, Proof.t, list(Obligation.t)) => {
    let (pm, proof) = run(src);
    (pm, proof, shown_obligations(pm, proof));
  };

  let obligations_named =
      (name: string, src: string): (ProofMap.t, Proof.t, list(Obligation.t)) => {
    let (pm, proof) = run_named(name, src);
    (pm, proof, shown_obligations(pm, proof));
  };

  let incoming_of = (pm: ProofMap.t, p: Proof.t): Exp.t =>
    switch (ProofMap.lookup(Proof.rep_id(p), pm)) {
    | Some({incoming: Some(e), _}) => e
    | _ => Alcotest.fail("no incoming goal recorded for the proof node")
    };

  let contains = (haystack: string, needle: string): bool => {
    let hl = String.length(haystack);
    let nl = String.length(needle);
    let rec go = i =>
      i
      + nl <= hl
      && (String.sub(haystack, ~pos=i, ~len=nl) == needle || go(i + 1));
    nl == 0 || go(0);
  };

  /* On one line, and cut short when long. */
  let trunc = (s: string): string => {
    let s = String.map(~f=c => c == '\n' ? ' ' : c, s);
    String.length(s) > 2000 ? String.sub(s, ~pos=0, ~len=2000) ++ " ..." : s;
  };

  let show_obligation = (ob: Obligation.t): string =>
    trunc(print_exp(ob.goal))
    ++ " ["
    ++ Obligation.show_discharge(ob.discharge)
    ++ "]";

  /* The `!!e` goals among `obs`, printed. */
  let standardness_goals = (obs: list(Obligation.t)): list(string) =>
    obs
    |> List.filter(~f=(ob: Obligation.t) => ob.kind == Standardness)
    |> List.map(~f=(ob: Obligation.t) => print_exp(ob.goal));

  /* Each step of `proof` with its incoming and outgoing goals, marks and
   * obligations, indented by nesting, for failure messages. */
  let dump = (pm: ProofMap.t, proof: Proof.t): string => {
    let rec go = (indent: string, p: Proof.t): string => {
      let exp_str = (e: option(Exp.t)): string =>
        switch (e) {
        | Some(e) => trunc(print_exp(shown(pm, Proof.rep_id(p), e)))
        | None => "<none>"
        };
      let (inc, out, marks, obs) =
        switch (ProofMap.lookup(Proof.rep_id(p), pm)) {
        | Some({incoming, outgoing, marks, obligations, _}) => (
            exp_str(incoming),
            exp_str(outgoing),
            marks
            |> List.map(~f=m => trunc(ProofMark.show(m)))
            |> String.concat(~sep="; "),
            obligations
            |> List.map(~f=(ob: Obligation.t) =>
                 show_obligation({
                   ...ob,
                   goal: shown(pm, ob.origin, ob.goal),
                 })
               )
            |> String.concat(~sep="; "),
          )
        | None => ("<no entry>", "", "", "")
        };
      let here =
        indent
        ++ Proof.show_cls(Proof.cls_of_term(p.term))
        ++ "\n"
        ++ indent
        ++ "  in:  "
        ++ inc
        ++ "\n"
        ++ indent
        ++ "  out: "
        ++ out
        ++ (marks == "" ? "" : "\n" ++ indent ++ "  marks: " ++ marks)
        ++ (obs == "" ? "" : "\n" ++ indent ++ "  obs: " ++ obs);
      /* A sequence's steps line up; anything else nests. */
      let inner =
        switch (p.term) {
        | Seq(_) => indent
        | _ => indent ++ "  "
        };
      String.concat(
        ~sep="\n",
        [here, ...List.map(~f=go(inner), Proof.children(p))],
      );
    };
    go("", proof);
  };

  let check_mark_free = (msg, pm, proof) =>
    switch (find_marked_sub(pm, proof)) {
    | None => ()
    | Some((_, marks)) =>
      Alcotest.fail(
        msg
        ++ ": expected no marks, got "
        ++ String.concat(~sep="; ", List.map(~f=ProofMark.show, marks))
        ++ "\n--- proof dump ---\n"
        ++ dump(pm, proof),
      )
    };

  let check_status = (msg, expected: ProofMap.full_status, pm, proof) => {
    let actual = ProofMap.full_status_of_proof(pm, proof);
    if (actual != expected) {
      Alcotest.fail(
        msg
        ++ "\nexpected: "
        ++ ProofMap.show_full_status(expected)
        ++ "\ngot:      "
        ++ ProofMap.show_full_status(actual)
        ++ "\n--- proof dump ---\n"
        ++ dump(pm, proof),
      );
    };
  };

  let check_proven = (msg, pm, proof) =>
    check_status(msg, ProofMap.Proven, pm, proof);

  /* Tests leave lemmas unfinished (`proof ?`) to use them as axioms, and
   * citing one rests on it: an obligation of its own. These helpers set
   * those citations aside. */
  let without_citations = (obs: list(Obligation.t)) =>
    List.filter(~f=(ob: Obligation.t) => ob.kind != Citation, obs);

  /* Proven, or proven given the unfinished lemmas it cites. */
  let check_proven_given_lemmas = (msg, pm, proof) =>
    switch (ProofMap.full_status_of_proof(pm, proof)) {
    | ProvenModulo(obs) when without_citations(obs) == [] => ()
    | _ => check_proven(msg, pm, proof)
    };

  let check_obligation_count = (msg, expected: int, pm, proof) => {
    let count =
      List.length(
        without_citations(ProofMap.obligations_of_proof(pm, proof)),
      );
    if (count != expected) {
      Alcotest.fail(
        msg
        ++ "\nexpected "
        ++ string_of_int(expected)
        ++ " obligations, got "
        ++ string_of_int(count)
        ++ "\n--- proof dump ---\n"
        ++ dump(pm, proof),
      );
    };
  };

  /* The full status of the theorem `name`'s proof, by constructor. */
  let status_of = (name, src): string => {
    let (pm, proof) = run_named(name, src);
    switch (ProofMap.full_status_of_proof(pm, proof)) {
    | Proven => "Proven"
    | ProvenModulo(_) => "ProvenModulo"
    | Incomplete => "Incomplete"
    };
  };
};
include Harness;

let outgoing = (pm: ProofMap.t, proof: Proof.t): Exp.t =>
  switch (ProofMap.lookup(Proof.rep_id(proof), pm)) {
  | Some({outgoing: Some(e), _}) => e
  | Some({outgoing: None, _})
  | None => Alcotest.fail("no outgoing goal\n" ++ dump(pm, proof))
  };

let check_marked = (msg, mark: ProofMark.t => bool, (pm, proof)) =>
  if (!has_mark_kind(pm, proof, mark)) {
    Alcotest.fail(msg ++ "\n--- proof dump ---\n" ++ dump(pm, proof));
  };

/* Proofs the checker accepts, by theorem name and program. */
let proven = [
  (
    "refl",
    "t",
    {|theorem t = 1 == 1 proof at 1 == 1 do rewrite refl end end in t|},
  ),
  (
    "refl under the theorem's own forall",
    "t",
    {|theorem t = forall x -> x == x proof at x == x do rewrite refl end end in t|},
  ),
  (
    "two chained eval steps",
    "thm",
    {|theorem thm = 1 + 4 == 5 proof at 1 + 4 do step end; at 5 == 5 do step end in thm|},
  ),
  (
    "the built-in axiom and_comm",
    "t",
    {|theorem t = (true && false) == (false && true) proof at true && false do rewrite and_comm end end; at (false && true) == (false && true) do rewrite refl end end in t|},
  ),
  (
    "the built-in axiom impl_def",
    "t",
    {|theorem t = forall p -> forall q -> (p ==> q) == (!p || q) proof at p ==> q do rewrite impl_def end end; at (!p || q) == (!p || q) do rewrite refl end end in t|},
  ),
  (
    "the built-in axiom nil_app",
    "t",
    {|theorem t = forall m: [Int] -> [] @ m == m proof at [] @ m do rewrite nil_app end end; rewrite refl end in t|},
  ),
  (
    "the built-in axiom cons_app",
    "t",
    {|theorem t = forall x: Int -> forall l: [Int] -> forall m: [Int] -> (x :: l) @ m == x :: (l @ m) proof at (x :: l) @ m do rewrite cons_app end end; rewrite refl end in t|},
  ),
  (
    "a pattern target: $e == $e",
    "t",
    {|theorem t = 1 == 1 proof at $e == $e do rewrite refl end end in t|},
  ),
  (
    "a pattern target under a binder, which needn't name it",
    "t",
    {|theorem t = forall x -> x == x proof at $e == $e do rewrite refl end end in t|},
  ),
  /* Theorems live in their own namespace, so a value binding of the same
   * name doesn't hide `lem` from the citation. */
  (
    "a citation survives a value of the same name",
    "g",
    {|theorem lem = 1 + 1 == 2 proof at 1 + 1 do step end; at 2 == 2 do rewrite refl end end in let lem = 5 in theorem g = (1 + 1) + 1 == 3 proof at 1 + 1 do rewrite lem end end; at 2 + 1 do step end; at 3 == 3 do rewrite refl end end in lem|},
  ),
  /* A theorem's name is not a value: the body is ordinary code. */
  (
    "a theorem whose body ignores it",
    "t",
    {|theorem t = 1 == 1 proof at 1 == 1 do rewrite refl end end in 7|},
  ),
];

let proven_tests =
  List.map(
    ~f=
      ((what, name, src)) =>
        test_case(
          "proven: " ++ what,
          `Quick,
          () => {
            let (pm, proof) = run_named(name, src);
            check_proven(src, pm, proof);
          },
        ),
    proven,
  );

/* The goal a proof leaves, by program and expected goal. */
let outgoing_tests =
  List.map(
    ~f=
      ((what, src, expected)) =>
        test_case(
          "leaves the goal: " ++ what,
          `Quick,
          () => {
            let (pm, proof) = run(src);
            check_exp(dump(pm, proof), expected, outgoing(pm, proof));
          },
        ),
    [
      (
        "one eval step, in a theorem whose body is still empty",
        "theorem thm = 1 + 4 == 5 proof \nat 1 + 4 do step end\n  in",
        "5 == 5",
      ),
      /* The pattern locates `1 + 2`, and that subterm steps. */
      (
        "an eval step at a pattern",
        {|theorem t = (1 + 2) == 3 proof at $e + $e do step end in t|},
        "3 == 3",
      ),
      /* `$v` matches values only, so `$v + $v` matches the two inner sums
       * and not the outer one; `index 1` picks the second match. */
      (
        "the second match of a value pattern",
        {|theorem t = (1 + 2) + (3 + 4) == 10 proof at $v + $v index 1 do step end in t|},
        "(1 + 2) + 7 == 10",
      ),
    ],
  );

/* Steps the checker marks, by program and mark. */
let marked_tests =
  List.map(
    ~f=
      ((what, src, mark)) =>
        test_case("marks " ++ what, `Quick, () =>
          check_marked(what, mark, run(src))
        ),
    [
      (
        "a citation of an unknown rule",
        {|theorem t = 1 == 1 proof at 1 == 1 do rewrite bogus end end in t|},
        fun
        | ProofMark.UnknownEquality(_) => true
        | _ => false,
      ),
      (
        "a pattern target that matches nothing",
        {|theorem t = 1 == 1 proof at $e + $e do rewrite refl end end in t|},
        fun
        | ProofMark.PatternNotFound(_) => true
        | _ => false,
      ),
      (
        "a step at a value",
        {|theorem t = 1 == 1 proof at 1 do step end in t|},
        fun
        | ProofMark.NothingToStep => true
        | _ => false,
      ),
      (
        "a `forall` step on a goal that isn't one",
        {|theorem t = 1 == 1 proof forall x => at 1 == 1 do rewrite refl end end in t|},
        fun
        | ProofMark.ExpectedForallGoal => true
        | _ => false,
      ),
      /* Unlike `?`, which is an unfinished proof and unmarked. */
      (
        "an expression in proof position",
        {|theorem t = 1 == 1 proof 1 + 1 in t|},
        fun
        | ProofMark.MalformedProofTerm => true
        | _ => false,
      ),
    ],
  );

/* The entry of the step a theorem's proof focuses on. */
let focused_entry = (state: EvaluatorState.t, elab: Exp.t): ProofMap.entry =>
  switch (proof_of(elab).term) {
  | Focus({body, _}) =>
    switch (
      ProofMap.lookup(
        Proof.rep_id(body),
        EvaluatorState.get_proof_map(state),
      )
    ) {
    | Some(entry) => entry
    | None => Alcotest.fail("no proof-map entry for the focused step")
    }
  | _ => Alcotest.fail("the proof is not a focus")
  };

/* A parenthesized redex has one hidden transition before the visible
 * arithmetic step. auto_incoming stores (justification, resulting_exp):
 * the expression is therefore the result of removing parentheses, not
 * the input that still contains them. */
let test_leading_auto_step_trace = () => {
  let src = {|theorem t = (1 + 2) == 3 proof at (1 + 2) do step end in t|};
  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
  let entry = focused_entry(state, elab);
  check_exp(
    "incoming precedes hidden step",
    "(1 + 2)",
    require_exp("expected incoming", entry.incoming),
  );
  switch (entry.auto_incoming) {
  | [("remove parentheses", resulting_exp)] =>
    check_exp(
      "auto_incoming expression follows hidden step",
      "1 + 2",
      resulting_exp,
    )
  | _ => Alcotest.fail("expected one leading remove-parentheses transition")
  };
  Alcotest.check(
    Alcotest.int,
    "no hidden transitions follow visible arithmetic",
    0,
    List.length(entry.auto_outgoing),
  );
  check_exp(
    "outgoing follows visible arithmetic",
    "3",
    require_exp("expected outgoing", entry.outgoing),
  );
};

/* Selecting the conditional branch is the visible step; removing the
 * selected branch's parentheses is hidden afterward. auto_outgoing stores
 * (input_exp, justification), so it must retain the still-parenthesized
 * input rather than the result of the hidden transition. */
let test_trailing_auto_step_trace = () => {
  let src = {|theorem t = (if true then (3) else 4) == 3 proof at (if true then (3) else 4) do step end in t|};
  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
  let entry = focused_entry(state, elab);
  switch (entry.auto_outgoing) {
  | [(input_exp, "remove parentheses")] =>
    check_exp(
      "auto_outgoing expression precedes hidden step",
      "(3)",
      input_exp,
    )
  | _ =>
    Alcotest.fail(
      "expected one trailing remove-parentheses transition: "
      ++ ProofMap.show_entry(entry),
    )
  };
  check_exp(
    "outgoing follows trailing lookup",
    "3",
    require_exp("expected outgoing", entry.outgoing),
  );
};

/* Rewrite (AlgebriteStep) should locate the `at_exp` pattern in the
 * incoming goal. Here `x + x` is literally the left-hand side of the
 * goal `x + x == 2 * x`, so occurrence 0 must be found and no
 * PatternNotFound mark should be emitted. */
let test_rewrite_finds_pattern = () => {
  let src = {|theorem t = forall x -> x + x == 2 * x proof at x + x do algebra 2 * x end end in t|};
  let uexp = parse_exp(src);
  let (state, _, elab) = eval_with_proof(uexp);
  let pm = EvaluatorState.get_proof_map(state);
  let proof = proof_of(elab);
  Alcotest.check(
    Alcotest.bool,
    "algebra must find `x + x` (no PatternNotFound mark)",
    false,
    has_mark_kind(
      pm,
      proof,
      fun
      | ProofMark.PatternNotFound(_) => true
      | _ => false,
    ),
  );
};

/* A focus index counts occurrences in the goal as written: the goal
 * `sum == fold_left(_, sum, 0)` has one `0`, though `sum`'s body has
 * more. */
let rewrite_zero_src = {|let plus = fun (x,y) -> x + y in
let sum(xs) = case xs
| [] => 0
| x::xs => x + sum(xs)
end
in

theorem t =
    sum == fold_left(_, sum, 0)
proof
    at 0 do algebra 0 + 0 end end
in t|};

let test_rewrite_zero_as_written = () => {
  let (state, _, elab) = rewrite_zero_src |> parse_exp |> eval_with_proof;
  let pm = EvaluatorState.get_proof_map(state);
  let proof = proof_of(elab);
  let entry =
    switch (ProofMap.lookup(Proof.rep_id(proof), pm)) {
    | Some(entry) => entry
    | None => Alcotest.fail("no proof-map entry for the rewrite")
    };
  check_exp(
    "the goal's own `0` is the one rewritten",
    "sum == fold_left(_, sum, 0 + 0)",
    Harness.shown(
      pm,
      Proof.rep_id(proof),
      require_exp("expected outgoing", entry.outgoing),
    ),
  );
};

/* Same as above but under `use Nat`, which sets the numeric operator
 * mode to Nat, so both the goal's `x + x` and the rewrite's `at_exp`
 * must elaborate to Nat(Plus) and still match. This needs the proof
 * term's expressions to be elaborated too. */
let test_rewrite_finds_pattern_nat = () => {
  let src = {|use Nat in theorem t = forall x -> x + x == 2 * x proof at x + x do algebra 2 * x end end in t|};
  let uexp = parse_exp(src);
  let (state, _, elab) = eval_with_proof(uexp);
  let pm = EvaluatorState.get_proof_map(state);
  let proof = proof_of(elab);
  Alcotest.check(
    Alcotest.bool,
    "algebra under `use Nat` must find `x + x` (no PatternNotFound mark)",
    false,
    has_mark_kind(
      pm,
      proof,
      fun
      | ProofMark.PatternNotFound(_) => true
      | _ => false,
    ),
  );
};

/* The id of a marked step is among `error_ids`, which the code view
 * highlights. */
let test_marked_id_is_an_error_id = () => {
  let (pm, proof) =
    run({|theorem t = 1 == 1 proof at 1 == 1 do rewrite bogus end end in t|});
  switch (find_marked_sub(pm, proof)) {
  | Some((id, _)) =>
    Alcotest.check(
      Alcotest.bool,
      "marked id is an error id",
      true,
      List.mem(ProofMap.error_ids(pm), id, ~equal=Id.equal),
    )
  | None => Alcotest.fail("no marked step\n" ++ dump(pm, proof))
  };
};

/* `?` passes the goal through unchanged and unmarked, so an unreduced
 * goal stays unproven. */
let test_empty_hole_passes_goal_through = () => {
  let src = {|theorem t = 1 + 1 == 2 proof ? in t|};
  let (pm, proof) = run(src);
  check_status(src, ProofMap.Incomplete, pm, proof);
  check_exp("the goal passes through", "1 + 1 == 2", outgoing(pm, proof));
  check_mark_free(src, pm, proof);
};

/* A citation that doesn't apply leaves the goal where it was. That is
 * neither a proof nor a disproof. */
let test_false_goal_not_proven = () => {
  let (pm, proof) =
    run({|theorem t = 1 == 2 proof at 1 == 2 do rewrite refl end end in t|});
  Alcotest.check(
    Alcotest.option(bool),
    "neither proven nor disproven",
    None,
    ProofMap.status_of_proof(pm, proof),
  );
};

/* A broken step is marked and passes the goal through, so the next step
 * still runs; the proof reaches `true` but doesn't count as proven. */
let test_broken_step_passes_goal_through = () => {
  let (pm, proof) =
    run(
      {|theorem t = 1 == 1 proof at 1 == 1 do rewrite bogus end end; at 1 == 1 do rewrite refl end end in t|},
    );
  check_exp("the later step still ran", "true", outgoing(pm, proof));
  Alcotest.check(
    Alcotest.option(bool),
    "not proven",
    None,
    ProofMap.status_of_proof(pm, proof),
  );
};

/* Evaluator states carry their proof maps through `append`. */
let test_append_proof_map = () => {
  let (state, _, elab) =
    {|theorem t = 1 == 1 proof at 1 == 1 do rewrite refl end end in t|}
    |> parse_exp
    |> eval_with_proof;
  let merged = EvaluatorState.append(EvaluatorState.empty, state);
  Alcotest.check(
    Alcotest.bool,
    "the merged proof map has the proof's entry",
    true,
    Option.is_some(
      ProofMap.lookup(
        Proof.rep_id(proof_of(elab)),
        EvaluatorState.get_proof_map(merged),
      ),
    ),
  );
};

/* `rewriteleft` parses to a Left-direction step, and printing and
 * reparsing keeps it. */
let test_axiom_direction_roundtrip = () => {
  let rec direction = (p: Proof.t): option(Util.Direction.t) =>
    switch (p.term) {
    | AxiomStep({direction, _}) => Some(direction)
    | Seq(p1, p2) => Option.first_some(direction(p1), direction(p2))
    | Forall(_, body) => direction(body)
    | Assume(_)
    | Have(_)
    | Alias(_)
    | Revert(_)
    | Generalize(_)
    | Cases(_)
    | Induction(_)
    | AlgebriteStep(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | EvalStep
    | Focus(_)
    | Parens(_) => None
    };
  let direction_of = (e: Exp.t) =>
    Option.bind(~f=direction, find_theorem_proof(e));
  let uexp =
    parse_exp({|theorem t = 1 == 1 proof rewriteleft refl end in t|});
  Alcotest.check(
    Alcotest.bool,
    "rewriteleft parses to a Left-direction step",
    true,
    direction_of(uexp) == Some(Util.Direction.Left),
  );
  Alcotest.check(
    Alcotest.bool,
    "direction survives print + reparse",
    true,
    direction_of(parse_exp(print_exp(uexp))) == Some(Util.Direction.Left),
  );
};

/* --- Assume / obligation tests -------------------------------------
 *
 * `assume <name> = <exp> => <proof>` hypothesizes <exp> for the sub-proof and
 * incurs a sequent obligation, recorded on the assume node's proof-map
 * entry with discharge provenance. `full_status_of_proof` refines
 * `status_of_proof` with the obligation-aware `ProvenModulo`. */

/* Closed evaluation never runs a recursive function, whether the goal
 * calls it directly, through a non-recursive closure or as a builtin. */
let check_assume_stays_pending = (prefix: string, fact: string, ()) => {
  let src =
    prefix
    ++ "theorem t = 1 == 1 proof have h = "
    ++ fact
    ++ " proof ? => at 1 == 1 do rewrite refl end end in t";
  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
  let pm = EvaluatorState.get_proof_map(state);
  Alcotest.check(
    Alcotest.bool,
    "the obligation stays Pending",
    true,
    switch (ProofMap.obligations_of_proof(pm, proof_of(elab))) {
    | [ob] => ob.discharge == Obligation.Pending
    | _ => false
    },
  );
};

let countdown = "let r = fun (n : Int) -> if n == 0 then 0 else r(n - 1) in ";

/* The assumed equation is used: citing the hypothesis name `h`
 * rewrites the goal with the assumed equation, so the theorem is
 * ProvenModulo its single pending obligation. */
let test_assume_hypothesis_used = () => {
  let src = {|theorem t = forall x: Int -> x == 1 ==> x == 1 proof assume h = x == 1 => at x do rewrite h end end; at 1 == 1 do rewrite refl end end in t|};
  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
  let pm = EvaluatorState.get_proof_map(state);
  let proof = proof_of(elab);
  Alcotest.check(
    Alcotest.string,
    "proven by citing the hypothesis",
    "Proven",
    ProofMap.show_full_status(ProofMap.full_status_of_proof(pm, proof)),
  );
};

/* --- Implication ---------------------------------------------------- */

/* `==>` parses right-associative, just below `||`, and round-trips
 * through printing. */
let test_implies_parse_and_roundtrip = () => {
  let same = (msg, a, b) =>
    Alcotest.check(
      Alcotest.bool,
      msg,
      true,
      Exp.fast_equal(parse_exp(a), parse_exp(b)),
    );
  let diff = (msg, a, b) =>
    Alcotest.check(
      Alcotest.bool,
      msg,
      false,
      Exp.fast_equal(parse_exp(a), parse_exp(b)),
    );
  same(
    "==> binds looser than ==",
    "a == b ==> c == d",
    "(a == b) ==> (c == d)",
  );
  same("==> is right-associative", "a ==> b ==> c", "a ==> (b ==> c)");
  diff("==> is not left-associative", "a ==> b ==> c", "(a ==> b) ==> c");
  same(
    "==> binds looser than ||",
    "a || b ==> c || d",
    "(a || b) ==> (c || d)",
  );
  let roundtrip = src => {
    let e = parse_exp(src);
    Alcotest.check(
      Alcotest.bool,
      "round-trip: " ++ src,
      true,
      Exp.fast_equal(e, parse_exp(print_exp(e))),
    );
  };
  roundtrip("a == b ==> c == d");
  roundtrip("a ==> b ==> c");
  roundtrip("(a ==> b) ==> c");
};

/* Implication intro via assume: when the assumed exp is the antecedent of
 * the incoming `A ==> B` goal, the checker strips it (the body's incoming
 * is B) and no obligation is incurred. A complete proof goes through with
 * full status Proven and zero obligations. */
let test_impl_intro_via_assume = () => {
  let src = {|theorem t = forall x: Int -> x == 2 ==> x + 1 == 3 proof assume h = x == 2 => at x do rewrite h end end; at 2 + 1 do step end; at 3 == 3 do rewrite refl end end in t|};
  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
  let pm = EvaluatorState.get_proof_map(state);
  let proof = proof_of(elab);
  Alcotest.check(
    Alcotest.int,
    "intro incurs ZERO obligations",
    0,
    List.length(ProofMap.obligations_of_proof(pm, proof)),
  );
  Alcotest.check(
    Alcotest.bool,
    "full status is Proven",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
  );
};

/* A non-matching assume against an implication goal is not an intro:
 * the goal keeps its antecedent, so the proof can't strip it, and the
 * assume incurs its obligation. */
/* `assume` is implication introduction only: on a goal that isn't
 * `P ==> Q` with P the written proposition it is refused, and incurs
 * nothing. A hole for P assumes nothing yet and isn't refused. */
let test_assume_needs_an_implication = () => {
  let assume_marks = src => {
    let (pm, proof) = run(src);
    (
      ProofMap.marks_of(Proof.rep_id(proof), pm),
      ProofMap.obligations_of_proof(pm, proof),
    );
  };
  let refused = src =>
    switch (assume_marks(src)) {
    | ([ProofMark.ExpectedImplicationGoal(_)], []) => true
    | _ => false
    };
  Alcotest.check(
    Alcotest.bool,
    "refused when P isn't the antecedent",
    true,
    refused(
      {|theorem t = forall x -> x == 2 ==> x + 1 == 3 proof assume h = x == 5 => ? in t|},
    ),
  );
  Alcotest.check(
    Alcotest.bool,
    "refused when the goal isn't an implication",
    true,
    refused({|theorem t = 1 == 1 proof assume h = 1 == 2 => ? in t|}),
  );
  Alcotest.check(
    Alcotest.bool,
    "a hole isn't refused",
    true,
    assume_marks({|theorem t = 1 == 1 proof assume h = ? => ? in t|})
    == ([], []),
  );
};

/* Conditional rule via `==>`: a use site with a closed
 * instantiation incurs the instantiated antecedent, which closed evaluation
 * discharges (`Evaluated`), so full status is Proven. */
let test_conditional_rule_closed_discharges = () => {
  let src = {|theorem inv = forall x: Int -> x != 0 ==> x == x proof assume h = x != 0 => at x == x do rewrite refl end end in theorem u = 2 == 2 proof at 2 do rewrite inv end end; at 2 == 2 do rewrite refl end end in u|};
  let (pm, use_proof) = run_named("u", src);
  let obs = ProofMap.obligations_of_proof(pm, use_proof);
  Alcotest.check(
    Alcotest.int,
    "the use site incurs one obligation",
    1,
    List.length(obs),
  );
  switch (obs) {
  | [ob] =>
    check_exp("the obligation is the instantiated guard", "2 != 0", ob.goal);
    Alcotest.check(
      Alcotest.bool,
      "discharged by closed evaluation",
      true,
      ob.discharge == Obligation.Evaluated,
    );
  | _ => ()
  };
  check_proven("use is fully Proven", pm, use_proof);
};

/* Same rule with an open instantiation: the instantiated guard can't be
 * evaluated (open goals never are) and nothing in scope covers it, so it
 * is Pending and the use is ProvenModulo. */
let test_conditional_rule_open_pending = () => {
  let src = {|theorem inv = forall x: Int -> x != 0 ==> x == x proof assume h = x != 0 => at x == x do rewrite refl end end in theorem u = forall y: Int -> y == y proof at y do rewrite inv end end; at y == y do rewrite refl end end in u|};
  let (pm, use_proof) = run_named("u", src);
  switch (ProofMap.full_status_of_proof(pm, use_proof)) {
  | ProvenModulo([ob]) =>
    check_exp("pending obligation is the open guard", "y != 0", ob.goal)
  | other =>
    Alcotest.fail(
      "expected ProvenModulo with one pending obligation, got: "
      ++ ProofMap.show_full_status(other),
    )
  };
};

/* Wildcards in a target slot must not read as free variables: the
 * statics case that covers stepper filters covers these slots too, so
 * the program has no free-variable mark. */
let test_pattern_wildcard_not_free = () => {
  let src = {|theorem t = 1 == 1 proof at $e == $e do rewrite refl end end in t|};
  let (statics, _) = statics_and_elab(parse_exp(src));
  let free =
    Id.Map.exists(
      (_, info) =>
        switch (info) {
        | Info.InfoExp({marks, _}) =>
          List.exists(
            ~f=
              fun
              | Mark.Free(name) => String.equal(name, "$e")
              | _ => false,
            marks,
          )
        | _ => false
        },
      statics,
    );
  Alcotest.check(Alcotest.bool, "no wildcard is marked free", false, free);
};

/* Each step records the scope it was checked in: a form's own node has
 * the enclosing scope, its body the scope the form opens. */
let test_entries_record_scope = () => {
  let src = {|theorem t = forall (x : Int) -> x == 1 ==> x == x proof assume h = x == 1 => ? in t|};
  let (pm, proof) = run(src);
  let hole =
    switch (proof.term) {
    | Assume(_, _, body) => body
    | _ => Alcotest.fail("not assume h = _ => ?")
    };
  let ctx_of = (p: Proof.t) =>
    switch (ProofMap.lookup(Proof.rep_id(p), pm)) {
    | Some(entry) => entry.ctx
    | None => Alcotest.fail("no entry")
    };
  let fact_names = p =>
    SemanticCtx.facts(ctx_of(p)) |> List.map(~f=((name, _, _)) => name);
  check(
    bool,
    "the statement's binder is in scope",
    true,
    Ctx.lookup_var(SemanticCtx.get_ctx(ctx_of(proof)), "x") != None,
  );
  check(
    bool,
    "the assume is checked without its hypothesis",
    false,
    List.mem(fact_names(proof), "h", ~equal=String.equal),
  );
  check(
    bool,
    "the assume's body has the hypothesis",
    true,
    List.mem(fact_names(hole), "h", ~equal=String.equal),
  );
};

/* An induction steps to its conclusion, `true`, once its cases cover the
 * scrutinee, so the row after it never repeats the goal; a case still
 * open keeps the proof incomplete. */
let test_unfinished_induction_steps_to_true = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall xs : [Int] -> xs == xs proof induction xs | [] => at [] == [] do rewrite refl end end | y :: ys => ? end in t|},
    );
  let outgoing =
    switch (ProofMap.lookup(Proof.rep_id(proof), pm)) {
    | Some({outgoing: Some(e), _}) => print_exp(e)
    | _ => "<none>"
    };
  Alcotest.check(Alcotest.string, "outgoing", "true", outgoing);
  check_status("an open case", ProofMap.Incomplete, pm, proof);
};

/* Assuming a goal's antecedent steps to `true`, as a split does, so the
 * assume's body result never stands in for the implication; an
 * unfinished body keeps the proof incomplete. */
let test_assume_of_antecedent_steps_to_true = () => {
  let (pm, proof) =
    run({|theorem t = 1 == 2 ==> false proof assume h = 1 == 2 => ? in t|});
  check_status("an unfinished body", ProofMap.Incomplete, pm, proof);
  let (pm, proof) =
    run(
      {|theorem t = forall x: Int -> x == 1 ==> 2 == 2 proof assume h = x == 1 => step in t|},
    );
  check_status("a finished body", ProofMap.Proven, pm, proof);
  /* In a focus, the body's result would replace the implication. */
  let (pm, proof) =
    run_named(
      "bad",
      {|theorem bad = forall x: Int -> (!(x == 0) || x == 1) == false proof at !(x == 0) || x == 1 do rewriteleft impl_def end; assume h = x == 0 => at x do rewrite h end end; step end; step in bad|},
    );
  check_status("in a focus", ProofMap.Incomplete, pm, proof);
};

/* A `have`'s premise is proven only when its subproof's splits and
 * assumes are finished too. */
let test_have_premise_needs_closed_cases = () => {
  let pending = src => {
    let (_, _, obs) = obligations(src);
    List.length(List.filter(~f=Obligation.is_pending, obs));
  };
  Alcotest.check(
    Alcotest.int,
    "an open induction case",
    1,
    pending(
      {|theorem t = 1 == 1 proof have hp = 1 == 2 proof induction [1] | [] => ? | h :: rest => ? end => step in t|},
    ),
  );
  Alcotest.check(
    Alcotest.int,
    "an unfinished assume",
    1,
    pending(
      {|theorem t = forall x: Int -> 1 == 1 proof have hp = x == 2 ==> x == 3 proof assume h = x == 2 => ? => step in t|},
    ),
  );
};

/* Citing a theorem whose proof isn't finished, even one that reaches
 * `false`, rests on its statement, an obligation. */
let test_citation_follows_the_cited_verdict = () => {
  let cite = lemma =>
    run_named(
      "t",
      "theorem lemma = 1 == 2 proof "
      ++ lemma
      ++ " in theorem t = 1 == 2 proof at 1 do rewrite lemma end end; step in t",
    );
  List.iter(
    ["?", "step"],
    ~f=lemma => {
      let (pm, proof) = cite(lemma);
      switch (ProofMap.full_status_of_proof(pm, proof)) {
      | ProvenModulo([{kind: Citation, _}]) => ()
      | status =>
        Alcotest.fail(
          "lemma proof "
          ++ lemma
          ++ ": expected ProvenModulo on the citation, got "
          ++ ProofMap.show_full_status(status),
        )
      };
    },
  );
  let (pm, proof) =
    run_named(
      "t",
      {|theorem lemma = 1 + 1 == 2 proof step in theorem t = 1 + 1 == 2 proof at 1 + 1 do rewrite lemma end end; step in t|},
    );
  check_status("proven", ProofMap.Proven, pm, proof);
};

/* A `forall` step names the goal's binder: a different name renames it,
 * unless the goal already uses that name. */
let test_forall_renames_the_binder = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall a: Int -> a == a proof generalize a => forall b => at b == b do rewrite refl end end in t|},
    );
  check_status("renamed", ProofMap.Proven, pm, proof);
  let (pm, _) =
    run(
      {|theorem t = forall a: Int -> forall b: Int -> a + b == a + b proof generalize a => forall b => ? in t|},
    );
  Alcotest.check(
    Alcotest.bool,
    "a name the goal uses is refused",
    true,
    List.mem(
      List.concat_map(
        ~f=((_, entry: ProofMap.entry)) => entry.marks,
        Id.Map.bindings(pm),
      ),
      ProofMark.BinderCaptures({var: "b"}),
      ~equal=Poly.equal,
    ),
  );
};

/* An implication in parentheses is still one: `assume` introduces its
 * antecedent, and a lemma stated with one is a conditional rule. */
let test_implication_through_parens = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall x: Int -> x == x ==> (forall y: Int -> (y == x ==> y == x)) proof assume h = x == x => forall y => assume h = y == x => ? in t|},
    );
  Alcotest.check(
    Alcotest.int,
    "assume: no pending obligation",
    0,
    List.length(
      List.filter(
        ~f=Obligation.is_pending,
        ProofMap.obligations_of_proof(pm, proof),
      ),
    ),
  );
  let (pm, proof) =
    run_named(
      "u",
      {|theorem inv = forall x: Int -> (x != 0 ==> x == x) proof assume h = x != 0 => at x == x do rewrite refl end end in theorem u = forall y: Int -> y == y proof at y do rewrite inv end end; at y == y do rewrite refl end end in u|},
    );
  switch (ProofMap.full_status_of_proof(pm, proof)) {
  | ProvenModulo([ob]) =>
    check_exp("a cited lemma's antecedent", "y != 0", ob.goal)
  | other =>
    Alcotest.fail(
      "expected the antecedent pending, got "
      ++ ProofMap.show_full_status(other),
    )
  };
};

/* `==` is reflexive at `nan`, so `refl` instantiated there proves only
 * what is true. */
let test_refl_at_nan = () => {
  let (pm, proof) =
    run_named(
      "bad",
      {|theorem refl_f = forall x: Float -> x == x proof rewrite refl end in theorem bad = false proof revert refl_f with x = nan => at $e == $e do step end; step in bad|},
    );
  check_status("not proven", ProofMap.Incomplete, pm, proof);
};

/* A split whose scrutinee is still a hole, as the Strategy tab writes
 * it, is unfinished, and needs nothing of the hole. */
let test_hole_scrutinee_needs_nothing = () =>
  List.iter(
    ~f=
      split => {
        let (_, _, obs) =
          obligations(
            "theorem t = forall xs: [Int] -> xs == xs proof "
            ++ split
            ++ " ? end in t",
          );
        Alcotest.check(
          Alcotest.list(Alcotest.string),
          split ++ " ?",
          [],
          List.map(~f=show_obligation, obs),
        );
      },
    ["induction", "cases"],
  );

let tests = (
  "Evaluator.ProofMap",
  proven_tests
  @ outgoing_tests
  @ marked_tests
  @ [
    test_case("algebra finds pattern", `Quick, test_rewrite_finds_pattern),
    test_case(
      "a focus index counts occurrences as written",
      `Quick,
      test_rewrite_zero_as_written,
    ),
    test_case(
      "algebra finds pattern under use Nat",
      `Quick,
      test_rewrite_finds_pattern_nat,
    ),
    test_case(
      "a split on a hole needs nothing of it",
      `Quick,
      test_hole_scrutinee_needs_nothing,
    ),
    test_case(
      "a forall step renames the goal's binder",
      `Quick,
      test_forall_renames_the_binder,
    ),
    test_case(
      "an implication in parentheses is an implication",
      `Quick,
      test_implication_through_parens,
    ),
    test_case("refl at nan proves nothing false", `Quick, test_refl_at_nan),
    test_case(
      "assuming a goal's antecedent steps to true",
      `Quick,
      test_assume_of_antecedent_steps_to_true,
    ),
    test_case(
      "a have's premise needs its subproof's cases closed",
      `Quick,
      test_have_premise_needs_closed_cases,
    ),
    test_case(
      "a citation follows the cited theorem's verdict",
      `Quick,
      test_citation_follows_the_cited_verdict,
    ),
    test_case(
      "each step records the scope it was checked in",
      `Quick,
      test_entries_record_scope,
    ),
    test_case(
      "eval trace records leading hidden transition",
      `Quick,
      test_leading_auto_step_trace,
    ),
    test_case(
      "eval trace records trailing hidden transition",
      `Quick,
      test_trailing_auto_step_trace,
    ),
    test_case(
      "a marked step's id is an error id",
      `Quick,
      test_marked_id_is_an_error_id,
    ),
    test_case(
      "an empty hole passes the goal through",
      `Quick,
      test_empty_hole_passes_goal_through,
    ),
    test_case(
      "a false goal is not proven",
      `Quick,
      test_false_goal_not_proven,
    ),
    test_case(
      "a broken step passes the goal through",
      `Quick,
      test_broken_step_passes_goal_through,
    ),
    test_case("append carries proof_map", `Quick, test_append_proof_map),
    test_case(
      "rewrite direction survives round trip",
      `Quick,
      test_axiom_direction_roundtrip,
    ),
    test_case(
      "assumed hypothesis is citable and rewrites the goal",
      `Quick,
      test_assume_hypothesis_used,
    ),
    test_case(
      "closed evaluation doesn't run a recursive function",
      `Quick,
      check_assume_stays_pending(countdown, "r(3) == 0"),
    ),
    test_case(
      "closed evaluation doesn't run a closure that recurses",
      `Quick,
      check_assume_stays_pending(
        countdown ++ "let h = fun (n : Int) -> r(n) in ",
        "h(3) == 0",
      ),
    ),
    test_case(
      "closed evaluation doesn't run a recursive builtin",
      `Quick,
      check_assume_stays_pending("", "length([1, 2]) == 2"),
    ),
    test_case(
      "==> parses and round-trips",
      `Quick,
      test_implies_parse_and_roundtrip,
    ),
    test_case(
      "implication intro via assume (no obligation)",
      `Quick,
      test_impl_intro_via_assume,
    ),
    test_case(
      "assume h = needs a goal P ==> Q",
      `Quick,
      test_assume_needs_an_implication,
    ),
    test_case(
      "conditional rule: closed instantiation discharges Evaluated",
      `Quick,
      test_conditional_rule_closed_discharges,
    ),
    test_case(
      "conditional rule: open instantiation stays Pending",
      `Quick,
      test_conditional_rule_open_pending,
    ),
    test_case(
      "pattern target: wildcards are not free variables",
      `Quick,
      test_pattern_wildcard_not_free,
    ),
    test_case(
      "an unfinished induction steps to true and stays incomplete",
      `Quick,
      test_unfinished_induction_steps_to_true,
    ),
  ],
);
