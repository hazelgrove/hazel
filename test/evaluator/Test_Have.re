open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Test_ProofMap.Harness;
open Poly;

/* The `have` proof form, `have <name> = <exp> proof <subproof> => <body>`: the
 * cut rule, and the obligations panel's "prove here" exit.
 *
 * Semantics under test (`ProofCheck.check_have`). Have is a two-premise
 * rule: with incoming goal G it incurs two obligations on its own node,
 * one per premise, each retired by its own attached proof.
 *   - premise 1's goal is <exp>, checked in the enclosing scope (it
 *     can't cite the have's own hypothesis). Dropped when the subproof
 *     closes it (`true`, clean subtree); otherwise it is discharged if it
 *     can be, so an already-known <exp> goes Remote/Evaluated with no
 *     subproof written;
 *   - premise 2's goal is G, in the scope extended with <exp> under
 *     <name>. Dropped when the body closes it; otherwise Pending, never
 *     discharged by lookup, which would trivially succeed against the
 *     new fact whenever G equals <exp>;
 *   - that hypothesis is installed whether or not the subproof is done,
 *     so an obligation incurred by a step inside the body discharges
 *     Remote by lookup as soon as the wrapper is written;
 *   - outgoing is the body's, and mark-free: an open premise is an
 *     incomplete proof, not a broken step. */

let int_check = (msg, expected, actual) =>
  Alcotest.check(Alcotest.int, msg, expected, actual);

let bool_check = (msg, expected, actual) =>
  Alcotest.check(Alcotest.bool, msg, expected, actual);

let dump_obligations = (obs: list(Obligation.t)): string =>
  obs
  |> List.map(~f=(ob: Obligation.t) =>
       "  "
       ++ String.map(~f=c => c == '\n' ? ' ' : c, print_exp(ob.goal))
       ++ " -> "
       ++ Obligation.show_discharge(ob.discharge)
     )
  |> String.concat(~sep="\n");

/* The shared shape: a theorem whose statement leaves `x` unrestricted, so
 * a `have` about `x` has an open goal, which closed evaluation can't
 * discharge. That is what makes the difference between a
 * proven and an unproven subproof visible in the obligation list. */
let with_have = (subproof: string): string =>
  "theorem t = forall x: Int -> x == x proof have h = x == x proof "
  ++ subproof
  ++ " => at x == x do rewrite refl end end in t";

/* --- 1. a proven subproof discharges the have's obligation ----------- */

let test_proven_subproof_discharges = () => {
  let (pm, proof) = run(with_have("at x == x do rewrite refl end end"));
  let obs = ProofMap.obligations_of_proof(pm, proof);
  if (obs != []) {
    Alcotest.fail(
      "a proven `have` subproof should leave NO obligation, got:\n"
      ++ dump_obligations(obs),
    );
  };
  check_mark_free("have with a proven subproof", pm, proof);
  bool_check(
    "the theorem is plain Proven",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
  );
};

/* --- 2. an incomplete subproof leaves the obligation pending --------- */

let test_incomplete_subproof_pending = () => {
  let (pm, proof) = run(with_have("?"));
  let obs = ProofMap.obligations_of_proof(pm, proof);
  int_check(
    "exactly one obligation — the have's own:\n" ++ dump_obligations(obs),
    1,
    List.length(obs),
  );
  bool_check(
    "and it is pending:\n" ++ dump_obligations(obs),
    true,
    List.for_all(~f=Obligation.is_pending, obs),
  );
  /* Mark-free: an unfinished subproof is an incomplete proof, not a
   * broken step. */
  check_mark_free("have with a hole subproof", pm, proof);
  /* The goal reached `true` granted the pending obligation. */
  bool_check(
    "status is ProvenModulo",
    true,
    switch (ProofMap.full_status_of_proof(pm, proof)) {
    | ProvenModulo(_) => true
    | Proven
    | Refuted
    | Incomplete => false
    },
  );
};

/* --- 3. the hypothesis is citable from the body ---------------------- */

/* The point of the "prove here" action: an obligation incurred inside the
 * body discharges against the have's hypothesis by lookup even while
 * the subproof is still a hole. `8 / z` in the goal makes the axiom step
 * incur `z != 0`, and nothing else in scope covers it. */
let citable_src = {|theorem gt = forall x: Int -> x > 1 ==> x + 0 == x proof assume h = x > 1 => at x + 0 do algebra x end end; at x == x do rewrite refl end end in
theorem t = forall z: Int -> z + 0 == z
proof have big = z > 1 proof ? => at z + 0 do rewrite gt end end; rewrite refl end
in t|};

let test_hypothesis_citable_in_body = () => {
  let (pm, proof) = run_named("t", citable_src);
  let obs = ProofMap.obligations_of_proof(pm, proof);
  let dump = dump_obligations(obs);
  /* Two obligations: the body's `z > 1` (Remote, against the have) and
   * the have's own `z > 1` (Pending, until the subproof is written). */
  int_check("two obligations:\n" ++ dump, 2, List.length(obs));
  let remotes =
    List.filter(
      ~f=
        (ob: Obligation.t) =>
          switch (ob.discharge) {
          | Remote(_) => true
          | _ => false
          },
      obs,
    );
  int_check(
    "the body's obligation is discharged Remote:\n" ++ dump,
    1,
    List.length(remotes),
  );
  /* The receipt names the hypothesis the checker installed. */
  switch (remotes) {
  | [ob] =>
    switch (Obligation.remote_fact(ob)) {
    | Some((name, _)) =>
      Alcotest.check(
        Alcotest.string,
        "receipt names the have's fact",
        "big",
        name,
      )
    | None => Alcotest.fail("Remote discharge with no recoverable receipt")
    }
  | _ => ()
  };
  int_check(
    "the have itself still carries one pending obligation:\n" ++ dump,
    1,
    List.length(List.filter(~f=Obligation.is_pending, obs)),
  );
  check_mark_free("have citable in body", pm, proof);
};

/* --- 4. the subproof may not cite the have's own hypothesis ---------- */

/* Soundness guard: were the subproof checked in the extended scope, `have
 * h = P proof <cite h> => ...` would prove anything. The subproof is
 * checked in the enclosing scope, so citing `h` there is an unknown
 * fact. */
let self_cite_src = {|theorem t = forall x: Int -> x == x
proof have h = x == 1 proof at x do rewrite h end end => at x == x do rewrite refl end end
in t|};

let test_subproof_cannot_self_cite = () => {
  let (pm, proof) = run(self_cite_src);
  bool_check(
    "citing the have's own hypothesis inside its subproof does not prove it",
    false,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
  );
  let obs = ProofMap.obligations_of_proof(pm, proof);
  bool_check(
    "the have's obligation is still pending:\n" ++ dump_obligations(obs),
    true,
    List.exists(~f=Obligation.is_pending, obs),
  );
};

/* --- 5. round-trip: the form survives print/parse -------------------- */

let test_form_roundtrips = () => {
  let src = with_have("?");
  let printed = print_exp(parse_exp(src));
  bool_check(
    "printed program still contains the have form: " ++ printed,
    true,
    contains(printed, "have"),
  );
  /* Re-parsing the printed text yields the same proof term. */
  let p1 = proof_of(parse_exp(src));
  let p2 = proof_of(parse_exp(printed));
  bool_check(
    "reparse is proof-equal:\n" ++ printed,
    true,
    Proof.fast_equal(p1, p2),
  );
};

let split_probe_src = {|theorem gt = forall x: Int -> x > 1 ==> x + 0 == x proof assume h = x > 1 => at x + 0 do algebra x end end; at x == x do rewrite refl end end in
theorem t = forall z: Int -> z + 0 == z
proof cases z > 1 | true => at z + 0 do rewrite gt end end; rewrite refl end | false => ? end
in t|};

/* The obligations panel's split exit, end to end: in the `true` branch
 * the case equation `(z > 1) == true` covers the branch's `z > 1`
 * obligation by lookup (modulo `ProofCheck.Discharge.strip_eq_true`). The `false`
 * branch is left to the user, so the theorem is Incomplete. */
let test_split_discharges_in_true_branch = () => {
  let (pm, proof) = run_named("t", split_probe_src);
  let obs = ProofMap.obligations_of_proof(pm, proof);
  let dump = dump_obligations(obs);
  int_check("one obligation:\n" ++ dump, 1, List.length(obs));
  bool_check(
    "discharged against the case equation:\n" ++ dump,
    true,
    List.for_all(
      ~f=
        (ob: Obligation.t) =>
          switch (ob.discharge) {
          | Remote(_) => true
          | Evaluated
          | Pending => false
          },
      obs,
    ),
  );
  switch (obs) {
  | [ob] =>
    switch (Obligation.remote_fact(ob)) {
    | Some((name, _)) =>
      bool_check(
        "the receipt names the case equation, got " ++ name,
        true,
        String.length(name) >= 7
        && String.sub(name, ~pos=0, ~len=7) == "case_eq",
      )
    | None => Alcotest.fail("Remote discharge with no recoverable receipt")
    }
  | _ => ()
  };
};

/* The (first) `have` node in a proof term. The theorem's proof root is
 * not necessarily the have itself (binder peeling, `;` chains), and the
 * obligation's `origin` is the have's own rep_id. */
let rec find_have = (p: Proof.t): option(Proof.t) =>
  switch (p.term) {
  | Have(_, _, _, _) => Some(p)
  | Seq(a, b) =>
    switch (find_have(a)) {
    | Some(_) as r => r
    | None => find_have(b)
    }
  | Forall(_, b)
  | Assume(_, _, b)
  | Alias(_, _, b)
  | Generalize(_, b)
  | Witness(_, b)
  | Obtain(_, _, _, b)
  | Revert(_, _, b)
  | Parens(b) => find_have(b)
  | Cases(_, cases)
  | Induction(_, cases) =>
    List.fold_left(
      ~f=
        (acc, (_, b)) =>
          switch (acc) {
          | Some(_) => acc
          | None => find_have(b)
          },
      ~init=None,
      cases,
    )
  | EmptyHole
  | Invalid(_)
  | MultiHole(_)
  | AxiomStep(_)
  | AlgebriteStep(_)
  | EvalStep => None
  | Focus({body, _}) => find_have(body)
  };

/* --- 6. both premises open: two obligations on the have node --------- */

/* Have is a two-premise rule, so `have h = P proof ? => ?` on goal G carries
 * both premises as obligations of the have step itself, not only as
 * nested proof incompleteness. `P` here is `x == 2`, which is neither in
 * the theorem's context nor closed, so neither lookup nor closed
 * evaluation can discharge premise 1. */
let two_holes_src = {|theorem t = forall x: Int -> x == x
proof have h = x == 2 proof ? => ?
in t|};

let test_two_open_premises = () => {
  let (pm, proof) = run(two_holes_src);
  let obs = ProofMap.obligations_of_proof(pm, proof);
  let dump = dump_obligations(obs);
  int_check(
    "two obligations, one per premise:\n" ++ dump,
    2,
    List.length(obs),
  );
  /* Both are recorded on the have node, so the obligations panel groups
   * them under this step, as it does a two-condition axiom's. */
  let have_id =
    switch (find_have(proof)) {
    | Some(h) => Proof.rep_id(h)
    | None => Alcotest.fail("no `have` node in the proof term")
    };
  bool_check(
    "both obligations originate at the have step:\n" ++ dump,
    true,
    List.for_all(
      ~f=(ob: Obligation.t) => Id.compare(ob.origin, have_id) == 0,
      obs,
    ),
  );
  bool_check(
    "both are pending:\n" ++ dump,
    true,
    List.for_all(~f=Obligation.is_pending, obs),
  );
  /* Premise 1 is `<exp>`; premise 2 is the outer goal. */
  bool_check(
    "one obligation is the proposition:\n" ++ dump,
    true,
    List.exists(
      ~f=
        (ob: Obligation.t) =>
          Exp.fast_equal(ob.goal, elaborated_exp("x == 2")),
      obs,
    ),
  );
  bool_check(
    "the other is the incoming goal:\n" ++ dump,
    true,
    List.exists(
      ~f=
        (ob: Obligation.t) =>
          Exp.fast_equal(ob.goal, elaborated_exp("x == x")),
      obs,
    ),
  );
  /* Premise 2's local context is the extended one: the panel must show
   * the have's fact, which the premise is allowed to use. */
  switch (
    List.find(
      ~f=
        (ob: Obligation.t) =>
          Exp.fast_equal(ob.goal, elaborated_exp("x == x")),
      obs,
    )
  ) {
  | Some(ob) =>
    bool_check(
      "the body premise's bindings carry the have's fact `h`",
      true,
      List.exists(
        ~f=
          (e: Ctx.entry) =>
            switch (e) {
            | TheoremEntry({name, _}) => name == "h"
            | _ => false
            },
        ob.bindings,
      ),
    )
  | None => ()
  };
  check_mark_free("have with two hole premises", pm, proof);
  /* Not ProvenModulo: with the body open the goal never reaches `true`,
   * so a pending second premise cannot masquerade as "proven modulo". */
  bool_check(
    "status is Incomplete",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Incomplete,
  );
};

/* An open body premise with a closed subproof still leaves premise 2. */
let test_body_premise_alone = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall x: Int -> x == x
proof have h = 1 == 1 proof at 1 == 1 do rewrite refl end end => ?
in t|},
    );
  let obs = ProofMap.obligations_of_proof(pm, proof);
  let dump = dump_obligations(obs);
  int_check("only the body premise remains:\n" ++ dump, 1, List.length(obs));
  bool_check(
    "and it is the incoming goal:\n" ++ dump,
    true,
    switch (obs) {
    | [ob] => Exp.fast_equal(ob.goal, elaborated_exp("x == x"))
    | _ => false
    },
  );
};

/* --- 7. old documents: the unnamed form is gone ---------------------- */

/* Every `have` names its fact. Old documents with an unnamed one are
 * left to break, with no conversion, but they must load: the program
 * around the broken proof survives, and nothing throws. */
let old_text = "theorem t = 1 == 1 proof have 1 == 1 proof ? => ? in t";

/* The theorem a loaded document holds: its name, whether its proof is a
 * `have` that names its fact, and its body. The old text reads as an
 * incomplete named `have` (its `=` missing), with the old proposition
 * stranded in the name slot as broken pieces, so it names no fact. */
let loaded = (z: Haz3lcore.Zipper.t): (option(string), bool, string) =>
  switch (Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term.term) {
  | Theorem(p, _, proof, body) => (
      Pat.get_var(p),
      switch (proof.term) {
      | Have(_, name, _, _) => Option.is_some(Pat.get_var(name))
      | _ => false
      },
      print_exp(body),
    )
  | _ => Alcotest.fail("not a theorem")
  };

/* The old text is kept as typed, so nothing is lost. */
let check_text_kept = (z: Haz3lcore.Zipper.t) =>
  bool_check(
    "the old text is kept",
    true,
    contains(
      Haz3lcore.PersistentZipper.to_string(z),
      "have 1 == 1 proof ? => ?",
    ),
  );

let test_old_text_loads_broken = () => {
  let z =
    Haz3lcore.PersistentZipper.unpersist(
      Haz3lcore.PersistentZipper.of_text(old_text),
      ~root=Exp,
    );
  Alcotest.check(
    Alcotest.(triple(option(string), bool, string)),
    "the theorem and its body load; its proof names no fact",
    (Some("t"), false, "t"),
    loaded(z),
  );
  check_text_kept(z);
};

/* An editor structure saved by an older build names the removed form
 * (`ProofHave`), which no longer reads back, so loading falls back to the
 * saved text, which loads broken as above. The old structure is made by
 * renaming the form in a named have's saved structure. */
let test_old_structure_falls_back_to_text = () => {
  let saved =
    Haz3lcore.PersistentZipper.persist(
      Option.value_exn(
        Haz3lcore.Parser.to_zipper(
          "theorem t = 1 == 1 proof have h = 1 == 1 proof ? => ? in t",
          ~root=Exp,
        ),
      ),
    );
  let old_structure =
    Str.global_replace(
      Str.regexp_string("ProofHaveNamed"),
      "ProofHave",
      saved.zipper,
    );
  bool_check(
    "the old structure names the removed form",
    true,
    contains(old_structure, "(Compound ProofHave)"),
  );
  let z =
    Haz3lcore.PersistentZipper.unpersist(
      {
        zipper: old_structure,
        backup_text: old_text ++ "\n",
      },
      ~root=Exp,
    );
  Alcotest.check(
    Alcotest.(triple(option(string), bool, string)),
    "the backup text loads: the theorem and its body; its proof names no fact",
    (Some("t"), false, "t"),
    loaded(z),
  );
  check_text_kept(z);
};

let tests = (
  "Evaluator.Have",
  [
    test_case(
      "old text with an unnamed have loads, its proof broken",
      `Quick,
      test_old_text_loads_broken,
    ),
    test_case(
      "an old saved structure with the unnamed have falls back to its text",
      `Quick,
      test_old_structure_falls_back_to_text,
    ),
    test_case(
      "proven subproof discharges the obligation",
      `Quick,
      test_proven_subproof_discharges,
    ),
    test_case(
      "two open premises are two obligations on the have",
      `Quick,
      test_two_open_premises,
    ),
    test_case(
      "a closed subproof still leaves the body premise",
      `Quick,
      test_body_premise_alone,
    ),
    test_case(
      "incomplete subproof leaves it pending",
      `Quick,
      test_incomplete_subproof_pending,
    ),
    test_case(
      "hypothesis is citable in the body",
      `Quick,
      test_hypothesis_citable_in_body,
    ),
    test_case(
      "subproof cannot cite the have itself",
      `Quick,
      test_subproof_cannot_self_cite,
    ),
    test_case(
      "form round-trips through the printer",
      `Quick,
      test_form_roundtrips,
    ),
    test_case(
      "split discharges the obligation in the true branch",
      `Quick,
      test_split_discharges_in_true_branch,
    ),
  ],
);
