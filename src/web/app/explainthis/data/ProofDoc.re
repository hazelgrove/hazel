open Haz3lcore;
open Language;
open ExplainThisForm;
open Example;

/* ExplainThis documentation for the Proof sort — the prover's step forms.
 *
 * House rule for this file: every message names the facts the step brings
 * into scope (`assume`'s and `have`'s) and says whether the
 * step adds a side condition, in the words the Prover slides use, because
 * that is what a user sitting on the step needs to write the next one. */

/* A child slot, padded so the tile's shards read as delimiters. */
let slot = (p: Piece.t): Segment.t => [space(), p, space()];

let proof_body = () => proof("proof");

// Degenerate forms

let empty_hole: Simple.t = {
  group_id: ProofEmptyHole,
  form_id: ProofEmptyHole,
  abstract: ([proof("?")], []),
  explanation: "An unfinished proof: the goal it is handed stays open, so the theorem reads incomplete. In the stepper, the write box here offers the steps that apply to this goal.",
  examples: [],
};

let multi_hole: Simple.t = {
  group_id: ProofMultiHole,
  form_id: ProofMultiHole,
  abstract: ([proof("?")], []),
  explanation: "These pieces don't form a proof step yet, so nothing is checked here and the goal stays open.",
  examples: [],
};

let invalid: Simple.t = {
  group_id: ProofInvalid,
  form_id: ProofInvalid,
  abstract: ([proof("?")], []),
  explanation: "Not a proof step: this text isn't any of the step forms, so nothing is checked here and the goal stays open. In the stepper, the write box here offers the steps that apply to this goal.",
  examples: [],
};

// Sequencing

let seq = (~fst_id: Id.t, ~snd_id: Id.t): Simple.t => {
  let (p1, p2) = (proof("step"), proof("proof"));
  {
    group_id: ProofSeqStep,
    form_id: ProofSeqStep,
    abstract: (
      [p1, space(), proof_seq(), space(), p2],
      [(Piece.id(p1), fst_id), (Piece.id(p2), snd_id)],
    ),
    explanation:
      sprintf(
        "Runs the [*first step*](%s) on the goal, then gives the goal it leaves to the [*rest of the proof*](%s). A proof is a chain of steps, each replacing the goal with one that is enough to prove it, until the goal is `true`.",
        fst_id |> Id.to_string,
        snd_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofSeq1,
        term:
          mk_example(
            "theorem t = 1 + 4 == 5 proof at 1 + 4 do step end; step in 0",
          ),
        message: "The first step evaluates `1 + 4`, leaving the goal `5 == 5`; the second evaluates that to `true`.",
      },
    ],
  };
};

// Citation: rewrite / rewriteleft, with and without `with`

let axiom = (~name_id: Id.t): Simple.t => {
  let nm = exp("fact");
  {
    group_id: ProofAxiomStep,
    form_id: ProofAxiomStep,
    abstract: ([mk_axiom([slot(nm)])], [(Piece.id(nm), name_id)]),
    explanation:
      sprintf(
        "Uses the [*fact*](%s) — a theorem, a builtin rule, or a fact in scope such as an `assume`'s or a `have`'s — as a rule: on a goal that matches its left side, replaces the goal with its right side; inside an `at`, rewrites just the focused part. A fact that is a proposition `P` rather than an equation reads as `P == true`, so it rewrites `P` to `true`. A name means the nearest fact with that name; `alias` reaches one that a nearer fact hides. A rule with `==>` conditions adds them as side conditions of this step. Add `with x = e` when matching can't determine one of the rule's variables.",
        name_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofAxiom1,
        term:
          mk_example(
            "theorem t = (true && false) == (false && true) proof at true && false do rewrite and_comm end end; rewrite refl end in 0",
          ),
        message: "`and_comm` is a builtin rule, `a && b == b && a`. Rewriting the focused `true && false` with it makes the two sides equal, and `refl` closes the goal.",
      },
    ],
  };
};

let axiom_with = (~name_id: Id.t, ~var_id: Id.t, ~inst_id: Id.t): Simple.t => {
  let (nm, vr, it) = (exp("fact"), exp("x"), exp("e"));
  {
    group_id: ProofAxiomStep,
    form_id: ProofAxiomStep,
    abstract: (
      [mk_axiom_with([slot(nm), slot(vr), slot(it)])],
      [
        (Piece.id(nm), name_id),
        (Piece.id(vr), var_id),
        (Piece.id(it), inst_id),
      ],
    ),
    explanation:
      sprintf(
        "Uses the [*fact*](%s) as `rewrite` does, with its [*variable*](%s) set to the [*value*](%s) before matching. Write it when the variable appears only in the rule's conditions, so matching the goal can't determine it. The value must visibly terminate, and its own side conditions, such as `e != 0` for a divisor, are added to this step.",
        name_id |> Id.to_string,
        var_id |> Id.to_string,
        inst_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofAxiomWith1,
        term:
          mk_example(
            "let f = fun x -> x + 1 in\ntheorem lem = forall n: Int -> n == 1 ==> f(2) == 3 proof assume h = n == 1 => at f(2) do step end; at 2 + 1 do step end; step in\ntheorem g = f(2) == 3 proof at f(2) do rewrite lem with n = 1 end end; step in 0",
          ),
        message: "`lem`'s variable `n` appears only in its condition, so matching `f(2)` can't determine it, and without `with` the step is refused. `with n = 1` sets it; the condition `1 == 1` is this step's side condition, which evaluation closes.",
      },
    ],
  };
};

let axiomrev = (~name_id: Id.t): Simple.t => {
  let nm = exp("fact");
  {
    group_id: ProofAxiomRevStep,
    form_id: ProofAxiomRevStep,
    abstract: ([mk_axiom_rev([slot(nm)])], [(Piece.id(nm), name_id)]),
    explanation:
      sprintf(
        "`rewrite` right to left: on a goal that matches the [*fact*](%s)'s right side, replaces the goal with its left side; inside an `at`, rewrites just the focused part. On a fact that is a proposition `P`, it rewrites `true` to `P`; since `true` is everywhere, that is only done for a fact you name.",
        name_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofAxiomRev1,
        term:
          mk_example(
            "theorem t = (true && false) == (false && true) proof at false && true do rewriteleft and_comm end end; rewrite refl end in 0",
          ),
        message: "`and_comm` states `a && b == b && a`. Right to left on the focused `false && true`, it gives `true && false`, so the two sides are equal and `refl` closes the goal.",
      },
    ],
  };
};

let axiomrev_with = (~name_id: Id.t, ~var_id: Id.t, ~inst_id: Id.t): Simple.t => {
  let (nm, vr, it) = (exp("fact"), exp("x"), exp("e"));
  {
    group_id: ProofAxiomRevStep,
    form_id: ProofAxiomRevStep,
    abstract: (
      [mk_axiom_rev_with([slot(nm), slot(vr), slot(it)])],
      [
        (Piece.id(nm), name_id),
        (Piece.id(vr), var_id),
        (Piece.id(it), inst_id),
      ],
    ),
    explanation:
      sprintf(
        "`rewriteleft` with the [*fact*](%s)'s [*variable*](%s) set to the [*value*](%s) before matching. Matching a rule's right side often leaves more of its variables undetermined than matching its left, so this direction needs `with` more often. The value is checked as for `rewrite ... with`.",
        name_id |> Id.to_string,
        var_id |> Id.to_string,
        inst_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofAxiomRevWith1,
        term:
          mk_example(
            "let f = fun x -> x + 1 in\ntheorem lem = forall n: Int -> n == 1 ==> f(2) == 3 proof assume h = n == 1 => at f(2) do step end; at 2 + 1 do step end; step in\ntheorem g = 3 == f(2) proof at 3 do rewriteleft lem with n = 1 end end; rewrite refl end in 0",
          ),
        message: "Right to left, `lem` turns the `3` into `f(2)`, so the two sides are equal. `lem`'s `n` appears in neither side, so `with n = 1` is what lets it apply; its condition `1 == 1` is this step's side condition.",
      },
    ],
  };
};

// Step / focus

let eval_step: Simple.t = {
  group_id: ProofEvalStep,
  form_id: ProofEvalStep,
  abstract: ([mk_eval_step([])], []),
  explanation: "Takes one evaluation step at the root of the goal, or of the focused part inside an `at`: unfolds a definition, applies a function, or takes a branch. A function or `let` there takes its argument as it is, value or not, so `(fun x -> x + 1)(2 + 3)` becomes `2 + 3 + 1`, and `len(x :: app(xs, ys))` becomes `1 + len(app(xs, ys))`. A `case` takes the arm its scrutinee shows enough of. Otherwise the step is refused: focus on a part that can. The step adds no side condition.",
  examples: [
    {
      sub_id: ProofEval1,
      term:
        mk_example(
          "theorem t = 2 + 3 == 5 proof at 2 + 3 do step end; step in 0",
        ),
      message: "The root `2 + 3 == 5` can't step while `2 + 3` isn't a value, so the first step focuses on `2 + 3` and evaluates it to `5`. The second evaluates `5 == 5` to `true`.",
    },
  ],
};

let focus = (~selector_id: Id.t, ~body_id: Id.t): Simple.t => {
  let (sl, bd) = (exp("selector"), proof("steps"));
  {
    group_id: ProofFocusStep,
    form_id: ProofFocusStep,
    abstract: (
      [mk_focus([slot(sl), slot(bd)])],
      [(Piece.id(sl), selector_id), (Piece.id(bd), body_id)],
    ),
    explanation:
      sprintf(
        "Focuses on the first part of the goal that matches the [*selector*](%s), or another with `index n`, counting matches from 0 left to right, and runs the [*steps*](%s) on that part alone. Their result goes back into the goal in its place. In the selector, `$e` matches any expression, `$v` any value and `$x` any variable. It can match under a `fun`, a `forall`, a `let` body or a case arm, and facts about an outer variable of the same name don't apply there. A `forall`'s variable is an unknown value, as under `forall x =>`. A `fun`'s parameter may stand for an unfinished computation, so citing a theorem at it is refused there: state facts about functions for each argument, as `forall x -> f(x) == g(x)`. The steps' side conditions are their own.",
        selector_id |> Id.to_string,
        body_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofFocus1,
        term:
          mk_example(
            "theorem t = (1 + 2) + (3 + 4) == 10 proof at $v + $v index 1 do step end; at $v + $v do step end; at 3 + 7 do step end; step in 0",
          ),
        message: "`$v + $v` matches an addition of two values. `index 1` picks the second, so the first focus evaluates `3 + 4`, leaving `(1 + 2) + 7 == 10`; the second evaluates `1 + 2`. Then `3 + 7` evaluates to `10`, and `10 == 10` to `true`.",
      },
    ],
  };
};

// Binder manipulation

let forall_step = (~pat_id: Id.t, ~body_id: Id.t): Simple.t => {
  let (pt, bd) = (pat("x"), proof_body());
  {
    group_id: ProofForallStep,
    form_id: ProofForallStep,
    abstract: (
      [mk_proof_forall([slot(pt)]), space(), bd],
      [(Piece.id(pt), pat_id), (Piece.id(bd), body_id)],
    ),
    explanation:
      sprintf(
        "Names the [*variable*](%s) of a `forall` goal; the [*rest of the proof*](%s) proves the body for it, an unknown value. A theorem's outer `forall`s are named for you, so this is for a `forall` a later goal starts with, such as after `assume` or `generalize`.",
        pat_id |> Id.to_string,
        body_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofForall1,
        term:
          mk_example(
            "theorem t = true ==> (forall x: Int -> x == x) proof assume h = true => forall x => rewrite refl end in 0",
          ),
        message: "`assume h = true` leaves the goal `forall x: Int -> x == x`; `forall x` names its variable, and `refl` closes `x == x`.",
      },
    ],
  };
};

let assume = (~name_id: Id.t, ~exp_id: Id.t, ~body_id: Id.t): Simple.t => {
  let (nm, e, bd) = (pat("h"), exp("e"), proof_body());
  {
    group_id: ProofAssumeStep,
    form_id: ProofAssumeStep,
    abstract: (
      [mk_assume([slot(nm), slot(e)]), space(), bd],
      [
        (Piece.id(nm), name_id),
        (Piece.id(e), exp_id),
        (Piece.id(bd), body_id),
      ],
    ),
    explanation:
      sprintf(
        "On a goal `P ==> Q` whose `P` is the [*proposition*](%s), removes `P` from the goal and makes it a fact, under the [*name*](%s), for the [*rest of the proof*](%s), which proves `Q`. On any other goal the step is refused; `have` adds a fact to any goal. A nested `assume` with the same name hides this one: give it another name to keep both available. The name is only for the proof: it names a fact, not a value.",
        exp_id |> Id.to_string,
        name_id |> Id.to_string,
        body_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofAssume1,
        term:
          mk_example(
            "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x + y == 3 proof assume hx = x == 1 => assume hy = y == 2 => at x do rewrite hx end end; at y do rewrite hy end end; at 1 + 2 do step end; step in 0",
          ),
        message: "Each `assume` takes the goal's `P` as a fact: `hx` is `x == 1` and `hy` is `y == 2`. They rewrite `x` and `y`, and stepping closes `1 + 2 == 3`.",
      },
    ],
  };
};

let generalize = (~exp_id: Id.t, ~body_id: Id.t): Simple.t => {
  let (e, bd) = (exp("x"), proof_body());
  {
    group_id: ProofGeneralizeStep,
    form_id: ProofGeneralizeStep,
    abstract: (
      [mk_generalize([slot(e)]), space(), bd],
      [(Piece.id(e), exp_id), (Piece.id(bd), body_id)],
    ),
    explanation:
      sprintf(
        "Turns the named [*variable*](%s) back into a `forall`: the [*rest of the proof*](%s) proves `forall x -> goal`. Facts that mention the variable (from `assume` or `have`) leave scope inside, since they are about the old value.",
        exp_id |> Id.to_string,
        body_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofGeneralize1,
        term:
          mk_example(
            "theorem t = forall n: Int -> n == n proof generalize n => forall n => rewrite refl end in 0",
          ),
        message: "`generalize n` turns the goal back into `forall n -> n == n`, and `forall n` names the variable again.",
      },
    ],
  };
};

// Revert

let revert = (~exp_id: Id.t, ~body_id: Id.t): Simple.t => {
  let (e, bd) = (exp("fact"), proof_body());
  {
    group_id: ProofRevertStep,
    form_id: ProofRevertStep,
    abstract: (
      [mk_revert([slot(e)]), space(), bd],
      [(Piece.id(e), exp_id), (Piece.id(bd), body_id)],
    ),
    explanation:
      sprintf(
        "Moves the [*fact*](%s), given by name or written out, back into the goal: the [*rest of the proof*](%s) proves `fact ==> goal`. It adds no side condition, and the fact stays in scope. It lets steps work on the fact: rewrite the antecedent to `true` and drop it, or to `false`, and the implication is `true`.",
        exp_id |> Id.to_string,
        body_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofRevert1,
        term:
          mk_example(
            "theorem t = forall x: Int -> x == 1 ==> x + 1 == 2 proof assume h = x == 1 => revert h => at x do rewrite h end end; at 1 == 1 do step end; at true ==> x + 1 == 2 do step end; at x do rewrite h end end; at 1 + 1 do step end; step in 0",
          ),
        message: "`revert h` puts the fact back into the goal, giving `x == 1 ==> x + 1 == 2`. Rewriting its `x` with `h` gives `1 == 1`, which evaluates to `true`, and evaluation drops the antecedent. `h` is still in scope, so it rewrites the other `x` too.",
      },
    ],
  };
};

let revert_with =
    (~exp_id: Id.t, ~var_id: Id.t, ~inst_id: Id.t, ~body_id: Id.t): Simple.t => {
  let (e, vr, it, bd) = (exp("fact"), exp("x"), exp("e"), proof_body());
  {
    group_id: ProofRevertStep,
    form_id: ProofRevertStep,
    abstract: (
      [mk_revert_with([slot(e), slot(vr), slot(it)]), space(), bd],
      [
        (Piece.id(e), exp_id),
        (Piece.id(vr), var_id),
        (Piece.id(it), inst_id),
        (Piece.id(bd), body_id),
      ],
    ),
    explanation:
      sprintf(
        "Moves one instance of the [*fact*](%s) into the goal: the fact must be a `forall` over the [*variable*](%s), which is set to the [*value*](%s), and the [*rest of the proof*](%s) gets that instance as an antecedent. The value must visibly terminate, and its side conditions are added here. This is how a `forall` fact is used at a value other than its own.",
        exp_id |> Id.to_string,
        var_id |> Id.to_string,
        inst_id |> Id.to_string,
        body_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofRevertWith1,
        term:
          mk_example(
            "let f = fun x -> x + 1 in\ntheorem p = forall n: Int -> n == n proof rewrite refl end in\ntheorem g = f(2) == 3 proof revert p with n = 5 => at 5 == 5 do step end; at true ==> f(2) == 3 do step end; at f(2) do step end; at 2 + 1 do step end; at 3 == 3 do step end in 0",
          ),
        message: "`revert p with n = 5` puts the instance `5 == 5`, not the `forall`, into the goal. Evaluating it to `true` lets `step` drop the implication, leaving the original goal.",
      },
    ],
  };
};

// Have

let have =
    (~name_id: Id.t, ~exp_id: Id.t, ~sub_id: Id.t, ~body_id: Id.t): Simple.t => {
  let (nm, e, sub, bd) = (
    pat("h"),
    exp("e"),
    proof("subproof"),
    proof_body(),
  );
  {
    group_id: ProofHaveStep,
    form_id: ProofHaveStep,
    abstract: (
      [mk_have([slot(nm), slot(e), slot(sub)]), space(), bd],
      [
        (Piece.id(nm), name_id),
        (Piece.id(e), exp_id),
        (Piece.id(sub), sub_id),
        (Piece.id(bd), body_id),
      ],
    ),
    explanation:
      sprintf(
        "Proves the [*proposition*](%s) in the [*subproof*](%s) and makes it a fact, under the [*name*](%s), for the [*rest of the proof*](%s). It works on any goal. While the subproof is unfinished, the proposition is a side condition instead, and the theorem isn't proven until it is closed. A nested `have` or `assume` with the same name hides this one: give it another name to keep both available. The name is only for the proof: it names a fact, not a value.",
        exp_id |> Id.to_string,
        sub_id |> Id.to_string,
        name_id |> Id.to_string,
        body_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofHave1,
        term:
          mk_example(
            "theorem t = forall z: Int -> z > 0 ==> z * z != 0 proof assume pos = z > 0 => have nz = z != 0 proof rewrite nonzero_of_pos end => rewrite nonzero_mul end in 0",
          ),
        message: "The subproof derives `z != 0` from the assumption with the builtin rule `nonzero_of_pos`, and the rest of the proof can use it as `nz`. That fact closes both side conditions `z != 0` of `rewrite nonzero_mul`.",
      },
    ],
  };
};

// Hypothesis naming: `alias`

let alias = (~name_id: Id.t, ~exp_id: Id.t, ~body_id: Id.t): Simple.t => {
  let (nm, e, bd) = (pat("h"), exp("fact"), proof_body());
  {
    group_id: ProofAliasStep,
    form_id: ProofAliasStep,
    abstract: (
      [mk_alias([slot(nm), slot(e)]), space(), bd],
      [
        (Piece.id(nm), name_id),
        (Piece.id(e), exp_id),
        (Piece.id(bd), body_id),
      ],
    ),
    explanation:
      sprintf(
        "Gives a fact in scope a second [*name*](%s) for the [*rest of the proof*](%s). The [*fact*](%s) is given as for `revert`: by name, or written out. Nothing else changes: no side condition, and the goal stays the same. Its use is to keep a fact available when a later step will hide its name: alias an `assume`'s fact before another `assume` of the same name. Writing the proposition out is the only way to reach a fact that is already hidden.",
        name_id |> Id.to_string,
        body_id |> Id.to_string,
        exp_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofAlias1,
        term:
          mk_example(
            "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x + y == 3 proof assume h = x == 1 => alias hx = h => assume h = y == 2 => at x do rewrite hx end end; at y do rewrite h end end; at 1 + 2 do step end; step in 0",
          ),
        message: "The second `assume` reuses the name `h` and hides the first. Aliasing the first as `hx` beforehand keeps it available.",
      },
    ],
  };
};

// Dispatch

/* Total over the Proof sort: the compiler is the completeness check that
   no prover form falls back to a generic message. */
let rec single = (p: Proof.t): Simple.t =>
  switch (p.term) {
  | EmptyHole => empty_hole
  | MultiHole(_) => multi_hole
  | Invalid(_) => invalid
  /* Grouping only: explain the form inside the parens. */
  | Parens(inner) => single(inner)
  | Seq(p1, p2) => seq(~fst_id=Proof.rep_id(p1), ~snd_id=Proof.rep_id(p2))
  | AxiomStep({direction, equality, instantiation}) =>
    let name_id = Exp.rep_id(equality);
    switch (direction, instantiation) {
    | (Right, None) => axiom(~name_id)
    | (Left, None) => axiomrev(~name_id)
    | (Right, Some((v, i))) =>
      axiom_with(~name_id, ~var_id=Exp.rep_id(v), ~inst_id=Exp.rep_id(i))
    | (Left, Some((v, i))) =>
      axiomrev_with(~name_id, ~var_id=Exp.rep_id(v), ~inst_id=Exp.rep_id(i))
    };
  | EvalStep => eval_step
  | Focus({selector, body, _}) =>
    focus(~selector_id=Exp.rep_id(selector), ~body_id=Proof.rep_id(body))
  | Forall(pat, body) =>
    forall_step(~pat_id=Pat.rep_id(pat), ~body_id=Proof.rep_id(body))
  | Assume(e, h, body) =>
    assume(
      ~name_id=Pat.rep_id(h),
      ~exp_id=Exp.rep_id(e),
      ~body_id=Proof.rep_id(body),
    )
  | Alias(h, e, body) =>
    alias(
      ~name_id=Pat.rep_id(h),
      ~exp_id=Exp.rep_id(e),
      ~body_id=Proof.rep_id(body),
    )
  | Generalize(e, body) =>
    generalize(~exp_id=Exp.rep_id(e), ~body_id=Proof.rep_id(body))
  | Revert(e, None, body) =>
    revert(~exp_id=Exp.rep_id(e), ~body_id=Proof.rep_id(body))
  | Revert(e, Some((v, i)), body) =>
    revert_with(
      ~exp_id=Exp.rep_id(e),
      ~var_id=Exp.rep_id(v),
      ~inst_id=Exp.rep_id(i),
      ~body_id=Proof.rep_id(body),
    )
  | Have(e, h, sub, body) =>
    have(
      ~name_id=Pat.rep_id(h),
      ~exp_id=Exp.rep_id(e),
      ~sub_id=Proof.rep_id(sub),
      ~body_id=Proof.rep_id(body),
    )
  };
