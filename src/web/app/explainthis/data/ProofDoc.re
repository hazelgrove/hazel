open Haz3lcore;
open Language;
open ExplainThisForm;
open Example;

/* ExplainThis documentation for the Proof sort — the prover's step forms.
 *
 * House rule for this file: every message names the facts the step brings
 * into scope (`assume`'s and `have`'s, `case_eq`, `ih_t`) and says whether the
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

let related = (~relation: Relation.t, ~body_id: Id.t): Simple.t => {
  let bd = proof("step");
  let step = body_id |> Id.to_string;
  let (explanation, examples) =
    switch (relation) {
    | Equal => (
        sprintf(
          "Asks the [*step*](%s) to give back a goal equal to the one it was given, as a step does without a prefix.",
          step,
        ),
        [
          {
            sub_id: ProofRelated1,
            term:
              mk_example(
                "theorem t = 1 + 4 == 5 proof at 1 + 4 do == step end; step in 0",
              ),
            message: "Evaluating `1 + 4` gives `5`, which is equal to it, as `==` asks.",
          },
        ],
      )
    | ImpliedBy => (
        sprintf(
          "Lets the [*step*](%s) replace the goal with one that implies it, rather than one equal to it: a chain that reaches `true` from there still proves the goal. A `rewrite` citing an implication `A ==> B` here turns the goal `B` into `A`: `A` is the goal now, not a side condition. The values the rule's variables are set to must still be standard, as for any `rewrite`. Inside an `at`, the step lifts out through `&&`, `||`, the right of `==>` and `forall`; under `!` and left of `==>` it turns around, so a part there takes `==>`.",
          step,
        ),
        [
          {
            sub_id: ProofRelated1,
            term:
              mk_example(
                "theorem t = forall b: Bool -> forall c: Bool -> (b ==> c) ==> b ==> c proof assume h = b ==> c => assume hb = b => <== rewrite h end; rewrite hb end in 0",
              ),
            message: "`<== rewrite h` turns the goal `c` into `b`, which implies it by `h`. Then `hb` rewrites `b` to `true`.",
          },
        ],
      )
    | Implies => (
        sprintf(
          "Lets the [*step*](%s) replace the goal with one it implies. That serves inside an `at` on a part where a stronger part makes the goal weaker: under `!`, or left of `==>`. A `rewrite` citing an implication `A ==> B` here turns `A` into `B`.",
          step,
        ),
        [
          {
            sub_id: ProofRelated1,
            term:
              mk_example(
                "theorem t = forall x: Int -> 0 < x ==> 0 <= x proof forall x => at 0 < x do ==> rewrite le_of_lt end end; assume h = 0 <= x => rewrite h end in 0",
              ),
            message: "`0 < x` implies `0 <= x` by `le_of_lt`, so the goal `0 <= x ==> 0 <= x` implies `0 < x ==> 0 <= x`, and `h` finishes it.",
          },
        ],
      )
    | Le
    | Lt
    | Ge
    | Gt =>
      let token = Relation.token(relation);
      (
        sprintf(
          "Asks the [*step*](%s) for an Int term that the one it was given is `%s`. A `rewrite` citing `l %s r` turns `l` into `r`. Inside an `at`, the laws of `+`, `-` and negation, then of the comparison the part is in and the connectives around it, lift the step out, so the goal becomes one that implies it. Without the prefix, an `at` asks its steps for the relation it needs.",
          step,
          token,
          token,
        ),
        [
          {
            sub_id: ProofRelated1,
            term:
              mk_example(
                "theorem sq = forall a: Int -> 0 <= a * a proof ? in theorem t = forall x: Int -> 0 < x * x + 1 proof at x * x do >= rewriteleft sq end end; at 0 + 1 do step end; step in 0",
              ),
            message: "`0 <= a * a` read backwards gives `x * x >= 0`, so `>= rewriteleft sq` turns `x * x` into `0`. The goal it leaves, `0 < 0 + 1`, implies the one before, and evaluates to `true`.",
          },
        ],
      );
    };
  {
    group_id: ProofRelatedStep,
    form_id: ProofRelatedStep,
    abstract: (
      [mk_related(relation, []), space(), bd],
      [(Piece.id(bd), body_id)],
    ),
    explanation,
    examples,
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
        "Uses the [*fact*](%s) — a theorem, a builtin rule, or a fact in scope such as an `assume`'s or a `have`'s, `case_eq` or `ih_t` — as a rule: on a goal that matches its left side, replaces the goal with its right side; inside an `at`, rewrites just the focused part. A fact that is a proposition `P` rather than an equation reads as `P == true`, so it rewrites `P` to `true`. A name means the nearest fact with that name; `alias` reaches one that a nearer fact hides. A rule with `==>` conditions adds them as side conditions of this step. So does the value each of the rule's variables is set to: it must be standard (`!!e`: it has a value, and a function among its parts gives one on every standard argument). That usually needs nothing, and otherwise adds what it needs, such as `b != 0` for `a / b`, or `!!e` itself. The builtin `refl` and the builtin Boolean laws (`and_true`, `or_comm`, `false_impl` and the like) hold at every term and need nothing. Add `with x = e` when matching can't determine one of the rule's variables.",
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
        "Uses the [*fact*](%s) as `rewrite` does, with its [*variable*](%s) set to the [*value*](%s) before matching. Write it when the variable appears only in the rule's conditions, so matching the goal can't determine it. The value must be standard, as for `rewrite`: what that needs, such as `e != 0` for a divisor, is added to this step.",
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

// Algebra / step / focus

let algebra = (~with_id: Id.t): Simple.t => {
  let wi = exp("e");
  {
    group_id: ProofRewriteStep,
    form_id: ProofRewriteStep,
    abstract: (
      [mk_algebra_step([slot(wi)])],
      [(Piece.id(wi), with_id)],
    ),
    explanation:
      sprintf(
        "Replaces the goal, or the focused part inside an `at`, with the [*replacement*](%s), and checks with computer algebra that the two are equal. It checks Int, Nat, Bool and String expressions (arithmetic, comparisons, `&&`, `||`, `!`, `if`, `++` and some builtins such as `abs` and `int_mod`) over variables of those types. A part it can't read, such as a call `f(x)`, is an unknown, and must be standard: the step adds what that needs. A step it can't check is refused, not taken on trust. On Float terms the step is refused too: the field laws don't hold for floating point.",
        with_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofRewrite1,
        term:
          mk_example(
            "theorem t = 1 + 1 == 2 proof at 1 + 1 do algebra 2 end end; step in 0",
          ),
        message: "Rewrites the focused `1 + 1` to `2`, leaving `2 == 2`, which `step` evaluates to `true`.",
      },
    ],
  };
};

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
        "Focuses on the first part of the goal that matches the [*selector*](%s), or another with `index n`, counting matches from 0 left to right, and runs the [*steps*](%s) on that part alone. Their result goes back into the goal in its place. In the selector, `$e` matches any expression and `$v` any value, as in a stepper filter. It can match under a `fun`, a `forall`, a `let` body or a case arm, and facts about an outer variable of the same name don't apply there. A `forall`'s variable is an unknown standard value, as under `forall x =>`. A `fun`'s parameter may stand for an unfinished computation, so it isn't standard: `algebra` on it is refused, and `cases` or citing a theorem at it leaves `!!x` open. State facts about functions for each argument, as `forall x -> f(x) == g(x)`. A `let`'s variable is standard when the term it names is, and a case arm's when the scrutinee is. A selector that is a chain of `+`, `*`, `&&`, `||`, `++` or `@` also matches a run of consecutive operands of such a chain, though the parser groups `a + b + c` as `(a + b) + c`: the steps start from the run, and the chain goes back together as typed. A run of a sum may subtract, as `b - c` in `a + b - c` does, but can't start just after a `-`. Runs are counted after the other matches. The steps' side conditions are their own.",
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
      {
        sub_id: ProofFocus2,
        term:
          mk_example(
            "theorem t = 1 + 2 + 3 == 6 proof from 2 + 3 do step end; from 1 + 5 do step end; step in 0",
          ),
        message: "`1 + 2 + 3` is grouped as `(1 + 2) + 3`, so `2 + 3` is not a subterm of it, but it is a run of its operands. The first focus evaluates the run to `5`, leaving `1 + 5 == 6`.",
      },
    ],
  };
};

// Case analysis and induction

let cases = (~scrut_id: Id.t): Simple.t => {
  let (sc, pt, bd) = (exp("e"), pat("p"), proof("proof"));
  {
    group_id: ProofCasesStep,
    form_id: ProofCasesStep,
    abstract: (
      [
        mk_cases([
          [space(), sc, space(), mk_proof_rule([slot(pt)]), space(), bd],
        ]),
      ],
      [(Piece.id(sc), scrut_id)],
    ),
    explanation:
      sprintf(
        "Splits the goal into one case per pattern of the [*expression*](%s), which can be any expression. In each case the expression is replaced by the pattern in the goal, and the fact `case_eq` states `expression == pattern`. The patterns must cover the expression's type, its type must be known, and a computed expression must be standard, a side condition of this step; a split with no cases covers only a type with no values. Cases give no `ih_` facts: for those, use `induction`. A nested split's `case_eq` hides the outer one: write `alias h = case_eq =>` at the top of a case to keep its equation available as `h` in splits nested inside.",
        scrut_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofCases1,
        term:
          mk_example(
            "let sign = fun n -> if n > 0 then 1 else 0 in\ntheorem t = forall n: Int -> sign(n) <= 1 proof at sign(n) do step end; cases n > 0\n| true => at if true then 1 else 0 do step end; step\n| false => at if false then 1 else 0 do step end; step\nend in 0",
          ),
        message: "Unfolding `sign(n)` leaves an `if` on `n > 0`. In the `true` case that test is `true` in the goal, so the `if` takes its first branch; in the `false` case, its second. Either way the result is at most `1`.",
      },
    ],
  };
};

let induction = (~scrut_id: Id.t): Simple.t => {
  let (sc, pt, bd) = (exp("e"), pat("p"), proof("proof"));
  {
    group_id: ProofInductionStep,
    form_id: ProofInductionStep,
    abstract: (
      [
        mk_induction([
          [space(), sc, space(), mk_proof_rule([slot(pt)]), space(), bd],
        ]),
      ],
      [(Piece.id(sc), scrut_id)],
    ),
    explanation:
      sprintf(
        "Splits the goal into one case per pattern of the [*expression*](%s), as `cases` does, and in each case adds a fact for every variable of the expression's own type, named after it: `ih_t` for a tail `t`. That fact is the goal with the variable in place of the expression. The patterns must cover the type, and a computed expression must be standard. It is first replaced by a fresh variable, so there is no `case_eq`, and facts that mention the expression leave scope in the cases: `revert` a fact before the induction to keep it. Write `generalize` first to get `ih_` facts that are `forall`s, which can be used at other values. An `ih_` fact hides an outer one of the same name; `alias` keeps the outer one.",
        scrut_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofInduction1,
        term:
          mk_example(
            "type Nt = +Z+S(Nt) in\nlet pos = fun e -> case e | Z => true | S(b) => true end in\ntheorem t = forall e: Nt -> pos(e) proof induction e\n| Z => at pos(Z) do step end\n| S(b) => revert pos(b) => at pos(b) do rewrite ih_b end end; at true ==> pos(S(b)) do step end; at pos(S(b)) do step end\nend in 0",
          ),
        message: "The two cases cover `Nt`. The base case evaluates outright; the step case uses the fact `ih_b`, which states the goal for `b`.",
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
        "Names the [*variable*](%s) of a `forall` goal; the [*rest of the proof*](%s) proves the body for it, an unknown value. A theorem's outer `forall`s are named for you, so this is for a `forall` a later goal starts with, such as after `assume` or `generalize`. The variable ranges over standard values; write `forall (x : T !! h) =>` to have that as a fact named `h`, `!!x`.",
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
        "On a goal `P ==> Q` whose `P` is the [*proposition*](%s), removes `P` from the goal and makes it a fact, under the [*name*](%s), for the [*rest of the proof*](%s), which proves `Q`. `P` must be standard, a side condition of this step that the proof can leave for later; for a comparison of typed values it usually needs nothing. On any other goal the step is refused; `have` adds a fact to any goal. A nested `assume` with the same name hides this one: give it another name to keep both available. The name is only for the proof: it names a fact, not a value.",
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
        "Turns the named [*variable*](%s) back into a `forall`: the [*rest of the proof*](%s) proves `forall x -> goal`. Before `induction`, this makes the `ih_` facts `forall`s, so they can be used at values other than the one in hand. Facts that mention the variable (`assume`, `case_eq`, earlier `ih_` facts) leave scope inside, since they are about the old value.",
        exp_id |> Id.to_string,
        body_id |> Id.to_string,
      ),
    examples: [
      {
        sub_id: ProofGeneralize1,
        term:
          mk_example(
            "theorem t = forall n: Int -> n + 0 == n proof generalize n => forall n => at n + 0 do algebra n end end; rewrite refl end in 0",
          ),
        message: "`generalize n` turns the goal back into `forall n -> n + 0 == n`, and `forall n` names the variable again.",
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
            "type Nt = +Z+S(Nt) in\nlet pos = fun e -> case e | Z => true | S(b) => true end in\ntheorem t = forall e: Nt -> pos(e) proof induction e\n| Z => at pos(Z) do step end\n| S(b) => revert pos(b) => at pos(b) do rewrite ih_b end end; at true ==> pos(S(b)) do step end; at pos(S(b)) do step end\nend in 0",
          ),
        message: "In the step case the fact `pos(b)` goes into the goal, giving `pos(b) ==> pos(S(b))`. Rewriting it with `ih_b` makes the antecedent `true`, and evaluation drops it.",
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
        "Moves one instance of the [*fact*](%s) into the goal: the fact must be a `forall` over the [*variable*](%s), which is set to the [*value*](%s), and the [*rest of the proof*](%s) gets that instance as an antecedent. The value must be standard, and what that needs is added here. This is how a `forall` fact, such as an `ih_` fact after `generalize`, is used at a value other than its own.",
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
            "let f = fun x -> x + 1 in\ntheorem p = forall n: Int -> n + 0 == n proof at n + 0 do algebra n end end; rewrite refl end in\ntheorem g = f(2) == 3 proof revert p with n = 5 => at 5 + 0 do step end; at 5 == 5 do step end; at true ==> f(2) == 3 do step end; at f(2) do step end; at 2 + 1 do step end; at 3 == 3 do step end in 0",
          ),
        message: "`revert p with n = 5` puts the instance `5 + 0 == 5`, not the `forall`, into the goal. Evaluating it to `true` lets `step` drop the implication, leaving the original goal.",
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
        "Gives a fact in scope a second [*name*](%s) for the [*rest of the proof*](%s). The [*fact*](%s) is given as for `revert`: by name, or written out. Nothing else changes: no side condition, and the goal stays the same. Its use is to keep a fact available when a later step will hide its name: alias an outer `case_eq` at the top of a case before a nested split, or an `assume`'s fact before another `assume` of the same name. Writing the proposition out is the only way to reach a fact that is already hidden.",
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
  | Related(relation, body) =>
    related(~relation, ~body_id=Proof.rep_id(body))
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
  | AlgebriteStep(e) => algebra(~with_id=Exp.rep_id(e))
  | EvalStep => eval_step
  | Focus({selector, body, _}) =>
    focus(~selector_id=Exp.rep_id(selector), ~body_id=Proof.rep_id(body))
  | Cases(scrut, _cases) => cases(~scrut_id=Exp.rep_id(scrut))
  | Induction(scrut, _cases) => induction(~scrut_id=Exp.rep_id(scrut))
  | Forall(pat, body) =>
    forall_step(~pat_id=Pat.rep_id(pat), ~body_id=Proof.rep_id(body))
  | Assume(e, h, body) =>
    assume(
      ~name_id=HypPat.rep_id(h),
      ~exp_id=Exp.rep_id(e),
      ~body_id=Proof.rep_id(body),
    )
  | Alias(h, e, body) =>
    alias(
      ~name_id=HypPat.rep_id(h),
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
      ~name_id=HypPat.rep_id(h),
      ~exp_id=Exp.rep_id(e),
      ~sub_id=Proof.rep_id(sub),
      ~body_id=Proof.rep_id(body),
    )
  };
