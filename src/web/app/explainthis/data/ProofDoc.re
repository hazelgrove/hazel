open Haz3lcore;
open Language;
open ExplainThisForm;
open Example;

/* ExplainThis documentation for the Proof sort — the prover's step forms.
 *
 * House rule for this file: every message names the facts the step brings
 * into scope and says whether the
 * step adds a side condition, in the words the Prover slides use, because
 * that is what a user sitting on the step needs to write the next one. */

// Degenerate forms

let empty_hole: Simple.t = {
  group_id: ProofEmptyHole,
  form_id: ProofEmptyHole,
  abstract: ([proof("?")], []),
  explanation: "An unfinished proof: the goal it is handed stays open, so the theorem reads incomplete.",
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
  explanation: "Not a proof step: this text isn't any of the step forms, so nothing is checked here and the goal stays open.",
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
        term: mk_example("theorem t = 1 + 4 == 5 proof ?; ? in 0"),
        message: "A proof of two steps, neither written yet.",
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
  };
