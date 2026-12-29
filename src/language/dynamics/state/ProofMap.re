open Util;

/* For each proof sub-term the checker reaches, keyed by its `rep_id`: the
 * goal going into the step and the goal coming out, the marks that the
 * editor shows on that node, and the scope it was checked in.
 *
 * `None` on either side means checking broke down here: the incoming goal
 * couldn't be computed because an earlier step failed, or this step's
 * rule didn't apply. */

[@deriving (show({with_path: false}), sexp, yojson)]
type entry = {
  incoming: option(Exp.t),
  auto_incoming: list((string, Exp.t)),
  auto_outgoing: list((Exp.t, string)),
  outgoing: option(Exp.t),
  /* How `outgoing` relates to `incoming`: equal, or implying it. */
  relation: Relation.t,
  /* The relation the checker asked the step for (`None`: any), which a
   * step written in its place, or after it, is asked for too. */
  asked: option(Relation.t),
  marks: list(ProofMark.t),
  /* Obligations incurred by this step (e.g. an `assume`'s hypothesis),
   * with their discharge provenance. Empty for most steps. */
  obligations: list(Obligation.t),
  /* The scope the checker checked this step in: the variables and facts
   * a step written here can use. A form's body is recorded under the
   * body's own id, with the scope the form opens for it. */
  ctx: SemanticCtx.t,
};

[@deriving (show({with_path: false}), sexp, yojson)]
type t = Id.Map.t(entry);

let empty: t = Id.Map.empty;

let add = (id: Id.t, entry: entry, pm: t): t =>
  Id.Map.set(pm, ~key=id, ~data=entry);

let lookup = (id: Id.t, pm: t): option(entry) => Id.Map.find(pm, id);

let marks_of = (id: Id.t, pm: t): list(ProofMark.t) =>
  switch (lookup(id, pm)) {
  | Some({marks, _}) => marks
  | None => []
  };

let ask = (id: Id.t, asked: option(Relation.t), pm: t): t =>
  switch (lookup(id, pm)) {
  | Some(entry) =>
    add(
      id,
      {
        ...entry,
        asked,
      },
      pm,
    )
  | None => pm
  };

let add_mark = (mark: ProofMark.t, id: Id.t, pm: t): t =>
  switch (lookup(id, pm)) {
  | Some(entry) =>
    add(
      id,
      {
        ...entry,
        marks: entry.marks @ [mark],
      },
      pm,
    )
  | None => pm
  };

let error_ids = (pm: t): list(Id.t) =>
  Id.Map.fold(pm, ~init=[], ~f=(~key as id, ~data as entry, acc) =>
    List.is_empty(entry.marks) ? acc : [id, ...acc]
  );

/* Union prefers the right-hand side on overlap; used to merge a freshly-
 * produced proof map into the accumulated state. */
let union = (a: t, b: t): t =>
  Id.Map.merge_skewed(a, b, ~combine=(~key as _, _, r) => r);

/* No entry in the proof's subtree carries a mark, a `have`'s subproof
 * included. The checker passes the goal through a failed step unchanged
 * (`ProofCheck.check`), so a `true` outgoing goal alone doesn't mean the
 * proof holds. */
let rec proof_is_clean = (pm: t, proof: Proof.t): bool =>
  List.is_empty(marks_of(Proof.rep_id(proof), pm))
  && List.for_all(~f=proof_is_clean(pm), Proof.children(proof));

let is_bool = (b: bool, goal: option(Exp.t)): bool =>
  switch (goal) {
  | Some(e) => Exp.fast_equal(e, Exp.temp(Atom(Bool(b))))
  | None => false
  };

let outgoing_is = (b: bool, pm: t, proof: Proof.t): bool =>
  lookup(Proof.rep_id(proof), pm)
  |> Option.bind(~f=(entry: entry) => entry.outgoing)
  |> is_bool(b);

/* Every case of a split in the subtree reaches `true`, and so does the
 * body of every `assume` that steps to `true`. Both step to `true` before
 * their bodies are finished: a split as soon as its cases cover the
 * scrutinee, an `assume` of the goal's antecedent at once. */
let rec cases_closed = (pm: t, proof: Proof.t): bool =>
  (
    switch (proof.term) {
    | Cases(_, cases)
    | Induction(_, cases) =>
      List.for_all(~f=((_, body)) => outgoing_is(true, pm, body), cases)
    | Assume(_, _, body) =>
      !outgoing_is(true, pm, proof) || outgoing_is(true, pm, body)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Seq(_)
    | Parens(_)
    | Related(_)
    | AxiomStep(_)
    | AlgebriteStep(_)
    | EvalStep
    | Focus(_)
    | Forall(_)
    | Alias(_)
    | Generalize(_)
    | Revert(_)
    | Have(_) => true
    }
  )
  && List.for_all(~f=cases_closed(pm), Proof.children(proof));

/* UI status derived from a proof map for a given proof term:
 * - `Some(true)` (proven) iff the proof's outgoing expression is the
 *   literal `true`, no step in the proof is broken and every induction
 *   case reaches `true`.
 * - `Some(false)` (disproven) iff the proof's outgoing expression is the
 *   literal `false` and no step in the proof is broken.
 * - `None` otherwise — incomplete proofs (holes, open induction cases),
 *   broken steps (marks in the subtree), or any other non-boolean
 *   outgoing. A
 *   concrete-but-incorrect proof is not a disproof.
 */
let status_of_proof = (pm: t, proof: Proof.t): option(bool) =>
  if (!proof_is_clean(pm, proof) || !cases_closed(pm, proof)) {
    None;
  } else if (outgoing_is(true, pm, proof)) {
    Some(true);
  } else if (outgoing_is(false, pm, proof)) {
    Some(false);
  } else {
    None;
  };

/* All obligations recorded in the proof subtree, in proof-term order. */
let rec obligations_of_proof = (pm: t, proof: Proof.t): list(Obligation.t) => {
  let here =
    switch (lookup(Proof.rep_id(proof), pm)) {
    | Some({obligations, _}) => obligations
    | None => []
    };
  here @ List.concat_map(~f=obligations_of_proof(pm), Proof.children(proof));
};

/* The still-undischarged obligations in the proof subtree. */
let pending_obligations = (pm: t, proof: Proof.t): list(Obligation.t) =>
  obligations_of_proof(pm, proof) |> List.filter(~f=Obligation.is_pending);

/* `status_of_proof`, refined by obligations:
 * - Proven: `status_of_proof` is `true` and nothing in the subtree is
 *   pending;
 * - ProvenModulo(obs): proven, but the obligations `obs` are pending;
 * - Incomplete: everything else. */
[@deriving (show({with_path: false}), sexp, yojson)]
type full_status =
  | Proven
  | ProvenModulo(list(Obligation.t))
  | Incomplete;

let full_status_of_proof = (pm: t, proof: Proof.t): full_status =>
  switch (status_of_proof(pm, proof), pending_obligations(pm, proof)) {
  | (Some(true), []) => Proven
  | (Some(true), pending) => ProvenModulo(pending)
  | (Some(false) | None, _) => Incomplete
  };
