open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  /* Each with the names of the variables that a sample there captures: an edit
     can change those and leave the elaboration as it was, as that of `M.T` to
     `Int` does. */
  probe_ids: MerkleSet.t((Id.t, list(Var.t))),
};

let empty: t = { probe_ids: MerkleSet.empty };

let union = (a: t, b: t): t => {
  probe_ids: MerkleSet.union(a.probe_ids, b.probe_ids),
};

let union_all = (xs: list(t)): t =>
  List.fold_left(~f=union, ~init=empty, xs);

let equal = (a: t, b: t): bool => MerkleSet.equal(a.probe_ids, b.probe_ids);

/* Inject this id, with the names that a sample there captures, into the witness
 * if it's in the user's probe-targets map. Non-probed ids are not tracked here:
 * without a probe, whatever changes a result shows up in the elaboration. */
let add_self =
    (~is_probed: bool, ~captures: unit => list(Var.t), id: Id.t, t: t): t =>
  is_probed
    ? {
      probe_ids:
        MerkleSet.union(MerkleSet.singleton((id, captures())), t.probe_ids),
    }
    : t;

/* a full-capture probe inside: the witness differs from the plain one,
   so the evaluator retakes the samples instead of reusing them */
let mark_full = (t: t): t => {
  probe_ids:
    MerkleSet.union(t.probe_ids, MerkleSet.singleton((Id.invalid, []))),
};
