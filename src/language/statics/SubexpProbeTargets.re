open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  /* Each with the variable bindings (name and binding-site id) that a sample
     there captures: an edit can change a binding site or its names and leave
     the elaboration equal for evaluation, as repasting a binder or changing
     `M.T` to `Int` does. */
  probe_ids: MerkleSet.t((Id.t, Binding.s)),
};

let empty: t = { probe_ids: MerkleSet.empty };

let union = (a: t, b: t): t => {
  probe_ids: MerkleSet.union(a.probe_ids, b.probe_ids),
};

let union_all = (xs: list(t)): t =>
  List.fold_left(~f=union, ~init=empty, xs);

let equal = (a: t, b: t): bool => MerkleSet.equal(a.probe_ids, b.probe_ids);

/* Inject this id, with the bindings that a sample there captures, into the
 * witness if it's in the user's probe-targets map. Non-probed ids are not
 * tracked here: without a probe, whatever changes a result shows up in the
 * elaboration. */
let add_self =
    (~is_probed: bool, ~captures: unit => Binding.s, id: Id.t, t: t): t =>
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
