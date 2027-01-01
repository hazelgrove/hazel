include (module type of TermBase.Rul);
[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Rule;
let ids:
  (~any_ids: Grammar.any_t(IdTagged.IdTag.t) => list(Util.Id.t), t) =>
  list(Util.Id.t);
let rep_id:
  (~any_ids: Grammar.any_t(IdTagged.IdTag.t) => list(Util.Id.t), t) =>
  Util.Id.t;
