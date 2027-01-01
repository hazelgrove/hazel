[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type side =
  | Syn
  | Ana;
type out = {
  kept: Id.Set.t,
  gamma: list((Id.t, Typ.t)),
};
type engine = {
  query: (Id.t, side, Typ.t) => out,
  demand: (Id.t, side, Typ.t) => unit,
  probed: Id.t => bool,
  named: (Typ.t, Typ.t) => Typ.t,
  annotation: (Typ.t, Typ.t) => out,
  split:
    (~case: Id.t, ~whole: Typ.t, list((Id.t, Typ.t)), Typ.t) => list(Typ.t),
};
type fn = (engine, Typ.t) => out;
type t = {
  syn: fn,
  ana_of: list((Id.t, fn)),
};
let gap: out;
let is_gap: Typ.t => bool;
let leaf: (Id.t, Typ.t) => out;
let union: list(out) => out;
let keep: (list(Id.t), list(out)) => out;
let ask: (engine, Id.t, side, Typ.t) => out;
let keeping_for: (Id.t, engine => list(out), t) => t;
let assumptions_apart: (list(Id.t), ~ctx: Ctx.t, out) => list(Typ.t);
let discharge: (list(Id.t), out) => out;
let default: Id.t => t;
let opaque: t;
let ana_of: (t, Id.t) => option(fn);
let labels: Typ.t => list(string);
let part: (Typ.t, int) => Typ.t;
let slot: (Typ.t, int) => TypGap.entry;
let shaped: (Ctx.t, Typ.t) => Typ.t;
let element: (Ctx.t, Typ.t) => Typ.t;
let wrap: (Ctx.t, Typ.t, int, Typ.t) => Typ.t;
let wrap_entry: (Ctx.t, Typ.t, int, TypGap.entry => TypGap.entry) => Typ.t;
let wrap_slot: (Ctx.t, Typ.t, int, Typ.t) => Typ.t;
let extension: (Ctx.t, Typ.t, Typ.t, Typ.t) => option((Typ.t, Typ.t));
let list_of: Typ.t => Typ.t;
let within: (Ctx.t, Typ.t, Typ.t) => Typ.t;
let both_quantify: (Typ.t, Typ.t) => bool;
let beyond: (Ctx.t, Typ.t, Typ.t) => Typ.t;
let is_unknown: Typ.t => bool;
let asks_only_unknowns: (Ctx.t, Typ.t, Typ.t) => bool;
let given_by: (Ctx.t, Typ.t, Typ.t) => Typ.t;
let written_parts: Typ.t => Typ.t;
let covers: (Ctx.t, Typ.t, Typ.t) => bool;
let mine: (Id.t, list(out)) => out;
let labelled: TypGap.entry => bool;
let entries_relabelled: (Ctx.t, ~beside: Typ.t, Typ.t, Typ.t) => Typ.t;
let outermost: Typ.t => Typ.t;
let made: Id.t => fn;
let aligned: (Typ.t, Typ.t) => Typ.t;
let instance: (Ctx.t, list(TyVar.t), Typ.t, Typ.t) => (Typ.t, list(Typ.t));
type ctr = {
  name: string,
  head: option(TyVar.t),
};
let variant: (Ctx.t, Typ.t, ctr, Typ.t) => Typ.t;
let sum_head: (Ctx.t, Typ.t, ctr) => Typ.t;
let body_under: (TPat.t, Typ.t) => Typ.t;
let up: (Id.t, Typ.t => Typ.t) => fn;
let pass: (Id.t, Id.t) => t;
let conflict_evidence: (Ctx.t, Typ.t, Typ.t) => Typ.t;
let members_annotated: (Ctx.t, Typ.t, Typ.t) => bool;
let conflicting_pair:
  (Ctx.t, list((Id.t, Typ.t))) =>
  option(((Id.t, Typ.t, Typ.t), (Id.t, Typ.t, Typ.t)));
let first_conflict: (Ctx.t, list((Id.t, Typ.t))) => list((Id.t, Typ.t));
let matched_width: (Pat.t, ~named: Typ.t, Typ.t) => Typ.t;
let inferred_part: (Typ.t, Typ.t, Typ.t) => Typ.t;
let split:
  (engine, ~case: Id.t, ~whole: Typ.t, list((Id.t, Typ.t)), Typ.t) =>
  list(out);
let label_index: (Ctx.t, Typ.t, int, option(string)) => int;
let only_name: TypGap.entry => bool;
type written_entry = TupleEntry.t(Id.t);
let exp_entry: TupleEntry.t(Exp.t) => written_entry;
let pat_entry: TupleEntry.t(Pat.t) => written_entry;
let label_marks: TupleEntry.t('e) => list(Id.t);
let slots: (Ctx.t, Typ.t, list(TupleEntry.t('e))) => list(int);
let moved: (Ctx.t, Typ.t, list(written_entry), int) => bool;
let labels_placing:
  (Ctx.t, Typ.t, list(written_entry), int) => list((int, list(Id.t)));
type placing =
  | PlaceLabel(int)
  | PlaceShape(int)
  | EntryLabel(int);
let placing_evidence:
  (
    Ctx.t,
    Typ.t,
    ~claim: TupleEntry.t('e) => TupleEntry.claim,
    list(TupleEntry.t('e)),
    int
  ) =>
  list(placing);
let kept_marker: Typ.t;
let is_marker: Typ.t => bool;
let label_evidence: (Ctx.t, Typ.t) => option(Typ.t);
let family: Typ.t => (list(TyVar.t), Typ.t);
let argument: (ctr, Typ.t) => option(Typ.t);
let reads_no_argument: (Ctx.t, ctr, Typ.t) => bool;
let declared: (Ctx.t, ctr, Typ.t) => list((Id.t, Typ.t));
let instantiated: (Ctx.t, list(TyVar.t), Typ.t, Typ.t, Typ.t) => Typ.t;
type type_member = {
  name: string,
  binder: Id.t,
  typ: Typ.t,
  nested: bool,
};
type type_members =
  | Declared(list(type_member))
  | Renamed(Id.t, Id.t, Typ.t);
let has_members: type_members => bool;
let marked_members: (Ctx.t, Typ.t, Typ.t) => Typ.t;
let member: (string, Typ.t) => Typ.t;
let demands_types:
  (Ctx.t, ~name: TyVar.t, ~types: Typ.t, ~values: Typ.t, Typ.t) => bool;
let exports_type: type_members => Typ.t;
let members:
  (~name: TyVar.t, ~source: type_members, engine, Typ.t) => list(out);
let folded: Typ.t => bool;
let closed_rec: Typ.t => bool;
let binder_shape: Grammar.tpat_t(IdTagged.IdTag.t) => list(Id.t);
let alias_head: TPat.t => list(Id.t);
let alias_params: TPat.t => list(Id.t);
let arguments: Typ.t => list(Typ.t);
let without_params: (TPat.t, Typ.t) => Typ.t;
let applied: (TPat.t, Typ.t, Typ.t) => Typ.t;
let projection: (string, list(TypGap.entry), Typ.t) => Typ.t;
let pp: (Format.formatter, t) => unit;
let show: t => string;
let sexp_of_t: t => Sexp.t;
let t_of_sexp: Sexp.t => t;
let yojson_of_t: t => Yojson.Safe.t;
let t_of_yojson: Yojson.Safe.t => t;
let equal: (t, t) => bool;
type parent_ana =
  | Made
  | Written(int, fn);
let pp_parent_ana: (Format.formatter, parent_ana) => unit;
let show_parent_ana: parent_ana => string;
let sexp_of_parent_ana: parent_ana => Sexp.t;
let parent_ana_of_sexp: Sexp.t => parent_ana;
let yojson_of_parent_ana: parent_ana => Yojson.Safe.t;
let parent_ana_of_yojson: Yojson.Safe.t => parent_ana;
let ana: (~me: Id.t, ~parent: option(Id.t), option(t), parent_ana) => fn;
let rename: (Id.t, Id.t, t) => t;
