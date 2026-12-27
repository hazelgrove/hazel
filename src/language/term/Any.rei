include (module type of TermBase.Any);
let fast_equal: (Equality.Any.t, Equality.Any.t) => bool;
let equal: (Equality.Any.t, Equality.Any.t) => bool;
let fast_equal_with_annotations: (Equality.Any.t, Equality.Any.t) => bool;
let annotation_trace: TermBase.Any.t => IdTagged.annotation_trace;
let is_exp: t => option(TermBase.Exp.t);
let is_pat: t => option(TermBase.Pat.t);
let is_typ: t => option(TermBase.Typ.t);
let is_tpat: t => option(TermBase.TPat.t);
let is_drv_exp: t => option(DrvTermBase.Exp.t);
let drv_hole: list(TermBase.Any.t) => DrvTermBase.type_hole;
let is_mod: t => option(TermBase.Mod.t);
let is_sig: t => option(TermBase.Sig.t);
let is_mpat: t => option(TermBase.MPat.t);
let is_rul: t => option(TermBase.Rul.t);
let is_label: t => option(TermBase.Label.t);

/* Whether the term is a module expression (Exp Module) or a signature type
   (Typ Sig), not looking through parens. Unlike is_mod and is_sig, which
   select the module-item and signature-item sorts, this asks about the
   braced forms whose items those sorts are. */
let is_module_or_sig: t => bool;
let ids: Grammar.any_t(IdTagged.IdTag.t) => list(Id.t);
/* The ids of the tiles of the term's form: its own (ids), and those of the `=`
   tiles of a tuple's entries. */
let form_ids: t => list(Id.t);
let rep_id: TermBase.any_t => Id.t;
/* The value of the labeled entry whose `=` tile has the id, if it is an entry
   of this term. The tile is the term's: an entry is no term of its own. */
let value_at_eq: (Id.t, t) => option(t);
/* The value of the entry whose label has the id, if it is an entry of this
   term. */
let value_at_label: (Id.t, t) => option(t);
/* The term with each type in it as it is shown to somebody (Typ.cut_to_show). */
let with_types_cut: t => t;
let written_apart: t => t;
