let continue: 'a => 'a;
[@deriving (show({ with_path: false }), sexp, yojson)]
type any_t = Grammar.any_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type exp_t = Grammar.exp_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type exp_term = Grammar.exp_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type pat_t = Grammar.pat_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type pat_term = Grammar.pat_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type typ_t = Grammar.typ_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type typ_term = Grammar.typ_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type signature = Grammar.signature(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type tpat_t = Grammar.tpat_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type tpat_term = Grammar.tpat_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type rul_t = Grammar.rul_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type rul_term = Grammar.rul_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type mod_t = Grammar.mod_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type mod_term = Grammar.mod_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type sig_t = Grammar.sig_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type sig_term = Grammar.sig_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type mpat_t = Grammar.mpat_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type mpat_term = Grammar.mpat_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type label_t = Grammar.label_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type label_term = Grammar.label_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type hyp_t = Grammar.hyp_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type hyp_term = Grammar.hyp_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type stepper_filter_kind_t = Grammar.stepper_filter_kind_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type type_hole = Grammar.type_hole(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type type_provenance = Grammar.type_provenance(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type filter = Grammar.filter(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type deferral_position_t = Grammar.deferral_position_t;

let is_dynamic: type_provenance => bool;

let module_equations: list(mod_t) => list((tpat_t, typ_t));
let signature_heads: list(sig_t) => list(tpat_t);

/* The type a signature's item is written with: a type member's definition, or
   what a `let` or `module` item is ascribed. None if it is written without. */
let typ_of_sig_item: sig_t => option(typ_t);

/* The types [ty] is made of: see TypWalk.parts. */
let typ_parts: typ_t => list(typ_t);
/* Whether anything but types and the names they bind is in [ty]: an expression, a
   signature, or terms that did not parse. */
let holds_other_terms: typ_t => bool;
/* Whether an expression walk must look inside, including in signature items. */
let holds_expressions: typ_t => bool;

module rec Any: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = any_t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
}

and Exp: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = exp_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = exp_t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type deferral_position = deferral_position_t;
  /* For passes over a program. [enter] can change scope for a line's body
     and supply its rebuilding function. Otherwise [f_exp] must map
     the line through its continuation, with the body already mapped. */
  let program:
    (
      ~enter: ('s, t) => option(('s, t => t))=?,
      ~f_exp: ('s, t => t, t) => t,
      ~f_typ: ('s, Typ.t => Typ.t, Typ.t) => Typ.t,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: ('s, Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      's,
      t => t,
      t
    ) =>
    t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
}

and Pat: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = pat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = pat_t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
}

and Typ: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = typ_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = typ_t;
  type sum_map = ConstructorMap.t(t);
  /* Parens and Projector are transparent: code that inspects the head or
     shape of a type without normalizing it must look through them. */
  let strip_wrappers: t => t;

  /* Only syntax and annotations. For the shape a type stands for use Typ.view. */
  let written_term: t => term;
  let with_term: (t, term) => t;
  let unwrap_written: t => (term, term => t);
  let ids: t => list(Util.Id.t);
  let rep_id: t => Util.Id.t;
  let fresh: term => t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
}

and TPat: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = tpat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = tpat_t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
  let tyvar_of_utpat: t => option(TyVar.t);

  /* The binders of a single or multi-binder pattern, after removing any
     enclosing parentheses: `(a, b)` gives [a, b]; any other pattern gives
     itself as a singleton, unwrapped (`(a)` gives the inner `a` node, with
     its own id, not the `Parens` node). */
  let binders_of: t => list(t);

  /* The type variables bound by [binders_of]. */
  let tyvars_of: t => list(TyVar.t);

  /* [tp] with any enclosing parentheses removed. */
  let unwrap_parens: t => t;

  /* The name a (possibly parameterized, possibly parenthesized) alias head
     binds: `T` for `T`, `T(a, b)` and `(T)`; None for holes and tuples. */
  let head_name_of: t => option(TyVar.t);

  /* What the pattern of a type declaration binds: the name, the pattern that
     binds it, and the parameters, for `T`, `T(a, b)` and either in parentheses.
     None when it names no alias. */
  let alias_head: t => option((TyVar.t, t, list(t)));
  let alias_names: list(t) => list(TyVar.t);

  /* A literal re-export: T = T or T(a,b) = T(a,b). Its right hand side
     sees the previous binding, as in an ordinary use of T here. */
  let reexports: (t, typ_t) => bool;
  let explicit_nonrec: t => bool;
  let in_previous_scope: (t, typ_t) => bool;
}

and Rul: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = rul_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = rul_t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
}

and Mod: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = mod_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = mod_t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
}

and Sig: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = sig_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = sig_t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
}

and MPat: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = mpat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = mpat_t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
}

and Label: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = label_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = label_t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
}

and Hyp: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = hyp_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = hyp_t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
}

and StepperFilterKind: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = stepper_filter_kind_t;
  let map_term:
    (
      ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
      ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
      ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
      ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
      ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
      ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
      ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
      ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
      ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
      t
    ) =>
    t;
  let map: (Exp.t => Exp.t, t) => t;
};

let map_program:
  (
    ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t=?,
    ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?,
    ~f_pat: (Pat.t => Pat.t, Pat.t) => Pat.t=?,
    ~f_mod: (Mod.t => Mod.t, Mod.t) => Mod.t=?,
    ~f_sig: (Sig.t => Sig.t, Sig.t) => Sig.t=?,
    ~f_hyp: (Hyp.t => Hyp.t, Hyp.t) => Hyp.t=?,
    ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t=?,
    ~f_rul: (Rul.t => Rul.t, Rul.t) => Rul.t=?,
    ~f_mpat: (MPat.t => MPat.t, MPat.t) => MPat.t=?,
    ~f_label: (Label.t => Label.t, Label.t) => Label.t=?,
    ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
    ~f_any: (Any.t => Any.t, Any.t) => Any.t=?,
    Any.t
  ) =>
  Any.t;
