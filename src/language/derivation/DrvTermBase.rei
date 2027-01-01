[@deriving (show({ with_path: false }), sexp, yojson)]
type any_t = DrvGrammar.any_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type exp_t = DrvGrammar.exp_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type exp_term = DrvGrammar.exp_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type pat_t = DrvGrammar.pat_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type pat_term = DrvGrammar.pat_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type typ_t = DrvGrammar.typ_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type typ_term = DrvGrammar.typ_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type tpat_t = DrvGrammar.tpat_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type tpat_term = DrvGrammar.tpat_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type type_hole = DrvGrammar.type_hole(IdTagged.IdTag.t);

/* What to put in place of a name that is quoted, `$x` */
type unquoted =
  | Name(Var.t)
  /* a term, which has to be of the sort that is quoted there */
  | Term(any_t)
  | NoTerm(type_hole);
module rec Any: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = any_t;
  let map_term:
    (
      ~f_exp: (exp_t => exp_t, exp_t) => exp_t=?,
      ~f_pat: (pat_t => pat_t, pat_t) => pat_t=?,
      ~f_typ: (typ_t => typ_t, typ_t) => typ_t=?,
      ~f_tpat: (tpat_t => tpat_t, tpat_t) => tpat_t=?,
      ~f_any: (any_t => any_t, any_t) => any_t=?,
      t
    ) =>
    t;
  let eq: (t, t, ~skip_hole: bool) => bool;
  let sort: t => DrvSort.t;
  /* The term with something else for each name that is quoted in it, of any
     sort. A term of another sort than the name gives a hole. */
  let map_quoted: (Var.t => unquoted, t) => t;
  let quoted_names: t => list(Var.t);
}

and Exp: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = exp_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = exp_t;
  let map_term:
    (
      ~f_exp: (exp_t => exp_t, exp_t) => exp_t=?,
      ~f_pat: (pat_t => pat_t, pat_t) => pat_t=?,
      ~f_typ: (typ_t => typ_t, typ_t) => typ_t=?,
      ~f_tpat: (tpat_t => tpat_t, tpat_t) => tpat_t=?,
      ~f_any: (any_t => any_t, any_t) => any_t=?,
      t
    ) =>
    t;
  let subst: (t, string, t) => t;
  /* Replace both names simultaneously. The second shadows the first. */
  let subst_pair: ((t, t), (string, string), t) => t;
  let eq: (t, t, ~skip_hole: bool) => bool;
  let eq_with_annotations: (t, t, ~skip_hole: bool) => bool;
  let mem_ctx: (t, list(t)) => bool;
  let subset_ctx: (list(t), list(t)) => bool;
  let eq_ctx: (list(t), list(t)) => bool;
  let eq_key: (~skip_hole: bool, t, t) => bool;
  let cons_ctx: (list(t), t) => list(t);
}

and Pat: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = pat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = pat_t;
  let map_term:
    (
      ~f_exp: (exp_t => exp_t, exp_t) => exp_t=?,
      ~f_pat: (pat_t => pat_t, pat_t) => pat_t=?,
      ~f_typ: (typ_t => typ_t, typ_t) => typ_t=?,
      ~f_tpat: (tpat_t => tpat_t, tpat_t) => tpat_t=?,
      ~f_any: (any_t => any_t, any_t) => any_t=?,
      t
    ) =>
    t;
  let bound_vars: t => String.Set.t;
  let eq: (t, t, ~skip_hole: bool) => bool;
}

and Typ: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = typ_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = typ_t;
  let map_term:
    (
      ~f_exp: (exp_t => exp_t, exp_t) => exp_t=?,
      ~f_pat: (pat_t => pat_t, pat_t) => pat_t=?,
      ~f_typ: (typ_t => typ_t, typ_t) => typ_t=?,
      ~f_tpat: (tpat_t => tpat_t, tpat_t) => tpat_t=?,
      ~f_any: (any_t => any_t, any_t) => any_t=?,
      t
    ) =>
    t;
  let subst: (t, string, t) => t;
  let glb: (t, t) => t;
  /* Combine compatible observations of the same type, keeping the
     information each supplies at the other's blanks. */
  let fill: (t, t) => t;
  let eq: (t, t, ~skip_hole: bool) => bool;
}

and TPat: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = tpat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = tpat_t;
  let map_term:
    (
      ~f_exp: (exp_t => exp_t, exp_t) => exp_t=?,
      ~f_pat: (pat_t => pat_t, pat_t) => pat_t=?,
      ~f_typ: (typ_t => typ_t, typ_t) => typ_t=?,
      ~f_tpat: (tpat_t => tpat_t, tpat_t) => tpat_t=?,
      ~f_any: (any_t => any_t, any_t) => any_t=?,
      t
    ) =>
    t;
  let eq: (t, t, ~skip_hole: bool) => bool;
};
