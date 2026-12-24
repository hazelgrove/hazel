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
  /* [subst_pair((v1, v2), (x, y), e)] replaces the free occurrences of [x]
     and [y] in [e] with [v1] and [v2] at once: an [x] in [v2] or a [y] in
     [v1] stays as it is. [y] shadows an equal [x], as in [(x, y)]. */
  let subst_pair: ((t, t), (string, string), t) => t;
  /* Up to the names of bound variables, as is [Typ.eq]. */
  let eq: (t, t, ~skip_hole: bool) => bool;
  let eq_with_annotations: (t, t, ~skip_hole: bool) => bool;
  /* Contexts are sets: neither the order of the hypotheses nor how they are
     spaced matters. */
  let mem_ctx: (t, list(t)) => bool;
  let subset_ctx: (list(t), list(t)) => bool;
  let eq_ctx: (list(t), list(t)) => bool;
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
