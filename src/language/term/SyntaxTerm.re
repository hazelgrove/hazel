/* The written terms (Grammar.Syntax), specialised to IdTag annotations: one
   module per sort, with the helpers MakeTerm and the term map's readers
   use. The Unified counterparts are TermBase and Exp.re, Pat.re, .... */

module G = Grammar.Syntax;
[@deriving (show({with_path: false}), sexp, yojson)]
type tag = IdTagged.IdTag.t;

[@deriving (show({with_path: false}), sexp, yojson)]
type any = G.any_t(tag);

module Exp = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = G.exp_term(tag);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = G.exp_t(tag);
  let inject: t => TermBase.Exp.t = Grammar.Inject.convert_exp_t(Fn.id);
  let fresh: term => t = IdTagged.fresh;
  let rep_id: t => Id.t = IdTagged.rep_id;
  let hole = (tms: list(any)): term =>
    switch (tms) {
    | [] => EmptyHole
    | [_, ..._] => MultiHole(tms)
    };
  let is_deferral = (e: t): bool =>
    switch (e.term) {
    | Deferral => true
    | _ => false
    };
};
module Pat = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = G.pat_term(tag);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = G.pat_t(tag);
  let inject: t => TermBase.Pat.t = Grammar.Inject.convert_pat_t(Fn.id);
  let hole = (tms: list(any)): term =>
    switch (tms) {
    | [] => EmptyHole
    | [_, ..._] => MultiHole(tms)
    };
};
module Typ = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = G.typ_term(tag);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = G.typ_t(tag);
  let inject: t => TermBase.Typ.t = Grammar.Inject.convert_typ_t(Fn.id);
  let hole = (tms: list(any)): term =>
    switch (tms) {
    | [] => Unknown(Hole(EmptyHole))
    | [_, ..._] => Unknown(Hole(MultiHole(tms)))
    };
};
module TPat = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = G.tpat_term(tag);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = G.tpat_t(tag);
  let hole = (tms: list(any)): term =>
    switch (tms) {
    | [] => EmptyHole
    | [_, ..._] => MultiHole(tms)
    };
};
module Mod = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = G.mod_term(tag);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = G.mod_t(tag);
  let fresh: term => t = IdTagged.fresh;
  let hole = (tms: list(any)): term =>
    switch (tms) {
    | [] => EmptyHole
    | [_, ..._] => MultiHole(tms)
    };
};
module Sig = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = G.sig_term(tag);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = G.sig_t(tag);
  let fresh: term => t = IdTagged.fresh;
  let hole = (tms: list(any)): term =>
    switch (tms) {
    | [] => EmptyHole
    | [_, ..._] => MultiHole(tms)
    };
};
module MPat = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = G.mpat_term(tag);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = G.mpat_t(tag);
  let hole = (tms: list(any)): term =>
    switch (tms) {
    | [] => EmptyHole
    | [_, ..._] => MultiHole(tms)
    };
};
module Label = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = G.label_term(tag);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = G.label_t(tag);
  let hole = (tms: list(any)): term =>
    switch (tms) {
    | [] => EmptyHole
    | [_, ..._] => MultiHole(tms)
    };
};
module Rul = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = G.rul_term(tag);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = G.rul_t(tag);
  /* A rules term may have no ids of its own (a scrutinee with no rules) */
  let ids = (~any_ids, {term, annotation: {ids, _}}: t) =>
    switch (ids) {
    | [_, ..._] => ids
    | [] =>
      switch (term) {
      | MultiHole([tm, ..._]) => any_ids(tm)
      | Rules(scrut, []) => IdTagged.ids(scrut)
      | _ => []
      }
    };
};

/* A written tuple's entry (see TupleEntry) */
module TupleEntry = {
  type t('e) = G.tuple_entry(tag, 'e);
  let value: t('e) => 'e =
    fun
    | Labeled(_, _, v)
    | Unlabeled(v) => v;
  let map = (f: 'e1 => 'e2, entry: t('e1)): t('e2) =>
    switch (entry) {
    | Labeled(eq, l, v) => Labeled(eq, l, f(v))
    | Unlabeled(v) => Unlabeled(f(v))
    };
  /* The ids of the entries' `=` tiles */
  let eq_ids = (entries: list(t('e))): list(Id.t) =>
    List.concat_map(
      ~f=
        fun
        | G.Labeled(eq: tag, _, _) => eq.ids
        | Unlabeled(_) => [],
      entries,
    );
};

module Any = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = any;
  let is_exp: t => option(Exp.t) =
    fun
    | Exp(e) => Some(e)
    | _ => None;
  let is_pat: t => option(Pat.t) =
    fun
    | Pat(p) => Some(p)
    | _ => None;
  let is_typ: t => option(Typ.t) =
    fun
    | Typ(t) => Some(t)
    | _ => None;
  let is_mod: t => option(Mod.t) =
    fun
    | Mod(m) => Some(m)
    | _ => None;
  let is_sig: t => option(Sig.t) =
    fun
    | Sig(s) => Some(s)
    | _ => None;
  let is_drv_exp: t => option(DrvTermBase.Exp.t) =
    fun
    | Drv(Exp(e)) => Some(e)
    | _ => None;
  let drv_hole = (tms: list(t)): DrvTermBase.type_hole =>
    tms
    |> List.filter_map(
         ~f=
           fun
           | (Drv(exp): t) => Some(exp)
           | _ => None,
       )
    |> (
      fun
      | [] => DrvGrammar.EmptyHole
      | tms => DrvGrammar.MultiHole(tms)
    );

  let rec ids: t => list(Id.t) =
    fun
    | Exp(tm) => IdTagged.ids(tm)
    | Pat(tm) => IdTagged.ids(tm)
    | Typ(tm) => IdTagged.ids(tm)
    | TPat(tm) => IdTagged.ids(tm)
    | Rul(tm) => Rul.ids(~any_ids=ids, tm)
    | Drv(tm) => Drv.Any.ids(tm)
    | Mod(tm) => IdTagged.ids(tm)
    | Sig(tm) => IdTagged.ids(tm)
    | MPat(tm) => IdTagged.ids(tm)
    | Label(tm) => IdTagged.ids(tm)
    | Any () => [];

  /* See Language.Any.rep_id */
  let rep_id = (tm: t): Id.t =>
    switch (ids(tm)) {
    | [id, ..._] => id
    | [] => raise(Invalid_argument("SyntaxTerm.Any.rep_id"))
    };

  let inject: t => TermBase.Any.t = Grammar.Inject.convert_any_t(Fn.id);
};
