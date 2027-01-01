[@deriving (show({ with_path: false }), sexp, yojson)]
type ctx_t = list(DrvTermBase.exp_t);
module M:
  (
    W: {
      type t('a, 'b);
      let pp:
        (
          (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
          (Ppx_deriving_runtime.Format.formatter, 'b) => unit,
          Ppx_deriving_runtime.Format.formatter,
          t('a, 'b)
        ) =>
        unit;
      let show:
        (
          (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
          (Ppx_deriving_runtime.Format.formatter, 'b) => unit,
          t('a, 'b)
        ) =>
        string;
      let t_of_sexp:
        (Sexplib0.Sexp.t => 'a, Sexplib0.Sexp.t => 'b, Sexplib0.Sexp.t) =>
        t('a, 'b);
      let sexp_of_t:
        ('a => Sexplib0.Sexp.t, 'b => Sexplib0.Sexp.t, t('a, 'b)) =>
        Sexplib0.Sexp.t;
      let t_of_yojson:
        (Yojson.Safe.t => 'a, Yojson.Safe.t => 'b, Yojson.Safe.t) => t('a, 'b);
      let yojson_of_t:
        ('a => Yojson.Safe.t, 'b => Yojson.Safe.t, t('a, 'b)) => Yojson.Safe.t;
      let equal:
        (('a, 'a) => bool, ('b, 'b) => bool, t('a, 'b), t('a, 'b)) => bool;
    },
  ) =>
   {
    type term('a, 'b) =
      | LookUpExp(Var.t): term(DrvTermBase.exp_t, 'b)
      | LookUpPat(Var.t): term(DrvTermBase.pat_t, 'b)
      | LookUpTyp(Var.t): term(DrvTermBase.typ_t, 'b)
      | LookUpTPat(Var.t): term(DrvTermBase.tpat_t, 'b)
      | UnboxCtx(t(DrvTermBase.exp_t, 'b)): term(ctx_t, 'b)
      | UnboxNumLit(t(DrvTermBase.exp_t, 'b)): term(Util.Bigint.t, 'b)
      | UnboxExpVar(t(DrvTermBase.exp_t, 'b)): term(Var.t, 'b)
      | UnboxPatVar(t(DrvTermBase.pat_t, 'b)): term(Var.t, 'b)
      | UnboxTypVar(t(DrvTermBase.typ_t, 'b)): term(Var.t, 'b)
      | UnboxTPatVar(t(DrvTermBase.tpat_t, 'b)): term(Var.t, 'b)
      | ExpVar(t(Var.t, 'b)): term(DrvTermBase.exp_t, 'b)
      | HasType(t(DrvTermBase.exp_t, 'b), t(DrvTermBase.typ_t, 'b))
        : term(DrvTermBase.exp_t, 'b)
      | Binds(
          [
            | `Plain
            | `Check
          ],
          t(DrvTermBase.pat_t, 'b),
          t(DrvTermBase.typ_t, 'b),
        )
        : term(DrvTermBase.exp_t, 'b)
      | Type(t(DrvTermBase.typ_t, 'b)): term(DrvTermBase.exp_t, 'b)
      | Fix(t(DrvTermBase.pat_t, 'b), t(DrvTermBase.exp_t, 'b))
        : term(DrvTermBase.exp_t, 'b)
      | Subst(
          t(DrvTermBase.exp_t, 'b),
          t(Var.t, 'b),
          t(DrvTermBase.exp_t, 'b),
        )
        : term(DrvTermBase.exp_t, 'b)
      | SubstPair(
          (t(DrvTermBase.exp_t, 'b), t(DrvTermBase.exp_t, 'b)),
          (t(Var.t, 'b), t(Var.t, 'b)),
          t(DrvTermBase.exp_t, 'b),
        )
        : term(DrvTermBase.exp_t, 'b)
      | Ctx(t(ctx_t, 'b)): term(DrvTermBase.exp_t, 'b)
      | Cons(t(DrvTermBase.exp_t, 'b), t(ctx_t, 'b)): term(ctx_t, 'b)
      | Neg(t(Util.Bigint.t, 'b)): term(Util.Bigint.t, 'b)
      | Plus(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b))
        : term(Util.Bigint.t, 'b)
      | Minus(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b))
        : term(Util.Bigint.t, 'b)
      | Times(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b))
        : term(Util.Bigint.t, 'b)
      | TypVar(t(Var.t, 'b)): term(DrvTermBase.typ_t, 'b)
      | Rec(t(DrvTermBase.tpat_t, 'b), t(DrvTermBase.typ_t, 'b))
        : term(DrvTermBase.typ_t, 'b)
      | Glb(t(DrvTermBase.typ_t, 'b), t(DrvTermBase.typ_t, 'b))
        : term(DrvTermBase.typ_t, 'b)
      | SubstTy(
          t(DrvTermBase.typ_t, 'b),
          t(Var.t, 'b),
          t(DrvTermBase.typ_t, 'b),
        )
        : term(DrvTermBase.typ_t, 'b)
      | Ignore(t('a, 'b)): term(bool, 'b)
      | Gt(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | Lt(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | Eq(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | NotGt(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | NotLt(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | NotEq(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | EqExp(t(DrvTermBase.exp_t, 'b), t(DrvTermBase.exp_t, 'b))
        : term(bool, 'b)
      | EqCtx(t(ctx_t, 'b), t(ctx_t, 'b)): term(bool, 'b)
      | EqTyp(t(DrvTermBase.typ_t, 'b), t(DrvTermBase.typ_t, 'b))
        : term(bool, 'b)
      | Mem(t(DrvTermBase.exp_t, 'b), t(ctx_t, 'b)): term(bool, 'b)
      | Subset(t(ctx_t, 'b), t(ctx_t, 'b)): term(bool, 'b)
    and t('a, 'b) = W.t(term('a, 'b), 'b);
    let t_of_sexp: ('a, 'b, 'c) => 'd;
    let sexp_of_t: ('a, 'b, 'c) => 'd;
    let t_of_yojson: ('a, 'b, 'c) => 'd;
    let yojson_of_t: ('a, 'b, 'c) => 'd;
    let pp: ('a, 'b, 'c, 'd) => 'e;
    let term_of_sexp: ('a, 'b, 'c) => 'd;
    let sexp_of_term: ('a, 'b, 'c) => 'd;
    let term_of_yojson: ('a, 'b, 'c) => 'd;
    let yojson_of_term: ('a, 'b, 'c) => 'd;
    let pp_term: ('a, 'b, 'c, 'd) => 'e;
  };
module M_Annotated: {
  type term('a, 'b) =
    M(Annotated).term('a, 'b) =
      | LookUpExp(Var.t): term(DrvTermBase.exp_t, 'b)
      | LookUpPat(Var.t): term(DrvTermBase.pat_t, 'b)
      | LookUpTyp(Var.t): term(DrvTermBase.typ_t, 'b)
      | LookUpTPat(Var.t): term(DrvTermBase.tpat_t, 'b)
      | UnboxCtx(t(DrvTermBase.exp_t, 'b)): term(ctx_t, 'b)
      | UnboxNumLit(t(DrvTermBase.exp_t, 'b)): term(Util.Bigint.t, 'b)
      | UnboxExpVar(t(DrvTermBase.exp_t, 'b)): term(Var.t, 'b)
      | UnboxPatVar(t(DrvTermBase.pat_t, 'b)): term(Var.t, 'b)
      | UnboxTypVar(t(DrvTermBase.typ_t, 'b)): term(Var.t, 'b)
      | UnboxTPatVar(t(DrvTermBase.tpat_t, 'b)): term(Var.t, 'b)
      | ExpVar(t(Var.t, 'b)): term(DrvTermBase.exp_t, 'b)
      | HasType(t(DrvTermBase.exp_t, 'b), t(DrvTermBase.typ_t, 'b))
        : term(DrvTermBase.exp_t, 'b)
      | Binds(
          [
            | `Plain
            | `Check
          ],
          t(DrvTermBase.pat_t, 'b),
          t(DrvTermBase.typ_t, 'b),
        )
        : term(DrvTermBase.exp_t, 'b)
      | Type(t(DrvTermBase.typ_t, 'b)): term(DrvTermBase.exp_t, 'b)
      | Fix(t(DrvTermBase.pat_t, 'b), t(DrvTermBase.exp_t, 'b))
        : term(DrvTermBase.exp_t, 'b)
      | Subst(
          t(DrvTermBase.exp_t, 'b),
          t(Var.t, 'b),
          t(DrvTermBase.exp_t, 'b),
        )
        : term(DrvTermBase.exp_t, 'b)
      | SubstPair(
          (t(DrvTermBase.exp_t, 'b), t(DrvTermBase.exp_t, 'b)),
          (t(Var.t, 'b), t(Var.t, 'b)),
          t(DrvTermBase.exp_t, 'b),
        )
        : term(DrvTermBase.exp_t, 'b)
      | Ctx(t(ctx_t, 'b)): term(DrvTermBase.exp_t, 'b)
      | Cons(t(DrvTermBase.exp_t, 'b), t(ctx_t, 'b)): term(ctx_t, 'b)
      | Neg(t(Util.Bigint.t, 'b)): term(Util.Bigint.t, 'b)
      | Plus(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b))
        : term(Util.Bigint.t, 'b)
      | Minus(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b))
        : term(Util.Bigint.t, 'b)
      | Times(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b))
        : term(Util.Bigint.t, 'b)
      | TypVar(t(Var.t, 'b)): term(DrvTermBase.typ_t, 'b)
      | Rec(t(DrvTermBase.tpat_t, 'b), t(DrvTermBase.typ_t, 'b))
        : term(DrvTermBase.typ_t, 'b)
      | Glb(t(DrvTermBase.typ_t, 'b), t(DrvTermBase.typ_t, 'b))
        : term(DrvTermBase.typ_t, 'b)
      | SubstTy(
          t(DrvTermBase.typ_t, 'b),
          t(Var.t, 'b),
          t(DrvTermBase.typ_t, 'b),
        )
        : term(DrvTermBase.typ_t, 'b)
      | Ignore(t('a, 'b)): term(bool, 'b)
      | Gt(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | Lt(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | Eq(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | NotGt(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | NotLt(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | NotEq(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | EqExp(t(DrvTermBase.exp_t, 'b), t(DrvTermBase.exp_t, 'b))
        : term(bool, 'b)
      | EqCtx(t(ctx_t, 'b), t(ctx_t, 'b)): term(bool, 'b)
      | EqTyp(t(DrvTermBase.typ_t, 'b), t(DrvTermBase.typ_t, 'b))
        : term(bool, 'b)
      | Mem(t(DrvTermBase.exp_t, 'b), t(ctx_t, 'b)): term(bool, 'b)
      | Subset(t(ctx_t, 'b), t(ctx_t, 'b)): term(bool, 'b)
  and t('a, 'b) = Annotated.t(term('a, 'b), 'b);
  let t_of_sexp: ('a, 'b, 'c) => 'd;
  let sexp_of_t: ('a, 'b, 'c) => 'd;
  let t_of_yojson: ('a, 'b, 'c) => 'd;
  let yojson_of_t: ('a, 'b, 'c) => 'd;
  let pp: ('a, 'b, 'c, 'd) => 'e;
  let term_of_sexp: ('a, 'b, 'c) => 'd;
  let sexp_of_term: ('a, 'b, 'c) => 'd;
  let term_of_yojson: ('a, 'b, 'c) => 'd;
  let yojson_of_term: ('a, 'b, 'c) => 'd;
  let pp_term: ('a, 'b, 'c, 'd) => 'e;
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a) = M_Annotated.t('a, IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type term('a) = M_Annotated.term('a, IdTagged.IdTag.t);
let get_symbols: t('a) => list(string);
module M_Id: {
  module M_Id: {
    type term('a, 'b) =
      | LookUpExp(Var.t): term(DrvTermBase.exp_t, 'b)
      | LookUpPat(Var.t): term(DrvTermBase.pat_t, 'b)
      | LookUpTyp(Var.t): term(DrvTermBase.typ_t, 'b)
      | LookUpTPat(Var.t): term(DrvTermBase.tpat_t, 'b)
      | UnboxCtx(t(DrvTermBase.exp_t, 'b)): term(ctx_t, 'b)
      | UnboxNumLit(t(DrvTermBase.exp_t, 'b)): term(Util.Bigint.t, 'b)
      | UnboxExpVar(t(DrvTermBase.exp_t, 'b)): term(Var.t, 'b)
      | UnboxPatVar(t(DrvTermBase.pat_t, 'b)): term(Var.t, 'b)
      | UnboxTypVar(t(DrvTermBase.typ_t, 'b)): term(Var.t, 'b)
      | UnboxTPatVar(t(DrvTermBase.tpat_t, 'b)): term(Var.t, 'b)
      | ExpVar(t(Var.t, 'b)): term(DrvTermBase.exp_t, 'b)
      | HasType(t(DrvTermBase.exp_t, 'b), t(DrvTermBase.typ_t, 'b))
        : term(DrvTermBase.exp_t, 'b)
      | Binds(
          [
            | `Plain
            | `Check
          ],
          t(DrvTermBase.pat_t, 'b),
          t(DrvTermBase.typ_t, 'b),
        )
        : term(DrvTermBase.exp_t, 'b)
      | Type(t(DrvTermBase.typ_t, 'b)): term(DrvTermBase.exp_t, 'b)
      | Fix(t(DrvTermBase.pat_t, 'b), t(DrvTermBase.exp_t, 'b))
        : term(DrvTermBase.exp_t, 'b)
      | Subst(
          t(DrvTermBase.exp_t, 'b),
          t(Var.t, 'b),
          t(DrvTermBase.exp_t, 'b),
        )
        : term(DrvTermBase.exp_t, 'b)
      | SubstPair(
          (t(DrvTermBase.exp_t, 'b), t(DrvTermBase.exp_t, 'b)),
          (t(Var.t, 'b), t(Var.t, 'b)),
          t(DrvTermBase.exp_t, 'b),
        )
        : term(DrvTermBase.exp_t, 'b)
      | Ctx(t(ctx_t, 'b)): term(DrvTermBase.exp_t, 'b)
      | Cons(t(DrvTermBase.exp_t, 'b), t(ctx_t, 'b)): term(ctx_t, 'b)
      | Neg(t(Util.Bigint.t, 'b)): term(Util.Bigint.t, 'b)
      | Plus(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b))
        : term(Util.Bigint.t, 'b)
      | Minus(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b))
        : term(Util.Bigint.t, 'b)
      | Times(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b))
        : term(Util.Bigint.t, 'b)
      | TypVar(t(Var.t, 'b)): term(DrvTermBase.typ_t, 'b)
      | Rec(t(DrvTermBase.tpat_t, 'b), t(DrvTermBase.typ_t, 'b))
        : term(DrvTermBase.typ_t, 'b)
      | Glb(t(DrvTermBase.typ_t, 'b), t(DrvTermBase.typ_t, 'b))
        : term(DrvTermBase.typ_t, 'b)
      | SubstTy(
          t(DrvTermBase.typ_t, 'b),
          t(Var.t, 'b),
          t(DrvTermBase.typ_t, 'b),
        )
        : term(DrvTermBase.typ_t, 'b)
      | Ignore(t('a, 'b)): term(bool, 'b)
      | Gt(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | Lt(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | Eq(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | NotGt(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | NotLt(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | NotEq(t(Util.Bigint.t, 'b), t(Util.Bigint.t, 'b)): term(bool, 'b)
      | EqExp(t(DrvTermBase.exp_t, 'b), t(DrvTermBase.exp_t, 'b))
        : term(bool, 'b)
      | EqCtx(t(ctx_t, 'b), t(ctx_t, 'b)): term(bool, 'b)
      | EqTyp(t(DrvTermBase.typ_t, 'b), t(DrvTermBase.typ_t, 'b))
        : term(bool, 'b)
      | Mem(t(DrvTermBase.exp_t, 'b), t(ctx_t, 'b)): term(bool, 'b)
      | Subset(t(ctx_t, 'b), t(ctx_t, 'b)): term(bool, 'b)
    and t('a, 'b) = term('a, 'b);
    let t_of_sexp: ('a, 'b, 'c) => 'd;
    let sexp_of_t: ('a, 'b, 'c) => 'd;
    let t_of_yojson: ('a, 'b, 'c) => 'd;
    let yojson_of_t: ('a, 'b, 'c) => 'd;
    let pp: ('a, 'b, 'c, 'd) => 'e;
    let term_of_sexp: ('a, 'b, 'c) => 'd;
    let sexp_of_term: ('a, 'b, 'c) => 'd;
    let term_of_yojson: ('a, 'b, 'c) => 'd;
    let yojson_of_term: ('a, 'b, 'c) => 'd;
    let pp_term: ('a, 'b, 'c, 'd) => 'e;
  };
  include (module type of {
    include M_Id;
  });
  let tag_term: term('a, unit) => M_Annotated.term('a, IdTagged.IdTag.t);
  let tag: t('a, unit) => M_Annotated.t('a, IdTagged.IdTag.t);
};
