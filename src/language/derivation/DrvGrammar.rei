[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type op_bin =
  | Plus
  | Minus
  | Times
  | Gt
  | Lt
  | Eq;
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
    type any_t('a) =
      | Exp(exp_t('a))
      | Pat(pat_t('a))
      | Typ(typ_t('a))
      | TPat(tpat_t('a))
    and exp_term('a) =
      | Hole(type_hole('a))
      | Quote(Var.t)
      | Var(Var.t)
      | Parens(exp_t('a))
      | Tuple(list(exp_t('a)))
      | Val(exp_t('a))
      | Eval(exp_t('a), exp_t('a))
      | Entail(exp_t('a), exp_t('a))
      | Consistent(typ_t('a), typ_t('a))
      | MatchedArrow(typ_t('a), typ_t('a))
      | MatchedProd(typ_t('a), typ_t('a))
      | MatchedSum(typ_t('a), typ_t('a))
      | Ctx(list(exp_t('a)))
      | Cons(exp_t('a), exp_t('a))
      | Concat(exp_t('a), exp_t('a))
      | Type(typ_t('a))
      | HasType(exp_t('a), typ_t('a))
      | Syn(exp_t('a), typ_t('a))
      | Ana(exp_t('a), typ_t('a))
      | And(exp_t('a), exp_t('a))
      | Or(exp_t('a), exp_t('a))
      | Impl(exp_t('a), exp_t('a))
      | Truth
      | Falsity
      | NumLit(Bigint.t)
      | Neg(exp_t('a))
      | BinOp(op_bin, exp_t('a), exp_t('a))
      | True
      | False
      | If(exp_t('a), exp_t('a), exp_t('a))
      | Let(pat_t('a), exp_t('a), exp_t('a))
      | Fix(pat_t('a), exp_t('a))
      | Fun(pat_t('a), exp_t('a))
      | Ap(exp_t('a), exp_t('a))
      | Pair(exp_t('a), exp_t('a))
      | Triv
      | PrjL(exp_t('a))
      | PrjR(exp_t('a))
      | InjL(exp_t('a))
      | InjR(exp_t('a))
      | Case(exp_t('a), pat_t('a), exp_t('a), pat_t('a), exp_t('a))
      | Roll(exp_t('a))
      | Unroll(exp_t('a))
      | ExpHole
    and exp_t('a) = W.t(exp_term('a), 'a)
    and pat_term('a) =
      | Hole(type_hole('a))
      | Quote(Var.t)
      | Var(Var.t)
      | Parens(pat_t('a))
      | Cast(pat_t('a), typ_t('a))
      | InjL(pat_t('a))
      | InjR(pat_t('a))
      | Pair(pat_t('a), pat_t('a))
    and pat_t('a) = W.t(pat_term('a), 'a)
    and typ_term('a) =
      | Hole(type_hole('a))
      | Quote(Var.t)
      | Var(Var.t)
      | Parens(typ_t('a))
      | Num
      | Bool
      | Arrow(typ_t('a), typ_t('a))
      | Prod(typ_t('a), typ_t('a))
      | Unit
      | Sum(typ_t('a), typ_t('a))
      | Rec(tpat_t('a), typ_t('a))
      | TypHole
    and typ_t('a) = W.t(typ_term('a), 'a)
    and tpat_term('a) =
      | Hole(type_hole('a))
      | Quote(Var.t)
      | Var(Var.t)
    and tpat_t('a) = W.t(tpat_term('a), 'a)
    [@deriving (show({ with_path: false }), sexp, yojson, eq)]
    and type_hole('a) =
      | AbbrNotVar
      | AbbrNotFound
      | AbbrNotDrvTerm
      | Invalid(string)
      | EmptyHole
      | MultiHole(list(any_t('a)));
  };
module M_Annotated: {
  type any_t('a) =
    M(Annotated).any_t('a) =
      | Exp(exp_t('a))
      | Pat(pat_t('a))
      | Typ(typ_t('a))
      | TPat(tpat_t('a))
  and exp_term('a) =
    M(Annotated).exp_term('a) =
      | Hole(type_hole('a))
      | Quote(Var.t)
      | Var(Var.t)
      | Parens(exp_t('a))
      | Tuple(list(exp_t('a)))
      | Val(exp_t('a))
      | Eval(exp_t('a), exp_t('a))
      | Entail(exp_t('a), exp_t('a))
      | Consistent(typ_t('a), typ_t('a))
      | MatchedArrow(typ_t('a), typ_t('a))
      | MatchedProd(typ_t('a), typ_t('a))
      | MatchedSum(typ_t('a), typ_t('a))
      | Ctx(list(exp_t('a)))
      | Cons(exp_t('a), exp_t('a))
      | Concat(exp_t('a), exp_t('a))
      | Type(typ_t('a))
      | HasType(exp_t('a), typ_t('a))
      | Syn(exp_t('a), typ_t('a))
      | Ana(exp_t('a), typ_t('a))
      | And(exp_t('a), exp_t('a))
      | Or(exp_t('a), exp_t('a))
      | Impl(exp_t('a), exp_t('a))
      | Truth
      | Falsity
      | NumLit(Bigint.t)
      | Neg(exp_t('a))
      | BinOp(op_bin, exp_t('a), exp_t('a))
      | True
      | False
      | If(exp_t('a), exp_t('a), exp_t('a))
      | Let(pat_t('a), exp_t('a), exp_t('a))
      | Fix(pat_t('a), exp_t('a))
      | Fun(pat_t('a), exp_t('a))
      | Ap(exp_t('a), exp_t('a))
      | Pair(exp_t('a), exp_t('a))
      | Triv
      | PrjL(exp_t('a))
      | PrjR(exp_t('a))
      | InjL(exp_t('a))
      | InjR(exp_t('a))
      | Case(exp_t('a), pat_t('a), exp_t('a), pat_t('a), exp_t('a))
      | Roll(exp_t('a))
      | Unroll(exp_t('a))
      | ExpHole
  and exp_t('a) = Annotated.t(exp_term('a), 'a)
  and pat_term('a) =
    M(Annotated).pat_term('a) =
      | Hole(type_hole('a))
      | Quote(Var.t)
      | Var(Var.t)
      | Parens(pat_t('a))
      | Cast(pat_t('a), typ_t('a))
      | InjL(pat_t('a))
      | InjR(pat_t('a))
      | Pair(pat_t('a), pat_t('a))
  and pat_t('a) = Annotated.t(pat_term('a), 'a)
  and typ_term('a) =
    M(Annotated).typ_term('a) =
      | Hole(type_hole('a))
      | Quote(Var.t)
      | Var(Var.t)
      | Parens(typ_t('a))
      | Num
      | Bool
      | Arrow(typ_t('a), typ_t('a))
      | Prod(typ_t('a), typ_t('a))
      | Unit
      | Sum(typ_t('a), typ_t('a))
      | Rec(tpat_t('a), typ_t('a))
      | TypHole
  and typ_t('a) = Annotated.t(typ_term('a), 'a)
  and tpat_term('a) =
    M(Annotated).tpat_term('a) =
      | Hole(type_hole('a)) | Quote(Var.t) | Var(Var.t)
  and tpat_t('a) = Annotated.t(tpat_term('a), 'a)
  and type_hole('a) =
    M(Annotated).type_hole('a) =
      | AbbrNotVar
      | AbbrNotFound
      | AbbrNotDrvTerm
      | Invalid(string)
      | EmptyHole
      | MultiHole(list(any_t('a)));
  let pp_any_t:
    (
      (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
      Ppx_deriving_runtime.Format.formatter,
      any_t('a)
    ) =>
    unit;
  let show_any_t:
    ((Ppx_deriving_runtime.Format.formatter, 'a) => unit, any_t('a)) => string;
  let pp_exp_term:
    (
      (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
      Ppx_deriving_runtime.Format.formatter,
      exp_term('a)
    ) =>
    unit;
  let show_exp_term:
    ((Ppx_deriving_runtime.Format.formatter, 'a) => unit, exp_term('a)) =>
    string;
  let pp_exp_t:
    (
      (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
      Ppx_deriving_runtime.Format.formatter,
      exp_t('a)
    ) =>
    unit;
  let show_exp_t:
    ((Ppx_deriving_runtime.Format.formatter, 'a) => unit, exp_t('a)) => string;
  let pp_pat_term:
    (
      (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
      Ppx_deriving_runtime.Format.formatter,
      pat_term('a)
    ) =>
    unit;
  let show_pat_term:
    ((Ppx_deriving_runtime.Format.formatter, 'a) => unit, pat_term('a)) =>
    string;
  let pp_pat_t:
    (
      (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
      Ppx_deriving_runtime.Format.formatter,
      pat_t('a)
    ) =>
    unit;
  let show_pat_t:
    ((Ppx_deriving_runtime.Format.formatter, 'a) => unit, pat_t('a)) => string;
  let pp_typ_term:
    (
      (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
      Ppx_deriving_runtime.Format.formatter,
      typ_term('a)
    ) =>
    unit;
  let show_typ_term:
    ((Ppx_deriving_runtime.Format.formatter, 'a) => unit, typ_term('a)) =>
    string;
  let pp_typ_t:
    (
      (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
      Ppx_deriving_runtime.Format.formatter,
      typ_t('a)
    ) =>
    unit;
  let show_typ_t:
    ((Ppx_deriving_runtime.Format.formatter, 'a) => unit, typ_t('a)) => string;
  let pp_tpat_term:
    (
      (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
      Ppx_deriving_runtime.Format.formatter,
      tpat_term('a)
    ) =>
    unit;
  let show_tpat_term:
    ((Ppx_deriving_runtime.Format.formatter, 'a) => unit, tpat_term('a)) =>
    string;
  let pp_tpat_t:
    (
      (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
      Ppx_deriving_runtime.Format.formatter,
      tpat_t('a)
    ) =>
    unit;
  let show_tpat_t:
    ((Ppx_deriving_runtime.Format.formatter, 'a) => unit, tpat_t('a)) =>
    string;
  let pp_type_hole:
    (
      (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
      Ppx_deriving_runtime.Format.formatter,
      type_hole('a)
    ) =>
    unit;
  let show_type_hole:
    ((Ppx_deriving_runtime.Format.formatter, 'a) => unit, type_hole('a)) =>
    string;
  let any_t_of_sexp: (Sexplib0.Sexp.t => 'a, Sexplib0.Sexp.t) => any_t('a);
  let exp_term_of_sexp:
    (Sexplib0.Sexp.t => 'a, Sexplib0.Sexp.t) => exp_term('a);
  let exp_t_of_sexp: (Sexplib0.Sexp.t => 'a, Sexplib0.Sexp.t) => exp_t('a);
  let pat_term_of_sexp:
    (Sexplib0.Sexp.t => 'a, Sexplib0.Sexp.t) => pat_term('a);
  let pat_t_of_sexp: (Sexplib0.Sexp.t => 'a, Sexplib0.Sexp.t) => pat_t('a);
  let typ_term_of_sexp:
    (Sexplib0.Sexp.t => 'a, Sexplib0.Sexp.t) => typ_term('a);
  let typ_t_of_sexp: (Sexplib0.Sexp.t => 'a, Sexplib0.Sexp.t) => typ_t('a);
  let tpat_term_of_sexp:
    (Sexplib0.Sexp.t => 'a, Sexplib0.Sexp.t) => tpat_term('a);
  let tpat_t_of_sexp: (Sexplib0.Sexp.t => 'a, Sexplib0.Sexp.t) => tpat_t('a);
  let type_hole_of_sexp:
    (Sexplib0.Sexp.t => 'a, Sexplib0.Sexp.t) => type_hole('a);
  let sexp_of_any_t: ('a => Sexplib0.Sexp.t, any_t('a)) => Sexplib0.Sexp.t;
  let sexp_of_exp_term:
    ('a => Sexplib0.Sexp.t, exp_term('a)) => Sexplib0.Sexp.t;
  let sexp_of_exp_t: ('a => Sexplib0.Sexp.t, exp_t('a)) => Sexplib0.Sexp.t;
  let sexp_of_pat_term:
    ('a => Sexplib0.Sexp.t, pat_term('a)) => Sexplib0.Sexp.t;
  let sexp_of_pat_t: ('a => Sexplib0.Sexp.t, pat_t('a)) => Sexplib0.Sexp.t;
  let sexp_of_typ_term:
    ('a => Sexplib0.Sexp.t, typ_term('a)) => Sexplib0.Sexp.t;
  let sexp_of_typ_t: ('a => Sexplib0.Sexp.t, typ_t('a)) => Sexplib0.Sexp.t;
  let sexp_of_tpat_term:
    ('a => Sexplib0.Sexp.t, tpat_term('a)) => Sexplib0.Sexp.t;
  let sexp_of_tpat_t: ('a => Sexplib0.Sexp.t, tpat_t('a)) => Sexplib0.Sexp.t;
  let sexp_of_type_hole:
    ('a => Sexplib0.Sexp.t, type_hole('a)) => Sexplib0.Sexp.t;
  let any_t_of_yojson:
    (
      Ppx_yojson_conv_lib.Yojson.Safe.t => 'a,
      Ppx_yojson_conv_lib.Yojson.Safe.t
    ) =>
    any_t('a);
  let exp_term_of_yojson:
    (
      Ppx_yojson_conv_lib.Yojson.Safe.t => 'a,
      Ppx_yojson_conv_lib.Yojson.Safe.t
    ) =>
    exp_term('a);
  let exp_t_of_yojson:
    (
      Ppx_yojson_conv_lib.Yojson.Safe.t => 'a,
      Ppx_yojson_conv_lib.Yojson.Safe.t
    ) =>
    exp_t('a);
  let pat_term_of_yojson:
    (
      Ppx_yojson_conv_lib.Yojson.Safe.t => 'a,
      Ppx_yojson_conv_lib.Yojson.Safe.t
    ) =>
    pat_term('a);
  let pat_t_of_yojson:
    (
      Ppx_yojson_conv_lib.Yojson.Safe.t => 'a,
      Ppx_yojson_conv_lib.Yojson.Safe.t
    ) =>
    pat_t('a);
  let typ_term_of_yojson:
    (
      Ppx_yojson_conv_lib.Yojson.Safe.t => 'a,
      Ppx_yojson_conv_lib.Yojson.Safe.t
    ) =>
    typ_term('a);
  let typ_t_of_yojson:
    (
      Ppx_yojson_conv_lib.Yojson.Safe.t => 'a,
      Ppx_yojson_conv_lib.Yojson.Safe.t
    ) =>
    typ_t('a);
  let tpat_term_of_yojson:
    (
      Ppx_yojson_conv_lib.Yojson.Safe.t => 'a,
      Ppx_yojson_conv_lib.Yojson.Safe.t
    ) =>
    tpat_term('a);
  let tpat_t_of_yojson:
    (
      Ppx_yojson_conv_lib.Yojson.Safe.t => 'a,
      Ppx_yojson_conv_lib.Yojson.Safe.t
    ) =>
    tpat_t('a);
  let type_hole_of_yojson:
    (
      Ppx_yojson_conv_lib.Yojson.Safe.t => 'a,
      Ppx_yojson_conv_lib.Yojson.Safe.t
    ) =>
    type_hole('a);
  let yojson_of_any_t:
    ('a => Ppx_yojson_conv_lib.Yojson.Safe.t, any_t('a)) =>
    Ppx_yojson_conv_lib.Yojson.Safe.t;
  let yojson_of_exp_term:
    ('a => Ppx_yojson_conv_lib.Yojson.Safe.t, exp_term('a)) =>
    Ppx_yojson_conv_lib.Yojson.Safe.t;
  let yojson_of_exp_t:
    ('a => Ppx_yojson_conv_lib.Yojson.Safe.t, exp_t('a)) =>
    Ppx_yojson_conv_lib.Yojson.Safe.t;
  let yojson_of_pat_term:
    ('a => Ppx_yojson_conv_lib.Yojson.Safe.t, pat_term('a)) =>
    Ppx_yojson_conv_lib.Yojson.Safe.t;
  let yojson_of_pat_t:
    ('a => Ppx_yojson_conv_lib.Yojson.Safe.t, pat_t('a)) =>
    Ppx_yojson_conv_lib.Yojson.Safe.t;
  let yojson_of_typ_term:
    ('a => Ppx_yojson_conv_lib.Yojson.Safe.t, typ_term('a)) =>
    Ppx_yojson_conv_lib.Yojson.Safe.t;
  let yojson_of_typ_t:
    ('a => Ppx_yojson_conv_lib.Yojson.Safe.t, typ_t('a)) =>
    Ppx_yojson_conv_lib.Yojson.Safe.t;
  let yojson_of_tpat_term:
    ('a => Ppx_yojson_conv_lib.Yojson.Safe.t, tpat_term('a)) =>
    Ppx_yojson_conv_lib.Yojson.Safe.t;
  let yojson_of_tpat_t:
    ('a => Ppx_yojson_conv_lib.Yojson.Safe.t, tpat_t('a)) =>
    Ppx_yojson_conv_lib.Yojson.Safe.t;
  let yojson_of_type_hole:
    ('a => Ppx_yojson_conv_lib.Yojson.Safe.t, type_hole('a)) =>
    Ppx_yojson_conv_lib.Yojson.Safe.t;
  let equal_any_t: (('a, 'a) => bool, any_t('a), any_t('a)) => bool;
  let equal_exp_term: (('a, 'a) => bool, exp_term('a), exp_term('a)) => bool;
  let equal_exp_t: (('a, 'a) => bool, exp_t('a), exp_t('a)) => bool;
  let equal_pat_term: (('a, 'a) => bool, pat_term('a), pat_term('a)) => bool;
  let equal_pat_t: (('a, 'a) => bool, pat_t('a), pat_t('a)) => bool;
  let equal_typ_term: (('a, 'a) => bool, typ_term('a), typ_term('a)) => bool;
  let equal_typ_t: (('a, 'a) => bool, typ_t('a), typ_t('a)) => bool;
  let equal_tpat_term:
    (('a, 'a) => bool, tpat_term('a), tpat_term('a)) => bool;
  let equal_tpat_t: (('a, 'a) => bool, tpat_t('a), tpat_t('a)) => bool;
  let equal_type_hole:
    (('a, 'a) => bool, type_hole('a), type_hole('a)) => bool;
};
include (module type of {
  include M_Annotated;
});
let map_exp_annotation: ('a => 'b, exp_t('a)) => exp_t('b);
let map_pat_annotation: ('a => 'b, pat_t('a)) => pat_t('b);
let map_typ_annotation: ('a => 'b, typ_t('a)) => typ_t('b);
let map_tpat_annotation: ('a => 'b, tpat_t('a)) => tpat_t('b);
let map_type_hole_annotation: ('a => 'b, type_hole('a)) => type_hole('b);
let map_any_annotation: ('a => 'b, any_t('a)) => any_t('b);
