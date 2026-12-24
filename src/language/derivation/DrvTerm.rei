module TypeHole: {
  [@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
  type cls =
    | AbbrNotVar
    | AbbrNotFound
    | AbbrNotDrvTerm
    | Invalid
    | EmptyHole
    | MultiHole;
  let cls_of: DrvTermBase.type_hole => cls;
};
module Exp: {
  [@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
  type cls =
    | Hole(TypeHole.cls)
    | Var
    | Quote
    | Parens
    | Tuple
    | Val
    | Eval
    | Entail
    | Consistent
    | MatchedArrow
    | MatchedProd
    | MatchedSum
    | Ctx
    | Cons
    | Concat
    | Type
    | HasType
    | Syn
    | Ana
    | And
    | Or
    | Impl
    | Truth
    | Falsity
    | NumLit
    | Neg
    | BinOp(DrvGrammar.op_bin)
    | True
    | False
    | If
    | Let
    | Fix
    | Fun
    | Ap
    | Pair
    | Triv
    | PrjL
    | PrjR
    | InjL
    | InjR
    | Case
    | Roll
    | Unroll
    | ExpHole;
  include (module type of DrvTermBase.Exp);
  let rep_id: t => Util.Id.t;
  let term_of: t => term;
  let unwrap: t => (term, term => t);
  let fresh: term => t;
  let cls_of_term: term => cls;
  let is_hole: term => bool;
};
module Pat: {
  [@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
  type cls =
    | Hole(TypeHole.cls)
    | Quote
    | Var
    | Cast
    | InjL
    | InjR
    | Ap
    | Pair
    | Parens;
  include (module type of DrvTermBase.Pat);
  let rep_id: t => Util.Id.t;
  let term_of: t => term;
  let unwrap: t => (term, term => t);
  let fresh: term => t;
  let cls_of_term: term => cls;
  let is_hole: term => bool;
};
module Typ: {
  [@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
  type cls =
    | Hole(TypeHole.cls)
    | Quote
    | Var
    | Parens
    | Num
    | Bool
    | Arrow
    | Prod
    | Unit
    | Sum
    | Rec
    | TypHole;
  include (module type of DrvTermBase.Typ);
  let rep_id: t => Util.Id.t;
  let term_of: t => term;
  let unwrap: t => (term, term => t);
  let fresh: term => t;
  let cls_of_term: term => cls;
  let is_hole: term => bool;
};
module TPat: {
  [@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
  type cls =
    | Hole(TypeHole.cls)
    | Quote
    | Var;
  include (module type of DrvTermBase.TPat);
  let rep_id: t => Util.Id.t;
  let term_of: t => term;
  let unwrap: t => (term, term => t);
  let fresh: term => t;
  let cls_of_term: term => cls;
  let is_hole: term => bool;
};
module Any: {
  [@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
  type cls =
    | Exp(Exp.cls)
    | Pat(Pat.cls)
    | Typ(Typ.cls)
    | TPat(TPat.cls);
  include (module type of DrvTermBase.Any);
  let rep_id: t => Id.t;
  let ids: t => list(Id.t);
  let cls_of: t => cls;
  let is_hole: t => bool;
  let contains_hole: t => bool;
  /* The variables that the term names in place of a part of it (`Quote`). A
     quotation reads them from the environment when it is evaluated. */
  let quoted_vars: t => list(Var.t);
};
