open Web.DrvDoc;
open SymbolMap;
open Language;
open DrvGrammar;
open DrvTermBase;

/* One input to every documentation arm, including the two kinds of
   context, and one per binary operation. Use the page's metavariables. */
let judgments: list(exp_term) = [
  Val(e),
  Eval(e, v),
  Entail(gamma, a),
  Consistent(t1, t2),
  MatchedArrow(t1, t2),
  MatchedProd(t1, t2),
  MatchedSum(t1, t2),
  Ctx([]),
  Ctx([a]),
  Cons(a, gamma),
  Concat(gamma, b),
  Type(t),
  HasType(e, t),
  Syn(e, t),
  Ana(e, t),
  And(a, b),
  Or(a, b),
  Impl(a, b),
  Truth,
  Falsity,
];

let expressions: list(exp_term) =
  (
    [
      Hole(EmptyHole),
      Var("x"),
      Quote("x"),
      Parens(e),
      NumLit(Util.Bigint.of_int(1)),
      Neg(e),
      True,
      False,
      If(e, e1, e2),
      Let(x, e1, e2),
      Fix(x, e),
      Fun(x, e),
      Ap(e1, e2),
      Tuple([e1, e2]),
      Pair(e1, e2),
      Triv,
      PrjL(e),
      PrjR(e),
      InjL(e),
      InjR(e),
      Case(e, x, e1, y, e2),
      Roll(e),
      Unroll(e),
      ExpHole,
    ]:
      list(exp_term)
  )
  @ List.map(DrvGrammar.all_of_op_bin, ~f=op => DrvGrammar.BinOp(op, e1, e2));

let visit = check => {
  let docs = (fresh, form, inputs) =>
    List.iter(inputs, ~f=term => check(fst(form(fresh(term)))));
  docs(Drv.Exp.fresh, exp_form, judgments @ expressions);
  docs(
    Drv.Typ.fresh,
    typ_form,
    [
      Hole(EmptyHole),
      Var("a"),
      Quote("a"),
      Num,
      Bool,
      Arrow(t1, t2),
      Prod(t1, t2),
      Unit,
      Sum(t1, t2),
      Rec(tpat, t),
      TypHole,
      Parens(t),
    ],
  );
  docs(
    Drv.Pat.fresh,
    pat_form,
    [
      Hole(EmptyHole),
      Quote("x"),
      Var("x"),
      Cast(x, t),
      InjL(x),
      InjR(x),
      Pair(x, y),
      Parens(x),
    ],
  );
  docs(
    Drv.TPat.fresh,
    tpat_form,
    [Hole(EmptyHole), Quote("a"), Var("a")],
  );
};
