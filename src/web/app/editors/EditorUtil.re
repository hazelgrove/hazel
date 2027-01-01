open Language;

/* Only the declarations around the end of a cell scope over the next.
   Give the caller a way to put each one back around a different body. */
let rec fold_cell = (~modules, ~f, ~last, e1: Exp.t) => {
  let mk = (term, e1): Language.Exp.t => {
    term,
    annotation:
      Language.IdTagged.IdTag.mk(
        Language.IdTagged.ids(e1),
        Language.IdTagged.IdTag.empty_secondary,
      ),
  };
  let under = (body, put) =>
    f(e1, e => mk(put(e), e1), fold_cell(~modules, ~f, ~last, body));
  switch (e1.term) {
  | EmptyHole
  | Invalid(_)
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Undefined
  | Deferral(_)
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | TupleExtension(_)
  | Constructor(_)
  | Closure(_)
  | Fun(_)
  | TypFun(_)
  | FixF(_)
  | Forall(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | Var(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Test(_)
  | HintedTest(_)
  | Parens(_)
  | Projector(_)
  | Cons(_)
  | ListConcat(_)
  | LivelitName(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Asc(_)
  | Module(_)
  | Match(_) => last(e1)
  | ModuleExp(p, def, body) =>
    modules ? under(body, e => ModuleExp(p, def, e)) : last(e1)
  | Seq(first, body) => under(body, e => Seq(first, e))
  | Filter(kind, body) => under(body, e => Filter(kind, e))
  | Let(p, def, body) => under(body, e => Let(p, def, e))
  | Theorem(h, stmt, body) => under(body, e => Theorem(h, stmt, e))
  | TyAlias(tp, def, body) => under(body, e => TyAlias(tp, def, e))
  | Import(s, body) => under(body, e => Import(s, e))
  | Use(t, body) => under(body, e => Use(t, e))
  };
};

let append_exp = (~modules=false, e1, e2) =>
  fold_cell(
    ~modules,
    ~f=(_, put, body) => put(body),
    ~last=e => Exp.fresh(Seq(e, e2)),
    e1,
  );
