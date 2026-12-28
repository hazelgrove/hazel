/* The context a definition actually needs. Record the questions, not
   just the answers: a previously missing name may have become bound.
   In particular a constructor and a module compete at an expression,
   while a pattern can ask for all the constructors with that name. */
type name =
  | Value(string)
  | Type(TyVar.t);

type syntax =
  | Binding(Pat.t, Exp.t)
  | Statement(Exp.t)
  | Alias(bool, TPat.t, Typ.t);

type t = option(list(name));

let identical = (a, b) =>
  switch (a, b) {
  | (Binding(p, d), Binding(q, e)) => phys_equal(p, q) && phys_equal(d, e)
  | (Statement(d), Statement(e)) => phys_equal(d, e)
  | (Alias(m, p, d), Alias(n, q, e)) =>
    Bool.equal(m, n) && phys_equal(p, q) && phys_equal(d, e)
  | (Binding(_), Statement(_) | Alias(_))
  | (Statement(_), Binding(_) | Alias(_))
  | (Alias(_), Binding(_) | Statement(_)) => false
  };

/* Use the ordinary term visitors for all the syntax of the item, leaving
   out the following scope. Never checked or made part of the program. */
let key_term =
  fun
  | Binding(p, d) => Exp.temp(Let(p, d, Exp.temp(Tuple([]))))
  | Statement(e) => e
  | Alias(_, p, d) => Exp.temp(TyAlias(p, d, Exp.temp(Tuple([]))));

let inputs = (~ctx, ~expected, syntax): t => {
  let seen = ref([]);
  let opaque = ref(false);
  let rec need = name =>
    if (!List.mem(seen^, name, ~equal=Poly.equal)) {
      seen := [name, ...seen^];
      switch (name) {
      | Value(x) =>
        Option.iter(Ctx.lookup_var(ctx, x), ~f=value);
        List.iter(Ctx.lookup_ctrs(ctx, x), ~f=value);
      | Type(x) =>
        Option.iter(Ctx.lookup_in_term(ctx, x), ~f=y => need(Type(y)));
        Option.iter(
          Ctx.lookup_tvar(ctx, x),
          ~f=
            fun
            | Singleton(t) => typ(t)
            | Called(_)
            | Abstract => (),
        );
        Option.iter(Ctx.lookup_var_named(ctx, x), ~f=value);
        Option.iter(TyVar.as_written(x), ~f=s => need(Value(s)));
      };
    }
  and typ = ty => List.iter(Typ.mentioned_vars(ty), ~f=x => need(Type(x)))
  and value = (v: Ctx.var_entry) => {
    typ(v.typ);
    Option.iter(v.stands_for, ~f=typ);
  };
  let f_exp = (go, e: Exp.t) => {
    switch (e.term) {
    | Var(x)
    | Constructor(x, None | Some(None)) => need(Value(x))
    | Constructor(_, Some(Some(_)))
    | Closure(_)
    | FixF(_, _, Some(_))
    | DrvQuote(_)
    | LivelitName(_) => opaque := true
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | ListLit(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
    | FixF(_, _, None)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Parens(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Module(_)
    | ModuleExp(_) => ()
    };
    go(e);
  };
  let f_pat = (go, p: Pat.t) => {
    switch (p.term) {
    | Constructor(c, _) => need(Value(c))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Cons(_)
    | Var(_)
    | Tuple(_)
    | LabelLit(_)
    | Parens(_)
    | Projector(_)
    | Ap(_)
    | Asc(_) => ()
    };
    go(p);
  };
  let f_typ =
    TypWalk.once_in_term((go, ty) => {
      switch (ty.term) {
      | Var(v) => need(Type(v))
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | List(_)
      | Arrow(_)
      | Sum(_)
      | Prod(_)
      | Label(_)
      | Parens(_)
      | Projector(_)
      | Rec(_)
      | Poly(_)
      | ProofOf(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Sig(_)
      | TypeMember(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
      | Deferral => ()
      };
      go(ty);
    });
  let f_any = (go, any: Any.t) => {
    switch (any) {
    | Drv(_) => opaque := true
    | Pat(_)
    | Exp(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Label(_)
    | Any(_) => ()
    };
    go(any);
  };
  Option.iter(expected, ~f=typ);
  ignore(Exp.map_term(~f_exp, ~f_pat, ~f_typ, ~f_any, key_term(syntax)));
  opaque^ ? None : Some(seen^);
};

let same = (~before: Ctx.t, ~after: Ctx.t, inputs) => {
  let agrees = (~equal=Poly.equal, read) =>
    equal(read(before), read(after));
  let var = (a, b) =>
    phys_equal(a, b) || FloatLitBits.same_entry(VarEntry(a), VarEntry(b));
  let tvar = (a, b) =>
    phys_equal(a, b) || FloatLitBits.same_entry(TVarEntry(a), TVarEntry(b));
  Poly.equal(before.use_mode, after.use_mode)
  && (
    phys_equal(before.entries, after.entries)
    || Option.exists(
         inputs,
         ~f=
           List.for_all(
             ~f=
               fun
               | Value(x) =>
                 agrees(Ctx.lookup_value(_, x))
                 && agrees(~equal=Option.equal(var), Ctx.lookup_var(_, x))
                 && agrees(~equal=List.equal(var), Ctx.lookup_ctrs(_, x))
               | Type(x) =>
                 agrees(Ctx.lookup_in_term(_, x))
                 && agrees(
                      ~equal=Option.equal(tvar),
                      Ctx.lookup_tvar_entry(_, x),
                    )
                 && agrees(
                      ~equal=Option.equal(var),
                      Ctx.lookup_var_named(_, x),
                    )
                 && agrees(Ctx.lookup_root_in_term(~leads=_ => true, _, x)),
           ),
       )
  );
};
