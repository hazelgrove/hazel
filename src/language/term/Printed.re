open Util;

/* What a correct print keeps of a term: two terms print and read back alike
   when these are the same. What it loses is dropped (parentheses, projectors,
   dynamic errors, closures, a function's name, a constructor's type), and what
   prints alike is written one way. Parentheses that group need no trace of
   their own, as the term's shape has the grouping. The type variables are
   named apart first, as the printer does it, so every name below is the one
   that prints.

   This says what a print has to lose, not what the printer does lose: if it
   drops more, a term differs from its print read back, as it should.

   Some forms that only elaboration or evaluation makes stay different from
   the form they read back as: the literal `Int(-1)` from the negation of 1,
   the negation of a float x from `0.0 -. x`, and a constructor held as a
   variable from the constructor. A parser that mixes up two such forms must
   not go unnoticed, so a caller with elaborated or evaluated terms rewrites
   these first. */
let form = (any: Any.t): Any.t => {
  let atom = (a: Atom.t): Atom.t =>
    switch (a) {
    | Nat(n) => Int(n)
    | SInt(n) => Int(Bigint.of_int(n))
    | Int(_)
    | Float(_)
    | Bool(_)
    | String(_) => a
    };
  let un_op = (op: Operators.op_un): Operators.op_un =>
    switch (op) {
    | Nat(o)
    | SInt(o) => Int(o)
    | Int(_)
    | Float(_)
    | Bool(_) => op
    };
  let bin_op = (op: Operators.op_bin): Operators.op_bin =>
    switch (op) {
    | Nat(o)
    | SInt(o) => Int(o)
    | Int(_)
    | Float(_)
    | Bool(_)
    | String(_)
    | Poly(_) => op
    };

  /* The token kept with a term is a part of the program only in a hole: the
     `??` that it is, or the operator that joins its pieces. Any other term
     goes without, as do the terms written here in its place: an ascription
     made from a pattern `x + y` has no `+`. */
  let without_token = (ann: IdTagged.IdTag.t): IdTagged.IdTag.t => {
    ...ann,
    lexeme: None,
  };

  /* A labeled field `a=e` is a field of the tuple, or an argument of the
     partial application, that it stands directly in (`~field`). Anywhere
     else, in parentheses too, it is a tuple of that one field:
     `((a=1), 2)` holds a tuple and `(a=1, 2)` doesn't. */
  let rec exp = (~field=false, continue, e: Exp.t): Exp.t => {
    let rewrap = (term: Exp.term): Exp.t => {
      term,
      annotation: without_token(e.annotation),
    };
    let fields = List.map(~f=exp(~field=true, continue));
    switch (e.term) {
    | Parens(x)
    | Projector(_, x) => exp(continue, x)
    | DynamicErrorHole(x, _)
    | Closure(_, x)
    | Filter(Residue(_), x) => exp(~field, continue, x)
    | TupLabel(_) =>
      field
        ? continue(rewrap(e.term))
        : rewrap(Tuple([continue(rewrap(e.term))]))
    | Tuple([x]) =>
      switch (exp(~field=true, continue, x)) {
      | { term: TupLabel(_), _ } as x => rewrap(Tuple([x]))
      /* Whatever else is alone in a tuple needs the mark `_=` in print, or
         its parentheses would only group. */
      | x =>
        let nonlabel = rewrap(Deferral(OutsideAp));
        rewrap(Tuple([rewrap(TupLabel(nonlabel, x))]));
      }
    | Tuple(xs) => rewrap(Tuple(fields(xs)))
    | DeferredAp(f, args) =>
      rewrap(DeferredAp(exp(continue, f), fields(args)))
    /* An ascription is the only way to write the argument's type. */
    | Fun(p, body, Some(t), _) =>
      let p: Pat.t = {
        term: Asc(p, t),
        annotation: without_token(p.annotation),
      };
      continue(rewrap(Fun(p, body, None, None)));
    | Fun(p, body, None, _) => continue(rewrap(Fun(p, body, None, None)))
    | TypFun(tp, body, _) => continue(rewrap(TypFun(tp, body, None)))
    | FixF(p, body, _) => continue(rewrap(FixF(p, body, None)))
    | Constructor(c, _) => rewrap(Constructor(c, None))
    | BuiltinFun(f) => rewrap(Var(f))
    | ExplicitNonlabel
    | Deferral(_) => rewrap(Deferral(OutsideAp))
    | Atom(a) => rewrap(Atom(atom(a)))
    | UnOp(op, x) => continue(rewrap(UnOp(un_op(op), x)))
    | BinOp(op, l, r) => continue(rewrap(BinOp(bin_op(op), l, r)))
    | EmptyHole
    | MultiHole(_) => continue(e)
    | Invalid(_)
    | Undefined
    | DrvQuote(_)
    | ListLit(_)
    | Label(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(Filter(_), _)
    | Cons(_)
    | ListConcat(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Module(_)
    | ModuleExp(_) => continue(rewrap(e.term))
    };
  };

  let rec pat = (~field=false, continue, p: Pat.t): Pat.t => {
    let rewrap = (term: Pat.term): Pat.t => {
      term,
      annotation: without_token(p.annotation),
    };
    switch (p.term) {
    | Parens(x)
    | Projector(_, x) => pat(continue, x)
    | TupLabel(_) =>
      field
        ? continue(rewrap(p.term))
        : rewrap(Tuple([continue(rewrap(p.term))]))
    | Tuple([x]) =>
      switch (pat(~field=true, continue, x)) {
      | { term: TupLabel(_), _ } as x => rewrap(Tuple([x]))
      /* Whatever else is alone in a tuple is marked, as in an expression. */
      | x => rewrap(Tuple([rewrap(TupLabel(rewrap(Wild), x))]))
      }
    | Tuple(xs) =>
      rewrap(Tuple(List.map(~f=pat(~field=true, continue), xs)))
    | Constructor(c, _) => rewrap(Constructor(c, None))
    | ExplicitNonlabel => rewrap(Wild)
    | Atom(a) => rewrap(Atom(atom(a)))
    | EmptyHole
    | MultiHole(_) => continue(p)
    | Invalid(_)
    | Wild
    | ListLit(_)
    | Cons(_)
    | Var(_)
    | Label(_)
    | Ap(_)
    | Asc(_) => continue(rewrap(p.term))
    };
  };

  let rec typ = (~field=false, continue, t: Typ.t): Typ.t => {
    let rewrap = (term: Typ.term): Typ.t => {
      term,
      annotation: without_token(t.annotation),
    };
    let variant = (v: ConstructorMap.variant(Typ.t)) =>
      switch (v) {
      | Variant(c, ann, t) =>
        ConstructorMap.Variant(c, ann, Option.map(~f=typ(continue), t))
      /* A sum's entry reads as a constructor if it is a name, alone or
         applied, and as a bad entry whatever else it is. */
      | BadEntry({ term: Var(name), _ }) =>
        Variant(TyVar.written(name), ConstructorMap.empty_variant_ann, None)
      | BadEntry(t) =>
        switch (typ(continue, t)) {
        /* A name in parentheses is something else, so these stay. */
        | { term: Var(_), _ } as name => BadEntry(rewrap(Parens(name)))
        /* Whatever else it is, its parentheses tell nothing. */
        | t => BadEntry(t)
        }
      };
    switch (t.term) {
    | Parens(x)
    | Projector(_, x) => typ(continue, x)
    | TupLabel(_) =>
      field
        ? continue(rewrap(t.term))
        : rewrap(Prod([continue(rewrap(t.term))]))
    | Prod([x]) =>
      switch (typ(~field=true, continue, x)) {
      | { term: TupLabel(_), _ } as x => rewrap(Prod([x]))
      /* Whatever else is alone in a tuple is marked, as in an expression. */
      | x => rewrap(Prod([rewrap(TupLabel(rewrap(ExplicitNonlabel), x))]))
      }
    | Prod(xs) => rewrap(Prod(List.map(~f=typ(~field=true, continue), xs)))
    | Sum(variants) => rewrap(Sum(List.map(~f=variant, variants)))
    | Unknown(Internal | SynSwitch | Hole(EmptyHole)) => {
        ...t,
        term: Unknown(Hole(EmptyHole)),
      }
    | Unknown(Hole(MultiHole(_))) => continue(t)
    | Unknown(Hole(Invalid(_)))
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | ExplicitNonlabel
    | Label(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => continue(rewrap(t.term))
    };
  };

  any
  |> Any.written_apart
  |> Any.map_term(
       ~f_exp=(continue, e) => exp(continue, e),
       ~f_pat=(continue, p) => pat(continue, p),
       ~f_typ=(continue, t) => typ(continue, t),
     );
};

/* The same `form`, compared exactly but for annotations: floats too, as a
   correct print has all the digits it takes to read the same one back. Of the
   annotations, a hole's token counts, as part of what the hole is: `??` and
   `?a`, which are not `?`, and what joins its pieces, an operator
   (`1 !!! 2`), or a keyword or the start of one (`1 then 2`, `1 th 2`). A
   plain `?` has a token or none. */
let equal: Equality.equality = {
  let hole_token = (ann: IdTagged.IdTag.t) =>
    Option.filter(ann.lexeme, ~f=lexeme =>
      Token.is_potential_operator(lexeme)
      || Token.is_keyword(lexeme)
      || Token.is_var(lexeme)
      || Token.is_llm_hole(lexeme)
    );
  let same_annotation = (a, b) =>
    Option.equal(String.equal, hole_token(a), hole_token(b));
  let any = (a, b) =>
    Grammar.equal_any_t(same_annotation, form(a), form(b));
  {
    exp: (a, b) => any(Exp(a), Exp(b)),
    pat: (a, b) => any(Pat(a), Pat(b)),
    typ: (a, b) => any(Typ(a), Typ(b)),
    tpat: (a, b) => any(TPat(a), TPat(b)),
    rul: (a, b) => any(Rul(a), Rul(b)),
    mod_: (a, b) => any(Mod(a), Mod(b)),
    sig_: (a, b) => any(Sig(a), Sig(b)),
    mpat: (a, b) => any(MPat(a), MPat(b)),
    any,
  };
};
