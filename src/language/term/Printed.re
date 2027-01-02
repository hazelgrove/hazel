open Util;

/* What a correct print keeps of a term: two terms print and read back alike
   when these are the same. What it loses is dropped (parentheses that group, projectors,
   dynamic errors, closures, a function's name, the backticks of a label, a constructor's type, the
   element type of a list), and what prints alike is written one way. Parentheses that group need no trace of
   their own, as the term's shape has the grouping. The type variables are
   named apart first, as the printer does it, so every name below is the one
   that prints.

   This says what a print has to lose, not what the printer does lose: if it
   drops more, a term differs from its print read back, as it should.

   Some forms that only elaboration or evaluation makes stay different from
   the form they read back as: the literal `Int(-1)` from the negation of 1,
   the negation of a float x from `-0.0 -. x`, and a constructor held as a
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

  /* An entry alone in a tuple needs a label or the mark `_=` in print, or the
     tuple's parentheses would only group: without either it gets the mark. */
  let marked = (annotation: IdTagged.IdTag.t, value) => {
    let annotation = without_token(annotation);
    Grammar.Labeled(
      annotation,
      {
        term: ExplicitNonlabel,
        annotation,
      },
      value,
    );
  };

  /* The parentheses of a hole's postfix `(…)` do not group: `A(Int)` is another
     program than `A` and `(Int)` side by side, so they stay. */
  let with_postfixes = (written: list(Any.t), formed: list(Any.t)) => {
    let is_postfix = IdTagged.IdTag.is_hole_parens;
    let with_postfix = (written: Any.t, formed: Any.t): Any.t =>
      switch (written, formed) {
      | (Exp({ term: Parens(_), annotation }), Exp(e))
          when is_postfix(annotation) =>
        Exp({
          term: Parens(e),
          annotation,
        })
      | (Pat({ term: Parens(_), annotation }), Pat(p))
          when is_postfix(annotation) =>
        Pat({
          term: Parens(p),
          annotation,
        })
      | (Typ(ty), Typ(t)) =>
        let node = Grammar.written(ty);
        if (is_postfix(node.annotation)) {
          switch (node.term) {
          | Parens(_) =>
            Typ(
              Grammar.typ({
                ...node,
                term: Parens(t),
              }),
            )
          | Prod([]) =>
            Typ(
              Grammar.typ({
                ...Grammar.written(t),
                annotation: node.annotation,
              }),
            )
          /* Only the two postfix encodings need their annotation restored. */
          | _ => formed
          };
        } else {
          formed;
        };
      | (TPat({ term: Parens(_), annotation }), TPat(tp))
          when is_postfix(annotation) =>
        TPat({
          term: Parens(tp),
          annotation,
        })
      /* The `()` of an empty argument list is a unit, told from one that is a
         piece of its own by its token alone. */
      | (Exp({ term: Tuple([]), annotation }), Exp(e))
          when is_postfix(annotation) =>
        Exp({
          ...e,
          annotation,
        })
      | (Pat({ term: Tuple([]), annotation }), Pat(p))
          when is_postfix(annotation) =>
        Pat({
          ...p,
          annotation,
        })
      /* Whatever else a piece is, it is no pair of postfix parentheses. */
      | _ => formed
      };
    switch (written, formed) {
    /* The first piece has none before it to be a postfix of, as where a
       signature takes `1()` for two items. */
    | ([_, ...written], [first, ...formed]) => [
        first,
        ...List.map2_exn(written, formed, ~f=with_postfix),
      ]
    | ([], _)
    | (_, []) => formed
    };
  };

  let label = (continue, l: Label.t): Label.t =>
    switch (l.term) {
    | EmptyHole => continue(l)
    | MultiHole(written) =>
      let formed = continue(l);
      switch (formed.term) {
      | MultiHole(pieces) => {
          ...formed,
          term: MultiHole(with_postfixes(written, pieces)),
        }
      /* `continue` only goes to the parts, so it is still a MultiHole. */
      | _ => formed
      };
    | Invalid(_)
    | Label(_)
    | ExplicitNonlabel =>
      continue({
        ...l,
        annotation: without_token(l.annotation),
      })
    };

  let rec exp = (continue, e: Exp.t): Exp.t => {
    let rewrap = (term: Exp.term): Exp.t => {
      term,
      annotation: without_token(e.annotation),
    };
    switch (e.term) {
    | Parens(x)
    | Projector(_, x)
    | DynamicErrorHole(x, _)
    | Closure(_, x)
    | Filter(Residue(_), x) => exp(continue, x)
    | Tuple([Unlabeled(x)]) =>
      continue(rewrap(Tuple([marked(e.annotation, x)])))
    /* An ascription is the only way to write the argument's type. */
    | Fun(p, body, Some(t), _) =>
      let p: Pat.t = {
        term: Asc(p, t),
        annotation: p.annotation,
      };
      continue(rewrap(Fun(p, body, None, None)));
    | Fun(p, body, None, _) => continue(rewrap(Fun(p, body, None, None)))
    | TypFun(tp, body, _) => continue(rewrap(TypFun(tp, body, None)))
    | FixF(p, body, _) => continue(rewrap(FixF(p, body, None)))
    | Constructor(c, _) => rewrap(Constructor(c, None))
    /* All three list forms carry their element type after elaboration.
       Only a separate ascription can say it in the text. */
    | ListLit((xs, _)) => continue(rewrap(ListLit((xs, Typ.unsettled))))
    | Cons(x, xs, _) => continue(rewrap(Cons(x, xs, Typ.unsettled)))
    | ListConcat(xs, ys, _) =>
      continue(rewrap(ListConcat(xs, ys, Typ.unsettled)))
    | BuiltinFun(f) => rewrap(Var(f))
    /* Statics numbers the slots. A `_` in parentheses is no slot. */
    | Deferral(InAp | InApNth(_)) => rewrap(Deferral(InAp))
    | Deferral(OutsideAp) => rewrap(Deferral(OutsideAp))
    | Atom(a) => rewrap(Atom(atom(a)))
    | UnOp(op, x) => continue(rewrap(UnOp(un_op(op), x)))
    | BinOp(op, l, r) => continue(rewrap(BinOp(bin_op(op), l, r)))
    | EmptyHole => continue(e)
    | Tuple([]) when IdTagged.IdTag.is_nullary_ap(e.annotation) => e
    | MultiHole(written) =>
      let formed = continue(e);
      switch (formed.term) {
      | MultiHole(pieces) => {
          ...formed,
          term: MultiHole(with_postfixes(written, pieces)),
        }
      /* `continue` only goes to the parts, so it is still a MultiHole. */
      | _ => formed
      };
    | Invalid(_)
    | Undefined
    | DrvQuote(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | Forall(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(Filter(_), _)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Module(_)
    | ModuleExp(_) => continue(rewrap(e.term))
    };
  };

  let rec pat = (continue, p: Pat.t): Pat.t => {
    let rewrap = (term: Pat.term): Pat.t => {
      term,
      annotation: without_token(p.annotation),
    };
    switch (p.term) {
    | Parens(x)
    | Projector(_, x) => pat(continue, x)
    | Tuple([Unlabeled(x)]) =>
      continue(rewrap(Tuple([marked(p.annotation, x)])))
    | Constructor(c, _) => rewrap(Constructor(c, None))
    | Atom(a) => rewrap(Atom(atom(a)))
    | EmptyHole => continue(p)
    | Tuple([]) when IdTagged.IdTag.is_nullary_ap(p.annotation) => p
    | MultiHole(written) =>
      let formed = continue(p);
      switch (formed.term) {
      | MultiHole(pieces) => {
          ...formed,
          term: MultiHole(with_postfixes(written, pieces)),
        }
      /* as in an expression */
      | _ => formed
      };
    | Invalid(_)
    | Wild
    | ListLit(_)
    | Cons(_)
    | Var(_)
    | Tuple(_)
    | LabelLit(_)
    | Qualified(_)
    | TypeParams(_)
    | Ap(_)
    | Asc(_) => continue(rewrap(p.term))
    };
  };

  /* The payload of a constructor written as the application of a type: its
     arguments are a tuple, and nothing is deferred. */
  let payload = (arg: Typ.t): Typ.t => {
    let arg =
      TypDeferral.map_slots(arg, ~f=slot =>
        TypDeferral.is_deferral(slot)
          ? Typ.with_term(slot, Unknown(Hole(Invalid(Token.wild)))) : slot
      );
    switch (Typ.written_term(arg)) {
    | TypTuple(args) =>
      Typ.with_term(arg, Prod(List.map(~f=Typ.entry_of_arg, args)))
    /* Any other is one argument. */
    | _ => arg
    };
  };

  let rec typ = (continue, t: Typ.t): Typ.t => {
    let rewrap = (term: Typ.term): Typ.t =>
      Grammar.typ({
        term,
        annotation: without_token(Grammar.written(t).annotation),
      });
    let variant = (v: ConstructorMap.variant(Typ.t)) =>
      switch (v) {
      | Variant(c, ann, t) =>
        ConstructorMap.Variant(c, ann, Option.map(~f=typ(continue), t))
      /* A sum's entry reads as a constructor if it is a name, alone or
         applied, and as a bad entry whatever else it is. */
      | BadEntry(t) =>
        let as_constructor = (t: Typ.t) => {
          let (head, arg) =
            switch (Typ.written_term(t)) {
            | TypParamAp(head, arg) => (head, Some(arg))
            /* Without an application the whole entry must be a name. */
            | _ => (t, None)
            };
          Option.map(Typ.name_token(Typ.written_term(head)), ~f=name =>
            (TyVar.written(name), arg)
          );
        };
        switch (as_constructor(t)) {
        | Some((name, arg)) =>
          Variant(
            name,
            ConstructorMap.empty_variant_ann,
            Option.map(arg, ~f=a => typ(continue, payload(a))),
          )
        | None =>
          let normalized = typ(continue, t);
          /* Parentheses that prevent a constructor reading are significant. */
          switch (as_constructor(normalized)) {
          | Some(_) => BadEntry(rewrap(Parens(normalized)))
          | None => BadEntry(normalized)
          };
        };
      };
    switch (Typ.written_term(t)) {
    | Parens(x)
    | Projector(_, x) => typ(continue, x)
    | Prod([Unlabeled(x)]) =>
      continue(rewrap(Prod([marked(Grammar.written(t).annotation, x)])))
    | Prod(entries) =>
      let formed = continue(rewrap(Typ.written_term(t)));
      switch (Typ.written_term(formed)) {
      | Prod(formed_entries) =>
        /* `((?), Int)` is not `(?, Int)`: only a bare `?` leaves its label
           open (TupleEntry.type_claim), so there the parentheses stay. */
        let entry = (written, formed) =>
          TupleEntry.both_or_neither_open(written, formed)
            ? formed : TupleEntry.map(t => rewrap(Parens(t)), formed);
        rewrap(Prod(List.map2_exn(entries, formed_entries, ~f=entry)));
      /* `continue` only goes to the parts, so it is still a Prod. */
      | _ => formed
      };
    | Sum(variants) => rewrap(Sum(List.map(~f=variant, variants)))
    | Unknown(Internal | Erased(_) | SynSwitch | Hole(EmptyHole)) =>
      Typ.with_term(t, Unknown(Hole(EmptyHole)))
    | Unknown(Hole(MultiHole(written))) =>
      let formed = continue(t);
      switch (Typ.written_term(formed)) {
      | Unknown(Hole(MultiHole(pieces))) =>
        Typ.with_term(
          formed,
          Unknown(Hole(MultiHole(with_postfixes(written, pieces)))),
        )
      /* as in an expression */
      | _ => formed
      };
    | Unknown(Dynamic)
    | Unknown(Hole(Invalid(_)))
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Deferral
    | Label(_)
    | Rec(_)
    | Poly(_)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypeMember(_)
    | Sig(_) => continue(rewrap(Typ.written_term(t)))
    };
  };

  let rec tpat = (continue, tp: TPat.t): TPat.t =>
    switch (tp.term) {
    | Parens(x) => tpat(continue, x)
    | EmptyHole => continue(tp)
    | MultiHole(written) =>
      let formed = continue(tp);
      switch (formed.term) {
      | MultiHole(pieces) => {
          ...formed,
          term: MultiHole(with_postfixes(written, pieces)),
        }
      /* as in an expression */
      | _ => formed
      };
    | Invalid(_)
    | Var(_)
    | Nonrec(_)
    | Param(_)
    | Tuple(_) =>
      continue({
        ...tp,
        annotation: without_token(tp.annotation),
      })
    };

  let hyp = (continue, h: Hyp.t): Hyp.t => {
    let formed: Hyp.t = continue(h);
    switch (h.term, formed.term) {
    | (MultiHole(written), MultiHole(pieces)) => {
        ...formed,
        term: MultiHole(with_postfixes(written, pieces)),
      }
    /* Only a hole can have a postfix among its pieces. */
    | _ => formed
    };
  };

  let mpat = (continue, mp: MPat.t): MPat.t => {
    let formed: MPat.t = continue(mp);
    switch (mp.term, formed.term) {
    | (MultiHole(written), MultiHole(pieces)) => {
        ...formed,
        term: MultiHole(with_postfixes(written, pieces)),
      }
    /* Only a hole can have a postfix among its pieces. */
    | _ => formed
    };
  };

  let mod_ = (continue, m: Mod.t): Mod.t => {
    let formed: Mod.t = continue(m);
    switch (m.term, formed.term) {
    | (MultiHole(written), MultiHole(pieces)) => {
        ...formed,
        term: MultiHole(with_postfixes(written, pieces)),
      }
    /* as in a module's name */
    | _ => formed
    };
  };

  let sig_ = (continue, s: Sig.t): Sig.t => {
    let formed: Sig.t = continue(s);
    switch (s.term, formed.term) {
    | (MultiHole(written), MultiHole(pieces)) => {
        ...formed,
        term: MultiHole(with_postfixes(written, pieces)),
      }
    /* as in a module's name */
    | _ => formed
    };
  };

  let rul = (continue, r: Rul.t): Rul.t => {
    let formed: Rul.t = continue(r);
    switch (r.term, formed.term) {
    | (MultiHole(written), MultiHole(pieces)) => {
        ...formed,
        term: MultiHole(with_postfixes(written, pieces)),
      }
    /* as in a module's name */
    | _ => formed
    };
  };

  any
  |> Any.written_apart
  |> Any.map_term(
       ~f_exp=exp,
       ~f_pat=pat,
       ~f_typ=typ,
       ~f_tpat=tpat,
       ~f_mpat=mpat,
       ~f_hyp=hyp,
       ~f_mod=mod_,
       ~f_sig=sig_,
       ~f_rul=rul,
       ~f_label=label,
       ~f_eq=without_token,
     );
};

/* The same `form`, compared exactly but for annotations: floats too, as a
   correct print has all the digits it takes to read the same one back. Of the
   annotations, a hole's token counts, as part of what the hole is: `??` and
   `?a`, which are not `?`, and what joins its pieces, an operator
   (`1 === 2`), or a keyword or the start of one (`1 then 2`, `1 th 2`), and
   the `(` of a postfix `(…)` in it. A plain `?` has a token or none. */
let annotation_key = (ann: IdTagged.IdTag.t) => {
  let hole_token =
    Option.filter(ann.lexeme, ~f=lexeme =>
      IdTagged.IdTag.is_hole_parens(ann)
      || IdTagged.IdTag.is_nullary_ap(ann)
      || Token.is_potential_operator(lexeme)
      || Token.is_keyword(lexeme)
      || Token.is_var(lexeme)
      || Token.is_llm_hole(lexeme)
    );
  /* A nullary call and a call with the unit argument both carry
     an empty tuple. Its lexeme is the spelling the printer keeps. */
  (hole_token, IdTagged.IdTag.is_nullary_ap(ann));
};

let equal: Equality.equality = {
  let same_annotation = (a, b) => {
    let (x, nullary_x) = annotation_key(a);
    let (y, nullary_y) = annotation_key(b);
    Option.equal(String.equal, x, y) && Bool.equal(nullary_x, nullary_y);
  };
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
