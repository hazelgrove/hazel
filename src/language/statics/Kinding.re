/* Kinds of types: a type function has an arrow kind, every other type
   `Type`. Type variables take their kind from the context. */

/* What `judge` finds out about a type: its kind, and the type with its
   ill-kinded parts replaced by `?`. Both are lazy, as whoever asks for the
   kind needs no new type. */
type judgement = {
  kind: Lazy.t(TypKind.t),
  typ: Lazy.t(Typ.t),
};

/* The judging of the outermost recursive type on the way. The first time through,
   the names of recursive types are abstract. A callee that is an entry of one can
   have no kind then, and if one is so [missing], all is judged once more, with
   each name standing for what it was defined as the first time. */
type recursion = {
  missing: ref(bool),
  /* By the body as written. VALID for one judging, where a body is in one ctx. */
  first: ObjectTable.t(Typ.t, Typ.t),
  is_first: bool,
};

/* What one way through a type keeps, and what it is given. */
type scope = {
  found: TypWalk.visits(judgement),
  /* The normal forms that finding kinds takes. */
  forms: Typ.normal_forms,
  /* The names in scope that recursive types have for themselves, while these
     are abstract. */
  own: list(TyVar.t),
  recursion: option(recursion),
  /* The kind statics has recorded for a written type, so that it is not worked
     out again. */
  known: Typ.t => option(TypKind.t),
  /* Whether the type has been judged before, and so stays as it is. */
  judged: bool,
  /* Recursive member definitions whose result kind is being read. */
  unfolding: list(Id.t),
};

let new_scope = (~own=[], ~known=_ => None, ~forms=?, ctx): scope => {
  found: TypWalk.visits(),
  forms:
    Option.value_or_thunk(forms, ~default=() => Typ.normal_forms_in(ctx)),
  own,
  recursion: None,
  known,
  judged: false,
  unfolding: [],
};

/* The `?` for a written type of which nothing is known: a hole, as a `?` that
   is written is one. An internal unknown says that nobody wrote a type, and at
   a `let` statics would then read the definition as if it had no annotation. */
let written_unknown: Typ.term = Unknown(Hole(EmptyHole));

let under = (names, scope) => {
  ...scope,
  found: TypWalk.under(names, scope.found),
  forms: Typ.under_names(names, scope.forms),
};

let type_ = Lazy.from_val(TypKind.Type);

/* A callee may need an entry of a type still being defined, directly
   (R.F) or through an earlier declaration such as module Self : R.
   A provisional unknown must keep its application for the next reading. */
let needs_own = (scope, ctx, ty) => {
  let seen = Hash_set.create((module TyVar));
  let rec go = vars =>
    switch (vars) {
    | [] => false
    | [x, ..._] when List.mem(scope.own, x, ~equal=TyVar.equal) => true
    | [x, ...xs] when Hash_set.mem(seen, x) => go(xs)
    | [x, ...xs] =>
      Hash_set.add(seen, x);
      switch (Ctx.newest_tvar_or_var(ctx, x)) {
      | Some(`TVar({ kind: Singleton(ty), _ }) | `Var({ typ: ty, _ })) =>
        go(List.rev_append(Typ.free_vars(ty), xs))
      | Some(`TVar({ kind: Abstract | Called(_), _ }))
      | None => go(xs)
      };
    };
  go(Typ.free_vars(ty));
};

/* The one judgement of the forms of types: statics asks it for the kind of each
   type it records, giving it those of the parts, and what is not written, or
   is needed before it is recorded, is judged by it alone.

   In [typ] each ill-kinded part is a `?`: an unapplied type function where a
   proper type must be (`let x : Option`), a type application with the wrong
   number or kind of arguments (`Either(Int)`, `Option(Option)`), or one whose
   callee is not a type function (`Int(Bool)`), and an application with
   deferred slots (`Result(String, _)`), a type function unless applied. The
   callee of a well-kinded application is a type function, with ill-kinded
   parts of its own: `Result(Option, _)(Int)` is `?(Int)`, which is `?`. Those
   parts already carry a kind mark, so analyzing against `?` there keeps that
   mark from cascading into a mismatch on the annotated term. The `?` holds the
   type function that was written (Typ.ill_kinded), so that its constructors are
   known: a module's are in no context.

   INVARIANT: only well-kinded types are normalized. An ill-kinded one may have
   no normal form: `abs a -> (a(a), a(a))` applied to itself doubles at each
   step. So no part of a type may be passed over here. A signature's items are
   judged where its earlier members are bound, when it is closed
   (TypeDecl.close); and a projection or an extension is of types already
   judged, as its own kind is found by reducing it. */
let rec judge = (scope: scope, ctx: Ctx.t, ty: Typ.t): judgement =>
  TypWalk.visit(scope.found, ty, () => judge_form(scope, ctx, ty))
and judge_form = (scope, ctx, ty) => {
  let part = judge(scope, ctx);
  let proper_part = t => as_proper(scope, ctx, part(t));
  /* The body of a binder [tp], in the ctx it is read in. */
  let body_of = (~scope=scope, ~typ_kind=?, tp, body) => {
    let names = TPat.tyvars_of(tp);
    judge(under(names, scope), Typ.bind_apart(~typ_kind?, ctx, tp), body);
  };
  let rewrap = (term: Typ.term): Typ.t => {
    ...ty,
    term,
  };
  let typ = (make: unit => Typ.t) =>
    scope.judged ? Lazy.from_val(ty) : (lazy(make()));
  /* A kind that takes those of parts. */
  let kind = (find: unit => TypKind.t) =>
    switch (scope.known(ty)) {
    | Some(kind) => Lazy.from_val(kind)
    | None => lazy(find())
    };
  let proper = (make: unit => Typ.term) => {
    kind: type_,
    typ: typ(() => rewrap(make())),
  };
  let as_written = kind => {
    kind: Lazy.from_val(kind),
    typ: Lazy.from_val(ty),
  };
  /* What takes entries of [tys]. Those of a parameter, or of a variable of a
     `poly`, cannot be known where they are taken: that is marked, and is `?`.
     Those of a recursive type inside itself can. */
  let taking_entries = (tys, term: Typ.term): Typ.term => {
    let is_unknown = ty =>
      switch (Typ.weak_head_normalize(~forms=scope.forms, ctx, ty).term) {
      | Var(x) =>
        Ctx.is_abstract(ctx, x)
        && !List.mem(scope.own, x, ~equal=TyVar.equal)
      /* It has entries, or has none. */
      | _ => false
      };
    List.exists(tys, ~f=is_unknown) ? written_unknown : term;
  };
  switch (ty.term) {
  | Unknown(_)
  /* Only its signature says what it refers to. */
  | TypeMember(_) => as_written(Unknown)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral => as_written(Type)
  | Var(name) =>
    /* A free one has the unknown kind, so `L(a)` with `L` unbound gets only
       the free-variable mark, not also one for applying it. */
    as_written(
      switch (Ctx.lookup_tvar_typ_kind(ctx, name)) {
      | Some(kind) => kind
      | None when Ctx.is_base_typ(name) => Type
      | None => Unknown
      },
    )
  | Parens(t) =>
    let t = part(t);
    {
      kind: t.kind,
      typ: typ(() => rewrap(Parens(Lazy.force(t.typ)))),
    };
  | Projector(_, t) => part(t)
  | List(t) => proper(() => List(proper_part(t)))
  | Arrow(t1, t2) => proper(() => Arrow(proper_part(t1), proper_part(t2)))
  | Prod(ts) => proper(() => Prod(TupleEntry.map_types(proper_part, ts)))
  | Sum(variants) =>
    proper(() => Sum(ConstructorMap.map_preserving(proper_part, variants)))
  /* No kind on its own: it is only ever the arguments of an application,
     checked there, and `Type` is a neutral fallback. */
  | TypTuple(ts) => proper(() => TypTuple(List.map(~f=proper_part, ts)))
  | Poly(tp, body) =>
    proper(() => {
      let ctx_body = Typ.bind_apart(ctx, tp);
      Poly(tp, as_proper(scope, ctx_body, body_of(tp, body)));
    })
  | Sig(Closed(_)) => as_written(Type)
  | Sig(Open(_)) => {
      kind: type_,
      typ: typ(() => raise(Sig.OpenSignature)),
    }
  | ProdExtension(t1, t2) =>
    proper(() => {
      let (t1, t2) = (proper_part(t1), proper_part(t2));
      taking_entries([t1, t2], ProdExtension(t1, t2));
    })
  /* The expression rule checks the values. Keep checking every type
     argument here too, before a projection can reduce the maker. */
  | Path(Literal(_)) => as_written(Type)
  | Path(Call(f, a)) =>
    proper(() => Path(Call(proper_part(f), proper_part(a))))
  | Path(Instantiate(p, t)) =>
    proper(() => Path(Instantiate(proper_part(p), proper_part(t))))
  | Path(Narrow(p, t)) =>
    proper(() => Path(Narrow(proper_part(p), proper_part(t))))
  | Path(Select(t, _, label))
  | ProdProjection(t, label) =>
    let t = lazy(proper_part(t));
    let projection = () => Typ.reproject(ty, Lazy.force(t), label);
    {
      /* `M.T` has the kind of what the module's signature says it is, so a
         parameterized member's is `(Type, …) -> Type`. */
      kind:
        kind(() => {
          let (kind, _, _) = project(scope, ctx, projection());
          kind;
        }),
      typ:
        typ(() =>
          rewrap(taking_entries([Lazy.force(t)], projection().term))
        ),
    };
  | TypAbs(tp, body) =>
    let body = body_of(tp, body);
    {
      kind:
        kind(() =>
          TypKind.arrows(
            List.map(TPat.binders_of(tp), ~f=_ => TypKind.Type),
            Lazy.force(body.kind),
          )
        ),
      typ: typ(() => rewrap(TypAbs(tp, Lazy.force(body.typ)))),
    };
  | TypParamAp(fn, arg) =>
    let fn = part(fn);
    let slots =
      List.map(TypDeferral.slots(arg), ~f=slot =>
        (slot, TypDeferral.is_deferral(slot) ? None : Some(part(slot)))
      );
    /* An unknown absorbs a deferral, including one from an error in an earlier
       definition. Anything else abstracts over the slots left open, also where
       its own kind is not known yet, as R's in `rec R -> R(_)`. */
    let at_slots =
      lazy({
        let k = Lazy.force(fn.kind);
        if (TypKind.equal(k, Unknown) && TypDeferral.has_deferral(arg)) {
          switch (Typ.unfold_recursive(ctx, Lazy.force(fn.typ))) {
          | Some({ term: Unknown(_), _ }) => (k, true)
          /* A mismatch found in the first reading would be `?` in the
             second, where it has to be found. */
          | Some(_) when Option.exists(scope.recursion, ~f=r => r.is_first) => (
              k,
              false,
            )
          | Some(_)
          | None =>
            let params = List.map(slots, ~f=_ => TypKind.Type);
            (TypKind.arrows(params, Unknown), false);
          };
        } else {
          (k, false);
        };
      });
    {
      /* Result kind depends only on which slots are deferred. Asking for
         an argument's kind here can demand the result itself, as in
         A.x when x = rec S -> First(S, A.x). Check the supplied kinds
         once, when judging the application below. */

      kind:
        kind(() =>
          TypKind.apply_slots_kind(
            fst(Lazy.force(at_slots)),
            List.map(slots, ~f=snd),
          )
        ),
      typ:
        typ(() => {
          let slot_kinds =
            List.map(slots, ~f=((_, judged)) =>
              Option.map(judged, ~f=({ kind, _ }) => Lazy.force(kind))
            );
          let slots =
            List.map(slots, ~f=((slot, judged)) =>
              Option.value_map(judged, ~default=slot, ~f=({ typ, _ }) =>
                Lazy.force(typ)
              )
            );
          let arg =
            switch (slots, TypDeferral.group(arg)) {
            | ([slot], None) => slot
            | (slots, _) => {
                ...arg,
                term: TypTuple(slots),
              }
            };
          let (fn_kind, absorbs) = Lazy.force(at_slots);
          let callee = Lazy.force(fn.typ);
          let pending =
            TypKind.equal(fn_kind, Unknown)
            && !List.is_empty(scope.own)
            && needs_own(scope, ctx, callee);
          if (pending) {
            Option.iter(scope.recursion, ~f=({ missing, _ }) =>
              missing := true
            );
          };
          /* A genuine unknown absorbs a deferral. Retain its name so
             an error in a definition does not move to a use of it. */
          let ap =
            absorbs && !pending ? callee : rewrap(TypParamAp(callee, arg));
          Option.is_some(TypKind.apply_slots(fn_kind, slot_kinds))
            ? ap : at_unknown_args(scope, ctx, ap);
        }),
    };
  | Rec(tp, body) =>
    /* `rec R -> body` has the kind of its body, and so has R. The parameters
       of a type function all have kind Type, so the body shows its kind with
       R's left unknown. Where it is R's own (`rec R -> R`) it stays unknown.
       What is recorded of the body was found with R at the kind sought here. */
    let kind =
      kind(() => {
        let scope = {
          ...scope,
          known: _ => None,
        };
        Lazy.force(body_of(~scope, ~typ_kind=Unknown, tp, body).kind);
      });
    {
      kind,
      typ:
        typ(() => {
          let typ_kind = Lazy.force(kind);
          let abstract = Typ.bind_apart(~typ_kind, ctx, tp);
          let (_, body, is_contractive) =
            recursive_body_in(scope, abstract, tp, [], typ_kind, body);
          is_contractive ? rewrap(Rec(tp, body)) : body;
        }),
    };
  };
}
/* The kind, the entry to show at the dot and the projections on a circle,
   all from one reduction of the judged operand. */
and project = (scope, ctx, ty) => {
  let cycle = ref([]);
  let resolved =
    Typ.weak_head_normalize(
      ~on_cycle=sites => cycle := sites,
      ~forms=scope.forms,
      ctx,
      ty,
    );
  let kind =
    switch (resolved.term) {
    /* Folding hides the parameters of a recursive type member too.
       Its kind is the kind of one unfolding. Stop at a recursive
       demand for the same definition's result kind, including at
       different arguments of its enclosing family. */
    | Path(Select(_))
    | ProdProjection(_) =>
      switch (Typ.folded_function(~forms=scope.forms, ctx, resolved)) {
      | Some({ term: TypAbs(tp, _), _ } as fn) =>
        let binder = TPat.rep_id(tp);
        List.mem(scope.unfolding, binder, ~equal=Id.equal)
          ? TypKind.Unknown
          : kind_of_judged(
              {
                ...scope,
                unfolding: [binder, ...scope.unfolding],
              },
              ctx,
              fn,
            );
      | _ =>
        Option.value_map(
          Typ.hidden_path(ctx, resolved),
          ~default=TypKind.Type,
          ~f=((_, _, params)) =>
          Sig.hidden_kind(params)
        )
      }
    /* Any other entry has the kind of its head. */
    | _ => kind_of_judged(scope, ctx, resolved)
    };
  (kind, resolved, cycle^);
}
/* In A = (x=Int, y=A.x(Int)), the callee has unknown kind while A is abstract.
   Only if a callee's kind was missing, all is judged again with the first
   definition available, so the bad application is erased too. Once for the
   outermost recursive type and those in it together: if each judged its own
   body again, the work would double with each that is in another. */
and recursive_body_in = (scope, ctx, tp, params, typ_kind, body) => {
  let names = TPat.tyvars_of(tp);
  let check = (scope, ctx) =>
    Lazy.force(judge(under(names, scope), ctx, body).typ);
  let first_in = (scope, recursion) => {
    let typ =
      check(
        {
          ...scope,
          own: names @ scope.own,
          recursion: Some(recursion),
        },
        ctx,
      );
    ObjectTable.set(recursion.first, body, typ);
    typ;
  };
  let again_in = (scope, recursion) => {
    /* What was in an ill-kinded part the first time was replaced with it. */
    let first =
      Option.value_or_thunk(
        ObjectTable.find(recursion.first, body), ~default=() =>
        first_in(
          scope,
          {
            ...recursion,
            is_first: true,
          },
        )
      );
    let ctx =
      switch (TPat.tyvar_of_utpat(tp)) {
      | Some(name) =>
        let typ = Typ.temp(Rec(tp, Typ.type_function(params, first)));
        Typ.bind_named(ctx, ~name, ~typ_kind, tp, Singleton(typ));
      | None => ctx
      };
    /* Bind this same first definition when recording errors. In
       S = S(_)(_, _), the recovered hole would hide the arity error. */
    (
      first,
      check(
        {
          ...scope,
          recursion: Some(recursion),
        },
        ctx,
      ),
    );
  };
  let (inside, checked) =
    switch (scope.recursion) {
    | Some({ is_first: true, _ } as recursion) =>
      let first = first_in(scope, recursion);
      (first, first);
    | Some({ is_first: false, _ } as recursion) =>
      again_in(scope, recursion)
    | None =>
      /* What is found in one of the two holds in that one only. */
      let apart = () => {
        ...scope,
        found: TypWalk.visits(),
      };
      let recursion = {
        missing: ref(false),
        first: ObjectTable.create(),
        is_first: true,
      };
      let first = first_in(apart(), recursion);
      recursion.missing^
        ? again_in(
            apart(),
            {
              ...recursion,
              is_first: false,
            },
          )
        : (first, first);
    };
  let whole = Rec(tp, Typ.type_function(params, checked)) |> Typ.temp;
  if (Definition.is_contractive(ctx, whole)) {
    (inside, checked, true);
  } else {
    /* What only leads back to itself is no type. */
    let unknown = Unknown(Internal) |> Typ.temp;
    (unknown, unknown, false);
  };
}
/* What stands for a judged type where a proper type must be. */
and as_proper = (scope, ctx, { kind, typ }): Typ.t =>
  if (scope.judged) {
    Lazy.force(typ);
  } else {
    switch (Lazy.force(kind)) {
    /* The judged type and not the written one, as what the `?` holds is
       normalized with it. */
    | Arrow(_) => at_unknown_args(scope, ctx, Lazy.force(typ))
    | Type
    | Unknown => Lazy.force(typ)
    };
  }
/* The kind of a type that has been judged: only that is reduced to find it. */
and kind_of_judged = (scope, ctx, ty): TypKind.t => {
  let scope = {
    ...scope,
    found: TypWalk.visits(),
    known: _ => None,
    judged: true,
  };
  Lazy.force(judge(scope, ctx, ty).kind);
}
/* The type function [ty] names, at `?` for each of its arguments, whatever
   arguments [ty] gives it, `Either(?, ?)` for `Either` and `Either(Int)`, held
   by a `?` (Typ.ill_kinded). Just `?` if [ty] names no type function. [ty]
   is judged. */
and at_unknown_args = (scope, ctx: Ctx.t, ty: Typ.t): Typ.t => {
  let rec apply = (ty: Typ.t, kind: TypKind.t): Typ.t =>
    switch (kind) {
    | Arrow(params, result) =>
      let arg =
        switch (
          List.map(params, ~f=_ => (Unknown(Internal): Typ.term) |> Typ.temp)
        ) {
        | [arg] => arg
        | args => TypTuple(args) |> Typ.temp
        };
      apply(TypParamAp(ty, arg) |> Typ.temp, result);
    | Type
    | Unknown => ty
    };
  let fn = Typ.callee(ty);
  switch (kind_of_judged(scope, ctx, fn)) {
  | Arrow(_) as kind => Typ.ill_kinded(apply(fn, kind))
  | Type
  | Unknown => written_unknown |> Typ.temp
  };
};

let kind_of_typ = (~known=?, ~forms=?, ctx: Ctx.t, ty: Typ.t): TypKind.t =>
  Lazy.force(judge(new_scope(~known?, ~forms?, ctx), ctx, ty).kind);

let projection = (~forms, ctx, ty) =>
  project(new_scope(~forms, ctx), ctx, ty);

let recursive_body = (~own=?, ~forms=?, ctx, tp, params, typ_kind, body) =>
  recursive_body_in(
    new_scope(~own?, ~forms?, ctx),
    ctx,
    tp,
    params,
    typ_kind,
    body,
  );

let erase_kind_errors =
    (~any_kind=false, ~own=?, ~known=?, ~forms=?, ctx: Ctx.t, ty: Typ.t)
    : Typ.t => {
  let scope = new_scope(~own?, ~known?, ~forms?, ctx);
  let judged = judge(scope, ctx, ty);
  any_kind ? Lazy.force(judged.typ) : as_proper(scope, ctx, judged);
};
