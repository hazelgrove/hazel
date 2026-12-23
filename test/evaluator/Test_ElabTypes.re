/* A type checker for elaborated terms, with no `?` to let anything pass: a
   value has a type only if it was made at it, or cast to it. Statics says what
   type each term of the program has; evaluation takes its word for it wherever
   it puts a value in a list, or matches a value on a variable. So each term's
   elaboration has to have the type statics records for it, as evaluation reads
   it, in the empty context, and each variable is bound to a value that has the
   type statics gives the variable. Where that fails, a cast is missing.

   Which casts evaluation makes by itself is written here: the parameter of a
   function is matched on any value, and so is one of a builtin. A constructor
   makes none. */

open Language;

/* Whether a value of type `had` may stand where one of type `needed` is
   expected, as it is. A `?` asks nothing, but a list carries the type of its
   elements, so that has to be the very type; an argument is cast by the
   function it is given to. */
let rec has = (~had: Typ.t, ~needed: Typ.t): bool =>
  Typ.fast_equal(had, needed)
  || (
    switch (Typ.term_of(had), Typ.term_of(needed)) {
    | (_, Unknown(_)) => true
    | (Arrow(_, had), Arrow(_, needed))
    | (TupLabel(_, had), TupLabel(_, needed))
    | (Poly(_, had), Poly(_, needed)) => has(~had, ~needed)
    | (Prod(had), Prod(needed))
        when List.length(had) == List.length(needed) =>
      List.for_all2_exn(had, needed, ~f=(had, needed) => has(~had, ~needed))
    | (Sum(had), Sum(needed)) =>
      List.for_all(had, ~f=entry =>
        switch (entry) {
        | ConstructorMap.Variant(name, _, had) =>
          switch (had, ConstructorMap.get_entry(name, needed)) {
          | (None, Some(None)) => true
          | (Some(had), Some(Some(needed))) => has(~had, ~needed)
          | _ => false
          }
        | BadEntry(_) => false
        }
      )
    /* Of two forms, or lists of two types. */
    | _ => false
    }
  );

let unknown: Typ.t = Typ.temp(Unknown(Internal));

let builtins = Builtins.ctx_init(Some(Int));
let builtin = (name): Typ.t =>
  switch (Ctx.lookup_var(builtins, name)) {
  | Some({ typ, _ }) => Typ.normalize(builtins, typ)
  | None => unknown
  };
/* Its custom statics know the type of what it gives. */
let is_custom = (name): bool =>
  switch (Ctx.lookup_var(builtins, name)) {
  | Some({ custom_statics, _ }) => Option.is_some(custom_statics)
  | None => false
  };

/* What is wrong with `elab`, the elaboration of a program with no error. */
let missing_casts = (info_map: Statics.Map.t, elab: Exp.t): list(string) => {
  let missing = ref([]);
  let expect = (~what, ~had, ~needed) =>
    if (!has(~had, ~needed)) {
      missing :=
        [
          Printf.sprintf(
            "%s: has %s, needs %s",
            what,
            Typ.pretty_print(had),
            Typ.pretty_print(needed),
          ),
          ...missing^,
        ];
    };
  let elem = (ty: Typ.t): Typ.t =>
    switch (Typ.term_of(ty)) {
    | List(ty) => ty
    | _ => unknown
    };
  let result = (ty: Typ.t): Typ.t =>
    switch (Typ.term_of(ty)) {
    | Arrow(_, ty) => ty
    | _ => unknown
    };
  /* What statics says of `e`; of a term elaboration made, nothing. */
  let recorded = (e: Exp.t): Typ.t =>
    switch (Statics.Map.lookup_exp(Exp.rep_id(e), info_map)) {
    | Some({ elab_syn_ty, ctx, _ }) => Typ.normalize(ctx, elab_syn_ty)
    | None => unknown
    };
  /* The variables of `p`, matched on a value of type `had`. */
  let rec bind = (env, p: Pat.t, had: Typ.t) =>
    switch (p.term) {
    | Var(x) =>
      switch (Statics.Map.lookup_pat(Pat.rep_id(p), info_map)) {
      | Some({ ty, ctx, _ }) =>
        let needed = Typ.normalize(ctx, ty);
        expect(~what="the variable " ++ x, ~had, ~needed);
        [(x, needed), ...env];
      | None => [(x, had), ...env]
      }
    | Asc(p, ty) => bind(env, p, ty)
    | Parens(p)
    | Projector(_, p) => bind(env, p, had)
    | TupLabel(_, p) =>
      switch (Typ.term_of(had)) {
      | TupLabel(_, had) => bind(env, p, had)
      | _ => bind(env, p, had)
      }
    | Tuple(ps) =>
      let parts =
        switch (Typ.term_of(had)) {
        | Prod(tys) when List.length(tys) == List.length(ps) => tys
        | _ => List.map(ps, ~f=_ => unknown)
        };
      List.fold2_exn(ps, parts, ~init=env, ~f=bind);
    | ListLit(ps) =>
      List.fold(ps, ~init=env, ~f=(env, p) => bind(env, p, elem(had)))
    | Cons(hd, tl) => bind(bind(env, hd, elem(had)), tl, had)
    | Ap(ctr, p) =>
      let payload =
        switch (Pat.ctr_name(ctr), Typ.term_of(had)) {
        | (Some(name), Sum(entries)) =>
          switch (ConstructorMap.get_entry(name, entries)) {
          | Some(Some(ty)) => ty
          | Some(None)
          | None => unknown
          }
        | _ => unknown
        };
      bind(env, p, payload);
    /* The others bind nothing. */
    | _ => env
    };
  /* The type `p` casts to whatever it matches. */
  let rec cast_by = (p: Pat.t): Typ.t =>
    switch (p.term) {
    | Asc(_, ty) => ty
    | Parens(p)
    | Projector(_, p) => cast_by(p)
    | TupLabel({ term: Label(l), _ }, p) =>
      TupLabel(Label(l) |> Typ.temp, cast_by(p)) |> Typ.temp
    | Tuple(ps) => Prod(List.map(ps, ~f=cast_by)) |> Typ.temp
    | _ => unknown
    };
  let rec go = (env, e: Exp.t): Typ.t => {
    let go' = go(env);
    let visit = es =>
      List.iter(
        es,
        ~f=e => {
          let _: Typ.t = go'(e);
          ();
        },
      );
    let had: Typ.t =
      switch (e.term) {
      | Atom(a) => Atom(Atom.cls_of_t(a)) |> Typ.temp
      | Var(x) =>
        List.Assoc.find(env, x, ~equal=String.equal)
        |> Option.value_or_thunk(~default=() => builtin(x))
      | ListLit((es, ty)) =>
        let needed = Option.value(ty, ~default=unknown);
        List.iter(es, ~f=e =>
          expect(~what="an element", ~had=go'(e), ~needed)
        );
        List(needed) |> Typ.temp;
      | Cons(hd, tl) =>
        let list = go'(tl);
        expect(
          ~what="the head of a cons",
          ~had=go'(hd),
          ~needed=elem(list),
        );
        list;
      | ListConcat(e1, e2) =>
        let ty = go'(e1);
        expect(~what="the second list", ~had=go'(e2), ~needed=ty);
        ty;
      | Tuple(es) => Prod(List.map(es, ~f=go')) |> Typ.temp
      | TupLabel({ term: Label(l), _ }, e) =>
        TupLabel(Label(l) |> Typ.temp, go'(e)) |> Typ.temp
      /* The cast is of its argument too. */
      | Asc({ term: Constructor(_), _ }, { term: Arrow(_), _ } as ty) => ty
      | Asc(e, ty) =>
        visit([e]);
        ty;
      | Constructor(_, Some(Some({ term: Arrow(needed, _), _ } as ty))) =>
        expect(~what="a constructor's argument", ~had=unknown, ~needed);
        ty;
      | Constructor(_, Some(Some(ty))) => ty
      | Ap(_, { term: Constructor(_, Some(Some(ty))), _ }, arg) =>
        switch (Typ.term_of(ty)) {
        | Arrow(needed, sum) =>
          expect(
            ~what="the argument of a constructor",
            ~had=go'(arg),
            ~needed,
          );
          sum;
        | _ => unknown
        }
      | Ap(_, { term: Var(f), _ }, arg)
          when !List.Assoc.mem(env, f, ~equal=String.equal) && is_custom(f) =>
        visit([arg]);
        recorded(e);
      | Ap(_, f, arg) =>
        visit([arg]);
        result(go'(f));
      | Fun(p, body, _, _) =>
        switch (Statics.Map.lookup_exp(Exp.rep_id(e), info_map)) {
        | Some({ elab_syn_ty: { term: Arrow(needed, _), _ }, ctx, _ })
            when !List.is_empty(Pat.bindings(p)) =>
          expect(
            ~what="a parameter",
            ~had=cast_by(p),
            ~needed=Typ.normalize(ctx, needed),
          )
        /* The body cannot tell what the argument is. */
        | _ => ()
        };
        Arrow(unknown, go(bind(env, p, unknown), body)) |> Typ.temp;
      | Let(p, def, body) =>
        let had = go'(def);
        go(bind(env, p, had), body);
      | FixF(p, def, _) =>
        /* The definition is checked with the types of the variables it is
           to bind, and then against them. */
        let env' = bind(env, p, unknown);
        let had = go(env', def);
        let _: list((string, Typ.t)) = bind(env, p, had);
        had;
      | If(cond, e1, e2) =>
        visit([cond]);
        let ty = go'(e1);
        expect(~what="the second branch", ~had=go'(e2), ~needed=ty);
        ty;
      | Match(scrut, rules) =>
        let had = go'(scrut);
        let tys = List.map(rules, ~f=((p, e)) => go(bind(env, p, had), e));
        List.hd(tys) |> Option.value(~default=unknown);
      | Parens(e)
      | Projector(_, e)
      | Closure(_, e)
      | TyAlias(_, _, e)
      | Use(_, e) => go'(e)
      | Seq(e1, e2) =>
        visit([e1]);
        go'(e2);
      /* The rest is taken at its word. */
      | _ => recorded(e)
      };
    expect(
      ~what=Exp.show_cls(Exp.cls_of_term(e.term)),
      ~had,
      ~needed=recorded(e),
    );
    had;
  };
  let _: Typ.t = go([], elab);
  List.rev(missing^);
};
