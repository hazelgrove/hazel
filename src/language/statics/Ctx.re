open Util;

[@deriving (show({with_path: false}), sexp, yojson)]
type custom_statics =
  | ToLvs
  | ProjectLabels
  | OmitLabels
  | OmitAllLabels
  | GroupByLabel
  | SelectLabels;

[@deriving (show({with_path: false}), sexp, yojson)]
type kind =
  | Singleton(TermBase.typ_t)
  | Abstract;

[@deriving (show({with_path: false}), sexp, yojson)]
type var_entry = {
  name: Var.t,
  id: Id.t,
  typ: TermBase.typ_t,
  custom_statics: option(custom_statics),
};

[@deriving (show({with_path: false}), sexp, yojson)]
type tvar_entry = {
  name: TyVar.t,
  id: Id.t,
  kind,
  typ_kind: TypKind.t,
};

type node_or_list =
  | Node(Virtual_dom.Vdom.Node.t)
  | List(list(Virtual_dom.Vdom.Node.t));

[@deriving (show({with_path: false}), sexp, yojson)]
type entry =
  | VarEntry(var_entry)
  | ConstructorEntry(var_entry)
  | TVarEntry(tvar_entry)
  | LivelitEntry(LivelitCtx.raw_livelit);

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  use_mode: option(Operators.mode), // None if elaboration has already occurred
  entries: list(entry),
};

let empty: t = {
  use_mode: None,
  entries: [],
};

let extend = (ctx: t, entry): t => {
  ...ctx,
  entries: List.cons(entry, ctx.entries),
};

let extend_tvar = (ctx: t, tvar_entry: tvar_entry): t =>
  extend(ctx, TVarEntry(tvar_entry));

/* Raw: binds the name as given, so an alias bound here captures earlier
   types' references to its name. Statics binds a written binder through
   Typ.bind_tvar, which renames it apart first, and a module's name through
   Typ.extend_alias. */
let extend_alias =
    (
      ctx: t,
      name: TyVar.t,
      id: Id.t,
      ~typ_kind=TypKind.Type,
      ty: TermBase.Typ.t,
    )
    : t =>
  extend_tvar(
    ctx,
    {
      name,
      id,
      kind: Singleton(ty),
      typ_kind,
    },
  );

let lookup_tvar = (ctx: t, name: TyVar.t): option(kind) =>
  List.find_map(
    ~f=
      fun
      | TVarEntry(v) when TyVar.equal(v.name, name) => Some(v.kind)
      | _ => None,
    ctx.entries,
  );

let lookup_tvar_typ_kind = (ctx: t, name: TyVar.t): option(TypKind.t) =>
  List.find_map(
    ~f=
      fun
      | TVarEntry(v) when TyVar.equal(v.name, name) => Some(v.typ_kind)
      | _ => None,
    ctx.entries,
  );

let lookup_tvar_id = (ctx: t, name: TyVar.t): option(Id.t) =>
  List.find_map(
    ~f=
      fun
      | TVarEntry(v) when TyVar.equal(v.name, name) => Some(v.id)
      | _ => None,
    ctx.entries,
  );

let lookup_livelit = (ctx: t, name: string): option(LivelitCtx.raw_livelit) =>
  List.find_map(
    ~f=
      fun
      | LivelitEntry(v) when String.equal(v.name, name) => Some(v)
      | _ => None,
    ctx.entries,
  );

let get_id: entry => Id.t =
  fun
  | VarEntry({id, _})
  | ConstructorEntry({id, _})
  | TVarEntry({id, _}) => id
  | LivelitEntry({name, _}) => Id.mk_str(name);

let lookup_var = (ctx: t, name: string): option(var_entry) =>
  List.find_map(
    ~f=
      fun
      | VarEntry(v) when String.equal(v.name, name) => Some(v)
      | _ => None,
    ctx.entries,
  );

/* the NEWEST binding of a capitalized name, whichever kind: a module (or
   any variable) bound after a constructor of the same name shadows it
   lexically, as any later binding shadows an earlier one */
let newest_var_or_ctr =
    (ctx: t, name: string)
    : option(
        [
          | `Var(var_entry)
          | `Ctr(var_entry)
        ],
      ) =>
  List.find_map(
    ~f=
      fun
      | VarEntry(v) when String.equal(v.name, name) => Some(`Var(v))
      | ConstructorEntry(c) when String.equal(c.name, name) => Some(`Ctr(c))
      | _ => None,
    ctx.entries,
  );

let lookup_ctr = (ctx: t, name: string): option(var_entry) =>
  List.find_map(
    ~f=
      fun
      | ConstructorEntry(t) when String.equal(t.name, name) => Some(t)
      | _ => None,
    ctx.entries,
  );

/* All constructor entries with a given name, innermost first.
   Multiple sum types in scope can declare a constructor of the same
   name — `lookup_ctr` returns just the innermost one (its OCaml-style
   shadowing semantics), while this helper exposes every candidate so
   higher-level code can disambiguate (typically by analysis type). */
let lookup_ctrs = (ctx: t, name: string): list(var_entry) =>
  List.filter_map(
    ~f=
      fun
      | ConstructorEntry(t) when String.equal(t.name, name) => Some(t)
      | _ => None,
    ctx.entries,
  );

/* Walk `ty` past `Poly`, `Arrow` outputs, `TypParamAp` callees, and
   `Parens` to the leftmost type-alias name. Used to align a
   constructor schema's result-type head with an analysis target's
   head for type-directed disambiguation. */
let rec result_head_name_of = (ty: TermBase.Typ.t): option(TyVar.t) =>
  switch (ty.term) {
  /* Look-through forms: walk towards the result-type's head. */
  | Poly(_, body) => result_head_name_of(body)
  | Arrow(_, out) => result_head_name_of(out)
  | TypParamAp(callee, _) => result_head_name_of(callee)
  | Parens(inner)
  | Projector(_, inner) => result_head_name_of(inner)
  | Rec(_, body) => result_head_name_of(body)
  | TypAbs(_, body) => result_head_name_of(body)
  /* The leftmost type-alias name — what we want. */
  | Var(name) => Some(name)
  /* Forms that have no head name. Listed explicitly (no `_` wildcard)
     so adding a new `Typ.term` constructor in the future forces this
     code to be revisited. */
  | Atom(_)
  | Unknown(_)
  | DrvQuoteTy(_)
  | List(_)
  | Sum(_)
  | Prod(_)
  | TypTuple(_)
  | Label(_)
  | TupLabel(_, _)
  | ExplicitNonlabel
  | ProdProjection(_, _)
  | ProdExtension(_, _)
  | ProofOf(_)
  | Sig(_) => None
  };

/* Type-directed constructor lookup. When two sum types in scope both
   declare a constructor `B`, plain `lookup_ctr` returns the innermost,
   but the user-visible meaning is determined by the analysis type
   (`ana`): a `B(true) : OneOfThree(_, _, _)` should resolve to
   `OneOfThree`'s `B` even if a more recent `Either`'s `B` is in
   scope. We pick the entry whose schema result-type head matches
   `ana`'s head; if no candidate matches we fall back to the
   innermost. */
let lookup_ctr_for_ana =
    (ctx: t, name: string, ana: option(TermBase.Typ.t)): option(var_entry) => {
  let candidates = lookup_ctrs(ctx, name);
  let target = Option.bind(ana, ~f=result_head_name_of);
  switch (target) {
  | None =>
    switch (candidates) {
    | [hd, ..._] => Some(hd)
    | [] => None
    }
  | Some(target) =>
    let matching =
      List.find(
        ~f=
          (e: var_entry) =>
            Option.equal(
              TyVar.equal,
              result_head_name_of(e.typ),
              Some(target),
            ),
        candidates,
      );
    switch (matching) {
    | Some(_) => matching
    | None =>
      switch (candidates) {
      | [hd, ..._] => Some(hd)
      | [] => None
      }
    };
  };
};

let is_alias = (ctx: t, name: TyVar.t): bool =>
  switch (lookup_tvar(ctx, name)) {
  | Some(Singleton(_)) => true
  | Some(Abstract)
  | None => false
  };

let is_abstract = (ctx: t, name: TyVar.t): bool =>
  switch (lookup_tvar(ctx, name)) {
  | Some(Abstract) => true
  | Some(Singleton(_))
  | None => false
  };

let lookup_alias = (ctx: t, name: TyVar.t): option(TermBase.Typ.t) =>
  switch (lookup_tvar(ctx, name)) {
  | Some(Singleton(ty)) => Some(ty)
  | Some(Abstract) => None
  | None =>
    Some(
      (Unknown(Hole(Invalid(TyVar.written(name)))): TermBase.Typ.term)
      |> IdTagged.fresh,
    )
  };

/* The type a constructor of alias `name` produces: the alias applied
   to its parameters, one application per parameter group, so
   `type Either(a, b) = …` gives `Either(a, b)` and the curried
   `type R = abs e -> abs o -> …` gives `R(e)(o)`. A parameter
   that is not a name (a hole) is applied as an unknown type. */
let result_type_for_params =
    (name: TyVar.t, param_groups: list(list(TermBase.TPat.t)))
    : TermBase.Typ.t => {
  let typ = (term: TermBase.Typ.term) => IdTagged.fresh(term);
  let arg = (param: TermBase.TPat.t) =>
    switch (TermBase.TPat.tyvar_of_utpat(param)) {
    | Some(param_name) => typ(Var(param_name))
    | None => typ(Unknown(Internal))
    };
  List.fold_left(
    ~f=
      (head, group) =>
        switch (group) {
        | [] => head
        | [param] => typ(TypParamAp(head, arg(param)))
        | _ =>
          typ(TypParamAp(head, typ(TypTuple(List.map(~f=arg, group)))))
        },
    ~init=typ(Var(name)),
    param_groups,
  );
};

/* A constructor schema quantifies all of its alias's parameters at once
   (`poly a, b -> …`), so one type application `C@<A, B>` instantiates it
   whether the alias's parameters are one group or curried. */
let quantify_params = (params: list(TermBase.TPat.t), ty: TermBase.Typ.t) =>
  switch (params) {
  | [] => ty
  | [param] => (Poly(param, ty): TermBase.Typ.term) |> IdTagged.fresh
  | _ =>
    let tuple_binder: TermBase.TPat.t =
      (Tuple(params): TermBase.TPat.term) |> IdTagged.fresh;
    (Poly(tuple_binder, ty): TermBase.Typ.term) |> IdTagged.fresh;
  };

let add_ctrs_with_params =
    (
      ctx: t,
      name: TyVar.t,
      param_groups: list(list(TermBase.TPat.t)),
      ctrs: TermBase.Typ.sum_map,
    )
    : t => {
  let result_ty = result_type_for_params(name, param_groups);
  {
    ...ctx,
    entries:
      List.filter_map(
        ~f=
          fun
          | ConstructorMap.Variant(ctr, ann, typ) => {
              let ctr_id = List.hd_exn(ann.ids);
              let typ =
                switch (typ) {
                | None => result_ty
                | Some(typ) =>
                  (Arrow(typ, result_ty): TermBase.Typ.term) |> IdTagged.fresh
                };
              Some(
                ConstructorEntry({
                  name: ctr,
                  id: ctr_id,
                  typ: quantify_params(List.concat(param_groups), typ),
                  custom_statics: None,
                }),
              );
            }
          | ConstructorMap.BadEntry(_) => None,
        ctrs,
      )
      @ ctx.entries,
  };
};

let add_ctrs = (ctx: t, name: TyVar.t, ctrs: TermBase.Typ.sum_map): t =>
  add_ctrs_with_params(ctx, name, [], ctrs);

let set_use_mode = (ctx: t, use_mode: option(Operators.mode)): t => {
  ...ctx,
  use_mode,
};

let subtract_prefix = (ctx: t, prefix_ctx: t): option(t) => {
  // NOTE: does not check that the prefix is an actual prefix
  let prefix_length = List.length(prefix_ctx.entries);
  let ctx_length = List.length(ctx.entries);
  if (prefix_length > ctx_length) {
    None;
  } else {
    Some({
      ...ctx,
      entries:
        List.rev(
          ListUtil.sublist(
            (prefix_length, ctx_length),
            List.rev(ctx.entries),
          ),
        ),
    });
  };
};

let added_bindings = (ctx_after: t, ctx_before: t): t => {
  /* Precondition: new_ctx is old_ctx plus some new bindings */
  let new_count =
    List.length(ctx_after.entries) - List.length(ctx_before.entries);
  switch (ListUtil.split_n_opt(new_count, ctx_after.entries)) {
  | Some((ctx, _)) => {
      ...ctx_after,
      entries: ctx,
    }
  | _ => {
      ...ctx_after,
      entries: [],
    }
  };
};

module VarSet = Stdlib.Set.Make(Var);

/* Removes shadowed variables from the context. A type variable is shadowed
   by a later one with the same written name, renamed apart or not. */
let filter_shadowed = (ctx: t): t => {
  ...ctx,
  entries:
    ctx.entries
    |> List.fold_left(
         ~f=
           ((ctx, term_set, typ_set), entry) => {
             switch (entry) {
             | VarEntry({name, _})
             | ConstructorEntry({name, _}) =>
               VarSet.mem(name, term_set)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], VarSet.add(name, term_set), typ_set)
             | TVarEntry({name, _}) =>
               let written = TyVar.written(name);
               VarSet.mem(written, typ_set)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], term_set, VarSet.add(written, typ_set));
             | LivelitEntry({name, _}) =>
               VarSet.mem(name, term_set)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], VarSet.add(name, term_set), typ_set)
             }
           },
         ~init=([], VarSet.empty, VarSet.empty),
       )
    |> (((ctx, _, _)) => List.rev(ctx)),
};

let filter_stepper_filter_variables = (ctx: t): t => {
  ...ctx,
  entries:
    ctx.entries
    |> List.fold_left(
         ~f=
           (ctx, entry) => {
             let name =
               switch (entry) {
               | VarEntry({name, _})
               | ConstructorEntry({name, _})
               | LivelitEntry({name, _}) => name
               | TVarEntry({name, _}) => TyVar.written(name)
               };
             String.is_prefix(name, ~prefix="$") ? ctx : [entry, ...ctx];
           },
         ~init=[],
       )
    |> List.rev,
};

/* Whether a type variable is written as a base type's name. */
let is_base_typ = (x: TyVar.t): bool =>
  Option.exists(TyVar.as_written(x), ~f=name =>
    List.exists(~f=String.equal(name), Token.base_typs)
  );

let empty_pre_elaboration = {
  use_mode: Some(Operators.default_mode),
  entries: [],
};
let empty_post_elaboration = {
  use_mode: None,
  entries: [],
};

/* The binding (binding site id and name) of `name` in `ctx` */
let binding_of = (ctx: t, name: Var.t): Binding.t =>
  switch (lookup_var(ctx, name)) {
  | Some({id, _}) => {
      id,
      name,
    }
  | _ => {
      id: Id.invalid,
      name,
    }
  };

let get_var_entries = (ctx: t): list(var_entry) =>
  List.filter_map(
    ~f=
      fun
      | VarEntry(v) => Some(v)
      | _ => None,
    ctx.entries,
  );
