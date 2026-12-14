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
  /* A value is named by its binding site (see Typ.bind_var), as a type
     variable is: a type's path root names its binder exactly (`m` in
     `m.T`), so a later `m` cannot capture it. An expression looks a value
     up by its written name. */
  name: TyVar.t,
  id: Id.t,
  typ: TermBase.typ_t,
  custom_statics: option(custom_statics),
};

[@deriving (show({with_path: false}), sexp, yojson)]
type tvar_entry = {
  name: TyVar.t,
  id: Id.t,
  kind,
};

[@deriving (show({with_path: false}), sexp, yojson)]
type entry =
  | VarEntry(var_entry)
  | ConstructorEntry(var_entry)
  | TVarEntry(tvar_entry)
  | LivelitEntry(LivelitCtx.raw_livelit)
  /* Marks the binding [id] of [name] as an implicit instance (see
     Implicits.re); it sits in front of the VarEntry it marks and is
     transparent to every lookup. */
  | ImplicitEntry({
      name: Var.t,
      id: Id.t,
    });

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  use_mode: option(Operators.mode), // None if elaboration has already occurred
  entries: list(entry),
};

let of_entries = (~use_mode=None, entries: list(entry)): t => {
  use_mode,
  entries,
};

let empty: t = of_entries([]);

let extend = (ctx: t, entry): t => {
  ...ctx,
  entries: List.cons(entry, ctx.entries),
};

let extend_tvar = (ctx: t, tvar_entry: tvar_entry): t =>
  extend(ctx, TVarEntry(tvar_entry));

/* Raw: binds the name as given, so an alias bound here captures earlier
   types' references to that name. Bind only a name its binding site
   distinguishes, as Typ.bind_tvar does. */
let extend_alias = (ctx: t, name: TyVar.t, id: Id.t, ty: TermBase.Typ.t): t =>
  extend_tvar(
    ctx,
    {
      name,
      id,
      kind: Singleton(ty),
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
  | TVarEntry({id, _})
  | ImplicitEntry({id, _}) => id
  | LivelitEntry({name, _}) => Id.mk_str(name);

/* The newest value written as [name], as an expression refers to it. */
let lookup_var = (ctx: t, name: string): option(var_entry) =>
  List.find_map(
    ~f=
      fun
      | VarEntry(v) when String.equal(TyVar.written(v.name), name) =>
        Some(v)
      | _ => None,
    ctx.entries,
  );

/* The value bound exactly as [name], as a resolved type names it. */
let lookup_var_named = (ctx: t, name: TyVar.t): option(var_entry) =>
  List.find_map(
    ~f=
      fun
      | VarEntry(v) when TyVar.equal(v.name, name) => Some(v)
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
      | VarEntry(v) when String.equal(TyVar.written(v.name), name) =>
        Some(`Var(v))
      | ConstructorEntry(c) when String.equal(TyVar.written(c.name), name) =>
        Some(`Ctr(c))
      | _ => None,
    ctx.entries,
  );

/* The binding of [name] as a type or a value, as a resolved path root
   (`M` in `M.T`) names it. A binder is named by its binding site, so one
   site's entries are all that have [name]; the newest of them, of either
   kind, is the one in scope. */
let newest_tvar_or_var =
    (ctx: t, name: TyVar.t)
    : option(
        [
          | `TVar(tvar_entry)
          | `Var(var_entry)
        ],
      ) =>
  List.find_map(
    ~f=
      fun
      | TVarEntry(v) when TyVar.equal(v.name, name) => Some(`TVar(v))
      | VarEntry(v) when TyVar.equal(v.name, name) => Some(`Var(v))
      | _ => None,
    ctx.entries,
  );

/* How many binders of types being walked are open in ctx (see
   Typ.open_binder): each is numbered by how many were open before it, so
   the newest has the highest number. */
let open_level = (ctx: t): int =>
  List.find_map(
    ~f=
      fun
      | TVarEntry({name, _}) =>
        switch (TyVar.site(name)) {
        | Some(Opened(n)) => Some(n + 1)
        | Some(Builtin | Binder(_))
        | None => None
        }
      | VarEntry(_)
      | ConstructorEntry(_)
      | LivelitEntry(_)
      | ImplicitEntry(_) => None,
    ctx.entries,
  )
  |> Option.value(~default=0);

/* Mark the innermost binding of [name] as an implicit instance. */
let mark_implicit = (ctx: t, name: Var.t): t =>
  switch (lookup_var(ctx, name)) {
  | Some({id, _}) =>
    extend(
      ctx,
      ImplicitEntry({
        name,
        id,
      }),
    )
  | None => ctx
  };

/* The implicit instances in scope, innermost first: the marked bindings
   whose name still resolves to the marked entry (a later ordinary binding
   of the same name shadows the instance). */
let implicit_instances = (ctx: t): list(var_entry) =>
  ctx.entries
  |> List.filter_map(
       ~f=
         fun
         | ImplicitEntry({name, id}) => Some((name, id))
         | _ => None,
     )
  |> List.fold_left(
       ~f=
         (acc, (name, id)) =>
           List.Assoc.mem(acc, name, ~equal=String.equal)
             ? acc : acc @ [(name, id)],
       ~init=[],
     )
  |> List.filter_map(~f=((name, id)) =>
       switch (lookup_var(ctx, name)) {
       | Some(v) when Id.equal(v.id, id) => Some(v)
       | _ => None
       }
     );

let lookup_ctr = (ctx: t, name: string): option(var_entry) =>
  List.find_map(
    ~f=
      fun
      | ConstructorEntry(t) when String.equal(TyVar.written(t.name), name) =>
        Some(t)
      | _ => None,
    ctx.entries,
  );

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

let add_ctrs = (ctx: t, name: TyVar.t, ctrs: TermBase.Typ.sum_map): t => {
  ...ctx,
  entries:
    List.filter_map(
      ~f=
        fun
        | ConstructorMap.Variant(ctr, ann, typ) => {
            let ctr_id = List.hd_exn(ann.ids);
            Some(
              ConstructorEntry({
                name: TyVar.of_written(ctr),
                id: ctr_id,
                typ:
                  switch (typ) {
                  | None => (Var(name): TermBase.typ_term) |> IdTagged.fresh
                  | Some(typ) =>
                    (
                      Arrow(
                        typ,
                        (Var(name): TermBase.typ_term) |> IdTagged.fresh,
                      ): TermBase.typ_term
                    )
                    |> IdTagged.fresh
                  },
                custom_statics: None,
              }),
            );
          }
        | ConstructorMap.BadEntry(_) => None,
      ctrs,
    )
    @ ctx.entries,
};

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

/* Removes shadowed variables from the context. A type variable is shadowed
   by a later one with the same written name, whatever site binds it. */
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
               let name = TyVar.written(name);
               Set.mem(term_set, name)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], Set.add(term_set, name), typ_set);
             | TVarEntry({name, _}) =>
               let written = TyVar.written(name);
               Set.mem(typ_set, written)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], term_set, Set.add(typ_set, written));
             | LivelitEntry({name, _}) =>
               Set.mem(term_set, name)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], Set.add(term_set, name), typ_set)
             /* A marker binds nothing; implicit_instances re-checks that the
                binding it marks is still the visible one. */
             | ImplicitEntry(_) => ([entry, ...ctx], term_set, typ_set)
             }
           },
         ~init=([], String.Set.empty, String.Set.empty),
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
               | LivelitEntry({name, _})
               | ImplicitEntry({name, _}) => name
               | VarEntry({name, _})
               | ConstructorEntry({name, _})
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
