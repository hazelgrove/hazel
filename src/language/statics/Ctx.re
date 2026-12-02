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
  | Singleton(TermBase.Ty.t)
  | Abstract;

[@deriving (show({with_path: false}), sexp, yojson)]
type var_entry = {
  name: Var.t,
  id: Id.t,
  typ: TermBase.Ty.t,
  custom_statics: option(custom_statics),
};

[@deriving (show({with_path: false}), sexp, yojson)]
type ctr_entry = {
  name: Constructor.t,
  id: Id.t,
  typ: TermBase.Ty.t,
};

[@deriving (show({with_path: false}), sexp, yojson)]
type tvar_entry = {
  name: TypVar.t,
  id: Id.t,
  kind,
};

type node_or_list =
  | Node(Virtual_dom.Vdom.Node.t)
  | List(list(Virtual_dom.Vdom.Node.t));

[@deriving (show({with_path: false}), sexp, yojson)]
type entry =
  | VarEntry(var_entry)
  | ConstructorEntry(ctr_entry)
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

let extend_alias = (ctx: t, name: TypVar.t, id: Id.t, ty: TermBase.Ty.t): t =>
  extend_tvar(
    ctx,
    {
      name,
      id,
      kind: Singleton(ty),
    },
  );

/* Binds [name] to nothing, for a type that binds it */
let extend_dummy_tvar = (ctx: t, name: option(TypVar.t)) =>
  switch (name) {
  | Some(name) =>
    extend_tvar(
      ctx,
      {
        kind: Abstract,
        name,
        id: Id.invalid,
      },
    )
  | None => ctx
  };

let lookup_tvar = (ctx: t, name: TypVar.t): option(kind) =>
  List.find_map(
    ~f=
      fun
      | TVarEntry(v) when TypVar.equal(v.name, name) => Some(v.kind)
      | _ => None,
    ctx.entries,
  );

let lookup_tvar_id = (ctx: t, name: TypVar.t): option(Id.t) =>
  List.find_map(
    ~f=
      fun
      | TVarEntry(v) when TypVar.equal(v.name, name) => Some(v.id)
      | _ => None,
    ctx.entries,
  );

let lookup_livelit =
    (ctx: t, name: LivelitName.t): option(LivelitCtx.raw_livelit) =>
  List.find_map(
    ~f=
      fun
      | LivelitEntry(v) when LivelitName.equal(v.name, name) => Some(v)
      | _ => None,
    ctx.entries,
  );

let get_id: entry => Id.t =
  fun
  | VarEntry({id, _})
  | ConstructorEntry({id, _})
  | TVarEntry({id, _}) => id
  | LivelitEntry({name, _}) => Id.mk_str(LivelitName.to_string(name));

let lookup_var = (ctx: t, name: Var.t): option(var_entry) =>
  List.find_map(
    ~f=
      fun
      | VarEntry(v) when Var.equal(v.name, name) => Some(v)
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
          | `Ctr(ctr_entry)
        ],
      ) =>
  List.find_map(
    ~f=
      fun
      | VarEntry(v) when String.equal(Var.to_string(v.name), name) =>
        Some(`Var(v))
      | ConstructorEntry(c)
          when String.equal(Constructor.to_string(c.name), name) =>
        Some(`Ctr(c))
      | _ => None,
    ctx.entries,
  );

let lookup_ctr = (ctx: t, name: Constructor.t): option(ctr_entry) =>
  List.find_map(
    ~f=
      fun
      | ConstructorEntry(t) when Constructor.equal(t.name, name) => Some(t)
      | _ => None,
    ctx.entries,
  );

let is_alias = (ctx: t, name: TypVar.t): bool =>
  switch (lookup_tvar(ctx, name)) {
  | Some(Singleton(_)) => true
  | Some(Abstract)
  | None => false
  };

let is_abstract = (ctx: t, name: TypVar.t): bool =>
  switch (lookup_tvar(ctx, name)) {
  | Some(Abstract) => true
  | Some(Singleton(_))
  | None => false
  };

let lookup_alias = (ctx: t, name: TypVar.t): option(TermBase.Ty.t) =>
  switch (lookup_tvar(ctx, name)) {
  | Some(Singleton(ty)) => Some(ty)
  | Some(Abstract) => None
  | None =>
    Some(
      (Unknown(Hole(Invalid(TypVar.to_string(name)))): TermBase.Ty.term)
      |> IdTagged.Internal.fresh,
    )
  };

let add_ctrs = (ctx: t, name: TypVar.t, ctrs: TermBase.Ty.sum_map): t => {
  ...ctx,
  entries:
    List.filter_map(
      ~f=
        fun
        | ConstructorMap.Variant(ctr, ann, typ) => {
            let ctr_id = List.hd_exn(ann.ids);
            Some(
              ConstructorEntry({
                name: ctr,
                id: ctr_id,
                typ:
                  switch (typ) {
                  | None =>
                    (Var(name): TermBase.Ty.term) |> IdTagged.Internal.fresh
                  | Some(typ) =>
                    (
                      Arrow(
                        typ,
                        (Var(name): TermBase.Ty.term)
                        |> IdTagged.Internal.fresh,
                      ): TermBase.Ty.term
                    )
                    |> IdTagged.Internal.fresh
                  },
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

/* Names of every kind, as written */
module NameSet = Stdlib.Set.Make(String);

/* Removes shadowed variables from the context */
let filter_shadowed = (ctx: t): t => {
  ...ctx,
  entries:
    ctx.entries
    |> List.fold_left(
         ~f=
           ((ctx, term_set, typ_set), entry) => {
             switch (entry) {
             | VarEntry({name, _}) =>
               let name = Var.to_string(name);
               NameSet.mem(name, term_set)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], NameSet.add(name, term_set), typ_set);
             | ConstructorEntry({name, _}) =>
               let name = Constructor.to_string(name);
               NameSet.mem(name, term_set)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], NameSet.add(name, term_set), typ_set);
             | TVarEntry({name, _}) =>
               let name = TypVar.to_string(name);
               NameSet.mem(name, typ_set)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], term_set, NameSet.add(name, typ_set));
             | LivelitEntry({name, _}) =>
               let name = LivelitName.to_string(name);
               NameSet.mem(name, term_set)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], NameSet.add(name, term_set), typ_set);
             }
           },
         ~init=([], NameSet.empty, NameSet.empty),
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
             switch (entry) {
             | VarEntry({name, _}) =>
               String.is_prefix(Var.to_string(name), ~prefix="$")
                 ? ctx : [entry, ...ctx]
             /* A livelit's name never begins with `$` */
             | LivelitEntry(_) => [entry, ...ctx]
             | TVarEntry({name, _}) =>
               String.is_prefix(TypVar.to_string(name), ~prefix="$")
                 ? ctx : [entry, ...ctx]
             | ConstructorEntry({name, _}) =>
               String.is_prefix(Constructor.to_string(name), ~prefix="$")
                 ? ctx : [entry, ...ctx]
             }
           },
         ~init=[],
       )
    |> List.rev,
};

let is_base_typ = (name: string): bool =>
  List.exists(~f=String.equal(name), Token.base_typs);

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
