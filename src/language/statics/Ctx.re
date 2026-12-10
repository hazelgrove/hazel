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
};

type node_or_list =
  | Node(Virtual_dom.Vdom.Node.t)
  | List(list(Virtual_dom.Vdom.Node.t));

/* The theorem namespace. A theorem entry names a judgment, not a value:
   theorems, axioms, and the hypotheses that `assume`, `have`, `case_eq`
   and `ih_<var>` install. Like the type namespace (`TVarEntry`), it is
   separate from variables: a theorem and a variable of the same name
   don't shadow each other. */
[@deriving (show({with_path: false}), sexp, yojson)]
type theorem_entry = {
  name: Var.t,
  id: Id.t,
  /* The proposition this entry asserts. `None` for the built-in axioms,
     whose statements are rules in `NewAxioms.re` (see
     `Statics.initial_theorems`). */
  prop: option(TermBase.exp_t),
};

[@deriving (show({with_path: false}), sexp, yojson)]
type entry =
  | VarEntry(var_entry)
  | ConstructorEntry(var_entry)
  | TVarEntry(tvar_entry)
  | LivelitEntry(LivelitCtx.raw_livelit)
  | TheoremEntry(theorem_entry);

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

let extend_theorem = (ctx: t, thm_entry: theorem_entry): t =>
  extend(ctx, TheoremEntry(thm_entry));

/* `ctx` without the facts `about` holds of. The built-in axioms state no
   proposition here, so they stay. */
let forget_facts = (about: TermBase.exp_t => bool, ctx: t): t => {
  ...ctx,
  entries:
    List.filter(
      ~f=
        fun
        | TheoremEntry({prop: Some(fact), _}) => !about(fact)
        | TheoremEntry({prop: None, _})
        | VarEntry(_)
        | ConstructorEntry(_)
        | TVarEntry(_)
        | LivelitEntry(_) => true,
      ctx.entries,
    ),
};

/* Raw: binds the name as given, so an alias bound here captures earlier
   types' references to its name. Statics binds a written binder through
   Typ.bind_tvar, which renames it apart first, and a module's name through
   Typ.extend_alias. */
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

let lookup_theorem = (ctx: t, name: Var.t): option(theorem_entry) =>
  List.find_map(
    ~f=
      fun
      | TheoremEntry(h) when String.equal(h.name, name) => Some(h)
      | _ => None,
    ctx.entries,
  );

let get_theorem_entries = (ctx: t): list(theorem_entry) =>
  List.filter_map(
    ~f=
      fun
      | TheoremEntry(h) => Some(h)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );

let get_id: entry => Id.t =
  fun
  | VarEntry({id, _})
  | ConstructorEntry({id, _})
  | TVarEntry({id, _}) => id
  | TheoremEntry({id, _}) => id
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
                name: ctr,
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

module VarSet = Stdlib.Set.Make(Var);

/* Removes shadowed variables from the context. A type variable is shadowed
   by a later one with the same written name, renamed apart or not. */
let filter_shadowed = (ctx: t): t => {
  ...ctx,
  entries:
    ctx.entries
    |> List.fold_left(
         ~f=
           ((ctx, term_set, typ_set, thm_set), entry) => {
             switch (entry) {
             | VarEntry({name, _})
             | ConstructorEntry({name, _}) =>
               VarSet.mem(name, term_set)
                 ? (ctx, term_set, typ_set, thm_set)
                 : (
                   [entry, ...ctx],
                   VarSet.add(name, term_set),
                   typ_set,
                   thm_set,
                 )
             | TVarEntry({name, _}) =>
               let written = TyVar.written(name);
               VarSet.mem(written, typ_set)
                 ? (ctx, term_set, typ_set, thm_set)
                 : (
                   [entry, ...ctx],
                   term_set,
                   VarSet.add(written, typ_set),
                   thm_set,
                 );
             | LivelitEntry({name, _}) =>
               VarSet.mem(name, term_set)
                 ? (ctx, term_set, typ_set, thm_set)
                 : (
                   [entry, ...ctx],
                   VarSet.add(name, term_set),
                   typ_set,
                   thm_set,
                 )
             | TheoremEntry({name, _}) =>
               /* Theorems shadow only other theorems. */
               VarSet.mem(name, thm_set)
                 ? (ctx, term_set, typ_set, thm_set)
                 : (
                   [entry, ...ctx],
                   term_set,
                   typ_set,
                   VarSet.add(name, thm_set),
                 )
             }
           },
         ~init=([], VarSet.empty, VarSet.empty, VarSet.empty),
       )
    |> (((ctx, _, _, _)) => List.rev(ctx)),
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
               | LivelitEntry({name, _})
               | TheoremEntry({name, _}) => name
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
