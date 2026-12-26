open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type custom_statics =
  | ToLvs
  | ProjectLabels
  | OmitLabels
  | OmitAllLabels
  | GroupByLabel
  | SelectLabels;

[@deriving (show({ with_path: false }), sexp, yojson)]
type kind =
  | Singleton(TermBase.typ_t)
  | Abstract
  /* No type: a variable that a definition's annotation has, and that the
     `typfun` the definition writes calls by this name instead
     (ImplicitQuantification.call_otherwise). */
  | Called(string);

[@deriving (show({ with_path: false }), sexp, yojson)]
type var_entry = {
  name: Var.t,
  id: Id.t,
  typ: TermBase.typ_t,
  custom_statics: option(custom_statics),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type tvar_entry = {
  /* What statics calls the variable: no other in scope has this name. */
  name: TyVar.t,
  /* What the term being read calls it: its binder's name there. A use in the
     term is resolved by this name ([lookup_in_term]). The two differ where
     statics renamed the binder apart from one in scope; and the name in a term
     may itself be a renaming, where elaboration made the term. */
  in_term: TyVar.t,
  id: Id.t,
  kind,
  typ_kind: TypKind.t,
};

type node_or_list =
  | Node(Virtual_dom.Vdom.Node.t)
  | List(list(Virtual_dom.Vdom.Node.t));

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry =
  | VarEntry(var_entry)
  | ConstructorEntry(var_entry)
  | TVarEntry(tvar_entry)
  | LivelitEntry(LivelitCtx.raw_livelit);

[@deriving (show({ with_path: false }), sexp, yojson)]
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
      in_term: name,
      id,
      kind: Singleton(ty),
      typ_kind,
    },
  );

/* An index of one shared tail of entries: the builtin ctx, which every
 * statics ctx is a user prefix consed onto (Builtins registers it). A
 * lookup scans the prefix and, on reaching that exact list, answers from
 * the index, which holds each name's FIRST entry of each kind (all of them,
 * for constructors) -- what the scan would have found. A ctx not ending in it (Ctx.filter_shadowed
 * builds one, say) is scanned to the end as before. A name that misses (a
 * lookup as a type variable, say, of what turns out to be a variable) used
 * to scan every builtin.
 *
 * INVARIANT: the index is only right because Builtins.ctx_entries is built
 * once, at module initialization, and never changes afterwards; the lookup
 * recognizes it by physical equality. Anything that makes the builtin ctx
 * dynamic (per-project livelits, builtins defined in configuration) must
 * call index_tail again with the new list. */
type tail_index = {
  tail: list(entry),
  tvars: Hashtbl.t(TyVar.t, tvar_entry),
  /* By what a term calls the variable (in_term). */
  tvars_in_term: Hashtbl.t(TyVar.t, tvar_entry),
  vars: Hashtbl.t(string, var_entry),
  /* All of a name, the first in front. */
  ctrs: Hashtbl.t(string, list(var_entry)),
};

let tail_index: ref(option(tail_index)) = ref(None);

let index_tail = (tail: list(entry)): unit => {
  let tvars = Hashtbl.create(~size=64, (module TyVar));
  let tvars_in_term = Hashtbl.create(~size=64, (module TyVar));
  let vars = Hashtbl.create(~size=256, (module String));
  let ctrs = Hashtbl.create(~size=256, (module String));
  /* Core's add keeps an existing binding, so the first (newest) wins. */
  let first = (tbl, key, data) => ignore(Hashtbl.add(tbl, ~key, ~data));
  List.iter(
    ~f=
      fun
      | TVarEntry(v) => {
          first(tvars, v.name, v);
          first(tvars_in_term, v.in_term, v);
        }
      | VarEntry(v) => first(vars, v.name, v)
      | ConstructorEntry(v) =>
        Hashtbl.update(ctrs, v.name, ~f=vs =>
          Option.value(vs, ~default=[]) @ [v]
        )
      | LivelitEntry(_) => (),
    tail,
  );
  tail_index :=
    Some({
      tail,
      tvars,
      tvars_in_term,
      vars,
      ctrs,
    });
};

let is_indexed_tail = (entries: list(entry)): bool =>
  Option.exists(tail_index^, ~f=ix => phys_equal(entries, ix.tail));

/* Whether lookups in CTX reach the indexed tail (for tests). */
let ends_in_indexed_tail = (ctx: t): bool =>
  switch (tail_index^) {
  | None => false
  | Some(ix) =>
    let rec go = entries =>
      phys_equal(entries, ix.tail)
      || (
        switch (entries) {
        | [] => false
        | [_, ...rest] => go(rest)
        }
      );
    go(ctx.entries);
  };

/* The first entry for which ENTRY answers, or the index's answer on
   reaching the indexed tail. Before Builtins registers the tail there is no
   index and this is the plain scan. */
let lookup_first =
    (ctx: t, ~entry: entry => option('a), ~index: tail_index => option('a))
    : option('a) => {
  let ix = tail_index^;
  let rec go = (entries: list(entry)) =>
    switch (ix, entries) {
    | (Some(ix), _) when phys_equal(entries, ix.tail) => index(ix)
    | (_, []) => None
    | (_, [e, ...rest]) =>
      switch (entry(e)) {
      | None => go(rest)
      | Some(_) as found => found
      }
    };
  go(ctx.entries);
};

let lookup_tvar_entry = (ctx: t, name: TyVar.t): option(tvar_entry) =>
  lookup_first(
    ctx,
    ~entry=
      fun
      | TVarEntry(v) when TyVar.equal(v.name, name) => Some(v)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~index=ix =>
    Hashtbl.find(ix.tvars, name)
  );

let lookup_tvar = (ctx: t, name: TyVar.t): option(kind) =>
  Option.map(lookup_tvar_entry(ctx, name), ~f=v => v.kind);

let lookup_tvar_typ_kind = (ctx: t, name: TyVar.t): option(TypKind.t) =>
  Option.map(lookup_tvar_entry(ctx, name), ~f=v => v.typ_kind);

let lookup_tvar_id = (ctx: t, name: TyVar.t): option(Id.t) =>
  Option.map(lookup_tvar_entry(ctx, name), ~f=v => v.id);

let lookup_in_term = (ctx: t, x: TyVar.t): option(TyVar.t) =>
  lookup_first(
    ctx,
    ~entry=
      fun
      | TVarEntry({ name, in_term, _ }) when TyVar.equal(in_term, x) =>
        Some(name)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~index=ix =>
    Hashtbl.find(ix.tvars_in_term, x) |> Option.map(~f=v => v.name)
  );

let lookup_livelit = (ctx: t, name: string): option(LivelitCtx.raw_livelit) =>
  List.find_map(
    ~f=
      fun
      | LivelitEntry(v) when String.equal(v.name, name) => Some(v)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );

let get_id: entry => Id.t =
  fun
  | VarEntry({ id, _ })
  | ConstructorEntry({ id, _ })
  | TVarEntry({ id, _ }) => id
  | LivelitEntry({ name, _ }) => Id.mk_str(name);

let lookup_var = (ctx: t, name: string): option(var_entry) =>
  lookup_first(
    ctx,
    ~entry=
      fun
      | VarEntry(v) when String.equal(v.name, name) => Some(v)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~index=ix =>
    Hashtbl.find(ix.vars, name)
  );

let shadowing_var = (ctx: t, name: string): option(var_entry) =>
  List.find_map(
    ~f=
      fun
      | VarEntry(v) when String.equal(v.name, name) => Some(Some(v))
      | ConstructorEntry(c) when String.equal(c.name, name) => Some(None)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  )
  |> Option.join;

let lookup_ctr = (ctx: t, name: string): option(var_entry) =>
  lookup_first(
    ctx,
    ~entry=
      fun
      | ConstructorEntry(v) when String.equal(v.name, name) => Some(v)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~index=ix =>
    Hashtbl.find(ix.ctrs, name) |> Option.bind(~f=List.hd)
  );

/* All constructor entries with a given name, innermost first.
   Multiple sum types in scope can declare a constructor of the same
   name — `lookup_ctr` returns just the innermost one (its OCaml-style
   shadowing semantics), while this helper exposes every candidate so
   higher-level code can disambiguate (typically by analysis type). */
let lookup_ctrs = (ctx: t, name: string): list(var_entry) => {
  let ix = tail_index^;
  let rec go = (entries: list(entry)) =>
    switch (ix, entries) {
    | (Some(ix), _) when phys_equal(entries, ix.tail) =>
      Hashtbl.find(ix.ctrs, name) |> Option.value(~default=[])
    | (_, []) => []
    | (_, [ConstructorEntry(v), ...rest]) when String.equal(v.name, name) => [
        v,
        ...go(rest),
      ]
    | (
        _,
        [
          VarEntry(_) | ConstructorEntry(_) | TVarEntry(_) | LivelitEntry(_),
          ...rest,
        ],
      ) =>
      go(rest)
    };
  go(ctx.entries);
};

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
  | Deferral
  | ProdProjection(_, _)
  | ProdExtension(_, _)
  | ProofOf(_)
  | Sig(_) => None
  };

/* Physical identity of entry lists, for memo tables keyed by list cells.
   This stays a Stdlib functor table on purpose: Core's Hashtbl keys need a
   total-order compare, and physical equality has none. */
module PhysEntries =
  Stdlib.Hashtbl.Make({
    type t = list(entry);
    let equal = phys_equal;
    /* By the head entry's binding site: cheap, and it never looks into
       types or livelit definitions. */
    let hash: t => int =
      fun
      | [] => 0
      | [
          VarEntry({ id, _ }) | ConstructorEntry({ id, _ }) |
          TVarEntry({ id, _ }),
          ..._,
        ] =>
        Id.hash(id)
      | [LivelitEntry({ name, _ }), ..._] => String.hash(name);
  });

/* The entries of ctx from its newest type entry on. What a type means in ctx
   depends on no others, so two ctxs for which this is one object read every
   type alike. */
let type_scope = (ctx: t): list(entry) => {
  let rec go = entries =>
    switch (entries) {
    | [VarEntry(_) | ConstructorEntry(_) | LivelitEntry(_), ...rest]
        when !is_indexed_tail(entries) =>
      go(rest)
    | [
        VarEntry(_) | ConstructorEntry(_) | LivelitEntry(_) | TVarEntry(_),
        ..._,
      ]
    | [] => entries
    };
  go(ctx.entries);
};

/* [retail(~from, ~onto)] maps a ctx whose entries end in the list FROM
   (physically: a ctx some analysis consed onto it) to the same ctx with
   that tail swapped for ONTO, and anything else to None. It is for
   repairing every ctx of an analyzed subtree at once, so the rebuilt
   prefixes are memoized and shared: mapping them all costs the number of
   distinct prefix cells, not the sum of their lengths. */
let retail = (~from: list(entry), ~onto: list(entry)): (t => option(t)) => {
  let memo = PhysEntries.create(64);
  let rec go = (entries: list(entry)): option(list(entry)) =>
    if (phys_equal(entries, from)) {
      Some(onto);
    } else {
      switch (PhysEntries.find_opt(memo, entries)) {
      | Some(r) => r
      | None =>
        let r =
          switch (entries) {
          | [] => None
          | [e, ...rest] => Option.map(go(rest), ~f=rest => [e, ...rest])
          };
        PhysEntries.add(memo, entries, r);
        r;
      };
    };
  ctx =>
    Option.map(go(ctx.entries), ~f=entries =>
      {
        ...ctx,
        entries,
      }
    );
};

let is_alias = (ctx: t, name: TyVar.t): bool =>
  switch (lookup_tvar(ctx, name)) {
  | Some(Singleton(_)) => true
  | Some(Abstract | Called(_))
  | None => false
  };

let is_abstract = (ctx: t, name: TyVar.t): bool =>
  switch (lookup_tvar(ctx, name)) {
  | Some(Abstract) => true
  | Some(Singleton(_) | Called(_))
  | None => false
  };

let lookup_alias = (ctx: t, name: TyVar.t): option(TermBase.Typ.t) =>
  switch (lookup_tvar(ctx, name)) {
  | Some(Singleton(ty)) => Some(ty)
  | Some(Abstract) => None
  | Some(Called(_))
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
        | [_, _, ..._] =>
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
  | [_, _, ..._] =>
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

/* Entries added_bindings has stepped over looking for the old list, so a
   test can hold its cost to the bindings added (Test_CtxIndex). */
let added_bindings_steps = ref(0);

let added_bindings = (ctx_after: t, ctx_before: t): t => {
  /* Precondition: ctx_after is ctx_before plus some new bindings, in front.
     extend conses onto the old entries, so ctx_after's entries usually end
     in ctx_before's very list: walk to it, in time proportional to the
     bindings added. Do not measure both contexts first: that walks every
     binding in scope, builtins included, and CoCtx.mk comes here at every
     let, so the statics would be quadratic in the number of definitions.
     A context rebuilt rather than extended does not share the old list:
     only then count both lengths and split off the difference. */
  let rec front = (acc, entries) =>
    if (phys_equal(entries, ctx_before.entries)) {
      Some(List.rev(acc));
    } else {
      switch (entries) {
      | [] => None
      | [entry, ...rest] =>
        incr(added_bindings_steps);
        front([entry, ...acc], rest);
      };
    };
  let entries =
    switch (front([], ctx_after.entries)) {
    | Some(entries) => entries
    | None =>
      let new_count =
        List.length(ctx_after.entries) - List.length(ctx_before.entries);
      switch (ListUtil.split_n_opt(new_count, ctx_after.entries)) {
      | Some((entries, _)) => entries
      | None => []
      };
    };
  {
    ...ctx_after,
    entries,
  };
};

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
             | VarEntry({ name, _ })
             | ConstructorEntry({ name, _ }) =>
               Set.mem(term_set, name)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], Set.add(term_set, name), typ_set)
             | TVarEntry({ name, in_term, _ }) =>
               let written = TyVar.written(name);
               Option.is_none(TyVar.as_written(in_term))
               || Set.mem(typ_set, written)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], term_set, Set.add(typ_set, written));
             | LivelitEntry({ name, _ }) =>
               Set.mem(term_set, name)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], Set.add(term_set, name), typ_set)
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
               | VarEntry({ name, _ })
               | ConstructorEntry({ name, _ })
               | LivelitEntry({ name, _ }) => name
               | TVarEntry({ name, _ }) => TyVar.written(name)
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
    List.mem(Token.base_typs, name, ~equal=String.equal)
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
  | Some({ id, _ }) => {
      id,
      name,
    }
  | None => {
      id: Id.invalid,
      name,
    }
  };

let get_var_entries = (ctx: t): list(var_entry) =>
  List.filter_map(
    ~f=
      fun
      | VarEntry(v) => Some(v)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );
