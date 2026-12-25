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
  /* A value is named by its binding site (see Typ.bind_var), as a type
     variable is: a type's path root names its binder exactly (`m` in
     `m.T`), so a later `m` cannot capture it. An expression looks a value
     up by its written name. */
  name: TyVar.t,
  id: Id.t,
  typ: TermBase.typ_t,
  custom_statics: option(custom_statics),
  /* The module this name is another name for, by its path: `A` after
     `module B = A`, `P.I` after `let b = P.I`. None for a module of its own,
     and for a value that is no module. Written by the module's first name
     (Typ.canonical_path), which is bound where this one is. */
  stands_for: option(TermBase.typ_t),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type tvar_entry = {
  /* What statics calls the variable, by the site that binds it: no other in
     scope has this name. */
  name: TyVar.t,
  /* What the term being read calls it: its binder's name there. A use in the
     term is resolved by this name ([lookup_in_term]). A program's binder has
     the name written; one in a term that elaboration made has the name statics
     gave it, or a renaming. */
  in_term: TyVar.t,
  id: Id.t,
  kind,
  typ_kind: TypKind.t,
};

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
  /* type variables by written name, each with the name it is bound as */
  tvars: Hashtbl.t(string, tvar_entry),
  /* values and constructors by written name, as an expression looks them
     up */
  vars: Hashtbl.t(string, var_entry),
  /* All of a name, the first in front. */
  ctrs: Hashtbl.t(string, list(var_entry)),
};

let tail_index: ref(option(tail_index)) = ref(None);

let index_tail = (tail: list(entry)): unit => {
  let tvars = Hashtbl.create(~size=64, (module String));
  let vars = Hashtbl.create(~size=256, (module String));
  let ctrs = Hashtbl.create(~size=256, (module String));
  /* Core's add keeps an existing binding, so the first (newest) wins. */
  let first = (tbl, key, data) => ignore(Hashtbl.add(tbl, ~key, ~data));
  List.iter(
    ~f=
      fun
      | TVarEntry(v) => first(tvars, TyVar.written(v.name), v)
      | VarEntry(v) => first(vars, TyVar.written(v.name), v)
      | ConstructorEntry(v) => {
          let name = TyVar.written(v.name);
          Hashtbl.update(ctrs, name, ~f=vs =>
            Option.value(vs, ~default=[]) @ [v]
          );
        }
      | LivelitEntry(_) => (),
    tail,
  );
  tail_index :=
    Some({
      tail,
      tvars,
      vars,
      ctrs,
    });
};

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

let lookup_tvar_named = (ctx: t, name: TyVar.t): option(tvar_entry) =>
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
    Hashtbl.find(ix.tvars, TyVar.written(name))
    |> Option.filter(~f=(v: tvar_entry) => TyVar.equal(v.name, name))
  );

let lookup_tvar = (ctx: t, name: TyVar.t): option(kind) =>
  lookup_tvar_named(ctx, name) |> Option.map(~f=(v: tvar_entry) => v.kind);

let lookup_tvar_typ_kind = (ctx: t, name: TyVar.t): option(TypKind.t) =>
  lookup_tvar_named(ctx, name)
  |> Option.map(~f=(v: tvar_entry) => v.typ_kind);

let lookup_tvar_id = (ctx: t, name: TyVar.t): option(Id.t) =>
  lookup_tvar_named(ctx, name) |> Option.map(~f=(v: tvar_entry) => v.id);

/* The variable that [x] refers to, a name in the term being read. A type of
   statics' can hold a name as written beside one bound at a place
   (`poly a, a@id -> ...`), so names that are only written alike do not refer to
   each other. */
let lookup_in_term = (ctx: t, x: TyVar.t): option(TyVar.t) =>
  lookup_first(
    ctx,
    ~entry=
      fun
      | TVarEntry(v) when TyVar.equal(v.in_term, x) => Some(v.name)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~index=ix =>
    Hashtbl.find(ix.tvars, TyVar.written(x))
    |> Option.filter(~f=(v: tvar_entry) => TyVar.equal(v.in_term, x))
    |> Option.map(~f=(v: tvar_entry) => v.name)
  );

/* What the root of a path may be, a name written as [written]: the newest type and
   the newest value of the name ([is_type] and [is_value] say which those are), the
   later one first, unless only the other is one that [leads] on. */
let lookup_root =
    (
      ~leads: entry => bool,
      ~is_type: tvar_entry => bool,
      ~is_value: TyVar.t => bool,
      ctx: t,
      written: string,
    )
    : option(TyVar.t) => {
  let type_ =
    fun
    | TVarEntry(v) as entry when is_type(v) => Some((v.name, entry))
    | VarEntry(_)
    | ConstructorEntry(_)
    | TVarEntry(_)
    | LivelitEntry(_) => None;
  let value =
    fun
    | VarEntry({ name, _ }) as entry when is_value(name) =>
      Some((name, entry))
    | VarEntry(_)
    | ConstructorEntry(_)
    | TVarEntry(_)
    | LivelitEntry(_) => None;
  let first = entry =>
    lookup_first(ctx, ~entry, ~index=ix => {
      /* The index does not say which of a type and a value came first, but
         most names are neither. */
      Hashtbl.mem(ix.tvars, written) || Hashtbl.mem(ix.vars, written)
        ? List.find_map(ix.tail, ~f=entry) : None
    });
  let of_either = entry =>
    switch (type_(entry)) {
    | Some((name, entry)) => Some((name, entry, value))
    | None =>
      value(entry)
      |> Option.map(~f=((name, entry)) => (name, entry, type_))
    };
  switch (first(of_either)) {
  | None => None
  | Some((name, entry, _)) when leads(entry) => Some(name)
  | Some((name, _, of_other)) =>
    switch (first(of_other)) {
    | Some((other, entry)) when leads(entry) => Some(other)
    | Some(_)
    | None => Some(name)
    }
  };
};

let lookup_root_in_term = (~leads, ctx: t, x: TyVar.t): option(TyVar.t) =>
  lookup_root(
    ~leads,
    ~is_type=v => TyVar.equal(v.in_term, x),
    ~is_value=
      name =>
        switch (TyVar.as_written(x)) {
        | Some(written) => String.equal(TyVar.written(name), written)
        | None => TyVar.equal(name, x)
        },
    ctx,
    TyVar.written(x),
  );

let lookup_root_as_written =
    (~leads, ctx: t, written: string): option(TyVar.t) => {
  let is_written = name => String.equal(TyVar.written(name), written);
  lookup_root(
    ~leads,
    ~is_type=v => is_written(v.name),
    ~is_value=is_written,
    ctx,
    written,
  );
};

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

/* Whether an expression finds the binding by [name]. */
let binds_value = (v: var_entry, name: string): bool =>
  String.equal(TyVar.written(v.name), name)
  && (
    switch (TyVar.site(v.name)) {
    | Some(PathRoot(_)) => false
    | Some(Builtin | Binder(_))
    | None => true
    }
  );

/* The newest value written as [name], as an expression refers to it. */
let lookup_var = (ctx: t, name: string): option(var_entry) =>
  lookup_first(
    ctx,
    ~entry=
      fun
      | VarEntry(v) when binds_value(v, name) => Some(v)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~index=ix =>
    Hashtbl.find(ix.vars, name)
  );

/* The value bound exactly as [name], as a resolved type names it. */
let lookup_var_named = (ctx: t, name: TyVar.t): option(var_entry) =>
  lookup_first(
    ctx,
    ~entry=
      fun
      | VarEntry(v) when TyVar.equal(v.name, name) => Some(v)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~index=ix =>
    Hashtbl.find(ix.vars, TyVar.written(name))
    |> Option.filter(~f=(v: var_entry) => TyVar.equal(v.name, name))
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
      | VarEntry(v) when binds_value(v, name) => Some(`Var(v))
      | ConstructorEntry(c) when String.equal(TyVar.written(c.name), name) =>
        Some(`Ctr(c))
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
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
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );

let lookup_ctr = (ctx: t, name: string): option(var_entry) =>
  lookup_first(
    ctx,
    ~entry=
      fun
      | ConstructorEntry(t) when String.equal(TyVar.written(t.name), name) =>
        Some(t)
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
    | (_, [ConstructorEntry(v), ...rest])
        when String.equal(TyVar.written(v.name), name) => [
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
  | Sig(_)
  | TypeMember(_) => None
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
                  name: TyVar.of_written(ctr),
                  id: ctr_id,
                  typ: quantify_params(List.concat(param_groups), typ),
                  custom_statics: None,
                  stands_for: None,
                }),
              );
            }
          | ConstructorMap.BadEntry(_) => None,
        ctrs,
      )
      @ ctx.entries,
  };
};

let note_modules = (notes: list((TyVar.t, TermBase.typ_t)), ctx: t): t => {
  let rec go = (notes, entries) =>
    switch (notes, entries) {
    | ([], _)
    | (_, []) => entries
    | ([_, ..._], [VarEntry(entry), ...rest]) =>
      switch (List.Assoc.find(notes, entry.name, ~equal=TyVar.equal)) {
      | Some(module_) => [
          VarEntry({
            ...entry,
            stands_for: Some(module_),
          }),
          ...go(
               List.Assoc.remove(notes, entry.name, ~equal=TyVar.equal),
               rest,
             ),
        ]
      | None => [VarEntry(entry), ...go(notes, rest)]
      }
    | (
        [_, ..._],
        [
          (ConstructorEntry(_) | TVarEntry(_) | LivelitEntry(_)) as entry,
          ...rest,
        ],
      ) => [
        entry,
        ...go(notes, rest),
      ]
    };
  {
    ...ctx,
    entries: go(notes, ctx.entries),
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

let added_bindings = (ctx_after: t, ctx_before: t): t => {
  /* Precondition: new_ctx is old_ctx plus some new bindings */
  let new_count =
    List.length(ctx_after.entries) - List.length(ctx_before.entries);
  switch (ListUtil.split_n_opt(new_count, ctx_after.entries)) {
  | Some((ctx, _)) => {
      ...ctx_after,
      entries: ctx,
    }
  | None => {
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
             | VarEntry({ name, _ })
             | ConstructorEntry({ name, _ }) =>
               let name = TyVar.written(name);
               Set.mem(term_set, name)
                 ? (ctx, term_set, typ_set)
                 : ([entry, ...ctx], Set.add(term_set, name), typ_set);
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
               | LivelitEntry({ name, _ }) => name
               | VarEntry({ name, _ })
               | ConstructorEntry({ name, _ })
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
