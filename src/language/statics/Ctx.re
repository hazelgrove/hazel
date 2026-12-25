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

module TyVarKey = {
  type t = TyVar.t;
  let sexp_of_t = TyVar.sexp_of_t;
  let t_of_sexp = TyVar.t_of_sexp;
  include (val Comparator.make(~compare=TyVar.compare, ~sexp_of_t));
};
module TyVarMap = Map.Make_tree(TyVarKey);

type value =
  | Variable(var_entry)
  | Constructor(var_entry);

/* What a name is bound to as a term: a variable, constructors, or both. */
type named = {
  var: option(var_entry),
  /* All of them, the newest first. */
  ctrs: list(var_entry),
  ctr_is_newest: bool,
};

/* How many entries a lookup goes through, at most, before it asks for the names
   of the rest (`names_of`). */
let stride = 16;

/* The newest entry of each name among some entries. */
type names = {
  terms: Maps.StringMap.t(named),
  tvars: TyVarMap.t(tvar_entry),
  /* By what a term calls the variable (in_term). */
  tvars_in_term: TyVarMap.t(tvar_entry),
  livelits: Maps.StringMap.t(LivelitCtx.raw_livelit),
  /* The types and values written as a name, all of them, the newest first: what a
     path may start at. A type is also at what a term calls it. */
  roots: Maps.StringMap.t(list(entry)),
  /* These entries from the newest on that a type can name (see the function
     below). */
  type_scope: list(entry),
};

type t = {
  use_mode: option(Operators.mode), // None if elaboration has already occurred
  entries: list(entry), // the newest first
  size: int, // how many entries
  /* How many of the newest a lookup goes through, fewer than a stride. They are
     counted from what the ctx was made of, so that the builtins, which every
     program looks up, are all found by name. */
  recent: int,
};

let empty: t = {
  use_mode: None,
  entries: [],
  size: 0,
  recent: 0,
};

let extend = (ctx: t, entry): t => {
  ...ctx,
  entries: [entry, ...ctx.entries],
  size: ctx.size + 1,
  recent: (ctx.recent + 1) mod stride,
};

let of_entries = (~use_mode=None, entries: list(entry)): t => {
  use_mode,
  entries,
  size: List.length(entries),
  recent: 0,
};

let no_names: names = {
  terms: Maps.StringMap.empty,
  tvars: TyVarMap.empty,
  tvars_in_term: TyVarMap.empty,
  livelits: Maps.StringMap.empty,
  roots: Maps.StringMap.empty,
  type_scope: [],
};

/* Whether a value of type [ty] may be a module, as far as the form of [ty]
   tells. A name may stand for the type of one, and `?` be one: a name, say, that
   a proof's expression binds. */
let rec may_be_module = (ty: TermBase.typ_t): bool =>
  switch (ty.term) {
  | Parens(ty)
  | Projector(_, ty)
  | Rec(_, ty) => may_be_module(ty)
  | Unknown(_)
  | Var(_)
  | Sig(_)
  | TypParamAp(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_) => true
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | Deferral
  | Label(_)
  | Poly(_)
  | TypAbs(_)
  | TypTuple(_)
  | ProofOf(_) => false
  };

/* Whether a type can name the entry: a type, or a module that a path starts
   at. */
let is_in_types: entry => bool =
  fun
  | TVarEntry(_) => true
  | VarEntry({ typ, _ }) => may_be_module(typ)
  | ConstructorEntry(_)
  | LivelitEntry(_) => false;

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

let add_root = (name: TyVar.t, entry: entry, names: names): names => {
  ...names,
  roots:
    Maps.StringMap.add_multi(
      names.roots,
      ~key=TyVar.written(name),
      ~data=entry,
    ),
};

let add_name = (entry: entry, names: names): names => {
  let named = name =>
    Maps.StringMap.find(names.terms, name)
    |> Option.value(
         ~default={
           var: None,
           ctrs: [],
           ctr_is_newest: false,
         },
       );
  switch (entry) {
  | VarEntry(v) =>
    let written = TyVar.written(v.name);
    let names = add_root(v.name, entry, names);
    if (binds_value(v, written)) {
      let data = {
        ...named(written),
        var: Some(v),
        ctr_is_newest: false,
      };
      {
        ...names,
        terms: Maps.StringMap.set(names.terms, ~key=written, ~data),
      };
    } else {
      names;
    };
  | ConstructorEntry(c) =>
    let written = TyVar.written(c.name);
    let { var, ctrs, _ } = named(written);
    let data = {
      var,
      ctrs: [c, ...ctrs],
      ctr_is_newest: true,
    };
    {
      ...names,
      terms: Maps.StringMap.set(names.terms, ~key=written, ~data),
    };
  | TVarEntry(v) =>
    let called =
      String.equal(TyVar.written(v.name), TyVar.written(v.in_term))
        ? [v.name] : [v.name, v.in_term];
    {
      ...
        List.fold(called, ~init=names, ~f=(names, x) =>
          add_root(x, entry, names)
        ),
      tvars: TyVarMap.set(names.tvars, ~key=v.name, ~data=v),
      tvars_in_term:
        TyVarMap.set(names.tvars_in_term, ~key=v.in_term, ~data=v),
    };
  | LivelitEntry(l) => {
      ...names,
      livelits: Maps.StringMap.set(names.livelits, ~key=l.name, ~data=l),
    }
  };
};

/* The names of the entries past the recent ones, made when a lookup first asks
   for them, from those of the list a stride shorter. A ctx nobody looks up in
   costs nothing, and those that extend one list share its names, for as long as
   it is in use.

   Outside the ctx, because a ctx is part of the key by which Statics.mk
   remembers its answers, under polymorphic compare: what depends on the lookups
   made so far must not be in it. */
let names_of_list: PhysMemo.t(list(entry), names) = PhysMemo.create();
let rec names_of = (entries: list(entry)): names =>
  switch (entries) {
  | [] => no_names
  | [_, ..._] =>
    PhysMemo.find_or_add(
      names_of_list,
      entries,
      ~compute=() => {
        let rec add = (entries, left) =>
          switch (entries) {
          | [entry, ...rest] when left > 0 =>
            let names = add_name(entry, add(rest, left - 1));
            is_in_types(entry)
              ? {
                ...names,
                type_scope: entries,
              }
              : names;
          | []
          | [_, ..._] => names_of(entries)
          };
        add(entries, stride);
      },
    )
  };

/* A ctx is written as its entries, without the counts of them. */
module Written = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    use_mode: option(Operators.mode),
    entries: list(entry),
  };
};
let written = ({ use_mode, entries, _ }: t): Written.t => {
  use_mode,
  entries,
};
let of_written = ({ use_mode, entries }: Written.t): t =>
  of_entries(~use_mode, entries);
let pp = (f, ctx) => Written.pp(f, written(ctx));
let show = ctx => Written.show(written(ctx));
let sexp_of_t = ctx => Written.sexp_of_t(written(ctx));
let t_of_sexp = sexp => of_written(Written.t_of_sexp(sexp));
let yojson_of_t = ctx => Written.yojson_of_t(written(ctx));
let t_of_yojson = json => of_written(Written.t_of_yojson(json));

let set_use_mode = (ctx: t, use_mode: option(Operators.mode)): t =>
  phys_equal(ctx.use_mode, use_mode)
    ? ctx
    : {
      ...ctx,
      use_mode,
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

/* The newest entry for which ENTRY answers, or else what OLDER does. */
let lookup_first =
    (ctx: t, ~entry: entry => option('a), ~older: names => option('a))
    : option('a) => {
  let rec go = (entries: list(entry), recent) =>
    switch (entries) {
    | [e, ...rest] when recent > 0 =>
      switch (entry(e)) {
      | None => go(rest, recent - 1)
      | Some(_) as found => found
      }
    | []
    | [_, ..._] => older(names_of(entries))
    };
  go(ctx.entries, ctx.recent);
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
    ~older=names =>
    TyVarMap.find(names.tvars, name)
  );

let lookup_tvar = (ctx: t, name: TyVar.t): option(kind) =>
  Option.map(lookup_tvar_entry(ctx, name), ~f=v => v.kind);

let lookup_tvar_typ_kind = (ctx: t, name: TyVar.t): option(TypKind.t) =>
  Option.map(lookup_tvar_entry(ctx, name), ~f=v => v.typ_kind);

let lookup_tvar_id = (ctx: t, name: TyVar.t): option(Id.t) =>
  Option.map(lookup_tvar_entry(ctx, name), ~f=v => v.id);

/* The variable that [x] refers to, a name in the term being read. A type of
   statics' can hold a name as written beside one bound at a place
   (`poly a, a@id -> ...`), so names that are only written alike do not refer to
   each other. */
let lookup_in_term = (ctx: t, x: TyVar.t): option(TyVar.t) =>
  lookup_first(
    ctx,
    ~entry=
      fun
      | TVarEntry(v) when TyVar.equal(v.in_term, x) => Some(v)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~older=names =>
    TyVarMap.find(names.tvars_in_term, x)
  )
  |> Option.map(~f=v => v.name);

/* The newest of the types and values written as [written] for which [entry]
   answers. */
let older_root =
    (~entry: entry => option('a), written: string, names: names): option('a) =>
  Maps.StringMap.find(names.roots, written)
  |> Option.bind(~f=List.find_map(_, ~f=entry));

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
    lookup_first(ctx, ~entry, ~older=older_root(~entry, written));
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
  lookup_first(
    ctx,
    ~entry=
      fun
      | LivelitEntry(v) when String.equal(v.name, name) => Some(v)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~older=names =>
    Maps.StringMap.find(names.livelits, name)
  );

let get_id: entry => Id.t =
  fun
  | VarEntry({ id, _ })
  | ConstructorEntry({ id, _ })
  | TVarEntry({ id, _ }) => id
  | LivelitEntry({ name, _ }) => Id.mk_str(name);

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
    ~older=names =>
    switch (Maps.StringMap.find(names.terms, name)) {
    | Some({ var, _ }) => var
    | None => None
    }
  );

/* The value bound exactly as [name], as a resolved type names it. */
let lookup_var_named = (ctx: t, name: TyVar.t): option(var_entry) => {
  let entry =
    fun
    | VarEntry(v) when TyVar.equal(v.name, name) => Some(v)
    | VarEntry(_)
    | ConstructorEntry(_)
    | TVarEntry(_)
    | LivelitEntry(_) => None;
  lookup_first(ctx, ~entry, ~older=older_root(~entry, TyVar.written(name)));
};

let lookup_value = (ctx: t, name: string): option(value) =>
  lookup_first(
    ctx,
    ~entry=
      fun
      | VarEntry(v) when binds_value(v, name) => Some(Variable(v))
      | ConstructorEntry(c) when String.equal(TyVar.written(c.name), name) =>
        Some(Constructor(c))
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~older=names =>
    switch (Maps.StringMap.find(names.terms, name)) {
    | Some({ ctrs: [c, ..._], ctr_is_newest: true, _ }) =>
      Some(Constructor(c))
    | Some({ var, _ }) => Option.map(var, ~f=v => Variable(v))
    | None => None
    }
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
      ) => {
  let entry =
    fun
    | TVarEntry(v) when TyVar.equal(v.name, name) => Some(`TVar(v))
    | VarEntry(v) when TyVar.equal(v.name, name) => Some(`Var(v))
    | VarEntry(_)
    | ConstructorEntry(_)
    | TVarEntry(_)
    | LivelitEntry(_) => None;
  lookup_first(ctx, ~entry, ~older=older_root(~entry, TyVar.written(name)));
};

/* All constructor entries with a given name, innermost first.
   Multiple sum types in scope can declare a constructor of the same
   name — `lookup_ctr` returns just the innermost one (its OCaml-style
   shadowing semantics), while this helper exposes every candidate so
   higher-level code can disambiguate (typically by analysis type). */
let lookup_ctrs = (ctx: t, name: string): list(var_entry) => {
  let rec go = (entries: list(entry), recent) =>
    switch (entries) {
    | [ConstructorEntry(v), ...rest]
        when recent > 0 && String.equal(TyVar.written(v.name), name) => [
        v,
        ...go(rest, recent - 1),
      ]
    | [_, ...rest] when recent > 0 => go(rest, recent - 1)
    | []
    | [_, ..._] =>
      switch (Maps.StringMap.find(names_of(entries).terms, name)) {
      | Some({ ctrs, _ }) => ctrs
      | None => []
      }
    };
  go(ctx.entries, ctx.recent);
};

let lookup_ctr = (ctx: t, name: string): option(var_entry) =>
  lookup_first(
    ctx,
    ~entry=
      fun
      | ConstructorEntry(v) when String.equal(TyVar.written(v.name), name) =>
        Some(v)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~older=names =>
    switch (Maps.StringMap.find(names.terms, name)) {
    | Some({ ctrs, _ }) => List.hd(ctrs)
    | None => None
    }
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

/* The entries of ctx from the newest on that a type can name, a type or a module
   that a path starts at. What a type means in ctx depends on no others, so two
   ctxs for which this is one object read every type alike. */
let type_scope = (ctx: t): list(entry) => {
  let rec go = (entries: list(entry), recent) =>
    switch (entries) {
    | [] => entries
    | [entry, ..._] when is_in_types(entry) => entries
    | [_, ...rest] when recent > 0 => go(rest, recent - 1)
    | [_, ..._] => names_of(entries).type_scope
    };
  go(ctx.entries, ctx.recent);
};

/* [retail(~from, ~onto)] maps a ctx that extends FROM (physically: a ctx some
   analysis consed onto its entries) to ONTO extended by the same entries, and
   anything else to None. It is for repairing every ctx of an analyzed subtree
   at once, so the rebuilt ctxs are memoized and shared: mapping them all
   costs the number of distinct prefix cells, not the sum of their lengths. */
let retail = (~from: t, ~onto: t): (t => option(t)) => {
  let memo = PhysEntries.create(64);
  let rec go = (entries: list(entry)): option(t) =>
    if (phys_equal(entries, from.entries)) {
      Some(onto);
    } else {
      switch (PhysEntries.find_opt(memo, entries)) {
      | Some(r) => r
      | None =>
        let r =
          switch (entries) {
          | [] => None
          | [e, ...rest] => Option.map(go(rest), ~f=extend(_, e))
          };
        PhysEntries.add(memo, entries, r);
        r;
      };
    };
  ctx => Option.map(go(ctx.entries), ~f=set_use_mode(_, ctx.use_mode));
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
  /* From the last, so that the first is the newest. */
  List.fold_right(ctrs, ~init=ctx, ~f=(ctr, ctx) =>
    switch (ctr) {
    | ConstructorMap.Variant(ctr, ann, typ) =>
      let typ =
        switch (typ) {
        | None => result_ty
        | Some(typ) =>
          (Arrow(typ, result_ty): TermBase.Typ.term) |> IdTagged.fresh
        };
      extend(
        ctx,
        ConstructorEntry({
          name: TyVar.of_written(ctr),
          id: List.hd_exn(ann.ids),
          typ: quantify_params(List.concat(param_groups), typ),
          custom_statics: None,
          stands_for: None,
        }),
      );
    | ConstructorMap.BadEntry(_) => ctx
    }
  );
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

/* The newest COUNT entries of ctx alone. */
let newest = (ctx: t, count: int): t =>
  of_entries(~use_mode=ctx.use_mode, List.take(ctx.entries, count));

let subtract_prefix = (ctx: t, prefix_ctx: t): option(t) => {
  // NOTE: does not check that the prefix is an actual prefix
  let count = ctx.size - prefix_ctx.size;
  count < 0 ? None : Some(newest(ctx, count));
};

/* Precondition: ctx_after is ctx_before plus some new bindings */
let added_bindings = (ctx_after: t, ctx_before: t): t =>
  newest(ctx_after, ctx_after.size - ctx_before.size);

/* Removes shadowed variables from the context. A type variable is shadowed
   by a later one with the same written name, whatever site binds it; one no
   term can write is none a program can use. */
let filter_shadowed = (ctx: t): t =>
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
  |> (((ctx, _, _)) => List.rev(ctx))
  |> of_entries(~use_mode=ctx.use_mode);

let filter_stepper_filter_variables = (ctx: t): t =>
  List.filter(ctx.entries, ~f=entry =>
    switch (entry) {
    | LivelitEntry({ name, _ }) => !String.is_prefix(name, ~prefix="$")
    | VarEntry({ name, _ })
    | ConstructorEntry({ name, _ })
    | TVarEntry({ name, _ }) =>
      !String.is_prefix(TyVar.written(name), ~prefix="$")
    }
  )
  |> of_entries(~use_mode=ctx.use_mode);

/* Whether a type variable is written as a base type's name. */
let is_base_typ = (x: TyVar.t): bool =>
  Option.exists(TyVar.as_written(x), ~f=name =>
    List.mem(Token.base_typs, name, ~equal=String.equal)
  );

let empty_pre_elaboration =
  set_use_mode(empty, Some(Operators.default_mode));
let empty_post_elaboration = empty;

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
