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

/* A named fact. Its name shadows only other facts. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type theorem_entry = {
  name: Var.t,
  id: Util.Id.t,
  prop: TermBase.exp_t,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type var_entry = {
  /* A value is named by its binding site (see Typ.bind_var), as a type
     variable is: a type's path root names its binder exactly (`m` in
     `m.T`), so a later `m` cannot capture it. An expression looks a value
     up by its written name. */
  name: TyVar.t,
  /* The binder in the term. A copy has its own [name] but keeps this
     site for paths resolved before substitution. */
  id: Id.t,
  typ: TermBase.typ_t,
  custom_statics: option(custom_statics),
  /* Which thing it is, if that has another name, a first one: after
     `let f = make and module B = A`, f(B) is make(A). What is a thing of its own
     says nothing here ([at] is None), but can say it of its parts: P.I is A after
     `module P = { module I = A }`. The paths can be used where the name can. */
  known: Known.t,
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
  /* Where the program writes the name: a written binder itself, and for one that
     was inserted, the first place in the annotation it was inserted for
     (IdTagged.place). None for a builtin. It is for showing the variable, and
     says nothing of what it is. */
  written_at: option(Id.t),
  kind,
  typ_kind: TypKind.t,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry =
  | VarEntry(var_entry)
  | ConstructorEntry(var_entry)
  | TVarEntry(tvar_entry)
  | LivelitEntry(LivelitCtx.raw_livelit)
  | TheoremEntry(theorem_entry);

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

/* A written name is indexed once, for both expressions and paths. */
type named = {
  /* All the types and values that a path can start at, newest first.
     A type is also indexed by what the term calls it. */
  roots: list(entry),
  var: option(var_entry),
  /* All of them, the newest first. */
  ctrs: list(var_entry),
  ctr_is_newest: bool,
};

/* The newest entry of each name among some entries. */
type names = {
  written: Maps.StringMap.t(named),
  /* Builtin and local sites are disjoint keys. Keep the builtin index
     separate so adding prelude aliases cannot deepen local lookups. */
  builtin_types: TyVarMap.t(tvar_entry),
  tvars: TyVarMap.t(tvar_entry),
  /* By what a term calls the variable (in_term). */
  tvars_in_term: TyVarMap.t(tvar_entry),
  livelits: Maps.StringMap.t(LivelitCtx.raw_livelit),
  /* These entries from the newest on that a type can name (see the function
     below). */
  type_scope: list(entry),
  /* From the newest binding that can affect a normal form. */
  normal_scope: list(entry),
  /* These entries from the newest that binds a type or a value as this very name,
     and how many they are. */
  bound_at: TyVarMap.t((int, list(entry))),
  depth: int,
};

type t = {
  use_mode: option(Operators.mode), // None if elaboration has already occurred
  entries: list(entry), // the newest first
  size: int, // how many entries
  type_items: list(string),
};

let empty: t = {
  use_mode: None,
  entries: [],
  size: 0,
  type_items: [],
};

let extend = (ctx: t, entry): t => {
  ...ctx,
  entries: [entry, ...ctx.entries],
  size: ctx.size + 1,
};

let of_entries = (~use_mode=None, entries: list(entry)): t => {
  use_mode,
  entries,
  size: List.length(entries),
  type_items: [],
};

let no_names: names = {
  written: Maps.StringMap.empty,
  builtin_types: TyVarMap.empty,
  tvars: TyVarMap.empty,
  tvars_in_term: TyVarMap.empty,
  livelits: Maps.StringMap.empty,
  type_scope: [],
  normal_scope: [],
  bound_at: TyVarMap.empty,
  depth: 0,
};

/* Whether a value of type [ty] may be a module, as far as the form of [ty]
   tells. A name can stand for the type of one, and `?` can be one. */
let rec may_be_module = (ty: TermBase.typ_t): bool =>
  switch (TermBase.Typ.written_term(ty)) {
  | Parens(ty)
  | Projector(_, ty)
  | Rec(_, ty) => may_be_module(ty)
  | Unknown(_)
  | Var(_)
  | Sig(_)
  | TypParamAp(_)
  | Path(_)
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
  | TypTuple(_) => false
  };

/* An expression in a type can also use the result of applying
   a function, possibly more than once, to supply a module. */
let rec may_supply_module = (ty: TermBase.typ_t) =>
  switch (TermBase.Typ.written_term(ty)) {
  | Parens(ty)
  | Projector(_, ty)
  | Rec(_, ty)
  | Arrow(_, ty)
  | Poly(_, ty) => may_supply_module(ty)
  | _ => may_be_module(ty)
  };

let unbound = {
  var: None,
  ctrs: [],
  ctr_is_newest: false,
  roots: [],
};

let add_name = (~entries, entry: entry, names: names): names => {
  let depth = names.depth + 1;
  let bound_at = name =>
    TyVarMap.set(names.bound_at, ~key=name, ~data=(depth, entries));
  let update = (index, name, f) =>
    Maps.StringMap.update_and_return(index, TyVar.written(name), ~f=previous =>
      f(Option.value(previous, ~default=unbound))
    );
  let root = named => {
    ...named,
    roots: [entry, ...named.roots],
  };
  switch (entry) {
  | VarEntry(v) =>
    let (named, written) =
      update(names.written, v.name, named =>
        switch (TyVar.site(v.name)) {
        /* Only a path can refer to this binding. */
        | Some(PathRoot(_)) => root(named)
        | Some(Builtin | Binder(_))
        | None => {
            ...root(named),
            var: Some(v),
            ctr_is_newest: false,
          }
        }
      );
    /* Any value can be named in a path, even an ill-typed one. After
       resolution it can affect a normal form only if it could supply
       a module or the newly indexed root hides another. */
    let shadows =
      switch (named.roots) {
      | [_, _, ..._] => true
      | _ => false
      };
    {
      ...names,
      written,
      type_scope: entries,
      normal_scope:
        shadows || may_supply_module(v.typ) ? entries : names.normal_scope,
      bound_at: bound_at(v.name),
      depth,
    };
  | ConstructorEntry(c) =>
    let (_, written) =
      update(names.written, c.name, named =>
        {
          ...named,
          ctrs: [c, ...named.ctrs],
          ctr_is_newest: true,
        }
      );
    {
      ...names,
      written,
      depth,
    };
  | TVarEntry(v) =>
    let (_, written) = update(names.written, v.name, root);
    let (tvars, builtin_types) =
      switch (TyVar.site(v.name)) {
      | Some(Builtin) => (
          names.tvars,
          TyVarMap.set(names.builtin_types, ~key=v.name, ~data=v),
        )
      | Some(Binder(_) | PathRoot(_))
      | None => (
          TyVarMap.set(names.tvars, ~key=v.name, ~data=v),
          names.builtin_types,
        )
      };
    {
      ...names,
      written:
        String.equal(TyVar.written(v.name), TyVar.written(v.in_term))
          ? written : snd(update(written, v.in_term, root)),
      tvars,
      builtin_types,
      tvars_in_term:
        TyVarMap.set(names.tvars_in_term, ~key=v.in_term, ~data=v),
      type_scope: entries,
      normal_scope: entries,
      bound_at: bound_at(v.name),
      depth,
    };
  | TheoremEntry(_) => {
      ...names,
      depth,
    }
  | LivelitEntry(l) => {
      ...names,
      livelits: Maps.StringMap.set(names.livelits, ~key=l.name, ~data=l),
      depth,
    }
  };
};

/* Start at the nearest known suffix, which can be a whole program
   away. Both building the index and replacing a context's tail need the
   intervening entries in order from oldest to newest. */
let fold_prefix = (~known, ~empty, ~f, entries) => {
  let rec collect = (pending, entries) =>
    switch (known(entries), entries) {
    | (Some(answer), _) => List.fold(pending, ~init=answer, ~f)
    | (None, []) => List.fold(pending, ~init=empty, ~f)
    | (None, [e, ...rest]) => collect([(entries, e), ...pending], rest)
    };
  collect([], entries);
};

/* The names of some entries, made when a lookup first asks for them, from those
   of all but the newest. A ctx nobody looks up in costs nothing, and those that
   extend one list share its names, for as long as it is in use.

   Outside the ctx, because a ctx is part of the key by which Statics.mk
   remembers its answers, under polymorphic compare: what depends on the lookups
   made so far must not be in it. */
let names_of_list = ObjectTable.create();
let names_of = entries =>
  fold_prefix(
    ~known=ObjectTable.find(names_of_list),
    ~empty=no_names,
    ~f=
      (names, (entries, entry)) => {
        let names = add_name(~entries, entry, names);
        ObjectTable.set(names_of_list, entries, names);
        names;
      },
    entries,
  );
let names = (ctx: t): names => names_of(ctx.entries);

/* A ctx is written as its entries, without the size. */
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

let extend_theorem = (ctx: t, thm_entry: theorem_entry): t =>
  extend(ctx, TheoremEntry(thm_entry));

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
      written_at: IdTagged.place_of_id(id),
      kind: Singleton(ty),
      typ_kind,
    },
  );

let lookup_tvar_entry = (ctx: t, name: TyVar.t): option(tvar_entry) => {
  let index = names(ctx);
  let types =
    switch (TyVar.site(name)) {
    | Some(Builtin) => index.builtin_types
    | Some(Binder(_) | PathRoot(_))
    | None => index.tvars
    };
  TyVarMap.find(types, name);
};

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
  TyVarMap.find(names(ctx).tvars_in_term, x) |> Option.map(~f=v => v.name);

let lookup_named = (ctx: t, name: string): option(named) =>
  Maps.StringMap.find(names(ctx).written, name);

/* The newest of the types and values written as [written] for which [entry]
   answers. */
let newest_root =
    (~entry: entry => option('a), ctx: t, written: string): option('a) =>
  lookup_named(ctx, written)
  |> Option.bind(~f=named => List.find_map(named.roots, ~f=entry));

/* The type that would be read if [written] were displayed as a type
   name by itself, even if a value of that name is newer. */
let lookup_tvar_as_written = (ctx: t, written: string): option(TyVar.t) =>
  newest_root(
    ~entry=
      fun
      | TVarEntry({ name, _ })
          when String.equal(TyVar.written(name), written) =>
        Some(name)
      | TVarEntry(_)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TheoremEntry(_)
      | LivelitEntry(_) => None,
    ctx,
    written,
  );

let lookup_livelit = (ctx: t, name: string): option(LivelitCtx.raw_livelit) =>
  Maps.StringMap.find(names(ctx).livelits, name);

let get_id: entry => Id.t =
  fun
  | VarEntry({ id, _ })
  | ConstructorEntry({ id, _ })
  | TheoremEntry({ id, _ })
  | TVarEntry({ id, _ }) => id
  | LivelitEntry({ name, _ }) => Id.mk_str(name);

/* The newest value written as [name], as an expression refers to it. */
let lookup_var = (ctx: t, name: string): option(var_entry) =>
  Option.bind(lookup_named(ctx, name), ~f=({ var, _ }) => var);

/* A preceding item of a partly evaluated module is still available
   in type paths, even after substitution removed its expression binding. */
let lookup_module_root = (ctx: t, written: string): option(var_entry) =>
  newest_root(
    ~entry=
      fun
      | VarEntry(v) => Some(v)
      | TVarEntry(_)
      | ConstructorEntry(_)
      | TheoremEntry(_)
      | LivelitEntry(_) => None,
    ctx,
    written,
  );

/* A path already resolved before evaluation must follow its own
   binder into a copy, even past a different binder spelled the same. */
let lookup_root_in_term = (ctx: t, x: TyVar.t): option(TyVar.t) =>
  switch (TyVar.site(x)) {
  | None =>
    Option.bind(TyVar.as_written(x), ~f=written =>
      Option.map(lookup_module_root(ctx, written), ~f=v => v.name)
    )
  | Some(Binder(id)) =>
    newest_root(
      ~entry=
        fun
        | VarEntry(v) when Id.equal(id, v.id) => Some(v.name)
        | _ => None,
      ctx,
      TyVar.written(x),
    )
  | Some(PathRoot(_) | Builtin) => None
  };

/* The value bound exactly as [name], as a resolved type names it. */
let lookup_var_named = (ctx: t, name: TyVar.t): option(var_entry) => {
  let entry =
    fun
    | VarEntry(v) when TyVar.equal(v.name, name) => Some(v)
    | VarEntry(_)
    | ConstructorEntry(_)
    | TVarEntry(_)
    | TheoremEntry(_)
    | LivelitEntry(_) => None;
  newest_root(~entry, ctx, TyVar.written(name));
};

let lookup_value = (ctx: t, name: string): option(value) =>
  switch (lookup_named(ctx, name)) {
  | Some({ ctrs: [c, ..._], ctr_is_newest: true, _ }) =>
    Some(Constructor(c))
  | Some({ var, _ }) => Option.map(var, ~f=v => Variable(v))
  | None => None
  };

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
    | TheoremEntry(_)
    | LivelitEntry(_) => None;
  newest_root(~entry, ctx, TyVar.written(name));
};

/* All constructor entries with a given name, innermost first.
   Multiple sum types in scope can declare a constructor of the same
   name — `lookup_ctr` returns just the innermost one (its OCaml-style
   shadowing semantics), while this helper exposes every candidate so
   higher-level code can disambiguate (typically by analysis type). */
let lookup_ctrs = (ctx: t, name: string): list(var_entry) =>
  switch (lookup_named(ctx, name)) {
  | Some({ ctrs, _ }) => ctrs
  | None => []
  };

let lookup_ctr = (ctx: t, name: string): option(var_entry) =>
  List.hd(lookup_ctrs(ctx, name));

/* Walk `ty` past `Poly`, `Arrow` outputs, `TypParamAp` callees, and
   `Parens` to the leftmost type-alias name. Used to align a
   constructor schema's result-type head with an analysis target's
   head for type-directed disambiguation. */
let rec result_head_name_of = (ty: TermBase.Typ.t): option(TyVar.t) =>
  switch (TermBase.Typ.written_term(ty)) {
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
  | Path(_)
  | ProdProjection(_, _)
  | ProdExtension(_, _)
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
          TVarEntry({ id, _ }) |
          TheoremEntry({ id, _ }),
          ..._,
        ] =>
        Id.hash(id)
      | [LivelitEntry({ name, _ }), ..._] => String.hash(name);
  });

/* The entries of ctx from the newest on that a type can name, a type or a module
   that a path starts at. What a type means in ctx depends on no others, so two
   ctxs for which this is one object read every type alike. */
let type_scope = (ctx: t): list(entry) => names(ctx).type_scope;
let scope_of = (ctx: t, xs: list(TyVar.t)): list(entry) => {
  let { bound_at, _ } = names(ctx);
  List.fold(xs, ~init=(0, []), ~f=((depth, _) as newest, x) =>
    switch (TyVarMap.find(bound_at, x)) {
    | Some((d, _) as at) when d > depth => at
    | Some(_)
    | None => newest
    }
  )
  |> snd;
};
let normal_scope = (ctx: t): list(entry) => names(ctx).normal_scope;

/* Replace the physical tail [from] with [onto]. If we reach [preserve]
   first, leave that tail alone. Other contexts give None. Memoizing
   rebuilt prefixes shares work across the entire analyzed subtree. */
let retail = (~from: t, ~onto: t, ~preserve=?, ()): (t => option(t)) => {
  let memo = PhysEntries.create(64);
  Option.iter(preserve, ~f=(outer: t) =>
    PhysEntries.add(memo, outer.entries, Some(outer))
  );
  let go = entries =>
    fold_prefix(
      ~known=
        entries =>
          phys_equal(entries, from.entries)
            ? Some(Some(onto)) : PhysEntries.find_opt(memo, entries),
      ~empty=None,
      ~f=
        (ctx, (entries, e)) => {
          let result = Option.map(ctx, ~f=extend(_, e));
          PhysEntries.add(memo, entries, result);
          result;
        },
      entries,
    );
  ctx =>
    Option.map(go(ctx.entries), ~f=rebuilt =>
      {
        ...ctx,
        entries: rebuilt.entries,
        size: rebuilt.size,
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
    Some(TermBase.Typ.fresh(Unknown(Hole(Invalid(TyVar.written(name))))))
  };

/* The type a constructor of a family produces: the family applied
   to its parameters, one application per parameter group, so
   `type Either(a, b) = …` gives `Either(a, b)` and the curried
   `type R = abs e -> abs o -> …` gives `R(e)(o)`. A parameter
   that is not a name (a hole) is applied as an unknown type. */
let result_type_for_params =
    (head: TermBase.Typ.t, param_groups: list(list(TermBase.TPat.t)))
    : TermBase.Typ.t => {
  let typ = TermBase.Typ.fresh;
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
    ~init=head,
    param_groups,
  );
};

/* A constructor schema quantifies all of its alias's parameters at once
   (`poly a, b -> …`), so one type application `C@<A, B>` instantiates it
   whether the alias's parameters are one group or curried. */
let quantify_params = (params: list(TermBase.TPat.t), ty: TermBase.Typ.t) =>
  switch (params) {
  | [] => ty
  | [param] => (Poly(param, ty): TermBase.Typ.term) |> TermBase.Typ.fresh
  | [_, _, ..._] =>
    let tuple_binder: TermBase.TPat.t =
      (Tuple(params): TermBase.TPat.term) |> IdTagged.fresh;
    (Poly(tuple_binder, ty): TermBase.Typ.term) |> TermBase.Typ.fresh;
  };

let constructor_schema = (head, param_groups) => {
  let result_ty = result_type_for_params(head, param_groups);
  let params = List.concat(param_groups);
  payload => {
    let typ =
      switch (payload) {
      | None => result_ty
      | Some(typ) =>
        (Arrow(typ, result_ty): TermBase.Typ.term) |> TermBase.Typ.fresh
      };
    quantify_params(params, typ);
  };
};

let add_ctrs_with_params =
    (
      ctx: t,
      name: TyVar.t,
      param_groups: list(list(TermBase.TPat.t)),
      ctrs: TermBase.Typ.sum_map,
    )
    : t => {
  let schema =
    constructor_schema(TermBase.Typ.fresh(Var(name)), param_groups);
  /* From the last, so that the first is the newest. */
  List.fold_right(ctrs, ~init=ctx, ~f=(ctr, ctx) =>
    switch (ctr) {
    | ConstructorMap.Variant(ctr, ann, typ) =>
      extend(
        ctx,
        ConstructorEntry({
          name: TyVar.of_written(ctr),
          id: List.hd_exn(ann.ids),
          typ: schema(typ),
          custom_statics: None,
          known: Known.nothing,
        }),
      )
    | ConstructorMap.BadEntry(_) => ctx
    }
  );
};

let note_known = (notes, ctx: t): t => {
  let rec go = (notes, entries) =>
    switch (entries) {
    | [] => []
    | _ when TyVarMap.is_empty(notes) => entries
    | [VarEntry(entry), ...rest] =>
      switch (TyVarMap.find(notes, entry.name)) {
      | Some(known) => [
          VarEntry({
            ...entry,
            known,
          }),
          ...go(TyVarMap.remove(notes, entry.name), rest),
        ]
      | None => [VarEntry(entry), ...go(notes, rest)]
      }
    | [entry, ...rest] => [entry, ...go(notes, rest)]
    };
  {
    ...ctx,
    entries: go(notes, ctx.entries),
  };
};

let shared = (a: t, b: t) =>
  phys_equal(a.entries, b.entries)
  && Poly.equal(a.use_mode, b.use_mode)
  && List.equal(String.equal, a.type_items, b.type_items);

/* What ctx_after has in front of ctx_before. Only the sizes are looked at: that it
   extends ctx_before is for the caller to know. */
let added_bindings = (ctx_after: t, ctx_before: t): t =>
  of_entries(
    ~use_mode=ctx_after.use_mode,
    List.take(ctx_after.entries, ctx_after.size - ctx_before.size),
  );

let same_entries = (a: t, b: t): bool => {
  let same_entry = (e: entry, e': entry) =>
    switch (e) {
    /* A livelit contains functions. Reuse only the very same one. */
    | LivelitEntry(l) =>
      switch (e') {
      | LivelitEntry(r) => phys_equal(l, r)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | TheoremEntry(_) => false
      }
    | VarEntry(_)
    | ConstructorEntry(_)
    | TVarEntry(_)
    | TheoremEntry(_) => Poly.equal(e, e')
    };
  let rec same = (es: list(entry), es': list(entry)) =>
    phys_equal(es, es')
    || (
      switch (es, es') {
      | ([e, ...es], [e', ...es']) => same_entry(e, e') && same(es, es')
      /* Two empty lists already passed the physical equality check. */
      | ([], _)
      | (_, []) => false
      }
    );
  a.size == b.size && same(a.entries, b.entries);
};

/* Removes shadowed variables from the context. A type variable is shadowed
   by a later one with the same written name, whatever site binds it; one no
   term can write is none a program can use. */
let filter_shadowed = (ctx: t): t =>
  ctx.entries
  |> List.fold_left(
       ~f=
         ((ctx, term_set, typ_set, thm_set), entry) => {
           switch (entry) {
           | VarEntry({ name, _ })
               when
                 switch (TyVar.site(name)) {
                 | Some(PathRoot(_)) => true
                 | _ => false
                 } => (
               ctx,
               term_set,
               typ_set,
               thm_set,
             )
           | VarEntry({ name, _ })
           | ConstructorEntry({ name, _ }) =>
             let name = TyVar.written(name);
             Set.mem(term_set, name)
               ? (ctx, term_set, typ_set, thm_set)
               : (
                 [entry, ...ctx],
                 Set.add(term_set, name),
                 typ_set,
                 thm_set,
               );
           | TVarEntry({ name, in_term, _ }) =>
             let written = TyVar.written(name);
             Option.is_none(TyVar.as_written(in_term))
             || Set.mem(typ_set, written)
               ? (ctx, term_set, typ_set, thm_set)
               : (
                 [entry, ...ctx],
                 term_set,
                 Set.add(typ_set, written),
                 thm_set,
               );
           | TheoremEntry({ name, _ }) =>
             Set.mem(thm_set, name)
               ? (ctx, term_set, typ_set, thm_set)
               : (
                 [entry, ...ctx],
                 term_set,
                 typ_set,
                 Set.add(thm_set, name),
               )
           | LivelitEntry({ name, _ }) =>
             Set.mem(term_set, name)
               ? (ctx, term_set, typ_set, thm_set)
               : (
                 [entry, ...ctx],
                 Set.add(term_set, name),
                 typ_set,
                 thm_set,
               )
           }
         },
       ~init=([], String.Set.empty, String.Set.empty, String.Set.empty),
     )
  |> (((ctx, _, _, _)) => List.rev(ctx))
  |> of_entries(~use_mode=ctx.use_mode);

let filter_stepper_filter_variables = (ctx: t): t => {
  /* The stepper's type and its constructors come from the prelude.
     A program can bind even the same written names. */
  let meta = TyVar.at("$Meta", Builtin);
  List.filter(ctx.entries, ~f=entry =>
    switch (entry) {
    | TVarEntry({ name, _ }) => !TyVar.equal(name, meta)
    | ConstructorEntry({ typ, _ }) =>
      !Option.exists(result_head_name_of(typ), ~f=TyVar.equal(meta))
    | VarEntry(_)
    | TheoremEntry(_)
    | LivelitEntry(_) => true
    }
  )
  |> of_entries(~use_mode=ctx.use_mode);
};

/* Whether a type variable is written as a base type's name. */
let is_base_typ = (x: TyVar.t): bool =>
  Option.exists(TyVar.as_written(x), ~f=name =>
    List.mem(Token.base_typs, name, ~equal=String.equal)
  );

/* A free type name in the items can only be one of these if it is
   declared further down. This is for the diagnostic alone. */
let with_type_items = (ctx, names) =>
  switch (names) {
  | [] => ctx
  | [_, ..._] => {
      ...ctx,
      type_items: names @ ctx.type_items,
    }
  };

let at_type_item = (ctx, name) => {
  ...ctx,
  type_items:
    List.filter(ctx.type_items, ~f=other => !String.equal(name, other)),
};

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
      | TheoremEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
  );

let get_theorem_entries = (ctx: t): list(theorem_entry) =>
  List.filter_map(
    ctx.entries,
    ~f=
      fun
      | TheoremEntry(h) => Some(h)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
  );
