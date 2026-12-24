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
  | Abstract;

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

module TyVarKey = {
  type t = TyVar.t;
  let sexp_of_t = TyVar.sexp_of_t;
  let t_of_sexp = TyVar.t_of_sexp;
  include (val Comparator.make(~compare=TyVar.compare, ~sexp_of_t));
};
module TyVarMap = Map.Make_tree(TyVarKey);

/* What a name is bound to as a term: a variable, constructors, or both. */
type named = {
  var: option(var_entry),
  /* All of them, the newest first. */
  ctrs: list(var_entry),
  ctr_is_newest: bool,
};

/* The newest entry of each name among some entries. */
type names = {
  terms: Maps.StringMap.t(named),
  tvars: TyVarMap.t(tvar_entry),
  /* By what a term calls the variable (in_term). */
  tvars_in_term: TyVarMap.t(tvar_entry),
  livelits: Maps.StringMap.t(LivelitCtx.raw_livelit),
};

/* What lookups answer from: a lookup goes through the RECENT newest entries,
   a bounded number, and then asks OLDER, which has the names of all the
   others. The maps are persistent, so a ctx shares them with the one it
   extends. Adding the entries to them max_recent at a time rather than one by
   one leaves small programs without that work, and a large one without a
   changed path of each map to keep for every ctx its infos hold.

   A ctx is part of the key by which Statics.mk remembers its answers, under
   polymorphic compare. So this has to be plain data: no closures, nothing
   lazy, no hash tables. */
type index = {
  size: int,
  recent: int,
  older: names,
};
let max_recent = 16;
/* More in a ctx made by `retail`: most of those are kept in an info and never
   looked up in, and there is one for every binding at every level of nested
   definitions. */
let max_recent_retailed = 128;

type t = {
  use_mode: option(Operators.mode), // None if elaboration has already occurred
  entries: list(entry), // the newest first
  index,
};

let empty: t = {
  use_mode: None,
  entries: [],
  index: {
    size: 0,
    recent: 0,
    older: {
      terms: Maps.StringMap.empty,
      tvars: TyVarMap.empty,
      tvars_in_term: TyVarMap.empty,
      livelits: Maps.StringMap.empty,
    },
  },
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
    let data = {
      ...named(v.name),
      var: Some(v),
      ctr_is_newest: false,
    };
    {
      ...names,
      terms: Maps.StringMap.set(names.terms, ~key=v.name, ~data),
    };
  | ConstructorEntry(c) =>
    let { var, ctrs, _ } = named(c.name);
    let data = {
      var,
      ctrs: [c, ...ctrs],
      ctr_is_newest: true,
    };
    {
      ...names,
      terms: Maps.StringMap.set(names.terms, ~key=c.name, ~data),
    };
  | TVarEntry(v) => {
      ...names,
      tvars: TyVarMap.set(names.tvars, ~key=v.name, ~data=v),
      tvars_in_term:
        TyVarMap.set(names.tvars_in_term, ~key=v.in_term, ~data=v),
    }
  | LivelitEntry(l) => {
      ...names,
      livelits: Maps.StringMap.set(names.livelits, ~key=l.name, ~data=l),
    }
  };
};

/* The same ctx, with no entry left to go through. */
let index_all = ({ entries, index, _ } as ctx: t): t => {
  ...ctx,
  index: {
    ...index,
    recent: 0,
    older:
      List.fold_right(
        List.take(entries, index.recent),
        ~init=index.older,
        ~f=add_name,
      ),
  },
};

let extend_within = (~max_recent: int, ctx: t, entry): t => {
  let { entries, index, _ } as ctx =
    ctx.index.recent < max_recent ? ctx : index_all(ctx);
  {
    ...ctx,
    entries: [entry, ...entries],
    index: {
      ...index,
      size: index.size + 1,
      recent: index.recent + 1,
    },
  };
};

let extend = extend_within(~max_recent);

let of_entries = (~use_mode=None, entries: list(entry)): t =>
  List.fold_right(
    entries,
    ~init={
      ...empty,
      use_mode,
    },
    ~f=(entry, ctx) =>
    extend(ctx, entry)
  );

/* A ctx is written without its index, which reading it makes again. */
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

/* The first recent entry for which ENTRY answers, or else what OLDER does. */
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
    | [_, ..._] => older(ctx.index.older)
    };
  go(ctx.entries, ctx.index.recent);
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
    ~older=names =>
    switch (Maps.StringMap.find(names.terms, name)) {
    | Some({ var, _ }) => var
    | None => None
    }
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
  lookup_first(
    ctx,
    ~entry=
      fun
      | VarEntry(v) when String.equal(v.name, name) => Some(`Var(v))
      | ConstructorEntry(c) when String.equal(c.name, name) => Some(`Ctr(c))
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~older=names =>
    switch (Maps.StringMap.find(names.terms, name)) {
    | Some({ ctrs: [c, ..._], ctr_is_newest: true, _ }) => Some(`Ctr(c))
    | Some({ var, _ }) => Option.map(var, ~f=v => `Var(v))
    | None => None
    }
  );

/* All constructor entries with a given name, innermost first.
   Multiple sum types in scope can declare a constructor of the same
   name — `lookup_ctr` returns just the innermost one (its OCaml-style
   shadowing semantics), while this helper exposes every candidate so
   higher-level code can disambiguate (typically by analysis type). */
let lookup_ctrs = (ctx: t, name: string): list(var_entry) => {
  let rec go = (entries: list(entry), recent) =>
    switch (entries) {
    | [ConstructorEntry(v), ...rest]
        when recent > 0 && String.equal(v.name, name) => [
        v,
        ...go(rest, recent - 1),
      ]
    | [_, ...rest] when recent > 0 => go(rest, recent - 1)
    | []
    | [_, ..._] =>
      switch (Maps.StringMap.find(ctx.index.older.terms, name)) {
      | Some({ ctrs, _ }) => ctrs
      | None => []
      }
    };
  go(ctx.entries, ctx.index.recent);
};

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
          | [e, ...rest] =>
            Option.map(
              go(rest),
              ~f=extend_within(~max_recent=max_recent_retailed, _, e),
            )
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
          name: ctr,
          id: List.hd_exn(ann.ids),
          typ: quantify_params(List.concat(param_groups), typ),
          custom_statics: None,
        }),
      );
    | ConstructorMap.BadEntry(_) => ctx
    }
  );
};

/* NAMES with OLD, one of the entries it was made from, replaced by REPLACEMENT,
   which has the same names. */
let replace_name = (names: names, old: entry, replacement: entry): names =>
  switch (old, replacement) {
  | (VarEntry(old), VarEntry(v)) =>
    switch (Maps.StringMap.find(names.terms, old.name)) {
    | Some({ var: Some(newest), _ } as named) when phys_equal(newest, old) =>
      let data = {
        ...named,
        var: Some(v),
      };
      {
        ...names,
        terms: Maps.StringMap.set(names.terms, ~key=old.name, ~data),
      };
    | Some(_)
    | None => names
    }
  | (ConstructorEntry(old), ConstructorEntry(c)) =>
    let terms =
      Maps.StringMap.change(
        names.terms,
        old.name,
        ~f=
          Option.map(~f=named =>
            {
              ...named,
              ctrs:
                List.map(named.ctrs, ~f=c' => phys_equal(c', old) ? c : c'),
            }
          ),
      );
    {
      ...names,
      terms,
    };
  | (TVarEntry(old), TVarEntry(v)) =>
    let replace = (tvars, name) =>
      TyVarMap.change(
        tvars,
        name,
        ~f=Option.map(~f=newest => phys_equal(newest, old) ? v : newest),
      );
    {
      ...names,
      tvars: replace(names.tvars, old.name),
      tvars_in_term: replace(names.tvars_in_term, old.in_term),
    };
  | (VarEntry(_) | ConstructorEntry(_) | TVarEntry(_) | LivelitEntry(_), _) => names
  };

let retype = (ctx: t, ~init: 'acc, ~f): t => {
  let older = ref(ctx.index.older);
  let rec go = (acc, recent, entries: list(entry)) =>
    switch (entries) {
    | [] => entries
    | [e, ...rest] =>
      let (acc, typ) = f(acc, e);
      let e' =
        switch (typ, e) {
        | (Some(typ), VarEntry(v)) =>
          VarEntry({
            ...v,
            typ,
          })
        | (Some(typ), ConstructorEntry(c)) =>
          ConstructorEntry({
            ...c,
            typ,
          })
        | (Some(typ), TVarEntry({ kind: Singleton(_), _ } as v)) =>
          TVarEntry({
            ...v,
            kind: Singleton(typ),
          })
        | (Some(_), TVarEntry({ kind: Abstract, _ }) | LivelitEntry(_))
        | (None, _) => e
        };
      let kept = phys_equal(e, e');
      if (recent <= 0 && !kept) {
        older := replace_name(older^, e, e');
      };
      let rest' = go(acc, recent - 1, rest);
      kept && phys_equal(rest, rest') ? entries : [e', ...rest'];
    };
  let entries = go(init, ctx.index.recent, ctx.entries);
  {
    ...ctx,
    entries,
    index: {
      ...ctx.index,
      older: older^,
    },
  };
};

/* The newest COUNT entries of ctx alone. */
let newest = (ctx: t, count: int): t =>
  of_entries(~use_mode=ctx.use_mode, List.take(ctx.entries, count));

let subtract_prefix = (ctx: t, prefix_ctx: t): option(t) => {
  // NOTE: does not check that the prefix is an actual prefix
  let count = ctx.index.size - prefix_ctx.index.size;
  count < 0 ? None : Some(newest(ctx, count));
};

/* Precondition: ctx_after is ctx_before plus some new bindings */
let added_bindings = (ctx_after: t, ctx_before: t): t =>
  newest(ctx_after, ctx_after.index.size - ctx_before.index.size);

/* Removes shadowed variables from the context. A type variable is shadowed
   by a later one with the same written name, renamed apart or not. */
let filter_shadowed = (ctx: t): t =>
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
           | TVarEntry({ name, _ }) =>
             let written = TyVar.written(name);
             Set.mem(typ_set, written)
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
    | VarEntry({ name, _ })
    | ConstructorEntry({ name, _ })
    | LivelitEntry({ name, _ }) => !String.is_prefix(name, ~prefix="$")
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
