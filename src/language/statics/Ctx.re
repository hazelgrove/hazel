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
  name: TyVar.t,
  id: Id.t,
  kind,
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
let extend_alias = (ctx: t, name: TyVar.t, id: Id.t, ty: TermBase.Typ.t): t =>
  extend_tvar(
    ctx,
    {
      name,
      id,
      kind: Singleton(ty),
    },
  );

/* An index of one shared tail of entries: the builtin ctx, which every
 * statics ctx is a user prefix consed onto (Builtins registers it). A
 * lookup scans the prefix and, on reaching that exact list, answers from
 * the index, which holds each name's FIRST entry of each kind -- what the
 * scan would have found. A ctx not ending in it (Ctx.filter_shadowed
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
  tvars: Hashtbl.t(TyVar.t, kind),
  vars: Hashtbl.t(string, var_entry),
  ctrs: Hashtbl.t(string, var_entry),
};

let tail_index: ref(option(tail_index)) = ref(None);

let index_tail = (tail: list(entry)): unit => {
  let tvars = Hashtbl.create(~size=64, (module TyVar));
  let vars = Hashtbl.create(~size=256, (module String));
  let ctrs = Hashtbl.create(~size=256, (module String));
  /* Core's add keeps an existing binding, so the first (newest) wins. */
  let first = (tbl, key, data) => ignore(Hashtbl.add(tbl, ~key, ~data));
  List.iter(
    ~f=
      fun
      | TVarEntry(v) => first(tvars, v.name, v.kind)
      | VarEntry(v) => first(vars, v.name, v)
      | ConstructorEntry(v) => first(ctrs, v.name, v)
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

/* Bind the member declared by a signature item, if any. Signature items
   scope sequentially: later items may mention earlier type members (`T`)
   and, through paths, earlier value and module members (`Inner.T`). */
let extend_sig_item = (ctx: t, item: TermBase.Sig.t): t =>
  switch (item.term) {
  | SigType({ term: Var(name), _ } as tp, ty) =>
    extend_alias(ctx, name, IdTagged.rep_id(tp), ty)
  | SigTypeAbstract({ term: Var(name), _ } as tp) =>
    extend_tvar(
      ctx,
      {
        name,
        id: IdTagged.rep_id(tp),
        kind: Abstract,
      },
    )
  | SigLet(_)
  | SigModule(_) =>
    switch (Sig.member_of_item(item)) {
    | Some(Val(name, typ)) =>
      extend(
        ctx,
        VarEntry({
          name,
          id: IdTagged.rep_id(item),
          typ,
          custom_statics: None,
        }),
      )
    | _ => ctx
    }
  | SigType(_, _)
  | SigTypeAbstract(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => ctx
  };

let extend_sig_items = (ctx: t, items: list(TermBase.Sig.t)): t =>
  List.fold(items, ~init=ctx, ~f=extend_sig_item);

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

let lookup_tvar = (ctx: t, name: TyVar.t): option(kind) =>
  lookup_first(
    ctx,
    ~entry=
      fun
      | TVarEntry(v) when TyVar.equal(v.name, name) => Some(v.kind)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~index=ix =>
    Hashtbl.find(ix.tvars, name)
  );
  tail_index :=
    Some({
      tail,
      tvars,
      vars,
      ctrs,
    });
};

let lookup_tvar = (ctx: t, name: string): option(kind) => {
  note_lookup(name);
  switch (tail_index^) {
  | None =>
    List.find_map(
      fun
      | TVarEntry(v) when v.name == name => Some(v.kind)
      | _ => None,
      ctx.entries,
    )
  | Some(ix) =>
    let rec go = (entries: list(entry)) =>
      if (entries === ix.tail) {
        incr(tail_index_hits);
        Hashtbl.find_opt(ix.tvars, name);
      } else {
        switch (entries) {
        | [] => None
        | [TVarEntry(v), ..._] when v.name == name => Some(v.kind)
        | [_, ...rest] => go(rest)
        };
      };
    go(ctx.entries);
  };
};

let lookup_tvar_id = (ctx: t, name: TyVar.t): option(Id.t) =>
  List.find_map(
    ~f=
      fun
      | TVarEntry(v) when TyVar.equal(v.name, name) => Some(v.id)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ctx.entries,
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
      | ConstructorEntry(v) when String.equal(v.name, name) => Some(v)
      | VarEntry(_)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    ~index=ix =>
    Hashtbl.find(ix.ctrs, name)
  );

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
  | None => {
      ...ctx_after,
      entries: [],
    }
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
