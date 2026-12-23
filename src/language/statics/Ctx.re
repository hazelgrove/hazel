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
  /* A value is named by its binding site (see Typ.bind_var), as a type
     variable is: a type's path root names its binder exactly (`m` in
     `m.T`), so a later `m` cannot capture it. An expression looks a value
     up by its written name. */
  name: TyVar.t,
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

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry =
  | VarEntry(var_entry)
  | ConstructorEntry(var_entry)
  | TVarEntry(tvar_entry)
  | LivelitEntry(LivelitCtx.raw_livelit);

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  use_mode: option(Operators.mode), // None if elaboration has already occurred
  entries: list(entry), /* newest first */
  size: int, /* the entries' length, so [added] is O(diff) */
  /* how many binders of types being walked are open (see Typ.open_binder):
     each is numbered by how many were open before it, so the newest has the
     highest number */
  level: int,
};

let empty: t = {
  use_mode: None,
  entries: [],
  size: 0,
  level: 0,
};

let extend = (ctx: t, entry): t => {
  ...ctx,
  entries: [entry, ...ctx.entries],
  size: ctx.size + 1,
  level:
    switch (entry) {
    | TVarEntry({ name, _ }) =>
      switch (TyVar.site(name)) {
      | Some(Opened(n)) => n + 1
      | Some(Builtin | Binder(_))
      | None => ctx.level
      }
    | VarEntry(_)
    | ConstructorEntry(_)
    | LivelitEntry(_) => ctx.level
    },
};

/* prepend a newest-first run of entries */
let prepend_entries = (ctx: t, new_entries: list(entry)): t =>
  List.fold_right(~f=(e, ctx) => extend(ctx, e), ~init=ctx, new_entries);

/* The same list when there is nothing to bind over, so the builtins' ctx
   ends in the indexed tail (index_tail). */
let of_entries = (~use_mode=None, entries: list(entry)): t => {
  ...prepend_entries(empty, entries),
  use_mode,
  entries,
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

/* A question about what is in scope. Everything that depends on a ctx asks
   one, and [ask] is the only way to answer it: that is what lets an item's
   check be reused while its questions have the answers they had (see
   [recording]). It is answered by the newest entry of the kinds [among]
   that goes by the name. */
[@deriving show({ with_path: false })]
type among =
  | Types
  | Values
  | Constructors
  | Livelits
  /* the newest of two kinds: either shadows the other */
  | ValuesOrConstructors
  | TypesOrValues;

[@deriving show({ with_path: false })]
type by =
  /* as a reference in the program does */
  | Written(string)
  /* the name a binding was given at its site, as a resolved type does */
  | Bound(TyVar.t);

[@deriving show({ with_path: false })]
type question = {
  among,
  by,
};

module Question = {
  type t = question;
  let sexp_of_t = q => Sexplib0.Sexp.Atom(show_question(q));
  let rank =
    fun
    | Types => 0
    | Values => 1
    | Constructors => 2
    | Livelits => 3
    | ValuesOrConstructors => 4
    | TypesOrValues => 5;
  let compare = (a, b) =>
    switch (Int.compare(rank(a.among), rank(b.among)), a.by, b.by) {
    | (0, Written(a), Written(b)) => String.compare(a, b)
    | (0, Bound(a), Bound(b)) => TyVar.compare(a, b)
    | (0, Written(_), Bound(_)) => (-1)
    | (0, Bound(_), Written(_)) => 1
    | (c, _, _) => c
    };
  let hash = ({ among, by }) =>
    8
    * (
      switch (by) {
      | Written(x) => String.hash(x)
      | Bound(x) => TyVar.hash(x) + 1
      }
    )
    + rank(among);
};

let answers = ({ among, by }: question, entry: entry): bool => {
  let named = (name: TyVar.t) =>
    switch (by) {
    | Written(x) => String.equal(TyVar.written(name), x)
    | Bound(x) => TyVar.equal(name, x)
    };
  switch (entry, among) {
  | (TVarEntry({ name, _ }), Types | TypesOrValues) => named(name)
  | (VarEntry({ name, _ }), Values | ValuesOrConstructors | TypesOrValues) =>
    named(name)
  | (ConstructorEntry({ name, _ }), Constructors | ValuesOrConstructors) =>
    named(name)
  | (LivelitEntry({ name, _ }), Livelits) =>
    switch (by) {
    | Written(x) => String.equal(name, x)
    | Bound(_) => false
    }
  | (TVarEntry(_), Values | Constructors | Livelits | ValuesOrConstructors)
  | (VarEntry(_), Types | Constructors | Livelits)
  | (ConstructorEntry(_), Types | Values | Livelits | TypesOrValues)
  | (
      LivelitEntry(_),
      Types | Values | Constructors | ValuesOrConstructors | TypesOrValues,
    ) =>
    false
  };
};

/* An index of one shared tail of entries: the builtin ctx, which every
 * statics ctx is a user prefix consed onto (Builtins registers it). A
 * lookup scans the prefix and, on reaching that exact list, answers from
 * the index, which holds each name's FIRST entry of each kind, and where in
 * the list it is -- what the scan would have found. A ctx not ending in it
 * (Ctx.filter_shadowed builds one, say) is scanned to the end as before. A
 * name that misses (a lookup as a type variable, say, of what turns out to
 * be a variable) used to scan every builtin.
 *
 * INVARIANT: the index is only right because Builtins.ctx_entries is built
 * once, at module initialization, and never changes afterwards; the lookup
 * recognizes it by physical equality. Anything that makes the builtin ctx
 * dynamic (per-project livelits, builtins defined in configuration) must
 * call index_tail again with the new list. */
type by_written = Hashtbl.t(string, (int, entry));
type tail_index = {
  tail: list(entry),
  types: by_written,
  values: by_written,
  ctrs: by_written,
  livelits: by_written,
};

let tail_index: ref(option(tail_index)) = ref(None);

let index_tail = (tail: list(entry)): unit => {
  let table = (): by_written => Hashtbl.create(~size=256, (module String));
  let (types, values, ctrs, livelits) = (table(), table(), table(), table());
  List.iteri(
    ~f=
      (i, entry) => {
        let (tbl, key) =
          switch (entry) {
          | TVarEntry(v) => (types, TyVar.written(v.name))
          | VarEntry(v) => (values, TyVar.written(v.name))
          | ConstructorEntry(v) => (ctrs, TyVar.written(v.name))
          | LivelitEntry(v) => (livelits, v.name)
          };
        /* Core's add keeps an existing binding, so the first (newest) wins */
        ignore(Hashtbl.add(tbl, ~key, ~data=(i, entry)));
      },
    tail,
  );
  tail_index :=
    Some({
      tail,
      types,
      values,
      ctrs,
      livelits,
    });
};

let is_indexed_tail = (entries: list(entry)): bool =>
  switch (tail_index^) {
  | Some(ix) => phys_equal(entries, ix.tail)
  | None => false
  };

/* Whether lookups in CTX reach the indexed tail (for tests). */
let ends_in_indexed_tail = (ctx: t): bool => {
  let rec go = entries =>
    is_indexed_tail(entries)
    || (
      switch (entries) {
      | [] => false
      | [_, ...rest] => go(rest)
      }
    );
  Option.is_some(tail_index^) && go(ctx.entries);
};

/* The first of the entries that answers the question. */
let indexed = (ix: tail_index, q: question): option(entry) => {
  let written =
    switch (q.by) {
    | Written(x) => x
    | Bound(x) => TyVar.written(x)
    };
  let find = tbl => Hashtbl.find(tbl, written);
  let newest = (a, b) =>
    switch (a, b) {
    | (Some((i, _)), Some((j, _))) => i <= j ? a : b
    | (Some(_), None) => a
    | (None, _) => b
    };
  let found =
    switch (q.among) {
    | Types => find(ix.types)
    | Values => find(ix.values)
    | Constructors => find(ix.ctrs)
    | Livelits => find(ix.livelits)
    | ValuesOrConstructors => newest(find(ix.values), find(ix.ctrs))
    | TypesOrValues => newest(find(ix.types), find(ix.values))
    };
  switch (found) {
  | None => None
  | Some((_, e)) when answers(q, e) => Some(e)
  /* written alike, but not the binding asked for: one may be behind it */
  | Some(_) => List.find(ix.tail, ~f=answers(q))
  };
};
let rec newest = (q: question, entries: list(entry)): option(entry) =>
  switch (tail_index^, entries) {
  | (Some(ix), _) when phys_equal(entries, ix.tail) => indexed(ix, q)
  | (_, []) => None
  | (_, [e, ...rest]) => answers(q, e) ? Some(e) : newest(q, rest)
  };

/* Whether two entries are the same version of the same binding, which is
   what an answer is compared by across an edit. A type is compared up to
   ids: a recursive alias gets a fresh binder each analysis. */
let entry_equal = (a: entry, b: entry): bool => {
  let var_equal = (a: var_entry, b: var_entry) =>
    TyVar.equal(a.name, b.name)
    && Id.equal(a.id, b.id)
    && Equality.syntactic.typ(a.typ, b.typ)
    && Option.equal(
         (x: custom_statics, y) =>
           switch (x, y) {
           | (ToLvs, ToLvs)
           | (ProjectLabels, ProjectLabels)
           | (OmitLabels, OmitLabels)
           | (OmitAllLabels, OmitAllLabels)
           | (GroupByLabel, GroupByLabel)
           | (SelectLabels, SelectLabels) => true
           | (
               ToLvs | ProjectLabels | OmitLabels | OmitAllLabels | GroupByLabel |
               SelectLabels,
               _,
             ) =>
             false
           },
         a.custom_statics,
         b.custom_statics,
       );
  phys_equal(a, b)
  || (
    switch (a, b) {
    | (VarEntry(a), VarEntry(b))
    | (ConstructorEntry(a), ConstructorEntry(b)) => var_equal(a, b)
    | (TVarEntry(a), TVarEntry(b)) =>
      TyVar.equal(a.name, b.name)
      && Id.equal(a.id, b.id)
      && (
        switch (a.kind, b.kind) {
        | (Singleton(a), Singleton(b)) => Equality.syntactic.typ(a, b)
        | (Abstract, Abstract) => true
        | (Singleton(_), Abstract)
        | (Abstract, Singleton(_)) => false
        }
      )
    /* closures: only the same object is the same livelit */
    | (LivelitEntry(_), LivelitEntry(_)) => false
    | (VarEntry(_) | ConstructorEntry(_) | TVarEntry(_) | LivelitEntry(_), _) =>
      false
    }
  );
};

/* What a computation read of the ctx it started from: each question it
   asked that its own bindings did not answer, with the answer then (None:
   nothing went by the name, which an insertion can change). The mode and
   the open binders it started under are read by all. */
type reads = {
  asked: list((question, option(entry))),
  from_mode: option(Operators.mode),
  from_level: int,
  /* whether asking again tells if the answers are the same. Not when the
     computation read a whole ctx, or one the outside's entries were
     rebuilt into and that answers otherwise. */
  again: bool,
};

type trace = {
  base: t,
  table: Hashtbl.t(question, option(entry)),
  mutable repeatable: bool,
  /* the entries last seen to extend [base], a shortcut for [extends] */
  mutable known: list(entry),
};
let active: ref(option(trace)) = ref(None);

/* Whether CTX is the trace's base with bindings added. */
let extends = (tr: trace, ctx: t): bool =>
  phys_equal(ctx.entries, tr.known)
  || {
    let rec drop = (n, entries) =>
      switch (entries) {
      | _ when n == 0 => phys_equal(entries, tr.base.entries)
      | [] => false
      | [_, ...rest] => drop(n - 1, rest)
      };
    let n = ctx.size - tr.base.size;
    let yes = n >= 0 && drop(n, ctx.entries);
    if (yes) {
      tr.known = ctx.entries;
    };
    yes;
  };

/* Whether any of ENTRIES came from the trace's base, by identity: a ctx
   rebuilt from others holds the same entries. The builtins are in every
   ctx, whatever it was built from. */
let has_outer = (tr: trace, entries: list(entry)): bool => {
  let rec mem = (e, base) =>
    !is_indexed_tail(base)
    && (
      switch (base) {
      | [] => false
      | [b, ...rest] => phys_equal(b, e) || mem(e, rest)
      }
    );
  let rec go = entries =>
    !is_indexed_tail(entries)
    && (
      switch (entries) {
      | [] => false
      | [e, ...rest] => mem(e, tr.base.entries) || go(rest)
      }
    );
  go(entries);
};

let ask_base = (tr: trace, q: question): option(entry) =>
  Hashtbl.find_or_add(tr.table, q, ~default=() => newest(q, tr.base.entries));

/* The answer to a question in CTX. What the ctx being traced answers is
   recorded; what was bound since is the computation's own. */
let ask = (ctx: t, q: question): option(entry) =>
  switch (active^) {
  | None => newest(q, ctx.entries)
  | Some(tr) =>
    let same = (a, b) => Option.equal(phys_equal, a, b);
    /* CTX does not extend the base: built up from nothing or the builtins,
       it says nothing of the outside, but entries of the outside in it do */
    let elsewhere = found => {
      let outer =
        switch (found) {
        | Some(e) => has_outer(tr, [e])
        | None => has_outer(tr, ctx.entries)
        };
      if (outer && !same(ask_base(tr, q), found)) {
        tr.repeatable = false;
      };
      found;
    };
    let rec go = entries =>
      if (phys_equal(entries, tr.base.entries)) {
        ask_base(tr, q);
      } else {
        switch (entries) {
        | [] => elsewhere(None)
        | _ when is_indexed_tail(entries) => elsewhere(newest(q, entries))
        | [e, ..._] when answers(q, e) =>
          extends(tr, ctx) ? Some(e) : elsewhere(Some(e))
        | [_, ...rest] => go(rest)
        };
      };
    go(ctx.entries);
  };

/* A read of everything in CTX. */
let read_whole = (ctx: t): unit =>
  switch (active^) {
  | Some(tr) when has_outer(tr, ctx.entries) => tr.repeatable = false
  | Some(_)
  | None => ()
  };

/* A reused result's reads, asked again in CTX: they are reads of whatever
   reuses it. */
let replay = (ctx: t, reads: reads): unit =>
  switch (active^) {
  | None => ()
  | Some(tr) =>
    if (!reads.again) {
      tr.repeatable = false;
    };
    List.iter(~f=((q, _)) => ignore(ask(ctx, q)), reads.asked);
  };

let no_reads: reads = {
  asked: [],
  from_mode: None,
  from_level: 0,
  again: false,
};

let within = (trace: option(trace), f: unit => 'a): 'a => {
  let saved = active^;
  active := trace;
  Exn.protect(~f, ~finally=() => active := saved);
};

let recording = (ctx: t, f: unit => 'a): ('a, reads) => {
  let tr = {
    base: ctx,
    table: Hashtbl.create(~size=16, (module Question)),
    repeatable: true,
    known: ctx.entries,
  };
  let reads = () => {
    asked: Hashtbl.to_alist(tr.table),
    from_mode: ctx.use_mode,
    from_level: ctx.level,
    again: tr.repeatable,
  };
  /* its reads are the enclosing computation's too, also of one that
     raises: whoever handles that depends on them */
  switch (within(Some(tr), f)) {
  | v =>
    let reads = reads();
    replay(ctx, reads);
    (v, reads);
  | exception e =>
    replay(ctx, reads());
    raise(e);
  };
};

let untraced = (f: unit => 'a): 'a => within(None, f);

let same_answers = (ctx: t, reads: reads): bool =>
  reads.again
  && reads.from_level == ctx.level
  && Poly.equal(reads.from_mode, ctx.use_mode)
  && List.for_all(reads.asked, ~f=((q, was)) =>
       Option.equal(entry_equal, was, newest(q, ctx.entries))
     );

let answered_by = (reads: reads, entries: list(entry)): bool =>
  List.exists(reads.asked, ~f=((_, answer)) =>
    switch (answer) {
    | Some(e) => List.exists(entries, ~f=phys_equal(e))
    | None => false
    }
  );

let questions = (reads: reads): list(question) =>
  List.map(~f=fst, reads.asked);
let repeatable = (reads: reads): bool => reads.again;

let poisoned = (ctx: t, reads: reads, ~decoys: list(string)): t => {
  let bad = (Label("poison"): TermBase.typ_term) |> IdTagged.fresh;
  let at = (written): TyVar.t => TyVar.at(written, Binder(Id.mk()));
  let value = (written): var_entry => {
    name: at(written),
    id: Id.mk(),
    typ: bad,
    custom_statics: None,
  };
  let answer =
    List.filter_map(reads.asked, ~f=((q, _)) => newest(q, ctx.entries));
  let kept =
    List.map(ctx.entries, ~f=e =>
      List.exists(answer, ~f=phys_equal(e)) ? e : VarEntry(value("poison"))
    );
  let decoys =
    List.concat_map(decoys, ~f=x =>
      [
        VarEntry(value(x)),
        ConstructorEntry(value(x)),
        TVarEntry({
          name: at(x),
          id: Id.mk(),
          kind: Singleton(bad),
        }),
      ]
    )
    |> List.filter(~f=e =>
         !List.exists(reads.asked, ~f=((q, _)) => answers(q, e))
       );
  of_entries(~use_mode=ctx.use_mode, decoys @ kept);
};

let use_mode = (ctx: t): option(Operators.mode) => ctx.use_mode;
let open_level = (ctx: t): int => ctx.level;

let as_tvar =
  fun
  | Some(TVarEntry(v)) => Some(v)
  | Some(VarEntry(_) | ConstructorEntry(_) | LivelitEntry(_))
  | None => None;
let as_var =
  fun
  | Some(VarEntry(v)) => Some(v)
  | Some(TVarEntry(_) | ConstructorEntry(_) | LivelitEntry(_))
  | None => None;

let lookup_tvar_entry = (ctx: t, name: TyVar.t): option(tvar_entry) =>
  ask(
    ctx,
    {
      among: Types,
      by: Bound(name),
    },
  )
  |> as_tvar;
let lookup_tvar = (ctx: t, name: TyVar.t): option(kind) =>
  lookup_tvar_entry(ctx, name) |> Option.map(~f=(v: tvar_entry) => v.kind);
let lookup_tvar_id = (ctx: t, name: TyVar.t): option(Id.t) =>
  lookup_tvar_entry(ctx, name) |> Option.map(~f=(v: tvar_entry) => v.id);

let lookup_livelit = (ctx: t, name: string): option(LivelitCtx.raw_livelit) =>
  switch (
    ask(
      ctx,
      {
        among: Livelits,
        by: Written(name),
      },
    )
  ) {
  | Some(LivelitEntry(v)) => Some(v)
  | Some(VarEntry(_) | ConstructorEntry(_) | TVarEntry(_))
  | None => None
  };

let get_id: entry => Id.t =
  fun
  | VarEntry({ id, _ })
  | ConstructorEntry({ id, _ })
  | TVarEntry({ id, _ }) => id
  | LivelitEntry({ name, _ }) => Id.mk_str(name);

/* The newest value written as [name], as an expression refers to it. */
let lookup_var = (ctx: t, name: string): option(var_entry) =>
  ask(
    ctx,
    {
      among: Values,
      by: Written(name),
    },
  )
  |> as_var;

/* The value bound exactly as [name], as a resolved type names it. */
let lookup_var_named = (ctx: t, name: TyVar.t): option(var_entry) =>
  ask(
    ctx,
    {
      among: Values,
      by: Bound(name),
    },
  )
  |> as_var;

let lookup_ctr = (ctx: t, name: string): option(var_entry) =>
  switch (
    ask(
      ctx,
      {
        among: Constructors,
        by: Written(name),
      },
    )
  ) {
  | Some(ConstructorEntry(v)) => Some(v)
  | Some(VarEntry(_) | TVarEntry(_) | LivelitEntry(_))
  | None => None
  };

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
  switch (
    ask(
      ctx,
      {
        among: ValuesOrConstructors,
        by: Written(name),
      },
    )
  ) {
  | Some(VarEntry(v)) => Some(`Var(v))
  | Some(ConstructorEntry(c)) => Some(`Ctr(c))
  | Some(TVarEntry(_) | LivelitEntry(_))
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
      ) =>
  switch (
    ask(
      ctx,
      {
        among: TypesOrValues,
        by: Bound(name),
      },
    )
  ) {
  | Some(TVarEntry(v)) => Some(`TVar(v))
  | Some(VarEntry(v)) => Some(`Var(v))
  | Some(ConstructorEntry(_) | LivelitEntry(_))
  | None => None
  };

/* The type variable that [x], written where ctx is in scope, refers to:
   the latest one bound under that written name. A name that is not as
   written, a binding's own or a renaming, refers to itself. None when
   nothing in ctx is bound under [x]. */
let lookup_written = (ctx: t, x: TyVar.t): option(TyVar.t) =>
  ask(
    ctx,
    {
      among: Types,
      by:
        switch (TyVar.as_written(x)) {
        | Some(written) => Written(written)
        | None => Bound(x)
        },
    },
  )
  |> as_tvar
  |> Option.map(~f=(v: tvar_entry) => v.name);

/* The binding that [x], written where ctx is in scope as the root of a
   path (`x` in `x.T`), refers to: the newest type or value of its name,
   as it is bound. None for a name nothing binds. A name that is not as
   written refers to itself. */
let lookup_root = (ctx: t, x: TyVar.t): option(TyVar.t) =>
  switch (TyVar.as_written(x)) {
  | None => Some(x)
  | Some(written) =>
    switch (
      ask(
        ctx,
        {
          among: TypesOrValues,
          by: Written(written),
        },
      )
    ) {
    | Some(TVarEntry({ name, _ }) | VarEntry({ name, _ })) => Some(name)
    | Some(ConstructorEntry(_) | LivelitEntry(_))
    | None => None
    }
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

/* [retail(~from, ~onto)] maps a ctx built by extending FROM (physically: a
   ctx some analysis consed onto it) to the same ctx over ONTO, and anything
   else to None. It is for repairing every ctx of an analyzed subtree at
   once, so the rebuilt prefixes are memoized and shared: mapping them all
   costs the number of distinct prefix cells, not the sum of their lengths.
   The prefix's entries are the same objects, so they are as local to an
   item as they were (see [ask]). FROM and ONTO have the same type binders
   open. */
let retail = (~from: t, ~onto: t): (t => option(t)) => {
  let memo = PhysEntries.create(64);
  let rec go = (entries: list(entry)): option(list(entry)) =>
    if (phys_equal(entries, from.entries)) {
      Some(onto.entries);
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
        size: ctx.size + onto.size - from.size,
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

let add_ctrs = (ctx: t, name: TyVar.t, ctrs: TermBase.Typ.sum_map): t =>
  prepend_entries(
    ctx,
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
    ),
  );

let set_use_mode = (ctx: t, use_mode: option(Operators.mode)): t => {
  ...ctx,
  use_mode,
};

/* The entries a ctx has beyond the first [size] bound: its newest. */
let newest_beyond = (ctx: t, size: int): option(list(entry)) =>
  ListUtil.split_n_opt(ctx.size - size, ctx.entries) |> Option.map(~f=fst);

let subtract_prefix = (ctx: t, prefix_ctx: t): option(t) => {
  // NOTE: does not check that the prefix is an actual prefix
  read_whole(ctx);
  newest_beyond(ctx, prefix_ctx.size)
  |> Option.map(~f=of_entries(~use_mode=ctx.use_mode));
};

let added = (ctx_after: t, ctx_before: t): list(entry) => {
  let added =
    Option.value(newest_beyond(ctx_after, ctx_before.size), ~default=[]);
  /* what was bound since ctx_before is no read of the outside, unless
     ctx_before is itself outside the item */
  switch (active^) {
  | Some(tr) when !extends(tr, ctx_before) && has_outer(tr, added) =>
    tr.repeatable = false
  | Some(_)
  | None => ()
  };
  added;
};

/* Removes shadowed variables from the context. A type variable is shadowed
   by a later one with the same written name, whatever site binds it. */
let filter_shadowed = (ctx: t): t =>
  of_entries(
    ~use_mode=ctx.use_mode,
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
  );

let filter_stepper_filter_variables = (ctx: t): t =>
  of_entries(
    ~use_mode=ctx.use_mode,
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
  );

/* Whether a type variable is written as a base type's name. */
let is_base_typ = (x: TyVar.t): bool =>
  Option.exists(TyVar.as_written(x), ~f=name =>
    List.mem(Token.base_typs, name, ~equal=String.equal)
  );

let empty_pre_elaboration =
  of_entries(~use_mode=Some(Operators.default_mode), []);
let empty_post_elaboration = of_entries(~use_mode=None, []);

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

/* Everything in scope, newest first. */
let entries = (ctx: t): list(entry) => {
  read_whole(ctx);
  ctx.entries;
};

let get_var_entries = (ctx: t): list(var_entry) =>
  List.filter_map(
    ~f=
      fun
      | VarEntry(v) => Some(v)
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => None,
    entries(ctx),
  );
