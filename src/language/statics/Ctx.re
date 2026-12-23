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
  /* The module this name is another name for, by its path (`module B = A`
     and `let b = P.Inner` are); None for a module of its own, and for a
     value that is no module. A hidden type of the one is that of the other,
     so a path rooted here is read as one rooted there
     (Typ.canonical_path). The module is bound where this name is. */
  stands_for: option(TermBase.typ_t),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type tvar_entry = {
  /* What statics calls the variable, by the site that binds it: no other in
     scope has this name. */
  name: TyVar.t,
  /* What the term being read calls it: its binder's name there. A use in the
     term is resolved by this name ([lookup_in_term]). A program's binder has
     the name written; one in a term that elaboration made has the name
     statics gave it, or a renaming. */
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
  entries: list(entry), /* newest first */
  size: int /* the entries' length, so [added] is O(diff) */
};

let empty: t = {
  use_mode: None,
  entries: [],
  size: 0,
};

let extend = (ctx: t, entry): t => {
  ...ctx,
  entries: [entry, ...ctx.entries],
  size: ctx.size + 1,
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

/* A question about what is in scope. Everything that depends on a ctx asks
   one, and [ask] is the only way to answer it: that is what lets an item's
   check be reused while its questions have the answers they had (see
   [recording]). It is answered by the newest entry of the kinds [among]
   that goes by the name, or by every one of them, newest first. */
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
  | Bound(TyVar.t)
  /* the name its binder has in the term being read, as a type in that term
     does before it is resolved ([refers_in_term]) */
  | InTerm(TyVar.t)
  /* whatever its name is, as what defines a type: an alias, or a value that
     may be a module */
  | Definition;

[@deriving show({ with_path: false })]
type how_many =
  | Newest
  | Every;

[@deriving show({ with_path: false })]
type question = {
  how_many,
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
  let rank_by =
    fun
    | Written(_) => 0
    | Bound(_) => 1
    | InTerm(_) => 2
    | Definition => 3;
  let rank_how_many =
    fun
    | Newest => 0
    | Every => 1;
  let compare_by = (a, b) =>
    switch (a, b) {
    | (Written(a), Written(b)) => String.compare(a, b)
    | (Bound(a), Bound(b))
    | (InTerm(a), InTerm(b)) => TyVar.compare(a, b)
    | (Written(_) | Bound(_) | InTerm(_) | Definition, _) =>
      Int.compare(rank_by(a), rank_by(b))
    };
  let compare = (a, b) =>
    switch (Int.compare(rank(a.among), rank(b.among))) {
    | 0 =>
      switch (
        Int.compare(rank_how_many(a.how_many), rank_how_many(b.how_many))
      ) {
      | 0 => compare_by(a.by, b.by)
      | c => c
      }
    | c => c
    };
  let hash = ({ how_many, among, by }) =>
    48
    * (
      switch (by) {
      | Written(x) => String.hash(x)
      | Bound(x)
      | InTerm(x) => TyVar.hash(x)
      | Definition => 0
      }
    )
    + 6
    * (2 * rank_by(by) + rank_how_many(how_many))
    + rank(among);
};

/* Whether [x], a name in the term being read, is one of [v]'s. A name as
   written refers to a binder by what it is written as; a renaming, which only
   a type that statics or elaboration made has, is not written, and is found
   by itself, as is any other name that was given. */
let refers_in_term = (x: TyVar.t, v: tvar_entry): bool =>
  switch (TyVar.as_written(x)) {
  | Some(written) =>
    String.equal(TyVar.written(v.in_term), written)
    && (
      Option.is_some(TyVar.as_written(v.in_term))
      || Option.is_some(TyVar.site(v.in_term))
    )
  | None => TyVar.equal(v.in_term, x) || TyVar.equal(v.name, x)
  };

/* The same for a value, whose binder has the name written in every term. */
let value_refers_in_term = (x: TyVar.t, v: var_entry): bool =>
  switch (TyVar.as_written(x)) {
  | Some(written) => String.equal(TyVar.written(v.name), written)
  | None => TyVar.equal(v.name, x)
  };

/* Whether a value of type [typ] may be a module, as far as the form of the type
   says: a name can stand for a signature. */
let rec may_be_module = (typ: TermBase.typ_t): bool =>
  switch (typ.term) {
  | Sig(_)
  | Var(_)
  | TypeMember(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypParamAp(_)
  | Rec(_) => true
  | Parens(typ)
  | Projector(_, typ) => may_be_module(typ)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | ExplicitNonlabel
  | Label(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | TupLabel(_)
  | Poly(_)
  | TypAbs(_)
  | TypTuple(_)
  | ProofOf(_) => false
  };

let answers = ({ among, by, how_many: _ }: question, entry: entry): bool => {
  let var_named = (v: var_entry) =>
    switch (by) {
    | Written(x) => String.equal(TyVar.written(v.name), x)
    | Bound(x) => TyVar.equal(v.name, x)
    | InTerm(x) => value_refers_in_term(x, v)
    | Definition => may_be_module(v.typ)
    };
  let tvar_named = (v: tvar_entry) =>
    switch (by) {
    | Written(x) => String.equal(TyVar.written(v.name), x)
    | Bound(x) => TyVar.equal(v.name, x)
    | InTerm(x) => refers_in_term(x, v)
    | Definition =>
      switch (v.kind) {
      | Singleton(_) => true
      | Abstract => false
      }
    };
  switch (entry, among) {
  | (TVarEntry(v), Types | TypesOrValues) => tvar_named(v)
  | (VarEntry(v), Values | ValuesOrConstructors | TypesOrValues) =>
    var_named(v)
  | (ConstructorEntry(v), Constructors | ValuesOrConstructors) =>
    var_named(v)
  | (LivelitEntry({ name, _ }), Livelits) =>
    switch (by) {
    | Written(x) => String.equal(name, x)
    | Bound(_)
    | InTerm(_)
    | Definition => false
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
 * the index, which holds each name's entries of each kind, newest first, and
 * where in the list each is -- what the scan would have found. A ctx not ending in it
 * (Ctx.filter_shadowed builds one, say) is scanned to the end as before. A
 * name that misses (a lookup as a type variable, say, of what turns out to
 * be a variable) used to scan every builtin.
 *
 * INVARIANT: the index is only right because Builtins.ctx_entries is built
 * once, at module initialization, and never changes afterwards; the lookup
 * recognizes it by physical equality. Anything that makes the builtin ctx
 * dynamic (per-project livelits, builtins defined in configuration) must
 * call index_tail again with the new list. */
type by_written = Hashtbl.t(string, list((int, entry)));
type tail_index = {
  tail: list(entry),
  types: by_written,
  values: by_written,
  ctrs: by_written,
  livelits: by_written,
  /* all those by [Definition], and where they are */
  definitions: list((int, entry)),
};

let tail_index: ref(option(tail_index)) = ref(None);

let index_tail = (tail: list(entry)): unit => {
  let placed = List.mapi(tail, ~f=(i, entry) => (i, entry));
  let table = (): by_written => Hashtbl.create(~size=256, (module String));
  let (types, values, ctrs, livelits) = (table(), table(), table(), table());
  /* From the oldest, so each name's newest entry comes to be first. */
  List.iter(
    ~f=
      ((i, entry)) => {
        let (tbl, key) =
          switch (entry) {
          | TVarEntry(v) => (types, TyVar.written(v.name))
          | VarEntry(v) => (values, TyVar.written(v.name))
          | ConstructorEntry(v) => (ctrs, TyVar.written(v.name))
          | LivelitEntry(v) => (livelits, v.name)
          };
        Hashtbl.add_multi(tbl, ~key, ~data=(i, entry));
      },
    List.rev(placed),
  );
  let definition = {
    how_many: Every,
    among: TypesOrValues,
    by: Definition,
  };
  tail_index :=
    Some({
      tail,
      types,
      values,
      ctrs,
      livelits,
      definitions:
        List.filter(placed, ~f=((_, entry)) => answers(definition, entry)),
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

/* The entries of the indexed tail that answer the question, newest first. */
let indexed = (ix: tail_index, q: question): list(entry) => {
  let find = tbl =>
    switch (q.by) {
    | Written(x) => Hashtbl.find_multi(tbl, x)
    | Bound(x)
    | InTerm(x) => Hashtbl.find_multi(tbl, TyVar.written(x))
    | Definition => ix.definitions
    };
  let merge = List.merge(~compare=((i, _), (j, _)) => Int.compare(i, j));
  let found =
    switch (q.among) {
    | Types => find(ix.types)
    | Values => find(ix.values)
    | Constructors => find(ix.ctrs)
    | Livelits => find(ix.livelits)
    | ValuesOrConstructors => merge(find(ix.values), find(ix.ctrs))
    | TypesOrValues =>
      switch (q.by) {
      | Definition => ix.definitions
      | Written(_)
      | Bound(_)
      | InTerm(_) => merge(find(ix.types), find(ix.values))
      }
    };
  let answer = ((_, e)) => answers(q, e) ? Some(e) : None;
  switch (q.how_many) {
  | Newest => Option.to_list(List.find_map(found, ~f=answer))
  | Every => List.filter_map(found, ~f=answer)
  };
};

/* The question's answer: the entries that answer it, newest first; at most
   one if it asks for the newest. */
let find = (q: question, entries: list(entry)): list(entry) => {
  let rec go = (above, entries) =>
    switch (tail_index^, entries) {
    | (Some(ix), _) when phys_equal(entries, ix.tail) =>
      List.rev_append(above, indexed(ix, q))
    | (_, []) => List.rev(above)
    | (_, [e, ...rest]) =>
      switch (answers(q, e), q.how_many) {
      | (true, Newest) => [e]
      | (true, Every) => go([e, ...above], rest)
      | (false, Newest | Every) => go(above, rest)
      }
    };
  go([], entries);
};

/* Whether two entries are the same version of the same binding, which is
   what an answer is compared by across an edit: an item is reused where it
   holds of every answer the item got. So whatever a look-up can tell of an
   entry has to be compared here, or an edit that changes only that reuses a
   check it should not. A type is compared up to ids but those of the places
   that a use can jump to (TypVersion): a recursive alias gets a fresh binder
   each analysis. */
let entry_equal = (a: entry, b: entry): bool => {
  let var_equal = (a: var_entry, b: var_entry) =>
    TyVar.equal(a.name, b.name)
    && Id.equal(a.id, b.id)
    && TypVersion.same(a.typ, b.typ)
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
       )
    /* `module B = A` and a copy of A with the same signature differ in
       nothing else. */
    && Option.equal(TypVersion.same, a.stands_for, b.stands_for);
  phys_equal(a, b)
  || (
    switch (a, b) {
    | (VarEntry(a), VarEntry(b))
    | (ConstructorEntry(a), ConstructorEntry(b)) => var_equal(a, b)
    | (TVarEntry(a), TVarEntry(b)) =>
      TyVar.equal(a.name, b.name)
      && TyVar.equal(a.in_term, b.in_term)
      && Id.equal(a.id, b.id)
      && TypKind.equal(a.typ_kind, b.typ_kind)
      && (
        switch (a.kind, b.kind) {
        | (Singleton(a), Singleton(b)) =>
          TypVersion.same(a, b)
          /* Other names of it leave what it is the same; this says how it
             shows where they are out of scope. */
          && Bool.equal(
               IdTagged.is_called_hidden(a),
               IdTagged.is_called_hidden(b),
             )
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

let map_entry_typ = (f: TermBase.typ_t => TermBase.typ_t, entry: entry): entry => {
  let var = (v: var_entry) => {
    ...v,
    typ: f(v.typ),
  };
  switch (entry) {
  | VarEntry(v) => VarEntry(var(v))
  | ConstructorEntry(v) => ConstructorEntry(var(v))
  | TVarEntry({ kind: Singleton(ty), _ } as v) =>
    TVarEntry({
      ...v,
      kind: Singleton(f(ty)),
    })
  | TVarEntry({ kind: Abstract, _ })
  | LivelitEntry(_) => entry
  };
};

/* What a computation read of the ctx it started from: each question it
   asked that its own bindings did not answer, with the answer then ([]:
   nothing went by the name, which an insertion can change). Of a question
   for every entry, its own bindings answer a part, and the rest is here. The
   mode it started under is read by all. */
type reads = {
  asked: list((question, list(entry))),
  from_mode: option(Operators.mode),
  /* whether asking again tells if the answers are the same. Not when the
     computation read a whole ctx, or one the outside's entries were
     rebuilt into and that answers otherwise. */
  again: bool,
};

type trace = {
  base: t,
  table: Hashtbl.t(question, list(entry)),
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

let ask_base = (tr: trace, q: question): list(entry) =>
  Hashtbl.find_or_add(tr.table, q, ~default=() => find(q, tr.base.entries));

/* The answer to a question in CTX, as [find] gives it. What the ctx being
   traced answers is recorded; what was bound since is the computation's
   own. */
let ask = (ctx: t, q: question): list(entry) =>
  switch (active^) {
  | None => find(q, ctx.entries)
  | Some(tr) =>
    /* CTX does not extend the base: built up from nothing or the builtins,
       it says nothing of the outside, but entries of the outside in it do:
       then the base has to give the same answer, behind the computation's
       own entries if it asks for every one. */
    let elsewhere = found => {
      let outer =
        switch (q.how_many, found) {
        | (Newest, [_, ..._]) => has_outer(tr, found)
        | (Newest, [])
        | (Every, _) => has_outer(tr, ctx.entries)
        };
      if (outer) {
        let base = ask_base(tr, q);
        let own = List.length(found) - List.length(base);
        let same =
          switch (q.how_many) {
          | Newest => own == 0
          | Every => own >= 0
          };
        if (!(same && List.equal(phys_equal, List.drop(found, own), base))) {
          tr.repeatable = false;
        };
      };
      found;
    };
    let rec go = (above, entries) =>
      if (phys_equal(entries, tr.base.entries)) {
        List.rev_append(above, ask_base(tr, q));
      } else {
        switch (entries) {
        | [] => elsewhere(List.rev(above))
        | _ when is_indexed_tail(entries) =>
          elsewhere(List.rev_append(above, find(q, entries)))
        | [e, ...rest] =>
          switch (answers(q, e), q.how_many) {
          | (true, Newest) => extends(tr, ctx) ? [e] : elsewhere([e])
          | (true, Every) => go([e, ...above], rest)
          | (false, Newest | Every) => go(above, rest)
          }
        };
      };
    go([], ctx.entries);
  };

let ask_newest = (ctx: t, among: among, by: by): option(entry) =>
  List.hd(
    ask(
      ctx,
      {
        how_many: Newest,
        among,
        by,
      },
    ),
  );

/* A read of everything in CTX, so also that nothing else is bound: of a ctx
   that is the base with bindings added, it is a read of the base even where the
   base has nothing but the builtins, as a program's first item has. */
let read_whole = (ctx: t): unit =>
  switch (active^) {
  | Some(tr) when extends(tr, ctx) || has_outer(tr, ctx.entries) =>
    tr.repeatable = false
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

let once_for_each = (f: t => 'a): (t => 'a) => {
  /* by size, which tells most ctxs of one program apart */
  let table: Hashtbl.t(int, list((t, 'a))) =
    Hashtbl.create(~size=16, (module Int));
  ctx => {
    let same_size = Hashtbl.find_multi(table, ctx.size);
    switch (List.Assoc.find(same_size, ctx, ~equal=phys_equal)) {
    | Some(v) => v
    | None =>
      let v = f(ctx);
      Hashtbl.add_multi(table, ~key=ctx.size, ~data=(ctx, v));
      v;
    };
  };
};

let same_answers = (ctx: t, reads: reads): bool =>
  reads.again
  && Poly.equal(reads.from_mode, ctx.use_mode)
  && List.for_all(reads.asked, ~f=((q, was)) =>
       List.equal(entry_equal, was, find(q, ctx.entries))
     );

let answered_by = (reads: reads, entries: list(entry)): bool =>
  !reads.again
  || List.exists(reads.asked, ~f=((_, answer)) =>
       List.exists(answer, ~f=e => List.exists(entries, ~f=phys_equal(e)))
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
    stands_for: None,
  };
  let answer =
    List.concat_map(reads.asked, ~f=((q, _)) => find(q, ctx.entries));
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
          in_term: TyVar.of_written(x),
          id: Id.mk(),
          kind: Singleton(bad),
          typ_kind: TypKind.Type,
        }),
      ]
    )
    |> List.filter(~f=e =>
         !List.exists(reads.asked, ~f=((q, _)) => answers(q, e))
       );
  of_entries(~use_mode=ctx.use_mode, decoys @ kept);
};

let use_mode = (ctx: t): option(Operators.mode) => ctx.use_mode;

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
  ask_newest(ctx, Types, Bound(name)) |> as_tvar;
let lookup_tvar = (ctx: t, name: TyVar.t): option(kind) =>
  lookup_tvar_entry(ctx, name) |> Option.map(~f=(v: tvar_entry) => v.kind);
let lookup_tvar_id = (ctx: t, name: TyVar.t): option(Id.t) =>
  lookup_tvar_entry(ctx, name) |> Option.map(~f=(v: tvar_entry) => v.id);

let lookup_tvar_typ_kind = (ctx: t, name: TyVar.t): option(TypKind.t) =>
  lookup_tvar_entry(ctx, name)
  |> Option.map(~f=(v: tvar_entry) => v.typ_kind);

let lookup_livelit = (ctx: t, name: string): option(LivelitCtx.raw_livelit) =>
  switch (ask_newest(ctx, Livelits, Written(name))) {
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
  ask_newest(ctx, Values, Written(name)) |> as_var;

/* The value bound exactly as [name], as a resolved type names it. */
let lookup_var_named = (ctx: t, name: TyVar.t): option(var_entry) =>
  ask_newest(ctx, Values, Bound(name)) |> as_var;

let lookup_ctr = (ctx: t, name: string): option(var_entry) =>
  switch (ask_newest(ctx, Constructors, Written(name))) {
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
  switch (ask_newest(ctx, ValuesOrConstructors, Written(name))) {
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
  switch (ask_newest(ctx, TypesOrValues, Bound(name))) {
  | Some(TVarEntry(v)) => Some(`TVar(v))
  | Some(VarEntry(v)) => Some(`Var(v))
  | Some(ConstructorEntry(_) | LivelitEntry(_))
  | None => None
  };

let name_of_type_or_value = (entry: entry): option(TyVar.t) =>
  switch (entry) {
  | TVarEntry({ name, _ })
  | VarEntry({ name, _ }) => Some(name)
  | ConstructorEntry(_)
  | LivelitEntry(_) => None
  };

let lookup_in_term = (ctx: t, x: TyVar.t): option(TyVar.t) =>
  ask_newest(ctx, Types, InTerm(x)) |> Option.bind(~f=name_of_type_or_value);

/* The newest type or value [x] may be as the root of a path. */
let lookup_root_in_term = (ctx: t, x: TyVar.t): option(TyVar.t) =>
  ask_newest(ctx, TypesOrValues, InTerm(x))
  |> Option.bind(~f=name_of_type_or_value);

let newest_type_written = (ctx: t, written: string): option(TyVar.t) =>
  ask_newest(ctx, Types, Written(written))
  |> Option.bind(~f=name_of_type_or_value);

let newest_type_or_value_written = (ctx: t, written: string): option(TyVar.t) =>
  ask_newest(ctx, TypesOrValues, Written(written))
  |> Option.bind(~f=name_of_type_or_value);

/* All constructor entries with a given name, innermost first.
   Multiple sum types in scope can declare a constructor of the same
   name — `lookup_ctr` returns just the innermost one (its OCaml-style
   shadowing semantics), while this helper exposes every candidate so
   higher-level code can disambiguate (typically by analysis type). */
let lookup_ctrs = (ctx: t, name: string): list(var_entry) =>
  ask(
    ctx,
    {
      how_many: Every,
      among: Constructors,
      by: Written(name),
    },
  )
  |> List.filter_map(
       ~f=
         fun
         | ConstructorEntry(c) => Some(c)
         | VarEntry(_)
         | TVarEntry(_)
         | LivelitEntry(_) => None,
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
  | TupLabel(_, _)
  | ExplicitNonlabel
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

/* [retail(~from, ~onto)] maps a ctx built by extending FROM (physically: a
   ctx some analysis consed onto it) to the same ctx over ONTO, and anything
   else to None. It is for repairing every ctx of an analyzed subtree at
   once, so the rebuilt prefixes are memoized and shared: mapping them all
   costs the number of distinct prefix cells, not the sum of their lengths.
   The prefix's entries are the same objects, so they are as local to an
   item as they were (see [ask]). */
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
  prepend_entries(
    ctx,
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
    ),
  );
};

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

/* The entries of [scope] bound since [ctx] are the computation's own, so to
   note something on one of them reads nothing of the outside. */
let note_modules =
    (~notes: list((TyVar.t, TermBase.typ_t)), ~ctx: t, scope: t): t =>
  List.is_empty(notes)
    ? scope
    : {
      ...
        prepend_entries(
          ctx,
          List.map(added(scope, ctx), ~f=entry =>
            switch (entry) {
            | VarEntry(entry) =>
              switch (List.Assoc.find(notes, entry.name, ~equal=TyVar.equal)) {
              | Some(module_) =>
                VarEntry({
                  ...entry,
                  stands_for: Some(module_),
                })
              | None => VarEntry(entry)
              }
            | ConstructorEntry(_)
            | TVarEntry(_)
            | LivelitEntry(_) => entry
            }
          ),
        ),
      use_mode: scope.use_mode,
    };

/* Removes shadowed variables from the context. A type variable is shadowed
   by a later one with the same written name, whatever site binds it. */
let filter_shadowed = (ctx: t): t => {
  read_whole(ctx);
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
};

let filter_stepper_filter_variables = (ctx: t): t => {
  read_whole(ctx);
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
};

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

let definitions = (ctx: t): list(entry) =>
  ask(
    ctx,
    {
      how_many: Every,
      among: TypesOrValues,
      by: Definition,
    },
  );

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
