open Util;
module StringMap = Maps.StringMap;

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

/* An entry where it is bound in a ctx: an object made for that, so it is in
   another ctx only if that was made by binding more, and then all below it is
   there too. */
type placed = {
  /* how many entries are below it */
  at: int,
  entry,
};

/* The entries of a ctx by what they are asked for by: the name written, or
   that they define a type. Each list is newest first. */
type index = {
  types: StringMap.t(list(placed)),
  /* those types whose name in the term they are read from is written otherwise
     than their name, by that one */
  in_term: StringMap.t(list(placed)),
  values: StringMap.t(list(placed)),
  constructors: StringMap.t(list(placed)),
  livelits: StringMap.t(list(placed)),
  definitions: list(placed),
};

type t = {
  use_mode: option(Operators.mode), // None if elaboration has already occurred
  entries: list(entry), /* newest first */
  size: int, /* the entries' length, so [added] is O(diff) */
  /* the newest of [entries] */
  top: option(placed),
  /* [entries] once more, so that a look-up doesn't walk them: a program's last
     item has all the others in scope */
  index,
};

let empty: t = {
  use_mode: None,
  entries: [],
  size: 0,
  top: None,
  index: {
    types: StringMap.empty,
    in_term: StringMap.empty,
    values: StringMap.empty,
    constructors: StringMap.empty,
    livelits: StringMap.empty,
    definitions: [],
  },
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

/* What can say what a type is: an alias, and a value that may be a module. */
let is_definition = (entry: entry): bool =>
  switch (entry) {
  | TVarEntry({ kind: Singleton(_), _ }) => true
  | VarEntry({ typ, _ }) => may_be_module(typ)
  | TVarEntry({ kind: Abstract, _ })
  | ConstructorEntry(_)
  | LivelitEntry(_) => false
  };

let extend = (ctx: t, entry): t => {
  let placed = {
    at: ctx.size,
    entry,
  };
  let add = (table, written) =>
    StringMap.update(table, written, ~f=named =>
      [placed, ...Option.value(named, ~default=[])]
    );
  let ix = ctx.index;
  let ix =
    switch (entry) {
    | TVarEntry({ name, in_term, _ }) =>
      let written = TyVar.written(name);
      let read_as = TyVar.written(in_term);
      {
        ...ix,
        types: add(ix.types, written),
        in_term:
          String.equal(written, read_as)
            ? ix.in_term : add(ix.in_term, read_as),
      };
    | VarEntry({ name, _ }) => {
        ...ix,
        values: add(ix.values, TyVar.written(name)),
      }
    | ConstructorEntry({ name, _ }) => {
        ...ix,
        constructors: add(ix.constructors, TyVar.written(name)),
      }
    | LivelitEntry({ name, _ }) => {
        ...ix,
        livelits: add(ix.livelits, name),
      }
    };
  {
    ...ctx,
    entries: [entry, ...ctx.entries],
    size: ctx.size + 1,
    top: Some(placed),
    index:
      is_definition(entry)
        ? {
          ...ix,
          definitions: [placed, ...ix.definitions],
        }
        : ix,
  };
};

/* prepend a newest-first run of entries */
let prepend_entries = (ctx: t, new_entries: list(entry)): t =>
  List.fold_right(~f=(e, ctx) => extend(ctx, e), ~init=ctx, new_entries);

let of_entries = (~use_mode=None, entries: list(entry)): t => {
  ...prepend_entries(empty, entries),
  use_mode,
};

/* As data and in text a ctx is its entries, from which its index is made. */
module Saved = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type saved = {
    use_mode: option(Operators.mode),
    entries: list(entry),
  };
  let of_ctx = ({ use_mode, entries, _ }: t): saved => {
    use_mode,
    entries,
  };
  let to_ctx = ({ use_mode, entries }: saved): t =>
    of_entries(~use_mode, entries);
};
let pp = (f, ctx: t) => Saved.pp_saved(f, Saved.of_ctx(ctx));
let show = (ctx: t) => Saved.show_saved(Saved.of_ctx(ctx));
let sexp_of_t = (ctx: t) => Saved.sexp_of_saved(Saved.of_ctx(ctx));
let t_of_sexp = sexp => Saved.to_ctx(Saved.saved_of_sexp(sexp));
let yojson_of_t = (ctx: t) => Saved.yojson_of_saved(Saved.of_ctx(ctx));
let t_of_yojson = json => Saved.to_ctx(Saved.saved_of_yojson(json));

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

/* Two lists of placed entries, newest first, as one. */
let both = (a: list(placed), b: list(placed)): list(placed) =>
  switch (a, b) {
  | ([], one)
  | (one, []) => one
  | ([_, ..._], [_, ..._]) =>
    List.merge(a, b, ~compare=(a, b) => Int.compare(b.at, a.at))
  };

/* The question's answer: the entries that answer it, newest first; at most
   one if it asks for the newest. */
let find = (q: question, { index: ix, _ }: t): list(placed) => {
  Work.step(1);
  let written =
    switch (q.by) {
    | Written(x) => Some(x)
    | Bound(x)
    | InTerm(x) => Some(TyVar.written(x))
    | Definition => None
    };
  let found =
    switch (written) {
    | None => ix.definitions
    | Some(x) =>
      let named = table =>
        Option.value(StringMap.find(table, x), ~default=[]);
      let types = () =>
        switch (q.by) {
        | InTerm(_) => both(named(ix.types), named(ix.in_term))
        | Written(_)
        | Bound(_)
        | Definition => named(ix.types)
        };
      switch (q.among) {
      | Types => types()
      | Values => named(ix.values)
      | Constructors => named(ix.constructors)
      | Livelits => named(ix.livelits)
      | ValuesOrConstructors =>
        both(named(ix.values), named(ix.constructors))
      | TypesOrValues => both(types(), named(ix.values))
      };
    };
  let is_answer = ({ entry, _ }: placed) => {
    Work.step(1);
    answers(q, entry);
  };
  switch (q.how_many) {
  | Newest => Option.to_list(List.find(found, ~f=is_answer))
  | Every =>
    /* what the index has as it is, if all of it answers: the same object from
       item to item, which [same_entries] relies on */
    switch (q.by, q.among) {
    | (Written(_), _)
    | (Definition, TypesOrValues) => found
    | (Bound(_) | InTerm(_) | Definition, _) =>
      List.filter(found, ~f=is_answer)
    }
  };
};

/* Whether two entries are the same version of the same binding, which is
   what an answer is compared by across an edit: an item is reused where it
   holds of every answer the item got. So whatever a look-up can tell of an
   entry has to be compared here, or an edit that changes only that reuses a
   check it should not. A type is compared up to ids but those of the places
   that a use can jump to (TypVersion): a recursive alias gets a fresh binder
   each analysis. */
let entry_equal = (a: entry, b: entry): bool => {
  Work.step(1);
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
  asked: list((question, list(placed))),
  from_mode: option(Operators.mode),
  /* whether asking again tells if the answers are the same. Not when the
     computation read a whole ctx, or one the outside's entries were
     rebuilt into and that answers otherwise. */
  again: bool,
};

type trace = {
  base: t,
  table: Hashtbl.t(question, list(placed)),
  mutable repeatable: bool,
};
let active: ref(option(trace)) = ref(None);

/* The entries of CTX that are found where ENTRY would be. */
let beside = ({ index: ix, _ }: t, entry: entry): list(placed) => {
  let (table, written) =
    switch (entry) {
    | TVarEntry({ name, _ }) => (ix.types, TyVar.written(name))
    | VarEntry({ name, _ }) => (ix.values, TyVar.written(name))
    | ConstructorEntry({ name, _ }) => (
        ix.constructors,
        TyVar.written(name),
      )
    | LivelitEntry({ name, _ }) => (ix.livelits, name)
    };
  Option.value(StringMap.find(table, written), ~default=[]);
};

/* Whether CTX is BASE with bindings added: the newest of BASE is bound in it,
   and then all that is below that. */
let extends = (~base: t, ctx: t): bool =>
  phys_equal(ctx.entries, base.entries)
  || ctx.size >= base.size
  && (
    switch (base.top) {
    | None => true
    | Some(top) =>
      let rec go = (placed: list(placed)) =>
        switch (placed) {
        | [p, ...rest] when p.at > top.at =>
          Work.step(1);
          go(rest);
        | [p, ..._] => phys_equal(p, top)
        | [] => false
        };
      Work.step(1);
      go(beside(ctx, top.entry));
    }
  );

/* The builtins' ctx: they are in every ctx, whatever it was built from. */
let builtins: ref(t) = ref(empty);
let register_builtins = (ctx: t): unit => builtins := ctx;

let has = (ctx: t, entry: entry): bool => {
  Work.step(1);
  List.exists(beside(ctx, entry), ~f=p => phys_equal(p.entry, entry));
};

/* Whether an entry came from the trace's base, by identity: a ctx rebuilt from
   others holds the same entries. */
let is_outer = (tr: trace, entry: entry): bool =>
  has(tr.base, entry) && !has(builtins^, entry);

/* Whether any in CTX did. */
let has_outer = (tr: trace, ctx: t): bool => {
  let rec go = entries =>
    !phys_equal(entries, builtins^.entries)
    && (
      switch (entries) {
      | [] => false
      | [e, ...rest] => is_outer(tr, e) || go(rest)
      }
    );
  go(ctx.entries);
};

let ask_base = (tr: trace, q: question): list(placed) =>
  Hashtbl.find_or_add(tr.table, q, ~default=() => find(q, tr.base));

/* The answer to a question in CTX, as [find] gives it. What the ctx being
   traced answers is recorded; what was bound since is the computation's
   own. */
let ask = (ctx: t, q: question): list(placed) => {
  let found = find(q, ctx);
  switch (active^) {
  | None => ()
  | Some(tr) when extends(~base=tr.base, ctx) =>
    switch (q.how_many, found) {
    | (Newest, [{ at, _ }, ..._]) when at >= tr.base.size => ()
    | (Newest | Every, _) => ignore(ask_base(tr, q): list(placed))
    }
  | Some(tr) =>
    /* CTX does not extend the base: built up from nothing or the builtins,
       it says nothing of the outside, but entries of the outside in it do:
       then the base has to give the same answer, behind the computation's
       own entries if it asks for every one. */
    let outer =
      switch (q.how_many, found) {
      | (Newest, [{ entry, _ }, ..._]) => is_outer(tr, entry)
      | (Newest, [])
      | (Every, _) => has_outer(tr, ctx)
      };
    if (outer) {
      let base = ask_base(tr, q);
      let own = List.length(found) - List.length(base);
      let same =
        switch (q.how_many) {
        | Newest => own == 0
        | Every => own >= 0
        };
      let same_entry = (a: placed, b: placed) =>
        phys_equal(a.entry, b.entry);
      if (!(same && List.equal(same_entry, List.drop(found, own), base))) {
        tr.repeatable = false;
      };
    };
  };
  found;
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
  )
  |> Option.map(~f=({ entry, _ }: placed) => entry);

/* A read of everything in CTX, so also that nothing else is bound: of a ctx
   that is the base with bindings added, it is a read of the base even where the
   base has nothing but the builtins, as a program's first item has. */
let read_whole = (ctx: t): unit =>
  switch (active^) {
  | Some(tr) when extends(~base=tr.base, ctx) || has_outer(tr, ctx) =>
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

/* Whether two answers have the same entries. Of a question for every entry
   they can be as long as the program, and each item's is that of the item
   before with a few more: [compared] has for a list the last one it was
   compared with, so all items' together cost what the last one's does.
   VALID for good: it depends on the two lists alone. */
let compared: ObjectTable.t(list(placed), (list(placed), bool)) =
  ObjectTable.create();
let same_entries = (was: list(placed), now: list(placed)): bool => {
  let known = (was, now) =>
    switch (ObjectTable.find(compared, was)) {
    | Some((with_, same)) when phys_equal(with_, now) => Some(same)
    | Some(_)
    | None => None
    };
  /* [above]: the lists passed on the way, all the same so far */
  let rec go = (above, was: list(placed), now: list(placed)) => {
    let settle = same => {
      List.iter(above, ~f=((was, now)) =>
        ObjectTable.set(compared, was, (now, same))
      );
      same;
    };
    if (phys_equal(was, now)) {
      settle(true);
    } else {
      switch (was, now) {
      | ([a], [b]) => settle(entry_equal(a.entry, b.entry))
      | ([a, ...was'], [b, ...now']) =>
        switch (known(was, now)) {
        | Some(same) => settle(same)
        | None =>
          let above = [(was, now), ...above];
          entry_equal(a.entry, b.entry)
            ? go(above, was', now')
            : {
              List.iter(above, ~f=((was, now)) =>
                ObjectTable.set(compared, was, (now, false))
              );
              false;
            };
        }
      | ([], _)
      | (_, []) => settle(false)
      };
    };
  };
  go([], was, now);
};

let same_answers = (ctx: t, reads: reads): bool =>
  reads.again
  && Poly.equal(reads.from_mode, ctx.use_mode)
  && List.for_all(reads.asked, ~f=((q, was)) =>
       same_entries(was, find(q, ctx))
     );

let answered_by = (reads: reads, entries: list(entry)): bool =>
  !reads.again
  || List.exists(reads.asked, ~f=((_, answer)) =>
       List.exists(answer, ~f=({ entry, _ }: placed) =>
         List.exists(entries, ~f=phys_equal(entry))
       )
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
    List.concat_map(reads.asked, ~f=((q, _)) => find(q, ctx))
    |> List.map(~f=({ entry, _ }: placed) => entry);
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
  |> List.filter_map(~f=({ entry, _ }: placed) =>
       switch (entry) {
       | ConstructorEntry(c) => Some(c)
       | VarEntry(_)
       | TVarEntry(_)
       | LivelitEntry(_) => None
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
  let rec go = (size: int, entries: list(entry)): t =>
    switch (entries) {
    | [e, ...rest] when size > from.size =>
      switch (PhysEntries.find_opt(memo, entries)) {
      | Some(r) => r
      | None =>
        let r = extend(go(size - 1, rest), e);
        PhysEntries.add(memo, entries, r);
        r;
      }
    | _ => onto
    };
  ctx =>
    extends(~base=from, ctx)
      ? Some({
          ...go(ctx.size, ctx.entries),
          use_mode: ctx.use_mode,
        })
      : None;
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
  | Some(tr)
      when
        !extends(~base=tr.base, ctx_before)
        && List.exists(added, ~f=is_outer(tr)) =>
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

let every_definition = {
  how_many: Every,
  among: TypesOrValues,
  by: Definition,
};

let definitions = (ctx: t): list(entry) =>
  ask(ctx, every_definition) |> List.map(~f=({ entry, _ }: placed) => entry);

let fold_definitions = (~init: 'a, ~f: (t, 'a, entry) => 'a): (t => 'a) => {
  /* VALID for good: [f] is given nothing but what is in the list. */
  let folded: ObjectTable.t(list(placed), (t, 'a)) = ObjectTable.create();
  /* [newer]: the lists passed on the way, the shortest first */
  let rec last_folded = (newer, definitions) =>
    switch (definitions) {
    | [] => (newer, (empty, init))
    | [_, ...older] =>
      switch (ObjectTable.find(folded, definitions)) {
      | Some(so_far) => (newer, so_far)
      | None =>
        last_folded(
          [(definitions, List.hd_exn(definitions)), ...newer],
          older,
        )
      }
    };
  ctx => {
    let (newer, so_far) = last_folded([], ask(ctx, every_definition));
    let (_, folded_all) =
      untraced(() =>
        List.fold(
          newer,
          ~init=so_far,
          ~f=((ctx, acc), (definitions, { entry, _ }: placed)) => {
            Work.step(1);
            let ctx = extend(ctx, entry);
            let so_far = (ctx, f(ctx, acc, entry));
            ObjectTable.set(folded, definitions, so_far);
            so_far;
          },
        )
      );
    folded_all;
  };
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
