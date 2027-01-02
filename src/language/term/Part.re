module Typ = TermBase.Typ;

type t = {
  id: int,
  typ: Typ.t,
  form,
  around: list(binder),
  names: named_around,
  mutable busy: bool,
}
and form =
  | Unknown(TermBase.type_provenance)
  | Atom(Atom.cls)
  | DrvQuoteTy(DrvSort.t)
  | Label(string)
  | Name(TyVar.t)
  | Param(int, int)
  | Again(int, definition)
  | Own(int, string)
  | Outside(int, Grammar.member_root)
  | List(t)
  | Arrow(t, option(TyVar.t), t)
  | Prod(tuple(t))
  | Sum(ConstructorMap.ordered(t))
  | Abs(option(int), t)
  | Poly(option(int), t)
  | Rec(definition)
  | Apply(t, list(t))
  | Project(t, option(string))
  | Extend(t, t)
  | Sig(signature)
  | Member(path, string)
  | Type_of(path)
and entry('a) = {
  value: TupleEntry.t('a),
  closed: bool,
}
and tuple('a) = {
  entries: Lazy.t(list(entry('a))),
  named: string => option('a),
  is_open: Lazy.t(bool),
}
and definition = {
  binder: TPat.t,
  body: Lazy.t(t),
  whole: option(Lazy.t(t)),
}
and signature = {
  members: list((string, member)),
  named_members: string => list(member),
  holes: Sig.holes,
  open_items: list(open_item),
}
and open_item = {
  site: Id.t,
  is_whole: bool,
  mentions: list(t),
}
and member =
  | Value(t)
  | Manifest(definition)
  | Abstract(int)
and binder =
  | Params(list(TPat.t))
  | Members(Lazy.t(t))
and path =
  | Root(TyVar.t)
  | Sibling(int, string)
  | Beyond(int, string)
  | Select(path, string)
  | Call(path, path)
  | Tuple(list(TupleEntry.t(path)))
  | Instantiate(path, list(t))
  | Narrow(path, t)
  | Ended(Grammar.hidden(IdTagged.IdTag.t))
  | This(option(int))
  | Literal(Atom.t)
  | Unfinished(TermBase.type_provenance)
and named_around = {
  depth: int,
  bound: Ctx.TyVarMap.t((int, named)),
  signatures: list(int),
  this: option(int),
}
and named =
  | A_value
  | A_param(int)
  | A_definition(definition);

/* What the names mean at a place in a type. */
type scope = {
  binders: list(binder),
  depth: int,
  /* What a name is, and how many binders were around it. */
  names: Ctx.TyVarMap.t((int, named)),
  /* The signatures around, innermost first, each with its types. */
  signatures: list((int, list((string, member)))),
  /* The thing that this is known of, where it is. */
  this: option(int),
  read: ObjectTable.t(Typ.t, t),
  paths: ObjectTable.t(Typ.t, option(path)),
};

/* What the form of a part rules out. A `?` instead would agree with every
   type, and so hide the mistake. */
let impossible = what => failwith("Part: " ++ what);

let nowhere = {
  binders: [],
  depth: 0,
  names: Ctx.TyVarMap.empty,
  signatures: [],
  this: None,
  read: ObjectTable.create(),
  paths: ObjectTable.create(),
};

let next = ref(0);
let make = (scope, typ, form) => {
  incr(next);
  {
    id: next^,
    typ,
    form,
    around: scope.binders,
    names: {
      depth: scope.depth,
      bound: scope.names,
      signatures: List.map(scope.signatures, ~f=fst),
      this: scope.this,
    },
    busy: false,
  };
};

let is_closed_entry = (entry: TupleEntry.t(Typ.t)) =>
  switch (TupleEntry.type_claim(entry)) {
  | Open => false
  | Closed
  | Written(_) => true
  };

let is_open = ({ value, closed }: entry('a)) =>
  !closed || TupleEntry.label_unknown(value);
let tuple = (entries: list(entry('a))): tuple('a) => {
  let by_name =
    lazy(
      List.filter_map(entries, ~f=({ value, _ }) =>
        TupleEntry.known_label_name(value)
        |> Option.map(~f=name => (name, TupleEntry.value(value)))
      )
      |> String.Map.of_alist_reduce(~f=(first, _) => first)
    );
  {
    entries: Lazy.from_val(entries),
    named: name => Map.find(Lazy.force(by_name), name),
    is_open: lazy(List.exists(entries, ~f=is_open)),
  };
};
let map_tuple = ({ entries, named, is_open }: tuple('a), ~f): tuple('b) => {
  entries:
    lazy(
      List.map(Lazy.force(entries), ~f=({ value, closed }) =>
        {
          value: TupleEntry.map(f, value),
          closed,
        }
      )
    ),
  named: name => Option.map(named(name), ~f),
  is_open,
};

/* How many parameters a binder has, None if it does not say. */
let count = tp =>
  TPat.binds_any_number(tp)
    ? None : Some(List.length(TPat.binders_of(tp)));

/* One path binder, like the self of a signature, but no sibling
   references count it when they count enclosing signatures. */
let under_value = (scope: scope, x, domain) => {
  ...scope,
  depth: scope.depth + 1,
  binders: [Members(domain), ...scope.binders],
  names: Ctx.TyVarMap.set(scope.names, ~key=x, ~data=(scope.depth, A_value)),
  read: ObjectTable.create(),
  paths: ObjectTable.create(),
};

let bound_path = (scope: scope, depth): path =>
  This(Some(scope.depth - depth - 1));

let under_params = (scope, tp) => {
  let binders = TPat.binders_of(tp);
  {
    ...scope,
    binders: [Params(binders), ...scope.binders],
    depth: scope.depth + 1,
    names:
      List.foldi(binders, ~init=scope.names, ~f=(i, names, tp) =>
        switch (TPat.tyvar_of_utpat(tp)) {
        | Some(x) =>
          Ctx.TyVarMap.set(names, ~key=x, ~data=(scope.depth, A_param(i)))
        | None => names
        }
      ),
    read: ObjectTable.create(),
    paths: ObjectTable.create(),
  };
};

/* RIGHT, for a closed type: each form has one case, which gives the same type.
   What a path is made of is read as a path, all else as a type, and only a
   module can stand before a `.`.

   Every object is read once in a scope (TypWalk), and one that has no name of
   the scope in it once for good: it means the same everywhere. */
let rec read = (scope: scope, ty: Typ.t): t =>
  switch (ty.term) {
  | Parens(inner)
  | Projector(_, inner) => read(scope, inner)
  | _ =>
    let is_free =
      scope.depth == 0
      && Ctx.TyVarMap.is_empty(scope.names)
      || !(Option.is_some(scope.this) && TypWalk.holds_this(ty))
      && TypWalk.member_depth(ty) <= 0
      && !
           List.exists(
             TypWalk.free_vars(ty),
             ~f=Ctx.TyVarMap.mem(scope.names),
           );
    let scope = is_free ? nowhere : scope;
    ObjectTable.find_or_add(scope.read, ty, () =>
      switch (TypDeferral.expand_ap(ty)) {
      | Some(written_out) => read(scope, written_out)
      | None => make(scope, ty, form(scope, ty))
      }
    );
  }
and form = (scope, ty: Typ.t): form => {
  let here = read(scope);
  switch (ty.term) {
  | Unknown(p) => Unknown(p)
  | Atom(c) => Atom(c)
  | DrvQuoteTy(s) => DrvQuoteTy(s)
  | Label(l) => Label(l)
  | Var(x) when phys_equal(scope, nowhere) => Name(x)
  | Var(x) =>
    switch (Ctx.TyVarMap.find(scope.names, x)) {
    | Some((depth, A_param(i))) => Param(scope.depth - depth - 1, i)
    | Some((depth, A_definition(d))) => Again(scope.depth - depth, d)
    /* A returned member may be the entire argument. Read its root
       in the same scope as the root of a longer path. */
    | Some((depth, A_value)) => Type_of(bound_path(scope, depth))
    | None => Name(x)
    }
  | List(ty) => List(here(ty))
  | Arrow(a, b) =>
    switch (TypWalk.parameter(a)) {
    | None => Arrow(here(a), None, here(b))
    | Some((x, _, input)) =>
      let domain = here(input);
      let inside = under_value(scope, x, Lazy.from_val(domain));
      Arrow(domain, Some(x), read(inside, b));
    }
  | Prod(entries) =>
    List.map(TupleEntry.without_repeated_labels(entries), ~f=entry =>
      {
        value: TupleEntry.map(here, entry),
        closed: is_closed_entry(entry),
      }
    )
    |> (entries => Prod(tuple(entries)))
  | Sum(ctrs) => Sum(ConstructorMap.map_preserving(here, ctrs))
  | TypAbs(tp, body) =>
    Abs(count(tp), read(under_params(scope, tp), body))
  | Poly(tp, body) => Poly(count(tp), read(under_params(scope, tp), body))
  | Rec(tp, body) =>
    let rec definition = {
      binder: tp,
      body: lazy(read(Lazy.force(inside), body)),
      whole: Some(lazy(read(scope, ty))),
    }
    and inside =
      lazy(
        switch (TPat.tyvar_of_utpat(tp)) {
        | None => scope
        | Some(x) => {
            ...scope,
            names:
              Ctx.TyVarMap.set(
                scope.names,
                ~key=x,
                ~data=(scope.depth, A_definition(definition)),
              ),
            read: ObjectTable.create(),
            paths: ObjectTable.create(),
          }
        }
      );
    Rec(definition);
  | TypParamAp(fn, arg) => Apply(here(fn), slots(scope, arg))
  | ProdProjection(ty, label) => Project(here(ty), Label.name(label))
  | ProdExtension(a, b) => Extend(here(a), here(b))
  | Sig(Closed(s)) => signature(scope, ty, ClosedSig.items(s))
  | Sig(Open(_)) => raise(Sig.OpenSignature)
  | TypeMember({ up, root: TypeRoot(name) as root }) =>
    switch (List.nth(scope.signatures, up)) {
    | None => Outside(up - List.length(scope.signatures), root)
    | Some((depth, types)) =>
      switch (List.Assoc.find(types, name, ~equal=String.equal)) {
      | Some(Manifest(d)) => Again(scope.depth - depth - 1, d)
      | Some(Abstract(_))
      /* A type that was left out of a signature while a value still names it
         (ModuleHelpers.left_in), as in `{let x:T}` of a module with an abstract
         T. It is a type of its own, so that nothing but itself agrees with it
         and the value is refused where it is used. */
      | Some(Value(_))
      | None => Own(scope.depth - depth - 1, name)
      }
    }
  | Path(Select(owner, TypeStep, label)) =>
    switch (path(scope, owner), Label.name(label)) {
    | (Some(p), Some(name)) => Member(p, name)
    | (Some(_), None) => Unknown(Hole(EmptyHole))
    /* Only `..` projects from a type. Statics marks `.` here (TypDotOnType). */
    | (None, _) => Unknown(Internal)
    }
  | TypeMember({ root: ValueRoot(_), _ })
  | Path(
      Select(_, ModuleStep, _) | Call(_) | Instantiate(_) | Narrow(_) |
      Literal(_) |
      Hidden(_) |
      This,
    ) =>
    switch (path(scope, ty)) {
    | Some(p) => Type_of(p)
    /* `M.?`, or a member of what is no module: an error, or a hole, that is
       marked where it is written (Mark.TypWantModule). */
    | None => Unknown(Internal)
    }
  /* A group of arguments, or one left out, where no type function takes it. */
  | TypTuple(_)
  | Deferral => Unknown(Hole(EmptyHole))
  | Parens(ty)
  | Projector(_, ty) => form(scope, ty)
  };
}
and slots = (scope, arg) =>
  List.map(TypDeferral.slots(arg), ~f=read(scope))
/* The first item of a name and kind is the member. */
and signature = (scope, ty, items): form => {
  let rec whole = lazy(make(scope, ty, Sig(Lazy.force(it))))
  and types =
    lazy(
      List.filter_map(items, ~f=item =>
        switch (Sig.member_of_item(item)) {
        | Some(TypeManifest(name, def)) =>
          let binder =
            switch (item.term) {
            | SigType(tp, _) => tp
            /* It declares a type. */
            | _ => TPat.fresh(EmptyHole)
            };
          Some((
            name,
            Manifest({
              binder,
              body: lazy(read(Lazy.force(inside), def)),
              whole: None,
            }),
          ));
        | Some(TypeAbstract(name, params)) =>
          Some((name, Abstract(List.length(params))))
        | Some(Val(_))
        | None => None
        }
      )
    )
  and inside =
    lazy({
      ...scope,
      binders: [Members(whole), ...scope.binders],
      depth: scope.depth + 1,
      signatures: [(scope.depth, Lazy.force(types)), ...scope.signatures],
      read: ObjectTable.create(),
      paths: ObjectTable.create(),
    })
  and members =
    lazy(
      Lazy.force(types)
      @ List.filter_map(items, ~f=item =>
          switch (Sig.member_of_item(item)) {
          | Some(Val(name, ty)) =>
            Some((name, Value(read(Lazy.force(inside), ty))))
          | Some(TypeManifest(_) | TypeAbstract(_))
          | None => None
          }
        )
    )
  and by_name = lazy(String.Map.of_alist_multi(Lazy.force(members)))
  and it =
    lazy({
      members: Lazy.force(members),
      named_members: name => Map.find_multi(Lazy.force(by_name), name),
      holes: Sig.holes(items),
      open_items:
        List.filter(items, ~f=Sig.is_hole)
        |> List.map(~f=(item: Sig.t) =>
             {
               site:
                 Option.value(
                   IdTagged.place(item),
                   ~default=Sig.rep_id(item),
                 ),
               is_whole: Sig.is_whole_hole(item),
               mentions:
                 Option.value_map(
                   Sig.typ_of_item(item),
                   ~default=[],
                   ~f=slots(Lazy.force(inside)),
                 ),
             }
           ),
    });
  Sig(Lazy.force(it));
}
/* None if it is no module. */
and path = (scope, ty) =>
  ObjectTable.find_or_add(scope.paths, ty, () => path_form(scope, ty))
and path_form = (scope, ty: Typ.t): option(path) => {
  let here = path(scope);
  switch (ty.term) {
  | Parens(ty)
  | Projector(_, ty) => here(ty)
  | Var(x) =>
    switch (Ctx.TyVarMap.find(scope.names, x)) {
    | Some((depth, A_value)) => Some(bound_path(scope, depth))
    | Some((_, A_param(_) | A_definition(_)))
    | None => Some(Root(x))
    }
  | TypeMember({ up, root: ValueRoot(name) }) =>
    Some(
      switch (List.nth(scope.signatures, up)) {
      | Some((depth, _)) => Sibling(scope.depth - depth - 1, name)
      | None => Beyond(up - List.length(scope.signatures), name)
      },
    )
  | Path(Select(p, ModuleStep, label)) =>
    Option.map2(here(p), Label.name(label), ~f=(p, name) =>
      Select(p, name)
    )
  | Prod(entries) =>
    List.map(entries, ~f=e => here(TupleEntry.value(e)))
    |> Option.all
    |> Option.map(~f=xs => Tuple(TupleEntry.with_values(entries, xs)))
  | Path(Call(f, x)) =>
    Option.map2(here(f), here(x), ~f=(f, x) => Call(f, x))
  | Path(Instantiate(p, args)) =>
    Option.map(here(p), ~f=p => Instantiate(p, slots(scope, args)))
  | Path(Narrow(p, s)) =>
    Option.map(here(p), ~f=p => Narrow(p, read(scope, s)))
  | Path(Literal(a)) => Some(Literal(a))
  | Path(Hidden(entry)) => Some(Ended(entry))
  | Path(This) =>
    Some(This(Option.map(scope.this, ~f=depth => scope.depth - depth - 1)))
  | Unknown(p) => Some(Unfinished(p))
  | TypeMember({ root: TypeRoot(_), _ })
  | Path(Select(_, TypeStep, _))
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | TypAbs(_)
  | Poly(_)
  | Rec(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Deferral
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => None
  };
};

let of_typ = read(nowhere);
let argument = path(nowhere);
let of_known = {
  let no_signature =
    lazy(of_typ(IdTagged.fresh(Unknown(Internal): Typ.term)));
  let self = {
    binders: [Members(no_signature)],
    depth: 1,
    names: Ctx.TyVarMap.empty,
    signatures: [],
    this: Some(0),
    read: ObjectTable.create(),
    paths: ObjectTable.create(),
  };
  (~parameters, ~relative) =>
    read(
      List.fold_right(
        parameters, ~init=relative ? self : nowhere, ~f=(x, scope) =>
        under_value(scope, x, no_signature)
      ),
    );
};

let operands = part =>
  switch (part.form) {
  | Apply(fn, args) => [fn, ...args]
  | Project(e, _) => [e]
  | Extend(a, b) => [a, b]
  /* A name is reduced by what it stands for, and a head not at all. */
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Name(_)
  | Param(_)
  | Again(_)
  | Own(_)
  | Outside(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | Abs(_)
  | Poly(_)
  | Rec(_)
  | Sig(_)
  | Member(_)
  | Type_of(_) => []
  };

let is_value =
  fun
  | Value(_) => true
  | Manifest(_)
  | Abstract(_) => false;
let type_member = ({ named_members, _ }: signature, name) =>
  List.find(named_members(name), ~f=member => !is_value(member));
let value_member = ({ named_members, _ }: signature, name) =>
  List.find_map(
    named_members(name),
    ~f=
      fun
      | Value(ty) => Some(ty)
      | Manifest(_)
      | Abstract(_) => None,
  );
