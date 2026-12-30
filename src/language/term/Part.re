type t = Annotated.t(term, IdTagged.IdTag.t)
and term =
  | Unknown(TermBase.type_provenance)
  | Atom(Atom.cls)
  | DrvQuoteTy(DrvSort.t)
  | Label(string)
  | Var(TyVar.t)
  | List(t)
  | Arrow(t, t)
  | Prod(list(entry))
  | Sum(ConstructorMap.ordered(t))
  | Abs(list(TPat.t), t)
  | Poly(list(TPat.t), t)
  | Rec(TPat.t, t)
  | Apply(t, list(t))
  | Project(t, string)
  | Extend(t, t)
  | Sig(signature)
  | Member(owner, string)
  | Type_of(path)
and entry = {
  value: TupleEntry.t(t),
  closed: bool,
}
and signature = {
  members: list(member),
  holes: Sig.holes,
  mentions: list(t),
}
and member =
  | Value(string, Id.t, t)
  | Manifest(string, Id.t, t)
  | Abstract(string, list(TPat.t))
and owner =
  | Around(int)
  | At(path)
and path =
  | Root(TyVar.t)
  | Sibling(int, string)
  | Select(path, string)
  | Call(path, path)
  | Instantiate(path, list(t))
  | Narrow(path, t)
  | Literal(Atom.t)
  | Unfinished(TermBase.type_provenance);

let is_closed = (entry: TupleEntry.t(Typ.t)) =>
  switch (TupleEntry.type_claim(entry)) {
  | Open => false
  | Closed
  | Written(_) => true
  };

/* RIGHT, for a closed type: each form has one case, which gives the same type.
   What a path is made of is read as a path, all else as a type, and the two
   agree on what they are given, since only a module can stand before a `.`.

   Every type is gone through once, though it is in many places (TypWalk). What
   it is read as depends on nothing around it: a sibling is named by how many
   signatures out it is, and any other name by its binding. So one table holds
   for good. */
let read: ObjectTable.t(Typ.t, t) = ObjectTable.create();

let rec of_typ = (ty: Typ.t): t =>
  switch (ty.term) {
  | Parens(inner)
  | Projector(_, inner) => of_typ(inner)
  | _ =>
    ObjectTable.find_or_add(read, ty, () =>
      switch (TypDeferral.expand_ap(ty)) {
      | Some(written_out) => of_typ(written_out)
      | None => {
          term: of_term(ty),
          annotation: ty.annotation,
        }
      }
    )
  }
and of_term = (ty: Typ.t): term =>
  switch (ty.term) {
  | Unknown(p) => Unknown(p)
  | Atom(c) => Atom(c)
  | DrvQuoteTy(s) => DrvQuoteTy(s)
  | Label(l) => Label(l)
  | Var(x) => Var(x)
  | List(ty) => List(of_typ(ty))
  | Arrow(a, b) => Arrow(of_typ(a), of_typ(b))
  | Prod(entries) =>
    Prod(
      List.map(entries, ~f=entry =>
        {
          value: TupleEntry.map(of_typ, entry),
          closed: is_closed(entry),
        }
      ),
    )
  | Sum(ctrs) => Sum(ConstructorMap.map_preserving(of_typ, ctrs))
  | TypAbs(tp, body) => Abs(TPat.binders_of(tp), of_typ(body))
  | Poly(tp, body) => Poly(TPat.binders_of(tp), of_typ(body))
  | Rec(tp, body) => Rec(tp, of_typ(body))
  | TypParamAp(fn, arg) => Apply(of_typ(fn), of_slots(arg))
  | ProdProjection(ty, label) => project(of_typ(ty), label)
  | ProdExtension(a, b) => Extend(of_typ(a), of_typ(b))
  | Sig(Closed(s)) => Sig(of_items(ClosedSig.items(s)))
  | Sig(Open(_)) =>
    Sig({
      members: [],
      holes: {
        values: true,
        types: true,
      },
      mentions: [],
    })
  | TypeMember({ up, root: TypeRoot(name) }) => Member(Around(up), name)
  | Path(Select(owner, TypeStep, label)) =>
    switch (path(owner), Label.name(label)) {
    | (Some(p), Some(name)) => Member(At(p), name)
    | (Some(_), None) => Unknown(Hole(EmptyHole))
    | (None, _) => project(of_typ(owner), label)
    }
  | TypeMember({ root: ValueRoot(_), _ })
  | Path(
      Select(_, ModuleStep, _) | Call(_) | Instantiate(_) | Narrow(_) |
      Literal(_),
    ) =>
    Option.value_map(path(ty), ~default=Unknown(Internal), ~f=p =>
      Type_of(p)
    )
  /* A group of arguments, or one left out, where no type function takes it. */
  | TypTuple(_)
  | Deferral => Unknown(Hole(EmptyHole))
  | Parens(ty)
  | Projector(_, ty) => of_term(ty)
  }
and of_slots = arg => List.map(TypDeferral.slots(arg), ~f=of_typ)
and project = (ty, label): term =>
  switch (Label.name(label)) {
  | Some(name) => Project(ty, name)
  | None => Unknown(Hole(EmptyHole))
  }
and of_items = (items: list(Sig.t)): signature => {
  members:
    List.filter_map(items, ~f=item =>
      Sig.member_of_item(item)
      |> Option.map(~f=(member: Sig.member) =>
           switch (member) {
           | Val(x, ty) =>
             let id =
               Option.value_map(
                 Sig.declared_value(item),
                 ~default=Id.invalid,
                 ~f=snd,
               );
             Value(x, id, of_typ(ty));
           | TypeManifest(name, ty) =>
             Manifest(name, named_at(item), of_typ(ty))
           | TypeAbstract(name, params) => Abstract(name, params)
           }
         )
    ),
  holes: Sig.holes(items),
  mentions:
    List.concat_map(items, ~f=item =>
      switch (item.term) {
      | SigHole(_, args) => of_slots(args)
      | SigLet(_)
      | SigType(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => []
      }
    ),
}
and named_at = (item: Sig.t) =>
  switch (item.term) {
  | SigType(tp, _) => TPat.rep_id(tp)
  | SigLet(_)
  | SigModule(_)
  | SigHole(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => Id.invalid
  }
/* None if it is no module. */
and path = (ty: Typ.t): option(path) =>
  switch (ty.term) {
  | Parens(ty)
  | Projector(_, ty) => path(ty)
  | Var(x) => Some(Root(x))
  | TypeMember({ up, root: ValueRoot(name) }) => Some(Sibling(up, name))
  | Path(Select(p, ModuleStep, label)) =>
    Option.map2(path(p), Label.name(label), ~f=(p, name) =>
      Select(p, name)
    )
  | Path(Call(f, x)) =>
    Option.map2(path(f), path(x), ~f=(f, x) => Call(f, x))
  | Path(Instantiate(p, args)) =>
    Option.map(path(p), ~f=p => Instantiate(p, of_slots(args)))
  | Path(Narrow(p, s)) =>
    Option.map(path(p), ~f=p => Narrow(p, of_typ(s)))
  | Path(Literal(a)) => Some(Literal(a))
  | Unknown(p) => Some(Unfinished(p))
  | TypeMember({ root: TypeRoot(_), _ })
  | Path(Select(_, TypeStep, _))
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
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

let binder = (binders: list(TPat.t)): TPat.t =>
  switch (binders) {
  | [one] => one
  | _ => TPat.fresh(Tuple(binders))
  };
let label = name => Label.temp(Label(name));

let written: ObjectTable.t(t, Typ.t) = ObjectTable.create();

let rec to_typ = (ty: t): Typ.t =>
  ObjectTable.find_or_add(written, ty, () =>
    {
      term: to_term(ty.term),
      annotation: ty.annotation,
    }
  )
and to_term = (term: term): Typ.term =>
  switch (term) {
  | Unknown(p) => Unknown(p)
  | Atom(c) => Atom(c)
  | DrvQuoteTy(s) => DrvQuoteTy(s)
  | Label(l) => Label(l)
  | Var(x) => Var(x)
  | List(ty) => List(to_typ(ty))
  | Arrow(a, b) => Arrow(to_typ(a), to_typ(b))
  | Prod(entries) =>
    Prod(
      List.map(entries, ~f=({ value, closed }) =>
        TupleEntry.map(to_typ, value) |> TupleEntry.close_type_if(closed)
      ),
    )
  | Sum(ctrs) => Sum(ConstructorMap.map_preserving(to_typ, ctrs))
  | Abs(binders, body) => TypAbs(binder(binders), to_typ(body))
  | Poly(binders, body) => Poly(binder(binders), to_typ(body))
  | Rec(tp, body) => Rec(tp, to_typ(body))
  | Apply(fn, args) => TypParamAp(to_typ(fn), to_slots(args))
  | Project(ty, name) => ProdProjection(to_typ(ty), label(name))
  | Extend(a, b) => ProdExtension(to_typ(a), to_typ(b))
  | Sig(s) => Sig(Closed(ClosedSig.of_items(to_items(s))))
  | Member(Around(up), name) =>
    TypeMember({
      up,
      root: TypeRoot(name),
    })
  | Member(At(p), name) => Path(Select(of_path(p), TypeStep, label(name)))
  | Type_of(p) => of_path(p).term
  }
and to_slots = (args: list(t)): Typ.t =>
  switch (args) {
  | [arg] => to_typ(arg)
  | _ => Typ.temp(TypTuple(List.map(args, ~f=to_typ)))
  }
and to_items = ({ members, holes, mentions }): list(Sig.t) =>
  List.map(
    members,
    ~f=
      fun
      | Value(name, id, ty) => {
          let item = Token.is_ctr(name) ? Sig.module_item : Sig.val_item;
          item(~id, name, to_typ(ty));
        }
      | Manifest(name, id, ty) => Sig.type_item(~id, name, to_typ(ty))
      | Abstract(name, params) =>
        Sig.item_of_member(TypeAbstract(name, params)),
  )
  @ (
    switch (mentions) {
    | [] => Sig.common_holes(holes, holes)
    | [_, ..._] => [
        Sig.temp(
          SigHole([], Typ.temp(TypTuple(List.map(mentions, ~f=to_typ)))),
        ),
      ]
    }
  )
and of_path = (p: path): Typ.t =>
  switch (p) {
  | Root(x) => Typ.temp(Var(x))
  | Sibling(up, name) =>
    Typ.temp(
      TypeMember({
        up,
        root: ValueRoot(name),
      }),
    )
  | Unfinished(p) => Typ.temp(Unknown(p))
  | Select(p, name) =>
    Typ.temp(Path(Select(of_path(p), ModuleStep, label(name))))
  | Call(f, x) => Typ.temp(Path(Call(of_path(f), of_path(x))))
  | Instantiate(p, args) =>
    Typ.temp(Path(Instantiate(of_path(p), to_slots(args))))
  | Narrow(p, s) => Typ.temp(Path(Narrow(of_path(p), to_typ(s))))
  | Literal(a) => Typ.temp(Path(Literal(a)))
  };
