/* Going through a type. See the interface for the rule and for what follows it. */
module Typ = TermBase.Typ;

type t = Typ.t;

let parts = (ty: t): list(t) =>
  switch (ty.term) {
  | Sig(s) => List.filter_map(Sig.items(s), ~f=Sig.typ_of_item)
  /* The rest have no items. */
  | _ => TermBase.typ_parts(ty)
  };

/* [ty] with [f] of each of its [parts]; [ty] itself if that changes none. */
let map_parts = (f: t => t, ty: t): t => {
  let changed = ref(false);
  let f = ty => {
    let ty' = f(ty);
    if (!phys_equal(ty, ty')) {
      changed := true;
    };
    ty';
  };
  let at_label = (label: t) =>
    switch (label.term) {
    | Label(_) => label
    /* Any other form is an error there, and can hold what a type can. */
    | _ => f(label)
    };
  let (term, rewrap) = IdTagged.unwrap(ty);
  let term: Typ.term =
    switch (term) {
    | Unknown(Hole(MultiHole([Typ(ty)]))) =>
      Unknown(Hole(MultiHole([Typ(f(ty))])))
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | ProofOf(_)
    | TypeMember(_)
    | Var(_) => term
    | Sig(Open(items)) => Sig(Open(List.map(items, ~f=Sig.map_typ(f))))
    | Sig(Closed(items)) =>
      Sig(Closed(ClosedSig.map(Sig.map_typ(f), items)))
    | Parens(ty) => Parens(f(ty))
    | Projector(data, ty) => Projector(data, f(ty))
    | List(ty) => List(f(ty))
    | TupLabel(label, ty) => TupLabel(at_label(label), f(ty))
    | ProdProjection(ty, label) => ProdProjection(f(ty), at_label(label))
    | Rec(tp, ty) => Rec(tp, f(ty))
    | Poly(tp, ty) => Poly(tp, f(ty))
    | TypAbs(tp, ty) => TypAbs(tp, f(ty))
    | TypParamAp(t1, t2) => TypParamAp(f(t1), f(t2))
    | ProdExtension(t1, t2) => ProdExtension(f(t1), f(t2))
    | Arrow(t1, t2) => Arrow(f(t1), f(t2))
    | TypTuple(tys) => TypTuple(List.map(tys, ~f))
    | Prod(tys) => Prod(List.map(tys, ~f))
    | Sum(sm) =>
      Sum(
        List.map(
          sm,
          ~f=
            fun
            | ConstructorMap.Variant(c, ann, ty) =>
              ConstructorMap.Variant(c, ann, Option.map(ty, ~f))
            | BadEntry(ty) => BadEntry(f(ty)),
        ),
      )
    };
  changed^ ? term |> rewrap : ty;
};

/* Whether [holds] of [ty] or of a type in it, found once for each type object. */
let somewhere = (holds: t => bool): (t => bool) => {
  /* VALID for good: [holds] is asked of the type alone. */
  let table = ObjectTable.create();
  let rec go = ty =>
    ObjectTable.find_or_add(table, ty, () =>
      holds(ty) || List.exists(parts(ty), ~f=go)
    );
  go;
};

/* The free variables of [ty], each once: type variables, and the values that
   root its paths (`m` in `m.T`). A binder is named by its site, so one name
   never means both. They are kept for each object of the forms that can hold one
   twice, so what substitutes for a variable can leave alone the parts it is not
   in. Those in what [in_name] picks of each name a type was written by as
   well. */
let vars_free_in =
    (~in_name: option(IdTagged.IdTag.called => list(t)))
    : ((~bound: list(TyVar.t)=?, t) => list(TyVar.t)) => {
  /* VALID for good: by name, whatever the names mean around the type. */
  let table = ObjectTable.create();
  let named = ObjectTable.create();
  let without = (names, xs) =>
    List.filter(xs, ~f=x => !List.mem(names, x, ~equal=TyVar.equal));
  let union = (xs, ys) => List.is_empty(ys) ? xs : xs @ without(xs, ys);
  let rec of_types = (tys: list(t)): list(TyVar.t) =>
    List.fold(tys, ~init=[], ~f=(xs, ty) => union(xs, free(ty)))
  and free = (ty: t): list(TyVar.t) =>
    switch (IdTagged.called(ty), in_name) {
    | ([_, ..._] as names, Some(in_name)) =>
      ObjectTable.find_or_add(named, ty, () =>
        List.concat_map(names, ~f=in_name)
        |> List.fold(~init=free_in_term(ty), ~f=(xs, part) =>
             union(xs, free(part))
           )
      )
    | ([], _)
    | (_, None) => free_in_term(ty)
    }
  and free_in_term = (ty: t): list(TyVar.t) =>
    switch (ty.term) {
    | Var(x) => [x]
    | Rec(tp, _)
    | Poly(tp, _)
    | TypAbs(tp, _) =>
      ObjectTable.find_or_add(table, ty, () =>
        without(TPat.tyvars_of(tp), of_types(parts(ty)))
      )
    | Sig(Open(items)) => of_items(items)
    | Sig(Closed(_))
    | Prod(_)
    | Sum(_)
    | Arrow(_)
    | TypParamAp(_)
    | TypTuple(_)
    | ProdExtension(_) =>
      ObjectTable.find_or_add(table, ty, () => of_types(parts(ty)))
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | List(_)
    | ExplicitNonlabel
    | Label(_)
    | TupLabel(_)
    | Parens(_)
    | Projector(_)
    | ProofOf(_)
    | TypeMember(_)
    | ProdProjection(_) => of_types(parts(ty))
    }
  /* Items as written scope sequentially, and a type's name is in scope in its
     own definition too. */
  and of_items = (items: list(Sig.t)): list(TyVar.t) =>
    switch (items) {
    | [] => []
    | [item, ...items] =>
      let names =
        Sig.declared_by(item)
        |> Option.value_map(~default=[], ~f=((written, bound)) =>
             [TyVar.of_written(written), bound]
           );
      let (own, params) =
        switch (item.term) {
        | SigType(tp, _) => (
            names,
            TPat.alias_head(tp)
            |> Option.value_map(~default=[], ~f=((_, _, params)) =>
                 List.concat_map(params, ~f=TPat.tyvars_of)
               ),
          )
        /* No type is written in it. */
        | SigTypeAbstract(_)
        | SigLet(_)
        | SigModule(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => ([], [])
        };
      union(
        without(
          own @ params,
          of_types(Option.to_list(Sig.typ_of_item(item))),
        ),
        without(names, of_items(items)),
      );
    };
  (~bound=[], ty) => without(bound, free(ty));
};

let free_vars = vars_free_in(~in_name=None);

/* What a substitution or a renaming has to look at: it goes into the arguments
   of names too (Typ.subst), where a variable can be that the type itself has
   not, as in `Tag(c)` where `type Tag(a) = Int`. */
let mentioned_vars = vars_free_in(~in_name=Some(({ args, _ }) => args));

let shown_vars =
  vars_free_in(~in_name=Some(({ name, args, _ }) => [name, ...args]));

/* Most types are small, and are gone through in less than it takes to keep
   anything. */
let steps_to_keep = 50;
type visits('a) = {
  steps: ref(int),
  /* The variables bound since [around]. */
  names: list(TyVar.t),
  around: option(visits('a)),
  found: ObjectTable.t(t, 'a),
};
let visits = (): visits('a) => {
  steps: ref(0),
  names: [],
  around: None,
  found: ObjectTable.create(),
};
let under = (names: list(TyVar.t), visits: visits('a)): visits('a) => {
  steps: visits.steps,
  names,
  around: Some(visits),
  found: ObjectTable.create(),
};
let work = ref(0);

/* One more step, and whether there were so many that it pays to keep things. */
let is_long = (visits: visits('a)): bool => {
  incr(visits.steps);
  incr(work);
  visits.steps^ > steps_to_keep;
};
let rec table_for =
        (tys: list(t), visits: visits('a)): ObjectTable.t(t, 'a) =>
  switch (visits.around) {
  | Some(around)
      when
        !
          List.exists(tys, ~f=ty =>
            List.exists(
              free_vars(ty),
              ~f=List.mem(visits.names, ~equal=TyVar.equal),
            )
          ) =>
    table_for(tys, around)
  | Some(_)
  | None => visits.found
  };
let visit = (visits: visits('a), ty: t, find: unit => 'a): 'a =>
  is_long(visits)
    ? ObjectTable.find_or_add(table_for([ty], visits), ty, find) : find();

let once = (f: (t => t, t) => t): ((t => t, t) => t) => {
  let visits = visits();
  (continue, ty) => visit(visits, ty, () => f(continue, ty));
};

let each = (f: t => unit, ty: t): unit => {
  let visits = visits();
  let rec go = ty =>
    visit(
      visits,
      ty,
      () => {
        f(ty);
        List.iter(parts(ty), ~f=go);
      },
    );
  go(ty);
};
