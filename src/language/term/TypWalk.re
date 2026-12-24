/* Going through a type. See the interface for the rule and for what follows it. */
module Typ = TermBase.Typ;
module TPat = TermBase.TPat;

type t = Typ.t;

let parts = TermBase.typ_parts;

let map_parts = (f: t => t, ty: t): t => {
  let changed = ref(false);
  let f = ty => {
    let ty' = f(ty);
    if (!phys_equal(ty, ty')) {
      changed := true;
    };
    ty';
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
    | Deferral
    | ProofOf(_)
    | TypeMember(_)
    | Var(_) => term
    | Sig(Open(items)) => Sig(Open(List.map(items, ~f=Sig.map_typ(f))))
    | Sig(Closed(items)) =>
      Sig(Closed(ClosedSig.map(Sig.map_typ(f), items)))
    | Parens(ty) => Parens(f(ty))
    | Projector(data, ty) => Projector(data, f(ty))
    | List(ty) => List(f(ty))
    | ProdProjection(ty, label) => ProdProjection(f(ty), label)
    | Rec(tp, ty) => Rec(tp, f(ty))
    | Poly(tp, ty) => Poly(tp, f(ty))
    | TypAbs(tp, ty) => TypAbs(tp, f(ty))
    /* In the order of [parts]. */
    | TypParamAp(t1, t2) =>
      let t1 = f(t1);
      TypParamAp(t1, f(t2));
    | ProdExtension(t1, t2) =>
      let t1 = f(t1);
      ProdExtension(t1, f(t2));
    | Arrow(t1, t2) =>
      let t1 = f(t1);
      Arrow(t1, f(t2));
    | TypTuple(tys) => TypTuple(List.map(tys, ~f))
    | Prod(entries) => Prod(List.map(entries, ~f=TupleEntry.map_type(f)))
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

/* The arguments of the names that [ty] was written by. */
let args_of_names = (ty: t): list(t) =>
  List.concat_map(IdTagged.called(ty) @ IdTagged.disagree(ty), ~f=({ args, _ }) =>
    args
  );

/* Whether [holds] of [ty] or of a type in it, found once for each type object;
   with [in_names], or in the arguments of the names a type was written by. */
let somewhere = (~in_names=false, holds: t => bool): (t => bool) => {
  /* VALID for good: [holds] is asked of the type alone. */
  let table = ObjectTable.create();
  let rec go = ty =>
    ObjectTable.find_or_add(table, ty, () =>
      holds(ty)
      || List.exists(parts(ty), ~f=go)
      || in_names
      && List.exists(args_of_names(ty), ~f=go)
    );
  go;
};

/* The free variables of [ty], each once. They are kept for each object of the
   forms that can hold one twice, so what substitutes for a variable can leave alone
   the parts it is not in. With [in_names], those in the arguments of the names a
   type was written by as well. */
let vars_free_in =
    (~in_names: bool): ((~bound: list(TyVar.t)=?, t) => list(TyVar.t)) => {
  /* VALID for good: by name, whatever the names mean around the type. */
  let table = ObjectTable.create();
  let named = ObjectTable.create();
  let without = (names, xs) =>
    List.filter(xs, ~f=x => !List.mem(names, x, ~equal=TyVar.equal));
  let union = (xs, ys) => List.is_empty(ys) ? xs : xs @ without(xs, ys);
  let rec of_parts = (ty: t): list(TyVar.t) => of_types(parts(ty))
  and of_types = (tys: list(t)): list(TyVar.t) =>
    List.fold(tys, ~init=[], ~f=(xs, ty) => union(xs, free(ty)))
  and free = (ty: t): list(TyVar.t) =>
    switch (args_of_names(ty)) {
    | [_, ..._] when in_names =>
      ObjectTable.find_or_add(named, ty, () =>
        args_of_names(ty)
        |> List.fold(~init=free_in_term(ty), ~f=(xs, arg) =>
             union(xs, free(arg))
           )
      )
    | _ => free_in_term(ty)
    }
  and free_in_term = (ty: t): list(TyVar.t) =>
    switch (ty.term) {
    | Var(x) => [x]
    | Rec(tp, _)
    | Poly(tp, _)
    | TypAbs(tp, _) =>
      ObjectTable.find_or_add(table, ty, () =>
        without(TPat.tyvars_of(tp), of_parts(ty))
      )
    | Prod(_)
    | Sum(_)
    | Arrow(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Sig(Closed(_))
    | ProdExtension(_) =>
      ObjectTable.find_or_add(table, ty, () => of_parts(ty))
    | Sig(Open(items)) =>
      ObjectTable.find_or_add(table, ty, () => of_items(items))
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | List(_)
    | Deferral
    | Label(_)
    | Parens(_)
    | Projector(_)
    | ProofOf(_)
    | ProdProjection(_)
    | TypeMember(_) => of_parts(ty)
    }
  /* Items as written scope sequentially, and a type's name is in scope in its
     own definition too. */
  and of_items = (items: list(Sig.t)): list(TyVar.t) =>
    List.fold_right(
      Sig.declarations(items),
      ~init=[],
      ~f=((item, declares), after) => {
        let names =
          switch (declares) {
          | Some((written, bound)) => [TyVar.of_written(written), bound]
          | None => []
          };
        let in_type =
          switch (item.term) {
          | SigType(tp, _) =>
            let params =
              switch (TPat.alias_head(tp)) {
              | Some((_, _, params)) =>
                List.concat_map(params, ~f=TPat.tyvars_of)
              | None => []
              };
            names @ params;
          | SigLet(_)
          | SigModule(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => []
          };
        let own = of_types(Option.to_list(Sig.typ_of_item(item)));
        union(without(in_type, own), without(names, after));
      },
    );
  (~bound=[], ty) => without(bound, free(ty));
};
let free_vars = vars_free_in(~in_names=false);
let mentioned_vars = vars_free_in(~in_names=true);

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
let visits = (~from_the_first=false, ()): visits('a) => {
  steps: ref(from_the_first ? steps_to_keep : 0),
  names: [],
  around: None,
  found: ObjectTable.create(),
};
let beside = (visits: visits('a)): visits('a) => {
  steps: visits.steps,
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
              mentioned_vars(ty),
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

let visit_pair =
    (visits: visits(list((t, 'a))), ty: t, beside: t, find: unit => 'a): 'a =>
  if (is_long(visits)) {
    let table = table_for([ty, beside], visits);
    let with_ty = Option.value(ObjectTable.find(table, ty), ~default=[]);
    switch (List.Assoc.find(with_ty, beside, ~equal=phys_equal)) {
    | Some(found) => found
    | None =>
      let found = find();
      ObjectTable.set(table, ty, [(beside, found), ...with_ty]);
      found;
    };
  } else {
    find();
  };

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
