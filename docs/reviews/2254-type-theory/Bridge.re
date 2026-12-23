open Language;
open Model;
/* Model types to Hazel's and back. */
let v = TyVar.of_written;
/* one binder id per name of definition, as an alias and its rec share it */
let binder_ids = Hashtbl.Poly.create();
let binder = x : TPat.t => Hashtbl.find_or_add(binder_ids, x, ~default=() => TPat.fresh(Var(v(x))));
let tpat = (xs): TPat.t =>
  switch (xs) {
  | [x] => TPat.temp(Var(v(x)))
  | xs => TPat.temp(Tuple(List.map(xs, ~f=x => TPat.temp(Var(v(x))))))
  };
let rec to_typ = (t: Model.t): Typ.t => Typ.temp(term(t))
and term = (t): Typ.term =>
  switch (t) {
  | Hole => Unknown(Internal)
  | Base("Int") => Atom(Int)
  | Base("Bool") => Atom(Bool)
  | Base(_) => Atom(String)
  | Rigid(n) => Var(v("!" ++ Int.to_string(n)))
  | Var("_") => ExplicitNonlabel
  | Var(x) => Var(v(x))
  | List(t) => List(to_typ(t))
  | Arrow(a, b) => Arrow(to_typ(a), to_typ(b))
  | Prod(ts) => Prod(List.map(ts, ~f=to_typ))
  | Record(ts) =>
    Prod(
      List.map(ts, ~f=((l, t)) =>
        Typ.temp(TupLabel(Typ.temp(Label(l)), to_typ(t)))
      ),
    )
  | Dot(t, l) => ProdProjection(to_typ(t), Typ.temp(Label(l)))
  | Sum(cs, h) =>
    Sum(
      List.map(cs, ~f=((c, t)) =>
        ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, Option.map(t, ~f=to_typ))
      )
      @ (h ? [ConstructorMap.BadEntry(Typ.temp(Unknown(Internal)))] : []),
    )
  | Poly(xs, t) => Poly(tpat(xs), to_typ(t))
  | Abs(xs, t) => TypAbs(tpat(xs), to_typ(t))
  | App(f, [t]) => TypParamAp(to_typ(f), to_typ(t))
  | App(f, ts) => TypParamAp(to_typ(f), Typ.temp(TypTuple(List.map(ts, ~f=to_typ))))
  | Rec(x, t) => Rec(binder(x), to_typ(t))
  };
let name = (x: TyVar.t) =>
  TyVar.written(x) ++ Option.value_map(TyVar.tag(x), ~default="", ~f=t => "~" ++ t);
let binders = tp => List.map(TPat.binders_of(tp), ~f=b => Option.value_map(TPat.tyvar_of_utpat(b), ~default="_", ~f=name));
let rec of_typ = (ty: Typ.t): Model.t =>
  switch (ty.term) {
  | Unknown(_) => Hole
  | ExplicitNonlabel => Var("_")
  | Atom(Int) => Base("Int")
  | Atom(Bool) => Base("Bool")
  | Atom(_) => Base("String")
  | Var(x) =>
    let x = name(x);
    String.is_prefix(x, ~prefix="!") ? Rigid(Int.of_string(String.drop_prefix(x, 1))) : Var(x);
  | List(t) => List(of_typ(t))
  | Arrow(a, b) => Arrow(of_typ(a), of_typ(b))
  | Prod(ts) =>
    let labelled = List.map(ts, ~f=t => switch (t.term) { | TupLabel({term: Label(l), _}, t) => Some((l, of_typ(t))) | _ => None });
    switch (Option.all(labelled)) { | Some([_, ..._] as ls) => Record(ls) | _ => Prod(List.map(ts, ~f=of_typ)) };
  | ProdProjection(t, {term: Label(l), _}) => Dot(of_typ(t), l)
  | Sum(cs) =>
    Sum(
      List.filter_map(cs, ~f=fun | ConstructorMap.Variant(c, _, t) => Some((c, Option.map(t, ~f=of_typ))) | BadEntry(_) => None),
      ConstructorMap.has_bad_entry(cs),
    )
  | Poly(tp, t) => Poly(binders(tp), of_typ(t))
  | TypAbs(tp, t) => Abs(binders(tp), of_typ(t))
  | Rec(tp, t) => Rec(List.hd_exn(binders(tp)), of_typ(t))
  | TypParamAp(f, a) => App(of_typ(f), List.map(TypDeferral.slots(a), ~f=of_typ))
  | Parens(t)
  | Projector(_, t) => of_typ(t)
  | _ => failwith("of_typ " ++ Typ.show(ty))
  };
