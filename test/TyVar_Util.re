open Language;

/* The [n]th renaming of a type binder written [x]: the one `TyVar.fresh`
   picks with [x]'s earlier renamings taken. */
let renamed = (x: string, n: int): TyVar.t => {
  let written = TyVar.of_written(x);
  let rec go = (taken: list(TyVar.t), k: int) => {
    let next =
      TyVar.fresh(~taken=List.mem(taken, ~equal=TyVar.equal), written);
    k == n ? next : go([next, ...taken], k + 1);
  };
  go([], 1);
};

/* A term with each type variable named as it is written, forgetting which
   binding it names: for comparing against a term written in plain names,
   where no two bindings in play share one. */
let as_written = (x: TyVar.t): TyVar.t =>
  TyVar.of_written(TyVar.written(x));

let f_typ = (continue: Typ.t => Typ.t, ty: Typ.t): Typ.t =>
  switch (ty.term) {
  | Var(x) =>
    continue({
      ...ty,
      term: Var(as_written(x)),
    })
  | TypeMember(r) => Typ.member_as_written(r)
  | _ => continue(ty)
  };

let f_tpat = (continue: TPat.t => TPat.t, tp: TPat.t): TPat.t =>
  continue(TPat.to_written(tp));

let typ_as_written = (ty: Typ.t): Typ.t => Typ.map_term(~f_typ, ~f_tpat, ty);

let exp_as_written = (e: Exp.t): Exp.t => Exp.map_term(~f_typ, ~f_tpat, e);
