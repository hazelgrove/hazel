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

/* [ty] with each free type variable named as it is written. A name that two of
   them are written as stays apart: the plain name would not say which of the
   two is meant. */
let free_as_written = (ty: Typ.t): Typ.t => {
  let free = Typ.free_vars(ty);
  List.fold(
    free,
    ~init=ty,
    ~f=(ty, x) => {
      let name = TyVar.written(x);
      List.count(free, ~f=y => String.equal(TyVar.written(y), name)) == 1
        ? Typ.subst(
            Var(TyVar.of_written(name)) |> Typ.temp,
            Var(x) |> TPat.temp,
            ty,
          )
        : ty;
    },
  );
};

/* Likewise, and with each binder in it and each mention of a signature's type
   member as the name it is written as. */
let typ_as_written = (ty: Typ.t): Typ.t => {
  let ty = free_as_written(ty);
  let apart =
    List.filter(Typ.free_vars(ty), ~f=x =>
      Option.is_none(TyVar.as_written(x))
    );
  Typ.map_term(
    ~f_typ=
      (continue, ty) =>
        switch (ty.term) {
        | Var(x) when List.mem(apart, x, ~equal=TyVar.equal) => ty
        | _ => f_typ(continue, ty)
        },
    ~f_tpat,
    ty,
  );
};

let exp_as_written = (e: Exp.t): Exp.t => Exp.map_term(~f_typ, ~f_tpat, e);
