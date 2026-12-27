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

/* [ty] with each free type variable named as it is written, for comparing with
   a type written in plain names. A name that two of them are written as stays
   apart: the plain name would not say which of the two is meant. */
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
