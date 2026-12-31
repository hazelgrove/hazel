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

/* Expectations use plain names. Only forget sites when one spelling
   denotes a single variable. Otherwise keep both binders and uses intact
   and let Equality compare them under its scoped alpha renaming. */
let as_written = (term: Any.t): Any.t => {
  let map = f =>
    Any.map_term(
      ~f_typ=
        TypWalk.once((go, ty) =>
          switch (Grammar.written(ty).term) {
          | Var(x) =>
            Grammar.typ({
              ...Grammar.written(ty),
              term: Var(f(x)),
            })
          | _ => go(ty)
          }
        ),
      ~f_tpat=
        (go, tp) =>
          switch (tp.term) {
          | Var(x) => {
              ...tp,
              term: Var(f(x)),
            }
          | _ => go(tp)
          },
      term,
    );
  let names = Hashtbl.create((module String));
  let shared = Hash_set.create((module String));
  ignore(
    map(x => {
      let name = TyVar.written(x);
      let first = Hashtbl.find_or_add(names, name, ~default=() => x);
      if (!TyVar.equal(first, x)) {
        Hash_set.add(shared, name);
      };
      x;
    }),
  );
  map(x => {
    let name = TyVar.written(x);
    Hash_set.mem(shared, name) ? x : TyVar.of_written(name);
  });
};

let typ_as_written = ty =>
  as_written(Typ(ty)) |> Any.is_typ |> Option.value_exn;
let exp_as_written = e =>
  as_written(Exp(e)) |> Any.is_exp |> Option.value_exn;
