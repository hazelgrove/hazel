open Language;

/* The names free in the types [exp] embeds, those stored on constructors
   included, that no `typfun` around them binds: evaluation substitutes for
   those and can resolve no others. */
let unresolved = (exp: Exp.t): list(TyVar.t) => {
  let found = ref([]);
  let rec go = (~bound, exp: Exp.t): Exp.t => {
    let within =
      switch (exp.term) {
      | TypFun(tp, _, _) => TPat.tyvars_of(tp) @ bound
      /* No other form binds a type variable once elaborated. */
      | _ => bound
      };
    let collect = ty =>
      found :=
        List.filter(Typ.free_vars(ty), ~f=x =>
          !List.mem(bound, x, ~equal=TyVar.equal)
        )
        @ found^;
    switch (exp.term) {
    | Constructor(_, Some(Some(ty))) => collect(ty)
    | _ => ()
    };
    let at_root = ref(true);
    TermBase.Exp.map_term(
      ~f_exp=
        (continue, e) =>
          if (at_root^) {
            at_root := false;
            continue(e);
          } else {
            go(~bound=within, e);
          },
      ~f_pat=
        (continue, p) => {
          switch (p.term) {
          | Constructor(_, Some(Some(ty))) => collect(ty)
          | _ => ()
          };
          continue(p);
        },
      ~f_typ=
        (_, ty) => {
          collect(ty);
          ty;
        },
      exp,
    );
  };
  ignore(go(~bound=[], exp): Exp.t);
  found^;
};
