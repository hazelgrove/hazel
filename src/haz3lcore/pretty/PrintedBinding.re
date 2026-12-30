open Language;

let hide_matching_fixpoint = (e: Exp.t): Exp.t =>
  switch (e.term) {
  | Let(p, { term: FixF(bound, def, _), _ }, body)
      when
        Printed.equal.pat(
          StaticsBase.without_inserted_casts(p),
          StaticsBase.without_inserted_casts(bound),
        ) => {
      ...e,
      term: Let(p, def, body),
    }
  /* Other expressions, including explicit fixpoints with a different binder. */
  | _ => e
  };
