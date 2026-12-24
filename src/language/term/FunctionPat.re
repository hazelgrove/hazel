open Grammar;
module Pat = TermBase.Pat;

/* Match an `Ap` spine headed by `Var(f)`.

   For the nullary form `f()`, the parser tags the empty tuple with
   `Id.nullary_ap_flag` so it can be distinguished from a 0-tuple
   literal. We replace that placeholder with a real deterministic id
   so each argument pattern is well-formed once it becomes a `Fun`
   parameter. */
let match_inner_binder = (pat: Pat.t): option((Pat.t, list(Pat.t))) => {
  let rec go = (pat: Pat.t, args) =>
    switch (IdTagged.term_of(pat), args) {
    | (Ap(fn, arg), _) =>
      let arg =
        Id.is_nullary_ap_flag(IdTagged.ids(arg))
          ? (Tuple([]): Pat.term)
            |> IdTagged.fresh_deterministic(IdTagged.rep_id(fn))
          : arg;
      go(fn, [arg, ...args]);
    /* A name annotated with the function's type, as module lowering
       writes it for a member with a signature. */
    | (Var(_) | Asc({ term: Var(_), _ }, _), [_, ..._]) =>
      Some((pat, args))
    | (
        Var(_) | Asc(_) | Parens(_) | Projector(_) | EmptyHole | Invalid(_) |
        MultiHole(_) |
        Wild |
        ExplicitNonlabel |
        Atom(_) |
        ListLit(_) |
        Constructor(_) |
        Cons(_) |
        Tuple(_) |
        Label(_) |
        TupLabel(_),
        _,
      ) =>
      None
    };
  go(pat, []);
};

let detect = (pat: Pat.t) => {
  let (inner_pat, ret_ty) =
    switch (IdTagged.term_of(pat)) {
    | Asc(inner, ret_ty) => (inner, Some(ret_ty))
    | Ap(_)
    | Var(_)
    | Parens(_)
    | Projector(_)
    | EmptyHole
    | Invalid(_)
    | MultiHole(_)
    | Wild
    | ExplicitNonlabel
    | Atom(_)
    | ListLit(_)
    | Constructor(_)
    | Cons(_)
    | Tuple(_)
    | Label(_)
    | TupLabel(_) => (pat, None)
    };
  match_inner_binder(inner_pat)
  |> Option.map(~f=((fn, args)) => (fn, args, ret_ty));
};
