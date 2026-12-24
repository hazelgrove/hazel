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

let rec is_var = (pat: Pat.t): option(Var.t) => {
  switch (pat.term) {
  | Parens(pat)
  | Projector(_, pat)
  | TupLabel(_, pat)
  | Asc(pat, _) => is_var(pat)
  | Var(v) => Some(v)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Cons(_, _)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | Constructor(_)
  | Ap(_) => None
  };
};

let rec is_tuple_of_vars = (pat: Pat.t) =>
  Option.is_some(is_var(pat))
  || (
    switch (pat.term) {
    | Parens(pat)
    | Projector(_, pat)
    | Asc(pat, _)
    | TupLabel(_, pat) => is_tuple_of_vars(pat)
    | Tuple(pats) =>
      pats |> List.for_all(~f=x => x |> is_var |> Option.is_some)
    | Label(_)
    | ExplicitNonlabel
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Cons(_, _)
    | Var(_)
    | Constructor(_)
    | Ap(_) => false
    }
  );

let rec get_num_of_vars = (pat: Pat.t) =>
  switch (is_var(pat)) {
  | Some(_) => Some(1)
  | None =>
    switch (pat.term) {
    | Parens(pat)
    | Projector(_, pat)
    | Asc(pat, _)
    | TupLabel(_, pat) => get_num_of_vars(pat)
    | Tuple(pats) => is_tuple_of_vars(pat) ? Some(List.length(pats)) : None
    | Label(_)
    | ExplicitNonlabel
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Cons(_, _)
    | Var(_)
    | Constructor(_)
    | Ap(_) => None
    }
  };
