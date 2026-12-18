let meet_of = (j: Mark.meet_type, ty: Typ.t): Typ.t =>
  switch (j) {
  | Id => ty
  | PolyEq => ty
  | List => List(ty) |> Typ.fresh
  };

let unknown_internal = () => Unknown(Internal) |> Typ.temp;

/* Why a [NoMeet(wrap, _)] mark was raised against the expectation [ana]:
   [Disagree] when the expectation admits a term of this shape (it meets the
   shape [wrap] around an unknown), so the elements disagree with each other;
   [Misfit(syn)] when it does not, so the term as a whole does not fit and
   [syn] is the shape it was expected to have. */
type no_meet_reason =
  | Disagree
  | Misfit(Typ.t);

let no_meet_reason =
    (ctx: Ctx.t, ~ana: Typ.t, wrap: Mark.meet_type): no_meet_reason => {
  let syn = meet_of(wrap, unknown_internal());
  switch (Typ.meet(ctx, ana, syn)) {
  | Some(_) => Disagree
  | None => Misfit(syn)
  };
};
