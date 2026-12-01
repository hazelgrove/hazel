let meet_of = (j: Mark.meet_type, ty: Ty.t): Ty.t =>
  switch (j) {
  | Id => ty
  | PolyEq => ty
  | List => List(ty) |> Ty.fresh
  };

let unknown_internal = () => Unknown(Internal) |> Ty.temp;
