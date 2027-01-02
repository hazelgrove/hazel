open Language;
type side = {
  full: Typ.t,
  focus: Typ.t,
  marks: Id.Set.t,
  location: string,
  reveal: Id.Set.t,
};
type noun =
  | Member
  | Entry;
type t = {
  expected: side,
  actual: side,
  agree: int,
  noun,
};
let compare: (~ctx: Ctx.t, ~expected: Typ.t, ~actual: Typ.t) => t;
let location: t => string;
