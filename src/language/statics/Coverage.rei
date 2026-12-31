module Constraint: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Truth
    | Hole(option(t))
    | BigInt(Util.Bigint.t)
    | SInt(int)
    | Float(float)
    | String(string)
    | Ap(Constructor.t, option(t))
    | Tuple(list(t));
  let nil: t;
  let cons: (t, t) => t;
  let true_: t;
  let false_: t;
  let is_irrefutable: t => bool;
  let may_miss: t => bool;
};
module Ctr: {
  type t;
  let mk: (Constructor.t, int) => t;
  let of_sint: int => t;
  let of_float: float => t;
  /* Inverts `of_float`: `Some` exactly for the ctrs it makes (the canonical
     "f" ++ decimal int64 bits, no arguments), `None` for every other. */
  let float_of_ctr: t => option(float);
  let of_string: string => t;
  let false_ctr: t;
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type redundant_rows = list(int);
module type CheckMatrix = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type exhaustiveness =
    | Exhaustive
    | Inexhaustive(Any.t);
  type t = {
    exhaustiveness,
    redundant_rows,
  };
  let check:
    (
      ~ctx: Ctx.t=?,
      ~on_call: unit => unit=?,
      ~concrete: bool=?,
      list(Constraint.t),
      Typ.t
    ) =>
    t;
};
module CheckMatrix: CheckMatrix;
/* [on_call] counts recursive calls, including the initial matrix.
   Used to compare work independently of machine speed.
   [concrete]: the example of a missing case names a value where `_` would also
   stand for one that a pattern names. */
let check:
  (
    ~ctx: Ctx.t=?,
    ~on_call: unit => unit=?,
    ~concrete: bool=?,
    list(Constraint.t),
    Typ.t
  ) =>
  CheckMatrix.t;
