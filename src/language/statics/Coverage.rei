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
};
module Ctr: {
  module M: {
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type t = {
      ctr: Constructor.t,
      num_args: int,
      string_key: string,
    };
    let compare: (t, t) => int;
    type comparator_witness;
    let comparator: Core.Comparator.comparator(t, comparator_witness);
  };
  include (module type of {
    include M;
  });
  module Map: (module type of Util.MapUtil.Make(M));
  module Set: (module type of Set.Make_using_comparator(M));
  let mk: (Constructor.t, int) => t;
  let num_args_of: t => int;
  let of_int: Util.Bigint.t => t;
  let of_sint: int => t;
  let of_float: float => t;
  /* Inverts `of_float`: `Some` exactly for the ctrs it makes (the canonical
     "f" ++ decimal int64 bits, no arguments), `None` for every other. */
  let float_of_ctr: t => option(float);
  let of_string: string => t;
  let tuple_ctr: int => t;
  let nil_ctr: t;
  let cons_ctr: t;
  let true_ctr: t;
  let false_ctr: t;
  let default_ctr: t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type arity = list(Typ.t);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type all_ctrs =
    | Unknown
    | Infinite
    | Finite(Map.t(arity));
  let arity_of: (t, all_ctrs) => arity;
  /* The constructors of a normalized type whose recursive structure is
     exposed (Typ.unfold_recursive). */
  let all_ctrs_of_typ: Typ.t => all_ctrs;
  let seen_all_ctrs: (Core.Set.t(M.t, 'a), all_ctrs) => bool;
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
  let check: (list(Constraint.t), Typ.t) => t;
};
module CheckMatrix: CheckMatrix;
let check: (list(Constraint.t), Typ.t) => CheckMatrix.t;
