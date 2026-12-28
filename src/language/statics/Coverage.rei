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
module Matrix: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type col = Constraint.t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type row = {
    idx: int,
    cols: list(col),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = list(row);
  let of_constraints: list(Constraint.t) => t;
  let contains_row: (int, t) => bool;
  let rev: t => t;
};
module Seen: {
  type t = {
    seen_ints: Util.Bigint.Set.t,
    seen_sints: Core.Int.Set.t,
    seen_floats: Core.Int64.Set.t, // by `FloatUtil.bits`: -0.0 is not 0.0
    seen_strings: Core.String.Set.t,
    seen_ctrs: Ctr.Set.t,
    seen_all_ctrs: bool,
    seen_truth: bool,
    seen_hole: bool,
    first_col_redundant_rows: redundant_rows,
  };
  let init: t;
};
module type UnseenPatternList = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type pat_t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t;
  let empty: t;
  let is_empty: t => bool;
  let ctr_belongs: (Ctr.t, Typ.t, Ctr.all_ctrs) => bool;
  let cons_ctr: (Ctr.t, Typ.t, Ctr.all_ctrs, t) => t;
  let cons_wild: t => t;
  let wilds: list(Typ.t) => t;
  let cons_from_type: (Seen.t, Typ.t, Ctr.all_ctrs, Ctr.t, t) => t;
  let cons_type_default: (Typ.t, Ctr.all_ctrs, Ctr.t, t) => t;
  let to_pat: t => Grammar.any_t(IdTagged.IdTag.t);
};
module UnseenPatternList: UnseenPatternList;
module Submatrices: {
  type t = {
    ctrs: Ctr.Map.t(Matrix.t),
    foreign_ctrs: Ctr.Map.t(Matrix.t),
    first_col_exhaustive: bool,
    first_col_redundant_rows: redundant_rows,
    seen_data: Seen.t,
  };
  let rev: t => t;
  let empty: t;
  let add_redundant_row_if: (bool, int, list(int)) => list(int);
  let seen: (~may_miss: Core.Int.Set.t, Matrix.t, Ctr.all_ctrs) => Seen.t;
  let add_row:
    (int, list(Matrix.col), option(Matrix.t)) => option(Matrix.t);
  let add_col: (list('a), 'a) => list('a);
  let update_ctrs:
    (Ctr.t, int, list(Matrix.col), Ctr.Map.t(Matrix.t)) =>
    Ctr.Map.t(Matrix.t);
  let of_matrix:
    (~may_miss: Core.Int.Set.t, Matrix.t, Typ.t, Ctr.all_ctrs) => t;
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type result = {
  is_exhaustive: bool,
  unseen_pattern: UnseenPatternList.t,
  redundant_rows,
};
module type CheckMatrix = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type exhaustiveness =
    | Exhaustive
    | Inexhaustive(Any.t);
  type t = {
    exhaustiveness,
    redundant_rows,
  };
  let check: (~ctx: Ctx.t=?, list(Constraint.t), Typ.t) => t;
};
module CheckMatrix: CheckMatrix;
let check: (~ctx: Ctx.t=?, list(Constraint.t), Typ.t) => CheckMatrix.t;
