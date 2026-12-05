module Solution: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t;
  let has_multiple_types: t => bool;
  let all_types_from_solution: t => list(Typ.t);
};

module SolutionMap: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t;
  let empty: t;
  let lookup_prov: (Prov.t, t) => option(Solution.t);
};

let go: list(Typ.equivalence) => SolutionMap.t;
let of_info_map: StaticsBase.Map.t => SolutionMap.t;
