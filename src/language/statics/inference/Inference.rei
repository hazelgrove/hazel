module TypSolutionMap: (module type of SolutionMap.Make(Solution.TypSolution));

let go: (list(Typ.equivalence), StaticsBase.Map.t) => TypSolutionMap.t;

let of_info_map: StaticsBase.Map.t => TypSolutionMap.t;
