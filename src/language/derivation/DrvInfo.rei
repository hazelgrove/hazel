[@deriving (show({with_path: false}), sexp, yojson, eq)]
type ancestors = list(Util.Id.t);
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type error =
  | BadToken(string)
  | MultiHole
  | FreeVar
  | VarNoJoin(DrvSort.t, Typ.t)
  | NoJoin(DrvSort.t, list(DrvSort.t));
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type status =
  | NotInHole
  | InHole(error);
[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  term: Drv.Any.t,
  cls: Cls.t,
  ancestors,
  sort: DrvSort.t,
  status,
};
let sort_of: t => DrvSort.t;
let cls_of: t => Cls.t;
let id_of: t => Util.Id.t;
let error_of: t => option(error);
let is_error: t => bool;
let ancestors_of: t => ancestors;
let sorts_of_exp: Drv.Exp.cls => list(DrvSort.t);
let status: (Drv.Any.t, ~sort: DrvSort.t) => status;
let derived: (Drv.Any.t, ~ancestors: ancestors, ~sort: DrvSort.t) => t;
