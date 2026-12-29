[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t =
  | Drv(DrvSort.t)
  | Any
  | Pat
  | Typ
  | TPat
  | Rul
  | Exp
  | Mod
  | Sig
  | MPat
  | HypPat
  | Proof
  | PRul;

let to_string =
  fun
  | Drv(s) => DrvSort.to_string(s)
  | _ as s => show(s);

let class_of =
  fun
  | Drv(s) => DrvSort.class_of(s)
  | _ as s => show(s);

let is_drv =
  fun
  | Drv(_) => true
  | Any
  | Pat
  | Typ
  | TPat
  | Rul
  | Exp
  | Mod
  | Sig
  | MPat
  | PRul
  | Proof
  | HypPat => false;

let all =
  (DrvSort.all |> List.map(~f=s => Drv(s))) @ [Any, Pat, Typ, Rul, Exp, TPat];
