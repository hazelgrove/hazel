[@deriving (show({ with_path: false }), sexp, yojson, eq)]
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
  | Label;

let to_string =
  fun
  | Drv(s) => DrvSort.to_string(s)
  | (Any | Label | Pat | Typ | TPat | Rul | Exp | Mod | Sig | MPat) as s =>
    show(s);

let class_of =
  fun
  | Drv(s) => DrvSort.class_of(s)
  | (Any | Label | Pat | Typ | TPat | Rul | Exp | Mod | Sig | MPat) as s =>
    show(s);

let is_drv =
  fun
  | Drv(_) => true
  | Any
  | Label
  | Pat
  | Typ
  | TPat
  | Rul
  | Exp
  | Mod
  | Sig
  | MPat => false;

let all =
  (DrvSort.all |> List.map(~f=s => Drv(s))) @ [Any, Pat, Typ, Rul, Exp, TPat];
