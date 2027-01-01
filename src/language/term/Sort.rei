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
  | Label
  | Hyp;
let to_string: t => string;
let class_of: t => string;
let is_drv: t => bool;
let has_members: t => bool;
let all: list(t);
