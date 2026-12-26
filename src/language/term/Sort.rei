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
let to_string: t => string;
let class_of: t => string;
let is_drv: t => bool;
/* a sort whose level is a member list: a module's body, or a signature's */
let is_member_list: t => bool;
let all: list(t);
