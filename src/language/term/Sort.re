[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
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

let to_string =
  fun
  | Drv(s) => DrvSort.to_string(s)
  | (Any | Label | Pat | Typ | TPat | Rul | Exp | Mod | Sig | MPat | Hyp) as s =>
    show(s);

let class_of =
  fun
  | Drv(s) => DrvSort.class_of(s)
  | (Any | Label | Pat | Typ | TPat | Rul | Exp | Mod | Sig | MPat | Hyp) as s =>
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
  | MPat
  | Hyp => false;

/* These bodies contain members separated by semicolons or item gaps. */
let has_members =
  fun
  | Mod
  | Sig => true
  | Drv(_)
  | Any
  | Pat
  | Typ
  | TPat
  | Rul
  | Exp
  | MPat
  | Label
  | Hyp => false;
