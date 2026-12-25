/* [enumerate] gives [all]: every sort, including each Drv sort. Tests that
   check a property "at every sort" range over it */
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

/* a sort whose level is a member list: a module's body, or a
   signature's */
let is_member_list =
  fun
  | Mod
  | Sig => true
  | Drv(Jdmt | Ctx | Prop | Exp | Pat | Typ | TPat)
  | Any
  | Label
  | Pat
  | Typ
  | TPat
  | Rul
  | Exp
  | MPat => false;
