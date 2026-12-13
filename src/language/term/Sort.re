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
  | MPat;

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
  | MPat => false;

/* Every sort, including each Drv sort. Keep in step with [t]: tests that
   check a property "at every sort" range over this list */
let all =
  (DrvSort.all |> List.map(~f=s => Drv(s)))
  @ [Any, Pat, Typ, TPat, Rul, Exp, Mod, Sig, MPat];
