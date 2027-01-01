[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type t =
  | Drv(Drv.Any.cls)
  | Exp(Exp.cls)
  | Pat(Pat.cls)
  | Typ(Typ.cls)
  | TPat(TPat.cls)
  | Rul(Rul.cls)
  | Secondary(Secondary.cls)
  | Mod(Mod.cls)
  | Sig(Sig.cls)
  | MPat(MPat.cls)
  | Label(Label.cls)
  | Hyp(Hyp.cls);
let elements_noun: t => string;
