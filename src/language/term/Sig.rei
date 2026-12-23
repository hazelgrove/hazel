[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | SigLet
  | SigType
  | SigTypeAbstract
  | SigModule;
include (module type of TermBase.Sig);
let fast_equal: (t, t) => bool;
let fast_equal_with_annotations: (t, t) => bool;
let fresh: term => t;
let rep_id: t => Id.t;
let hole: list(TermBase.Any.t) => TermBase.Sig.term;
let cls_of_term: Grammar.sig_term('a) => cls;
let temp: term => t;
let show_cls: cls => string;

[@deriving (show({ with_path: false }), sexp, yojson)]
type member =
  | Val(Var.t, TermBase.Typ.t)
  | TypeManifest(Var.t, TermBase.Typ.t)
  | TypeAbstract(Var.t);

let member_of_item: t => option(member);
let members: list(t) => list(member);
let item_of_member: member => t;
let module_item: (Var.t, TermBase.Typ.t) => t;
let of_members: list(member) => list(t);
let map_typ: (TermBase.Typ.t => TermBase.Typ.t, t) => t;
let dedup_names: list(Var.t) => list(Var.t);
let value_names: list(member) => list(Var.t);
let type_names: list(member) => list(Var.t);
let dedup_last: list(member) => list(member);
let dedup_last_items: list(t) => list(t);
let find_value: (list(member), Var.t) => option(TermBase.Typ.t);
let find_type: (list(member), Var.t) => option(member);
let find_type_def: (list(member), Var.t) => option(TermBase.Typ.t);
