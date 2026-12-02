/* Any's helpers over a stage's terms */
module Make = (S: Stage.S) => {
  module G = Grammar.Make(S);
  module TB = TermBase.Make(S);
  module MT = MapTerm.Make(S);
  module Rul = Rul.Make(S);

  include TB.Any;
  include MT.Any;

  let is_exp: t => option(TB.Exp.t) =
    fun
    | Exp(e) => Some(e)
    | _ => None;
  let is_pat: t => option(TB.Pat.t) =
    fun
    | Pat(p) => Some(p)
    | _ => None;
  let is_typ: t => option(TB.Typ.t) =
    fun
    | Typ(t) => Some(t)
    | _ => None;
  let is_drv_exp: t => option(DrvGrammar.exp_t(TB.tag)) =
    fun
    | Drv(Exp(e)) => Some(e)
    | _ => None;

  let drv_hole = (tms: list(TB.Any.t)): DrvGrammar.type_hole(TB.tag) =>
    tms
    |> List.filter_map(
         ~f=
           fun
           | G.Drv(exp) => Some(exp)
           | _ => None,
       )
    |> (
      fun
      | [] => DrvGrammar.EmptyHole
      | tms => DrvGrammar.MultiHole(tms)
    );

  let is_mod: t => option(TB.Mod.t) =
    fun
    | Mod(m) => Some(m)
    | _ => None;

  let is_sig: t => option(TB.Sig.t) =
    fun
    | Sig(s) => Some(s)
    | _ => None;

  let rec ids: TB.Any.t => list(Id.t) =
    fun
    | Exp(tm) => IdTagged.ids(tm)
    | Pat(tm) => IdTagged.ids(tm)
    | Typ(tm) => IdTagged.ids(tm)
    | TPat(tm) => IdTagged.ids(tm)
    | Rul(tm) => Rul.ids(~any_ids=ids, tm)
    | Drv(tm) => Drv.Any.ids(tm)
    | Mod(tm) => IdTagged.ids(tm)
    | Sig(tm) => IdTagged.ids(tm)
    | MPat(tm) => IdTagged.ids(tm)
    | Label(tm) => IdTagged.ids(tm)
    | Any () => [];

  // Terms may consist of multiple tiles, eg the commas in an n-tuple,
  // the rules of a case expression + the surrounding case-end tile,
  // the list brackets tile coupled with the elem-separating commas.
  // The _representative id_ is the canonical tile id used to identify
  // and look up info about a term.
  //
  // In instances like case expressions and list literals, where a parent
  // tile surrounds the other tiles, the representative id is the parent tile's.
  // In other instances like n-tuples, where the commas are all siblings,
  // the representative id is one of the comma ids, unspecified which one.
  // (This would change for n-tuples if we decided parentheses are necessary.)
  let rep_id =
    fun
    | (Exp(tm): TB.Any.t) => IdTagged.rep_id(tm)
    | Pat(tm) => IdTagged.rep_id(tm)
    | Typ(tm) => IdTagged.rep_id(tm)
    | TPat(tm) => IdTagged.rep_id(tm)
    | Rul(tm) => Rul.rep_id(~any_ids=ids, tm)
    | Drv(tm) => List.hd_exn(Drv.Any.ids(tm))
    | Mod(tm) => IdTagged.rep_id(tm)
    | Sig(tm) => IdTagged.rep_id(tm)
    | MPat(tm) => IdTagged.rep_id(tm)
    | Label(tm) => IdTagged.rep_id(tm)
    | Any () => raise(Invalid_argument("Term.rep_id"));
};

include Make(Stage.Internal);

let fast_equal = Equality.syntactic.any;
let equal = fast_equal;
