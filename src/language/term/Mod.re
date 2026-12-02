[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | ModLet
  | ModType
  | ModExp
  | ModuleMod;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid module"
  | MultiHole => "Broken module"
  | EmptyHole => "Module hole"
  | ModLet => "Let declaration"
  | ModType => "Type declaration"
  | ModExp => "Module expression"
  | ModuleMod => "Module declaration";

/* Mod's helpers over a stage's terms */
module Make = (S: Stage.S) => {
  module Tagged = IdTagged.Make(S.Tag);
  module G = Grammar.Make(S);
  module TB = TermBase.Make(S);
  module MT = MapTerm.Make(S);

  include TB.Mod;
  include MT.Mod;

  let rep_id: t => Id.t = IdTagged.rep_id;

  let fresh: term => t = Tagged.fresh;

  let hole = (tms: list(TB.Any.t)): TB.Mod.term =>
    switch (tms) {
    | [] => EmptyHole
    | [_, ..._] => MultiHole(tms)
    };

  let cls_of_term: G.mod_term('a) => cls =
    fun
    | Invalid(_) => Invalid
    | EmptyHole => EmptyHole
    | MultiHole(_) => MultiHole
    | ModLet(_, _) => ModLet
    | ModType(_, _) => ModType
    | ModExp(_) => ModExp
    | ModuleMod(_) => ModuleMod;
};

include Make(Stage.Internal);

let fast_equal = Equality.syntactic.mod_;
let equal = fast_equal;

let temp: term => t =
  term => {
    term,
    annotation: IdTag.Internal.temp(),
  };
