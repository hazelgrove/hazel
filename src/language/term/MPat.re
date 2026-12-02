[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var
  | Asc;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid module name"
  | MultiHole => "Broken module name"
  | EmptyHole => "Empty module name hole"
  | Var => "Module name"
  | Asc => "Annotated module name";

/* MPat's helpers over a stage's terms */
module Make = (S: Stage.S) => {
  module Tagged = IdTagged.Make(S.Tag);
  module G = Grammar.Make(S);
  module TB = TermBase.Make(S);
  module MT = MapTerm.Make(S);

  include TB.MPat;
  include MT.MPat;

  let fresh: term => t = Tagged.fresh;

  let rep_id: t => Id.t = IdTagged.rep_id;

  let hole = (tms: list(TB.Any.t)): TB.MPat.term =>
    switch (tms) {
    | [] => EmptyHole
    | [_, ..._] => MultiHole(tms)
    };

  let cls_of_term: G.mpat_term('a) => cls =
    fun
    | Invalid(_) => Invalid
    | EmptyHole => EmptyHole
    | MultiHole(_) => MultiHole
    | Var(_) => Var
    | Asc(_) => Asc;
};

include Make(Stage.Internal);

let temp: term => t =
  term => {
    term,
    annotation: IdTag.Internal.temp(),
  };
