[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | SigLet
  | SigType;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid signature"
  | MultiHole => "Broken signature"
  | EmptyHole => "Signature hole"
  | SigLet => "Let declaration"
  | SigType => "Type declaration";

/* Sig's helpers over a stage's terms */
module Make = (S: Stage.S) => {
  module Tagged = IdTagged.Make(S.Tag);
  module G = Grammar.Make(S);
  module TB = TermBase.Make(S);
  module MT = MapTerm.Make(S);

  include TB.Sig;
  include MT.Sig;

  let fresh: term => t = Tagged.fresh;

  let rep_id: t => Id.t = IdTagged.rep_id;

  let hole = (tms: list(TB.Any.t)): TB.Sig.term =>
    switch (tms) {
    | [] => EmptyHole
    | [_, ..._] => MultiHole(tms)
    };

  let cls_of_term: G.sig_term('a) => cls =
    fun
    | Invalid(_) => Invalid
    | EmptyHole => EmptyHole
    | MultiHole(_) => MultiHole
    | SigLet(_) => SigLet
    | SigType(_, _) => SigType;
};

include Make(Stage.Internal);

let temp: term => t =
  term => {
    term,
    annotation: IdTag.Internal.temp(),
  };
