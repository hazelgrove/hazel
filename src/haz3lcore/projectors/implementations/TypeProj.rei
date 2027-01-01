open Language;

let expected_ty: Info.t => option(Typ.t);
let self_ty: Info.t => option(Typ.t);

[@deriving (show({ with_path: false }), sexp, yojson)]
type side =
  | Expected
  | Self
  | Dynamic;

[@deriving (show({ with_path: false }), sexp, yojson)]
type probe = {
  side,
  pinned: bool,
  folds: list(TypFold.t),
};

let mk: side => probe;
let to_side: side => option(Slicer.side);
let of_side: Slicer.side => side;
let sides: option(Info.t) => list(side);
let effective: (option(Info.t), side) => side;
let equal_side: (side, side) => bool;
let distinct: (option(Info.t), list(probe)) => list((int, probe));

module M: {
  type action =
    | ToggleDisplay(int)
    | TogglePin(int)
    | SetFolds(int, list(TypFold.t));

  include
    ProjectorBase.Projector with
      type model = list(probe) and type action := action;

  type content =
    | FromRuntime({
        dynamic: option(Typ.t),
        static: TypeReadings.own,
      })
    | OfTyp(TypeReadings.own);
  type reading = {
    glyph: string,
    description: string,
    content,
  };
  let samples_of: ProjectorBase.info => list(Sample.t);
  let reading: (~samples: list(Sample.t), side, Info.t) => reading;
  let pin_view:
    (~local: action => Ui_effect.t(unit), JointProbeMarks.key, int, probe) =>
    Virtual_dom.Vdom.Node.t;
  let remove_view:
    (option(JointProbeMarks.key), Id.t) => Virtual_dom.Vdom.Node.t;
};

let decode: string => list(probe);
let encode: list(probe) => string;
let offside_cols: (string, option(Info.t)) => int;
let readings: Language.Info.t => option(TypeReadings.t);
