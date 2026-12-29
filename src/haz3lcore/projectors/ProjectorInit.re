open ProjectorBase;

module Cooked_projectors = {
  module Fold = Cook(FoldProj.M);
  module Statics = Cook(TypeProj.M);
  module Probe = Cook(ProbeProj.M);
  module Slider = Cook(SliderProj.M);
  module SliderF = Cook(SliderFProj.M);
  module Checkbox = Cook(CheckboxProj.M);
  module TextArea = Cook(TextAreaProj.M);
  module Livelit = Cook(LivelitProj.M);
  module Card = Cook(CardProj.M);
  module Keybinding = Cook(KeybindingProj.M);
  module Color = Cook(ColorProj.M);
  module Table = Cook(TableProj.M);
  module Csv = Cook(CSVProjector.M);
};

/* After adding a new projector module, add it here so that
 * it can be instantiated. The first-class module created by
 * this function must be reified whenever projector methods
 * are to be called; see `shape` below for an example */
let to_module = (kind: ProjectorCore.Kind.t): (module Cooked) =>
  switch (kind) {
  | Fold => (module Cooked_projectors.Fold)
  | Statics => (module Cooked_projectors.Statics)
  | Probe => (module Cooked_projectors.Probe)
  | Slider => (module Cooked_projectors.Slider)
  | SliderF => (module Cooked_projectors.SliderF)
  | Checkbox => (module Cooked_projectors.Checkbox)
  | TextArea => (module Cooked_projectors.TextArea)
  | Livelit => (module Cooked_projectors.Livelit)
  | Card => (module Cooked_projectors.Card)
  | Keybinding => (module Cooked_projectors.Keybinding)
  | Color => (module Cooked_projectors.Color)
  | Table => (module Cooked_projectors.Table)
  | Csv => (module Cooked_projectors.Csv)
  };

let init =
    (kind: ProjectorCore.Kind.t, syntax: syntax, any: Language.Any.t)
    : option(syntax) => {
  let (module P) = to_module(kind);
  P.init(any)
  |> Option.map(~f=(model): syntax =>
       Projector(ProjectorCore.mk(kind, syntax, model))
     );
};

let init_or_noop =
    (kind: ProjectorCore.Kind.t, syntax: syntax, any: Language.Any.t): syntax =>
  switch (init(kind, syntax, any)) {
  | Some(pr) => pr
  | None => syntax
  };

let init_or_noop_from_str =
    (
      ~id=?,
      kind: ProjectorCore.Kind.t,
      syntax: syntax,
      any: Language.Any.t,
      model_str: string,
    )
    : syntax => {
  let (module P) = to_module(kind);
  switch (P.init(any)) {
  | None => syntax
  | Some(_) => Projector(ProjectorCore.mk(~id?, kind, syntax, model_str))
  };
};
