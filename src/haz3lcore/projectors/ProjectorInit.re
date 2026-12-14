open ProjectorBase;

/* After adding a new projector module, add it here so that
 * it can be instantiated. The first-class module created by
 * this function must be reified whenever projector methods
 * are to be called; see `shape` below for an example */
let to_module = (kind: ProjectorCore.Kind.t): (module Cooked) =>
  switch (kind) {
  | Fold => (module Cook(FoldProj.M))
  | Statics => (module Cook(TypeProj.M))
  | Probe => (module Cook(ProbeProj.M))
  | Slider => (module Cook(SliderProj.M))
  | SliderF => (module Cook(SliderFProj.M))
  | Checkbox => (module Cook(CheckboxProj.M))
  | TextArea => (module Cook(TextAreaProj.M))
  | Livelit => (module Cook(LivelitProj.M))
  | Card => (module Cook(CardProj.M))
  | Keybinding => (module Cook(KeybindingProj.M))
  | Color => (module Cook(ColorProj.M))
  | Table => (module Cook(TableProj.M))
  | Csv => (module Cook(CSVProjector.M))
  | Exo(a) =>
    (module
     Cook(

         ExoProj.M({
           let exo = Exo.module_of_kind(a);
         }),

     ))
  | Graph => (module Cook(GraphProj.M))
  | Patchwork => (module Cook(PatchworkProj.M))
  | ObservablePlot => (module Cook(ObservablePlotProj.M))
  };

let init =
    (kind: ProjectorCore.Kind.t, syntax: syntax, any: Language.Any.t)
    : option(syntax) => {
  let (module P) = to_module(kind);
  switch (P.init(any)) {
  | None => None
  | Some(model) => Some(Projector(ProjectorCore.mk(kind, syntax, model)))
  };
};

let init_or_noop =
    (kind: ProjectorCore.Kind.t, syntax: syntax, any: Language.Any.t): syntax =>
  switch (init(kind, syntax, any)) {
  | Some(pr) => pr
  | None => syntax
  };

let init_or_noop_from_str =
    (
      kind: ProjectorCore.Kind.t,
      syntax: syntax,
      any: Language.Any.t,
      model_str: string,
    )
    : syntax => {
  let (module P) = to_module(kind);
  switch (P.init(any)) {
  | None => syntax
  | Some(_) => Projector(ProjectorCore.mk(kind, syntax, model_str))
  };
};

/* Whether replacing model a with b is invisible to undo: equal models, or
 * ones differing only in a repaint counter. */
let same_for_history = (kind: ProjectorCore.Kind.t, a: string, b: string) =>
  switch (kind) {
  | Probe => ProbeProj.same_for_history(a, b)
  | Fold
  | Statics
  | Slider
  | SliderF
  | Checkbox
  | TextArea
  | Livelit
  | Card
  | Keybinding
  | Color
  | Table
  | Csv
  | Graph
  | ObservablePlot
  | Patchwork
  | Exo(_) => String.equal(a, b)
  };
