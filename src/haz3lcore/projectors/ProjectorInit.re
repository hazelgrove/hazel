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

let init_from_str =
    (
      ~id=?,
      kind: ProjectorCore.Kind.t,
      syntax: syntax,
      any: Language.Any.t,
      model_str: string,
    )
    : option(syntax) => {
  let (module P) = to_module(kind);
  P.init(any)
  |> Option.map(~f=_: syntax =>
       Projector(ProjectorCore.mk(~id?, kind, syntax, model_str))
     );
};

let init_or_noop_from_str =
    (
      ~id=?,
      kind: ProjectorCore.Kind.t,
      syntax: syntax,
      any: Language.Any.t,
      model_str: string,
    )
    : syntax =>
  switch (init_from_str(~id?, kind, syntax, any, model_str)) {
  | Some(pr) => pr
  | None => syntax
  };
