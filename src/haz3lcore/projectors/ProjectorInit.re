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
  | HTML => (module Cook(HTMLProj.M))
  };

/* A Projector piece over the given syntax segment, or None when the
 * projector declines the term. */
let init =
    (kind: ProjectorCore.Kind.t, syntax: syntax, any: Language.Any.t)
    : option(Base.piece) => {
  let (module P) = to_module(kind);
  P.init(any)
  |> Option.map(~f=(model): Base.piece =>
       Projector(ProjectorCore.mk(kind, syntax, model))
     );
};

/* Like [init], but the syntax as it was when the projector declines. */
let init_or_noop =
    (kind: ProjectorCore.Kind.t, syntax: syntax, any: Language.Any.t)
    : Base.segment =>
  switch (init(kind, syntax, any)) {
  | Some(pr) => [pr]
  | None => syntax
  };

let init_or_noop_from_str =
    (
      kind: ProjectorCore.Kind.t,
      syntax: syntax,
      any: Language.Any.t,
      model_str: string,
    )
    : Base.segment => {
  let (module P) = to_module(kind);
  switch (P.init(any)) {
  | None => syntax
  | Some(_) => [Projector(ProjectorCore.mk(kind, syntax, model_str))]
  };
};
