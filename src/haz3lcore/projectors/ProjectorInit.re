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

/* The printer of a Term init override, which ProjectorPerform sets as it
 * is initialized. Printing a term needs ExpToSegment, which this module
 * cannot depend on, as ExpToSegment reaches it (by MakeTerm, Refractors
 * and on). ProjectorPerform is above both, and sets the printer SetTerm
 * uses, which reuses the selected syntax's splices by id. Until it is
 * set, a Term override keeps the selected syntax. From #2415. */
let term_printer:
  ref((~original_syntax: Base.segment, Language.Any.t) => Base.segment) =
  ref((~original_syntax, _) => original_syntax);

/* The syntax a projector stores, from the selected syntax and what its
 * [init] returned: a Term printed, a Syntax as it is, or the selection. */
let resolve_override =
    (syntax: syntax, override: option(init_override)): syntax =>
  switch (override) {
  | None => syntax
  | Some(Syntax(seg)) => seg
  | Some(Term(term)) => term_printer^(~original_syntax=syntax, term)
  };

/* A Projector piece over the given syntax segment, or the syntax its
 * [init] replaces it with (see ProjectorBase.init_override); None when
 * the projector declines the term. */
let init =
    (kind: ProjectorCore.Kind.t, syntax: syntax, any: Language.Any.t)
    : option(Base.piece) => {
  let (module P) = to_module(kind);
  P.init(any, syntax)
  |> Option.map(~f=((model, override)): Base.piece =>
       Projector(
         ProjectorCore.mk(kind, resolve_override(syntax, override), model),
       )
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
  switch (P.init(any, syntax)) {
  | None => syntax
  | Some((_, override)) => [
      Projector(
        ProjectorCore.mk(
          kind,
          resolve_override(syntax, override),
          model_str,
        ),
      ),
    ]
  };
};
