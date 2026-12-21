module Shape: {
  /* The single definition of what a livelit application looks like,
     looking through the Projector node and a slide's Parens layer. */
  let livelit_app:
    Language.TermBase.Exp.term => option((string, Language.TermBase.Exp.t));
  /* Put an updated model term back into the livelit application it came
     from; any other term is returned unchanged. */
  let replace_model_term:
    (Language.TermBase.Exp.t, Language.TermBase.Any.t) =>
    Language.TermBase.Any.t;
};
module M: ProjectorBase.Projector;
