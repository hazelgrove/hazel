/* Bumped on every optimistic-table change; keys ProjectorView's ViewCache. */
let optimistic_version: ref(int);
/* Whether an updated model persists to the program text or, not being
   checkpointable, lives only in the optimistic table. */
let commit_decision:
  Language.TermBase.Exp.t =>
  [
    | `Commit
    | `Ephemeral
  ];
/* The update redex an action commits: over the newest model value, or over
   the syntax model while that is a commit still evaluating. */
let update_redex:
  (
    ~ll_name: string,
    ~base_value: option(Language.TermBase.Exp.t),
    ~model: Language.TermBase.Exp.t,
    Language.TermBase.Exp.t
  ) =>
  option(Language.TermBase.Exp.t);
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
