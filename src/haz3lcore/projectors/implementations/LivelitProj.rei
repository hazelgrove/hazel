/* Bumped on every optimistic-table change (ProjectorView's ViewCache key). */
let optimistic_version: ref(int);
/* Whether an event-time update's model persists to the program text. */
let commit_decision:
  Language.TermBase.Exp.t =>
  [
    | `Commit
    | `Ephemeral
  ];
/* A livelit's `shape` member computed from its parameters. */
let evaluated_shape: Language.TermBase.Exp.t => option(Util.ProjectorShape.t);
/* Rewrite a use's model fields that hold parenthesized code into splices. */
let splice_marked_fields: Base.segment => option(Base.segment);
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
/* Columns a livelit's placeholder adds at its left for its syntax toggle. */
let toggle_cols: int;
module M: ProjectorBase.Projector;
