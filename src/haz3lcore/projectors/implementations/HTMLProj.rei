module M: ProjectorBase.Projector;

/* The HTML a msg makes from the HTML it is given, or why it makes none. */
let commit:
  (~statics: Language.Info.t=?, Language.Exp.t, Language.Exp.t) =>
  result(Language.Exp.t, string);
