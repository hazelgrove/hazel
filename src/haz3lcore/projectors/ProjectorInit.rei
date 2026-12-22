let to_module: ProjectorCore.Kind.t => (module ProjectorBase.Cooked);
let init:
  (
    ProjectorCore.Kind.t,
    ProjectorBase.syntax,
    ~placement: ProjectorCore.Placement.t=?,
    Language.Any.t
  ) =>
  option(ProjectorBase.syntax);
let init_or_noop:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t) =>
  ProjectorBase.syntax;
let init_or_noop_from_str:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t, string) =>
  ProjectorBase.syntax;
/* Whether replacing model a with b is invisible to undo: equal models, or
 * ones differing only in a repaint counter. */
let same_for_history: (ProjectorCore.Kind.t, string, string) => bool;
