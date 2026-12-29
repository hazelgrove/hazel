let to_module: ProjectorCore.Kind.t => (module ProjectorBase.Cooked);
/* Whether a projector of this kind can stand on this term */
let takes: (ProjectorCore.Kind.t, Language.Any.t) => bool;
let init:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t) =>
  option(ProjectorBase.syntax);
let init_or_noop:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t) =>
  ProjectorBase.syntax;
let init_or_noop_from_str:
  (
    ~id: Util.Id.t=?,
    ProjectorCore.Kind.t,
    ProjectorBase.syntax,
    Language.Any.t,
    string
  ) =>
  ProjectorBase.syntax;
