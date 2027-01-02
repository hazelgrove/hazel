let to_module: ProjectorCore.Kind.t => (module ProjectorBase.Cooked);
let init:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t) =>
  option(ProjectorBase.syntax);
let init_or_noop:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t) =>
  ProjectorBase.syntax;
let init_from_str:
  (
    ~id: Util.Id.t=?,
    ProjectorCore.Kind.t,
    ProjectorBase.syntax,
    Language.Any.t,
    string
  ) =>
  option(ProjectorBase.syntax);
let init_or_noop_from_str:
  (
    ~id: Util.Id.t=?,
    ProjectorCore.Kind.t,
    ProjectorBase.syntax,
    Language.Any.t,
    string
  ) =>
  ProjectorBase.syntax;
