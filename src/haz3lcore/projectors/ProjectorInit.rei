let to_module: ProjectorCore.Kind.t => (module ProjectorBase.Cooked);
let init:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t) =>
  option(ProjectorBase.syntax);
let init_or_noop:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t) =>
  ProjectorBase.syntax;
let init_or_noop_from_str:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t, string) =>
  ProjectorBase.syntax;
