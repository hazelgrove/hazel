let to_module: ProjectorCore.Kind.t => (module ProjectorBase.Cooked);
/* The printer of a Term init override, set by ProjectorPerform. */
let term_printer:
  ref((~original_syntax: Base.segment, Language.Any.t) => Base.segment);
/* The syntax a projector stores, from the selected syntax and what its
   [init] returned. */
let resolve_override:
  (ProjectorBase.syntax, option(ProjectorBase.init_override)) =>
  ProjectorBase.syntax;
let init:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t) =>
  option(Base.piece);
let init_or_noop:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t) =>
  ProjectorBase.syntax;
let init_or_noop_from_str:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t, string) =>
  ProjectorBase.syntax;
