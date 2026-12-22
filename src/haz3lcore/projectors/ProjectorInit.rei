let to_module: ProjectorCore.Kind.t => (module ProjectorBase.Cooked);
let term_printer:
  ref((~original_syntax: Base.segment, Language.Any.t) => Base.segment);
let resolve_override:
  (ProjectorBase.syntax, option(ProjectorBase.init_override)) =>
  ProjectorBase.syntax;
let spliced: ProjectorBase.syntax => ProjectorBase.syntax;
let unspliced: ProjectorBase.syntax => ProjectorBase.syntax;
let init:
  (
    ProjectorCore.Kind.t,
    ProjectorBase.syntax,
    ~placement: ProjectorCore.Placement.t=?,
    ~show_syntax: bool=?,
    Language.Any.t
  ) =>
  option(Base.piece);
let init_or_noop:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t) =>
  Base.segment;
let init_or_noop_from_str:
  (ProjectorCore.Kind.t, ProjectorBase.syntax, Language.Any.t, string) =>
  Base.segment;
/* Whether replacing model a with b is invisible to undo: equal models, or
 * ones differing only in a repaint counter. */
let same_for_history: (ProjectorCore.Kind.t, string, string) => bool;
