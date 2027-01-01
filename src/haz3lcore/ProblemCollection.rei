[@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
type problem_category =
  | Syntax
  | Hole
  | Static
  | Runtime
  | Warning
  | Projector;
type problem_source =
  | Structural(string)
  | FromInfo(Language.Info.t)
  | FromProjector(Language.ProjectorKind.t, ProjectorBase.error);
type problem = {
  id: Language.Id.t,
  category: problem_category,
  source: problem_source,
};
type problem_context = {
  info_map: Language.Statics.Map.t,
  syntax_error_ids: list((Language.Id.t, Language.Info.t)),
  hole_ids: list(Grout.t),
  concave_holes: list(Grout.t),
  static_error_ids: list((Language.Id.t, Language.Info.t)),
  runtime_errors: list((Language.Id.t, Language.InvalidOperationError.t)),
  warning_ids: list((Language.Id.t, Language.Info.t)),
  projector_errors:
    list((Language.Id.t, Language.ProjectorKind.t, ProjectorBase.error)),
  segment: Segment.t,
  measured: Measured.t,
  row_to_line: int => option(int),
  pos: Language.Id.t => Util.Point.t,
  nearest_measured_id: Language.Id.t => option(Language.Id.t),
};
let nearest_measured_id:
  (~info_map: Language.Statics.Map.t, ~measured: Measured.t, Language.Id.t) =>
  option(Language.Id.t);
let make_problem_context:
  (
    ~display_warnings: bool,
    ~statics: CachedStatics.t,
    ~runtime_errors: Language.Id.Map.t(Language.InvalidOperationError.t),
    ~syntax: CachedSyntax.t
  ) =>
  problem_context;
/* What to say of a tile with delimiters missing. */
let incomplete_description: Tile.t => string;
let collect_all_problems: problem_context => list(problem);
type editor_source = {
  statics: CachedStatics.t,
  runtime_errors: Language.Id.Map.t(Language.InvalidOperationError.t),
  syntax: CachedSyntax.t,
};
type editor_group_input = {
  label: option(string),
  sources: list(editor_source),
};
type located_problem = {
  problem,
  measured: Measured.t,
  row_to_line: int => option(int),
  nearest_measured_id: Language.Id.t => option(Language.Id.t),
  pos: Util.Point.t,
};
type problem_group = {
  label: option(string),
  single_source: bool,
  problems_by_category: list((problem_category, list(located_problem))),
  counts: list((problem_category, int)),
};
type problem_collection = {
  groups: list(problem_group),
  counts: list((problem_category, int)),
};
/* Count the problems now. Locate and sort the same problems on demand. */
let prepare:
  (~display_warnings: bool, list(editor_group_input)) =>
  (list((problem_category, int)), Lazy.t(problem_collection));
let make:
  (~display_warnings: bool, list(editor_group_input)) => problem_collection;
