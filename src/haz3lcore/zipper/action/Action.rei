[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type chunkiness =
  | ByChar
  | ByToken
  | BySmart;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type goal =
  | Hole(Util.Direction.t)
  | NextProblem(Util.Direction.t)
  | TileId(Util.Id.t)
  | BindingSiteOfIndicatedVar;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type vertical =
  | Up
  | Down;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type move =
  | Start
  | End
  | Line(Util.Direction.t)
  | Local(Util.Direction.t, chunkiness)
  | Vertical(vertical, chunkiness)
  | Point(Util.Point.t, option(chunkiness))
  | SplicePoint(Util.Id.t, Util.Point.t)
  | Goal(goal);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type rel =
  | Current
  | Id(Util.Id.t, Util.Direction.t);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type select =
  | All
  | PointToPoint((Util.Point.t, Util.Point.t))
  | Resize(move)
  | Smart(int)
  | Tile(rel)
  | Term(rel)
  | ToggleFocus
  | SetFocus(Util.Direction.t);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type sample_focus =
  | Capture(Language.Sample.Capture.t, option(Util.Id.t))
  | TogglePin(Language.CallStack.t, option(Language.Sample.Capture.t))
  | SetIndex(int)
  | Reset;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type chooser =
  | Specific(ProjectorCore.Kind.t)
  | ChooseLivelit;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type project =
  | SampleFocus(sample_focus)
  | SetIndicated(chooser) /* Project syntax at caret */
  | RemoveIndicated /* Remove projector at caret */
  | NewlineInString /* Convert a string to an editable text projector */
  | JoinTextLines(int, int, int, Util.Direction.t) /* Projector index, UTF-16 selection, deletion direction */
  | SetSyntax(int, ProjectorCore.Kind.t, Base.segment) /* Set underlying syntax */
  | SetTerm(int, Language.Any.t, bool) /* Set underlying term, optionally preserving original splices */
  | Unproject(int, Base.segment) /* Replace a projector with this segment, by index */
  | SetModel(int, ProjectorCore.Kind.t, string) /* Set serialized model (projector or refractor) */
  | SetModelQuiet(int, ProjectorCore.Kind.t, string) /* SetModel minus undo entry */
  | TogglePlacement /* Dock/undock the indicated projector to/from the sidebar */
  | ToggleSyntax(int) /* Show/hide a projector's own syntax below its UI */
  | Focus(int, ProjectorCore.Kind.t, option(Util.Direction.t)) /* Pass control to projector */
  | Escape(int, Util.Direction.t) /* Pass control to parent editor */
  | EscapeToLineEnd(int, ProjectorCore.Kind.t); /* Pass control to parent editor, move to end of line */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type completion_source =
  | TyDi
  | LLM(string);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type buffer =
  | Set(completion_source)
  | Clear
  | Accept;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type paste = string;
module Structural: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type path = string;
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type code = string;
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type target =
    | Definition
    | Body
    | Pattern
    | BindingClause;
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type insert_target =
    | After
    | Before;
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t =
    | Update(target, path, code)
    | Delete(target, path)
    | Insert(insert_target, path, code);
};
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type probe =
  | ToggleManual
  | ToggleAuto
  | ToggleStatics
  | StepInto(Language.CallStack.t, Language.CallStack.frame)
  | Pin(Language.CallStack.t, Util.Id.t)
  | RemoveAll;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type destruct =
  | Local(Util.Direction.t, chunkiness)
  | Line(Util.Direction.t);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type indent_gate =
  | Always
  | AtBoundary;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type format =
  | Indent
  | Spacing
  | Pretty
  | Preferred;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type apply_target =
  | All
  | One(Util.Id.t)
  | Next;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Reparse
  | Buffer(buffer)
  | Paste(paste)
  | Copy
  | Cut
  | Project(project)
  | Move(move)
  | Select(select)
  | Unselect(option(Util.Direction.t))
  | Destruct(destruct)
  | Insert(string)
  | Put_down
  | ApplyCompletion(apply_target)
  | Introduce
  | Probe(probe)
  | Format(format)
  | AdjustIndent(Util.Direction.t, indent_gate)
  | ToggleLineComment
  | Structural(Structural.t);
module Failure: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t =
    | Cant_move
    | Cant_insert
    | Cant_destruct
    | Cant_select
    | Cant_put_down
    | Cant_project
    | CantPaste
    | CantReparse
    | CantAccept
    | CantIntroduce
    | Composition_action_failure(string)
    | Cant_derive_local_AST_information;
  exception Exception(t);
};
module Result: {
  include (module type of {
    include Util.Result;
  });
  type t('success) = Util.Result.t('success, Failure.t);
};
let is_edit: t => bool;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type recompute_level =
  | Full
  | Layout;
let recompute_level: t => recompute_level;
let is_historic: t => bool;
let should_animate: t => bool;
