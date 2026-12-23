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
  | SetModel(int, ProjectorCore.Kind.t, string) /* Set serialized model (projector or refractor) */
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
type refactor =
  | InlineLet
  | FeedLet
  | RemoveUnusedLet
  | InlineAlias
  | ExtractAlias
  | AddTypeAnnotation
  | EtaExpand
  | EvaluateInPlace
  | AddCaseArm
  | ExpandWildcard
  | AddParameter
  | RemoveParameter
  | RenameFree(string, string)
  | RenameTypFree(string, string)
  | SwapParams(int)
  | SwapArms(int)
  | SwapTuplePat(int)
  | HoistLet
  | SinkLet
  | MergeUp
  | MergeDown
  | IfToCase
  | CaseToIf
  | ExtractLet
  | Explode
  | Implode
  | EtaReduce
  | BindArgument
  | UnfoldCall
  | HoistCarry
  | SinkCarry
  | LiftFunction
  | UnliftFunction
  | SplitComponent
  | JoinLet
  | BetaReduce
  | SplitLet
  | ReduceCase
  | BindArm
  | ReduceIf
  | NegateIf;

/* Directional refactor gestures (see Refactor.gesture): the caret's
 * target zone plus a direction resolves to a refactor, or a dead
 * press */
module Gesture: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t =
    | Up
    | Down
    | Left
    | Right
    /* the temporal axis: Step advances evaluation one rewrite
       (beta / take arm / take branch); Bind stages it (introduce
       the binding without substituting) */
    | Step
    | Bind;
};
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
  | Refactor(refactor)
  | RefactorGesture(Gesture.t)
  | RefactorPath(list((refactor, Util.Id.t)))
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
    | Cant_refactor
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
let is_historic: t => bool;
let should_animate: t => bool;
