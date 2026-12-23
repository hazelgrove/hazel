open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type chunkiness =
  | ByChar
  | ByToken
  /* Smart-rounded selection: char inside the starting token, whole
   * pieces once the focus has left that token's span. Only meaningful
   * for Select(Resize(Local | Vertical)) and Point-based selection. */
  | BySmart;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type goal =
  | Hole(Direction.t)
  | NextProblem(Direction.t)
  | TileId([@equal (_, _) => true] Id.t)
  | BindingSiteOfIndicatedVar;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type vertical =
  | Up
  | Down;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type move =
  | Start
  | End
  | Line(Direction.t)
  | Local(Direction.t, chunkiness)
  | Vertical(vertical, chunkiness)
  /* Point-based move/select. The optional chunkiness overrides the
   * selection_chunkiness setting for Select(Resize(Point(...))) drag;
   * `None` falls back to the settings-driven default. Ignored for
   * Move(Point(...)), which always lands the caret at the closest
   * grid position. */
  | Point(Point.t, option(chunkiness))
  | Goal(goal);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type rel =
  | Current
  | Id([@equal (_, _) => true] Id.t, Direction.t);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type select =
  | All
  | PointToPoint((Point.t, Point.t))
  | Resize(move)
  | Smart(int)
  | Tile(rel)
  | Term(rel)
  | ToggleFocus
  | SetFocus(Direction.t);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type sample_focus =
  | Capture(Language.Sample.Capture.t, option(Id.t))
  | TogglePin(Language.CallStack.t, option(Language.Sample.Capture.t))
  | SetIndex(int) /* Navigate to a specific depth in the call stack */
  | Reset;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type chooser =
  | Specific(ProjectorCore.Kind.t)
  | ChooseLivelit;

/* This type defines the top-level actions used to manage
 * projectors,as distinguished from external_action,
 * which defines the actions available internally to all projectors,
 * and from each projector's own internal action type */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type project =
  | SampleFocus(sample_focus)
  | SetIndicated(chooser) /* Project syntax at caret */
  | RemoveIndicated /* Remove projector at caret */
  | NewlineInString /* Convert a string to an editable text projector */
  | JoinTextLines(int, int, int, Direction.t) /* Projector index, UTF-16 selection, deletion direction */
  | SetSyntax(int, ProjectorCore.Kind.t, Base.segment) /* Set underlying syntax */
  | SetModel(int, ProjectorCore.Kind.t, string) /* Set serialized model (projector or refractor) */
  | Focus(int, ProjectorCore.Kind.t, option(Util.Direction.t)) /* Pass control to projector */
  | Escape(int, Direction.t) /* Pass control to parent editor */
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

module Structural = {
  /* A path identifies a let/type-alias binding by name, using `/` to
     address nested bindings (e.g. "a", "a/inner"). Resolved against
     the HighLevelNodeMap. */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type path = string;

  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type code = string;

  /* Which sub-expression of a binding to target */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type target =
    | Definition /* RHS of `=`, before `in` */
    | Body /* expression after `in` */
    | Pattern /* LHS of `=`, after `let`/`type`; updates also rename use sites */
    | BindingClause; /* entire `let ... = ... in` / `type ... = ... in` */

  /* Where to insert relative to the target binding */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type insert_target =
    | After /* insert within body (after target binding) */
    | Before; /* insert before target binding (wrapping around it) */

  /* Targeted structural edits on bindings identified by path */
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
  | Pin(Language.CallStack.t, Id.t)
  | RemoveAll;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type destruct =
  | Local(Direction.t, chunkiness)
  | Line(Direction.t);

/* Shift+Backspace acts as dedent only at a line's leading-whitespace
   boundary, falling through to plain backspace elsewhere (a held
   shift during ordinary corrections must not dedent); Cmd+[/] are
   position-independent. */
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
module Gesture = {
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
  /* re-indent + canonicalize within-line spacing */
  | Spacing
  | Pretty
  /* the cmd+S binding: resolved by CoreSettings.format_shortcut */
  | Preferred;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type apply_target =
  | All
  | One(Id.t)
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
  | Unselect(option(Direction.t))
  | Destruct(destruct)
  | Insert(string)
  | Put_down
  /* Materialize canonical-completion insertions into the buffer:
     one obligation (a tile's missing shards) or all of them */
  | ApplyCompletion(apply_target)
  | Introduce
  | Refactor(refactor)
  | RefactorGesture(Gesture.t)
  /* a drag ladder's commit: refactors in sequence, each at its own
     target in the state the previous left; one undo step */
  | RefactorPath(list((refactor, Id.t)))
  | Probe(probe)
  | Format(format)
  /* indent/dedent the caret's line (or all selected lines) one level */
  | AdjustIndent(Direction.t, indent_gate)
  | ToggleLineComment
  | Structural(Structural.t);

module Failure = {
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

module Result = {
  include Result;
  type t('success) = Result.t('success, Failure.t);
};

let is_edit: t => bool =
  fun
  | Paste(_)
  | Cut
  | Reparse
  | Insert(_)
  | Destruct(_)
  | Put_down
  | ApplyCompletion(_)
  | Introduce
  | Refactor(_)
  | RefactorGesture(_)
  | RefactorPath(_)
  | Buffer(Accept | Clear | Set(_))
  | Format(_)
  | AdjustIndent(_, _)
  | Structural(_)
  | ToggleLineComment => true
  | Copy
  | Move(_)
  | Select(_)
  | Unselect(_) => false
  | Project(p) =>
    switch (p) {
    | SetSyntax(_)
    | SetIndicated(_)
    | NewlineInString
    | JoinTextLines(_)
    | RemoveIndicated => true
    | SetModel(_)
    /* SetModel isn't an edit: CachedSyntax detects shape-affecting model
     * changes via map reference equality, keeping the statics recompute
     * out of continuous actions like slider drags. */
    | Focus(_)
    | SampleFocus(_)
    | Escape(_)
    | EscapeToLineEnd(_) => false
    }
  | Probe(_) => true;

/* Determines whether undo/redo skips action. CodeEditable.Update refines
 * two cases: pin_step makes SampleFocus historic when the pin changes, and
 * model_step drops a SetModel that leaves the model the same for history. */
let is_historic: t => bool =
  fun
  | Copy
  | Move(_)
  | Select(_)
  | Unselect(_) => false
  | Cut
  | Buffer(Accept | Clear | Set(_))
  | Paste(_)
  | Reparse
  | Insert(_)
  | Destruct(_)
  | Put_down
  | ApplyCompletion(_)
  | Introduce
  | Refactor(_)
  | RefactorGesture(_)
  | RefactorPath(_)
  | Format(_)
  | AdjustIndent(_, _)
  | Structural(_)
  | ToggleLineComment => true
  | Project(p) =>
    switch (p) {
    | SetSyntax(_)
    | SetModel(_)
    | SetIndicated(_)
    | NewlineInString
    | JoinTextLines(_)
    | RemoveIndicated => true
    | Focus(_)
    | SampleFocus(_)
    | Escape(_)
    | EscapeToLineEnd(_) => false
    }
  | Probe(_) => true;

let should_animate: t => bool =
  fun
  | Select(s) =>
    switch (s) {
    | All
    | Resize(_)
    | PointToPoint(_)
    | Smart(_)
    | Tile(_)
    | Term(_)
    | ToggleFocus
    | SetFocus(_) => true
    }
  | Unselect(_)
  | Paste(_)
  | Cut
  | Reparse
  | Insert(_)
  | Introduce
  | Destruct(_)
  | Put_down
  | ApplyCompletion(_)
  | Buffer(Accept | Clear | Set(_))
  | Copy
  | Move(_)
  | Structural(_)
  | Probe(_)
  | Refactor(_)
  | RefactorGesture(_)
  | RefactorPath(_)
  | Format(_)
  | AdjustIndent(_, _)
  | ToggleLineComment => true
  | Project(p) =>
    switch (p) {
    | SetSyntax(_)
    | SetModel(_)
    | SetIndicated(_)
    | NewlineInString
    | JoinTextLines(_)
    | RemoveIndicated
    | Focus(_)
    | SampleFocus(_)
    | Escape(_) => true
    | EscapeToLineEnd(_) => false
    };
