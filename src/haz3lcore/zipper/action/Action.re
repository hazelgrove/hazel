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
  /* A number of clicks, with the mouse on this side of the caret */
  | Smart(int, Direction.t)
  | Tile(rel)
  | Term(rel)
  | ToggleFocus
  | SetFocus(Direction.t);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type sample_focus =
  | Capture(Language.Sample.Capture.t)
  /* a call, by the ids of the applications that lead to it, innermost first */
  | TogglePin(list(Id.t))
  | MoveTo(list(Id.t)) /* a call on the focus bar */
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
  /* Set serialized model (projector or refractor), as part of a drag
     (DragStep) or by itself */
  | SetModel(int, ProjectorCore.Kind.t, string, option(Id.t))
  /* The same, and resets the sample focus with it: one change, for undo */
  | ResetModel(int, ProjectorCore.Kind.t, string)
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
  /* the call of this frame, made in that call */
  | StepInto(list(Id.t), Language.CallStack.frame)
  | Pin(list(Id.t))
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
    | Composition_action_failure(string)
    | Cant_derive_local_AST_information;

  exception Exception(t);
};

module Result = {
  include Result;
  type t('success) = Result.t('success, Failure.t);
};

/* Commands that ask about the term at the caret, a probed term, or
   diagnostics. Typing itself can use hints from the previous pass. A
   structural edit checks its own input (CachedStatics.for_zipper). */
let needs_statics: t => bool =
  fun
  | Probe(ToggleManual | ToggleAuto | ToggleStatics | StepInto(_) | Pin(_))
  | Introduce
  | Select(Term(Current) | Smart(_))
  | Move(Goal(BindingSiteOfIndicatedVar | NextProblem(_)))
  | Buffer(Set(TyDi) | Accept)
  /* A projector can require the elaborated term to initialize. */
  | Project(SetIndicated(_)) => true
  | Probe(RemoveAll)
  | Select(
      All | PointToPoint(_) | Resize(_) | Tile(_) | Term(Id(_)) | ToggleFocus |
      SetFocus(_),
    )
  | Move(
      Start | End | Line(_) | Local(_) | Vertical(_) | Point(_) |
      Goal(Hole(_) | TileId(_)),
    )
  | Buffer(Set(LLM(_)) | Clear)
  | Project(
      SampleFocus(_) | RemoveIndicated | NewlineInString | JoinTextLines(_) |
      SetSyntax(_) |
      SetModel(_) |
      ResetModel(_) |
      Focus(_) |
      Escape(_) |
      EscapeToLineEnd(_),
    )
  | Reparse
  | Paste(_)
  | Copy
  | Cut
  | Unselect(_)
  | Destruct(_)
  | Insert(_)
  | Put_down
  | ApplyCompletion(_)
  | Format(_)
  | AdjustIndent(_)
  | ToggleLineComment
  | Structural(_) => false;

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
    | ResetModel(_)
    /* SetModel isn't an edit: Editor.Update has CachedSyntax follow the
     * model, keeping the statics recompute out of continuous actions like
     * slider drags. */
    | Focus(_)
    | SampleFocus(_)
    | Escape(_)
    | EscapeToLineEnd(_) => false
    }
  | Probe(p) =>
    switch (p) {
    /* these change which probes there are, and so what is evaluated */
    | ToggleManual
    | ToggleAuto
    | ToggleStatics
    | RemoveAll => true
    /* these the focus only; a probe that they add is seen to by the targets
       (CodeWithStatics.calculate) */
    | StepInto(_)
    | Pin(_) => false
    };

/* An edit of the program itself, which gives the line edited the focus. */
let is_program_edit: t => bool =
  fun
  | Probe(_) => false
  /* is_edit tells the others apart, each by name */
  | action => is_edit(action);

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
  | Format(_)
  | AdjustIndent(_, _)
  | Structural(_)
  | ToggleLineComment => true
  | Project(p) =>
    switch (p) {
    | SetSyntax(_)
    | SetModel(_)
    | ResetModel(_)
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
  | Format(_)
  | AdjustIndent(_, _)
  | ToggleLineComment => true
  | Project(p) =>
    switch (p) {
    | SetSyntax(_)
    | SetModel(_)
    | ResetModel(_)
    | SetIndicated(_)
    | NewlineInString
    | JoinTextLines(_)
    | RemoveIndicated
    | Focus(_)
    | SampleFocus(_)
    | Escape(_) => true
    | EscapeToLineEnd(_) => false
    };
