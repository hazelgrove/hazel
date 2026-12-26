open Util;
open Haz3lcore;

/* A splice's sub-editor: a view of the main editor through one splice. The
 * splice's pieces are the main editor's pieces, and there is no model of its
 * own: the zipper, statics, undo history and persistence are the main
 * editor's, so the sub-editor cannot fall out of step with the code it
 * shows. Edits in either view are edits to the same program.
 *
 * What it draws comes from the syntax cache, which measures each splice's
 * content in a frame of its own, from (0,0) (CachedSyntax.splice). A caret
 * in the splice is in that frame (Zipper.splice_context), and an action
 * there acts on the splice's content as on a program of its own
 * (Perform.go). Ported from core2's SubEditor, for splices only: its
 * regions carved out of a host tile are for the proof stepper. */

type t = {
  /* The splice's id, which stays put while its content is edited. */
  id: Id.t,
  splice: CachedSyntax.splice,
};

/* None when the cache has not measured the splice yet, as in the middle of
 * a rewrite: the caller draws the splice's code without editing it, and the
 * next render has it. */
let mk = (editor: Editor.t, id: Id.t): option(t) =>
  switch (CachedSyntax.splice_opt(id, editor.syntax)) {
  | Some(splice) =>
    Some({
      id,
      splice,
    })
  | None => None
  };

/* The main editor's syntax as this frame draws it: the splice's content,
 * measured in its own frame. The rest is the main editor's, the projector
 * list too, as projector actions name a projector by its index in it. */
let syntax = (sub: t, syntax: CachedSyntax.t): CachedSyntax.t => {
  ...syntax,
  segment: sub.splice.segment,
  measured: sub.splice.measured,
};

/* Whether this frame draws the caret: whether the innermost splice around
 * the caret is this one. A caret in a splice inside this one is not in
 * this frame, though its pieces are. */
let owns_caret = (sub: t, z: Zipper.t): bool =>
  Zipper.splice_context(z) |> Option.exists(~f=Id.equal(sub.id));

/* The caret's own frame, as a program of its own: what decorations of the
 * caret and the selection walk, in the coordinates of that frame. */
let frame_zipper = (z: Zipper.t): Zipper.t => fst(Zipper.split_frame(z));

/* A point from this sub-editor's view is in its own frame, so it goes as a
 * SplicePoint, which Perform resolves in the splice's measured map, and
 * which takes the caret into the splice if it is not there. A drag in a
 * splice moves the caret for now: selecting by dragging is to come. */
let reframe_action = (sub: t, action: Action.t): Action.t =>
  switch (action) {
  | Move(Point(goal, _)) => Move(SplicePoint(sub.id, goal))
  | Select(Resize(Point(goal, _))) =>
    Select(Resize(SplicePoint(sub.id, goal)))
  | action => action
  };
