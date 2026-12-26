/* A splice's sub-editor: a view of the main editor through one splice,
   whose pieces are the main editor's own. */
type t = {
  id: Util.Id.t,
  splice: Haz3lcore.CachedSyntax.splice,
};
/* None when the syntax cache has not measured the splice yet. */
let mk: (Haz3lcore.Editor.t, Util.Id.t) => option(t);
/* The main editor's syntax as the splice's frame draws it. */
let syntax: (t, Haz3lcore.CachedSyntax.t) => Haz3lcore.CachedSyntax.t;
/* Whether the caret is in this splice's own frame. */
let owns_caret: (t, Haz3lcore.Zipper.t) => bool;
/* The zipper of the caret's own frame. */
let frame_zipper: Haz3lcore.Zipper.t => Haz3lcore.Zipper.t;
/* An action from the sub-editor's view, its points in the splice's frame. */
let reframe_action: (t, Haz3lcore.Action.t) => Haz3lcore.Action.t;
