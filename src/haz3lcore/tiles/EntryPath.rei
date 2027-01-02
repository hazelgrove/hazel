/* Paths use the editor's ids. Repeated names are unambiguous and a
   sibling can be inserted without changing any path. */
type t;
let empty: t;
/* Index the outline, keeping the paths in unchanged subtrees. The
   previous index stays valid for its own edition of the program. */
let update: (t, Outline.t) => t;
/* From the outermost entry down to the one holding this piece. Empty
   for a piece outside the outline. */
let of_piece: (t, Id.t) => list(Outline.entry);
/* At a boundary shared by two jump destinations, [jumped] breaks
   the tie in favour of the piece we just landed after. */
let at_caret: (~jumped: Util.Id.t=?, t, Zipper.t) => list(Outline.entry);
