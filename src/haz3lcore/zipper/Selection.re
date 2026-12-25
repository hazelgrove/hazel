open Util;
open Poly;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type buffer =
  | Parsed
  | Unparsed;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type mode =
  | Normal
  | Buffer(buffer);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type anchor_caret = CaretBase.t;

/* Invariant: content is joined, like any other segment: the delimiters it has
 * of one form are one tile, however they came to be selected. So it depends
 * only on which tokens are selected, and can be read as terms as it is.
 *
 * A token that an end of the selection is inside of is in content whole. The
 * inner offsets of the ends (anchor_caret, and the zipper's caret) are in the
 * outermost token itself, not in the tile it is joined to: see end_piece. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  focus: Direction.t,
  content: Segment.t,
  mode,
  /* The position offset of the anchor caret during range selections */
  anchor_caret,
  /* Smart-rounded selection: when true, the anchor is rendered at the
   * outer boundary of the anchor-side piece even if anchor_caret is
   * still Inner(n). Set when focus has crossed past the starting
   * token's edge; cleared when the selection shrinks back to a single
   * token so the original inner anchor position re-displays. */
  smart_rounded: bool,
};

let mk =
    (
      ~mode=Normal,
      ~focus=Direction.Left,
      ~anchor_caret=CaretBase.Outer,
      ~smart_rounded=false,
      content: Segment.t,
    ) => {
  focus,
  content: Segment.reassemble(content),
  mode,
  anchor_caret,
  smart_rounded,
};

let mk_buffer = buffer =>
  mk(
    ~mode=Buffer(buffer),
    ~focus=Direction.Left,
    ~anchor_caret=CaretBase.Outer,
  );

let is_buffer: t => bool =
  fun
  | { mode: Buffer(_), _ } => true
  | { mode: Normal, _ } => false;

let non_empty_parsed_buffer: t => bool =
  fun
  | { mode: Buffer(Parsed), content: [_, ..._], _ } => true
  | _ => false;

let buffer_cls: t => string =
  fun
  | { mode: Buffer(Unparsed), _ } => "buffer-unparsed"
  | { mode: Buffer(Parsed), _ } => "buffer-parsed"
  | { mode: Normal, _ } => "not-buffer";

let selection_ids = (sel: t): list(Id.t) => Segment.ids(sel.content);

let empty = mk(Segment.empty);

let toggle_focus = selection => {
  ...selection,
  focus: Util.Direction.toggle(selection.focus),
};

let shown_anchor = (sel: t): CaretBase.t =>
  sel.smart_rounded ? Outer : sel.anchor_caret;

let is_empty = (selection: t) => selection.content == Segment.empty;

let end_piece = (side: Direction.t, sel: t): option(Piece.t) =>
  switch (side) {
  | Left => List.hd(sel.content) |> Option.map(~f=Piece.l_shard_of)
  | Right => List.last(sel.content) |> Option.map(~f=Piece.r_shard_of)
  };

let focus_piece = (sel: t): option(Piece.t) => end_piece(sel.focus, sel);

let anchor_piece = (sel: t): option(Piece.t) =>
  end_piece(Direction.toggle(sel.focus), sel);

let is_one_token = (sel: t): bool =>
  switch (sel.content) {
  | [Tile({ shards: [_], _ })]
  | [Grout(_) | Secondary(_) | Projector(_)] => true
  | []
  | [Tile(_)]
  | [_, _, ..._] => false
  };

/* push and pop move one token and leave the invariant to rejoin, because
 * joining looks at all of content. They work on content in any state, joined
 * or not: its tokens and their order are the same, end_piece and is_one_token
 * see only tokens, and Piece.pop_l and pop_r take the outermost token off a
 * tile whichever of its form's delimiters it has. */
let push = (p: Piece.t, sel: t): t => {
  ...sel,
  content:
    switch (sel.focus) {
    | Left => Segment.cons(p, sel.content)
    | Right => Segment.snoc(sel.content, p)
    },
};

let rejoin = (sel: t): t => {
  ...sel,
  content: Segment.reassemble(sel.content),
};

let pop = (sel: t): option((Piece.t, t)) => {
  /* What is recorded about the starting token ends when the selection no
   * longer has it (anchor_caret) or no longer goes past it (smart_rounded). */
  let without = (content: Segment.t): t => {
    let sel = {
      ...sel,
      content,
    };
    {
      ...sel,
      anchor_caret: is_empty(sel) ? Outer : sel.anchor_caret,
      smart_rounded:
        sel.smart_rounded && !is_empty(sel) && !is_one_token(sel),
    };
  };
  switch (sel.focus, sel.content, ListUtil.split_last_opt(sel.content)) {
  | (_, [], _)
  | (_, _, None) => None
  | (Left, [p, ...content], _) =>
    let (p, rest) = Piece.pop_l(p);
    Some((p, without(rest @ content)));
  | (Right, _, Some((content, p))) =>
    let (rest, p) = Piece.pop_r(p);
    Some((p, without(content @ rest)));
  };
};
