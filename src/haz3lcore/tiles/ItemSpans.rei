/* A program's items by piece structure alone:
   the one division the per-item layers and the cells share. A level is the
   program's top level, a module literal's member list or a member that is
   a let chain, and on demand a definition's body; its spans are its items,
   whose slices partition it. Split down to definitions, never inside one.
   Pure: no parse, no statics. Levels are memoized on their pieces. */

type kind =
  /* let / type / module / theorem: an `…in` tile, or a member through its
     `;` */
  | Def
  /* a directive over what follows: `use M in`, or a filter `hide … in` */
  | Use
  /* `…;`, and a module body's last member without its `;` */
  | Stmt
  /* an expression level's last expression */
  | Tail;

type span = {
  /* the join key: a definition's or directive's head tile, a statement's
     `;`, else the item's first piece of content (an id derived from it for
     a last member that is a let chain, whose first item anchors there) */
  anchor: Id.t,
  kind,
  /* the slice [lo, hi). Slices partition the level; the trivia before an
     item is its slice's */
  lo: int,
  hi: int,
  /* the item without edge whitespace or its `;`: what a cell holds */
  core: (int, int),
  /* its line slot [lo, hi), when that is whole lines (None: it shares a
     line): from its first line's start, with that line's indentation and
     the comment lines directly above it, through the last linebreak after
     its terminator (its `in` or `;`, or the hole the parser leaves after a
     module's last `;`) and what shares that line */
  lines: option((int, int)),
  /* a module literal's brace tile, whose child is the member level */
  body: option(Id.t),
  /* the index of the `;` that ends it, if one */
  sep: option(int),
};

/* where a member level's items end. Written: at its member `;`s that no
   open form before takes. Read: also where an unfinished member meets its
   member line (MemberLines, where completion ends it), so an open form
   stays in its member. The parse and the layout divide by Read; cells,
   outline edits and completion by Written. They differ only at a member
   level holding an unfinished member */
[@deriving eq]
type ends =
  | Written
  | Read;

type level = {
  sort: Sort.t,
  ends,
  /* a Read level whose unfinished member ended at its member line */
  cut: bool,
  seg: Segment.t,
  pieces: array(Piece.t),
  spans: array(span),
  /* the level of the line pieces[0] is on, when the level starts mid-line
     (MemberLines): past a module's `{`, the module's member level */
  line: option(int),
  /* the level starts / ends a line */
  bol: bool,
  eol: bool,
  /* where pieces[0] sits in the segment holding the level: 0 but for a
     let chain or a member's body run, which lie in their member level */
  offset: int,
};

/* where a definition's body is: the last child of its `…in` head at [h],
   or the run [from, until) after its member head; a statement is its own */
type site =
  | Kid(int, Tile.t)
  | Run(int, int);

/* a module literal's brace, and its index in the segment holding it */
let brace_of: (array(Piece.t), site) => option((int, Tile.t));
/* where the span's definition body is, or its expression; none for a
   directive */
let site_of: (level, int) => option(site);
/* the ids of a member level's separators */
let separators: Segment.t => list(Util.Id.t);
/* levels built, cumulative: observability for tests */
let built: ref(int);
/* the top level of a program rooted at [root] (Mod, else Exp); its member
   levels end their items as it does */
let top: (~ends: ends=?, ~root: Sort.t, Segment.t) => level;
/* the span's member level, if it is a module literal */
let members: (level, int) => option(level);
/* the span's let chain, if it is a module member that is one */
let chain: (level, int) => option(level);
/* the span's pieces [lo, hi) */
let slice: (level, int) => Segment.t;
/* the level's partition, each slice keyed by its span's anchor */
let keyed: level => list((Util.Id.t, Segment.t));
let slices: level => list(Segment.t);
/* a lone module literal item: its member slices, the item with a new
   member list in their place, and the level of the members' first line,
   the item starting at [line] */
let module_item:
  (~root: Sort.t, ~line: option(int)=?, Segment.t) =>
  option((list(Segment.t), Segment.t => Segment.t, option(int)));
/* a lone module member that is a let chain, likewise */
let chain_item:
  (~line: option(int)=?, Segment.t) =>
  option((list(Segment.t), Segment.t => Segment.t, option(int)));
