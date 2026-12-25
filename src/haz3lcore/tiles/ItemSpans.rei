/* A program's items by piece structure alone. A level is the program's top
   level, a module literal's member list or a member that is a let chain; its
   spans are its items, whose slices partition it. Split down to definitions,
   never inside one. A signature's body is not a level: what is per item takes
   the item it is in whole. Pure: no parse, no statics. Levels are memoized on
   their pieces.

   Completion cuts the top level finer than this (Segment.top_items). Here an
   unfinished `let x =` holds all that follows it, as it does in the parse;
   completion has to say where it ends, so it starts from every place where an
   item could, and joins the parts again that belong together
   (CanonicalCompletion.complete_slices). An expression level's cuts here are
   among the cuts there (Test_ItemSpans), and what an `...in` item is is said
   once, in Segment.is_in_tile. Below the top level completion divides by
   [module_item] and [chain_item].

   Parse and layout both start at [top] and use [members] and [chain].
   Layout can break at member lines ([Read]). Parsing follows the
   separators on the page ([Written]), as in a whole-program parse. */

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
  /* its place by line, (lo, term, hi): from its first line's start, with
     that line's indentation and the comment lines directly above it,
     through the last linebreak after its terminator and what shares that
     line (from its first piece of content when it shares its first line).
     [term]: its terminator's end (its `in` or `;`, or the hole the parser
     leaves after a module's last `;`), else its content's */
  slot: (int, int, int),
  /* the slot's [lo, hi) when it is whole lines; None when it shares a
     line */
  lines: option((int, int)),
  /* the indentation of the line its core starts on */
  base_col: int,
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

type owner =
  | Top
  /* a module literal's members: the child of this brace tile */
  | Members(Id.t)
  /* a module member that is a let chain: its core, under the member's
     anchor */
  | Chain(Id.t);

type level = {
  sort: Sort.t,
  owner,
  ends,
  /* a Read level whose unfinished member ended at its member line */
  cut: bool,
  seg: Segment.t,
  pieces: array(Piece.t),
  spans: array(span),
  /* the indentation of the line the level starts on */
  indent: int,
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
   or the run [from, until) after its member head at [h] */
type site =
  | Kid(int, Tile.t)
  | Run(int, int, int);

/* a module literal's brace, and its index in the segment holding it */
let brace_of: (array(Piece.t), site) => option((int, Tile.t));
/* the span's definition body, if it is a definition */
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
