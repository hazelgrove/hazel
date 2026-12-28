/* A program's items by piece structure alone. A level is the program's top
   level, a module literal's members or a let chain. Its spans partition
   that level. A definition can contain another level. Lists and cases
   have their own grouping in the parser, so [collection] locates their
   contents without partitioning them. A signature stays in its item.
   Levels are memoized on their pieces and require no parse or statics.

   Completion cuts the top level finer than this (ItemSpans.completion_slices). Here an
   unfinished `let x =` holds all that follows it, as it does in the parse;
   completion has to say where it ends, so it starts from every place where an
   item could, and joins the parts again that belong together
   (CanonicalCompletion.complete_slices). An expression level's cuts here are
   among the cuts there (Test_ItemSpans), and what an `...in` item is is said
   once, in Segment.is_in_tile. Below the top level completion divides by
   [module_item].

   Parse, layout and outline start at [top] and use [members].
   Layout and outline can break at member lines ([Read]) and inside
   a member's [chain]. Parsing follows written separators. */

let completion_slices: Segment.t => list(Segment.t);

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
  /* the item without edge whitespace or its `;` */
  core: (int, int),
  /* its lines [lo, hi), None when it shares one: from its first line's
     start, with that line's indentation and the comment and blank lines above
     it, through the last linebreak after its end and what shares that line */
  lines: option((int, int)),
  /* From the first attached comment or blank line to just past the
     last inline comment, excluding the boundary space and indent. */
  attached: (int, int),
  /* the indentation of its first non-secondary piece */
  base_col: int,
  /* a module literal's brace tile, including the single token {} */
  body: option(Id.t),
  /* the index of the `;` that ends it, if one */
  sep: option(int),
};

/* where a member level's items end. Written: at its member `;`s that no
   open form before takes. Read also ends an unfinished member on its
   member line (MemberLines, where completion ends it) and recognizes
   a missing semicolon's grout when the parser reads it as a separator.
   Layout and outline use Read, parsing and completion use Written. */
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
};

/* where a definition's body is: the last child of its `…in` head at [h],
   or the run [from, until) after its member head at [h] */
type site =
  | Kid(int, Tile.t)
  | Run(int, int, int);

/* a module literal's brace, and its index in the segment holding it */
let brace_of:
  (~empty: bool=?, array(Piece.t), site) => option((int, Tile.t));
let brace: (Tile.t, Segment.t) => Piece.t;
let with_members: (site, (int, Tile.t), Segment.t) => (int, Piece.t);
/* the span's definition body, if it is a definition */
let site_of: (level, int) => option(site);
/* A missing operator inside one definition. Read uses the same
   grouping as the whole and incremental parsers. */
let grouped_body: (array(Piece.t), Skel.t) => Skel.t;
/* A complete list or case and its contents. */
let collection_child: Piece.t => option((Tile.t, Segment.t));
/* Inside a collection, a parenthesized element or rule with a complete
   pair of delimiters. Its child can be read independently. */
let element: Piece.t => option((Tile.t, Segment.t));
/* A list or case in the item, and the path of tiles whose last
   children lead to its interior. */
type interior = {
  path: list((int, Tile.t)),
  content: Segment.t,
};
let collection: (level, int) => option(interior);
/* the ids of a member level's separators */
let separators: Segment.t => list(Util.Id.t);
/* levels built, cumulative: observability for tests */
let built: ref(int);
/* Recompute the spans of a level from its pieces and surrounding
   indentation without reading or updating the cache. */
let rebuild: level => level;
/* the top level of a program rooted at [root] (Mod, else Exp); its member
   levels end their items as it does */
let top: (~ends: ends=?, ~root: Sort.t, Segment.t) => level;
/* The brace of a module literal, whose child holds members.
   A signature has the same delimiters but is not a module literal. */
let module_body: Piece.t => option(Tile.t);
/* the span's member level, if it is a module literal */
let members: (level, int) => option(level);
/* the span's let chain, if it is a module member that is one */
let chain: (level, int) => option(level);
/* The level under the span, either its members or its let chain. */
let children: (level, int) => option(level);
/* The item without edge whitespace or its separator. */
let core: (level, int) => Segment.t;
/* A definition's slice without its module literal's members, if any. */
let without_members: (level, int) => Segment.t;
/* Identity for editing: a statement keeps its own first piece outside
   nested tests when a move gives it a different separator. */
let item_id: (level, span) => Id.t;
/* The partition, keyed by the join anchor unless given another key. */
let keyed:
  (~key: (level, span) => Id.t=?, level) => list((Util.Id.t, Segment.t));
/* a lone module literal item: its member slices, the item with a new
   member list in their place, and the level of the members' first line,
   the item starting at [line] */
let module_item:
  (~root: Sort.t, ~line: option(int)=?, Segment.t) =>
  option((list(Segment.t), Segment.t => Segment.t, option(int)));

/* Scrutinee and each rule with its own expression body. */
let rule_parts: Segment.t => list(Segment.t);
