/* Fold-aware layout of probe sample values in the drawer, with no DOM: which
   of a value's lists, tuples and constructor applications are open, what
   fits the rows, and where a long list is cut. ValueOutlineView draws the
   result. */

/* A value, with the measurements of it taken so far. */
type node;
let build: Language.Exp.t => node;
/* The value as the drawer shows it, without ascriptions and projectors.
   Memoized. */
let tree: Language.Exp.t => node;

let ellipsis: string;
/* The `…+N` standing for N hidden items. */
let count_note: int => string;
/* A label as printed before its item: `name = `, or nothing. */
let prefix: option(string) => string;

/* The node on one line of at most this many columns. */
let summary: (ProjectorBase.utility, node, int) => string;

type body =
  /* a leaf, or a group shown whole */
  | Text(Lazy.t(string))
  /* a folded group, or a leaf too wide for its line */
  | Summary(string, Lazy.t(string))
  /* an opened wide leaf, pretty-printed: path, segment, rows */
  | Pretty(string, Segment.t, int)
  /* hidden items of the sequence at path; clicking shows `next` items */
  | More(string, int, int);

type out =
  /* label, body, suffix */
  | Row(option(string), body, string)
  | Block(block)
  /* short items packed across rows */
  | Packed(list(list(packed)))
and block = {
  /* the group's path into the value: "0.3" is item 3 of item 0 */
  key: string,
  label: option(string),
  opener: string,
  kids: list(out),
  closer: string,
  suffix: string,
}
and packed =
  | Item(string)
  | PackedMore(string, int, int);

/* The height of a layout. */
let rows: out => int;

/* Whether an opened leaf at this path folds back: all but the root. */
let can_fold_leaf: string => bool;

/* The narrowest drawer. */
let min_width: int;

/* How many items a sequence the user opens shows at first. */
let chunk: (ProjectorBase.utility, node, ~line_w: int) => int;

/* What the user set, by path: groups opened (true) or folded (false), and
   how many items a sequence shows. */
type folds = {
  opened: list((string, bool)),
  shown: list((string, int)),
};
let no_folds: folds;

/* The value at this width, fitted to `rows` (opening groups level by level,
   left to right, whenever all of a group fits, skipping any that don't),
   with the user's folds on top. Memoized, also for an equal value from a
   later run. */
let layout:
  (
    ProjectorBase.utility,
    Language.Exp.t,
    ~width: int,
    ~rows: int,
    ~folds: folds
  ) =>
  out;
