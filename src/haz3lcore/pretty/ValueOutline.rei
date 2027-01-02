/* A view-local choice, at a path from one root. */
type choice =
  | Open(bool)
  | Show(int);
type folds;
let no_folds: folds;
/* True only after the user has opened the root. */
let root_open: folds => bool;
let change: (folds, string, choice) => folds;
let count_note: (int, string) => string;
let row_count: Segment.t => int;

/* [inline] can decline before printing if the one-line budget runs out.
   [child] supplies the prefix and subtree of a visible entry. */
type node('source);
/* The caller can attach the original item for its ordinary, linked
   one-line view. A truncated row never carries that item. */
let from: ('source, node('source)) => node('source);
/* Preserve a node's printed segment on a one-line row (for example, to keep
   tile ids for mismatch marks without re-parenthesizing an enclosed tuple). */
let with_segment: (Lazy.t(Segment.t), node('source)) => node('source);
/* Preserve a labeled row's prefix segment (plus its plain separator) so
   mismatch marks on a tuple label survive multiline layout. */
let with_label_segment:
  (Lazy.t(Segment.t), string, node('source)) => node('source);
let leaf:
  (
    ~reveal: bool=?,
    ~segment: Lazy.t(Segment.t)=?,
    ~inline: int => option(string),
    int => Segment.t
  ) =>
  node('source);
/* In a signature, an entry can introduce a name for the rest of
   this page. The adapter gets precisely the prefix being drawn. */
let group_by:
  (
    ~reveal: bool=?,
    ~reference: string=?,
    ~noun: string=?,
    ~inline: int => option(string),
    ~opener: string,
    ~closer: string,
    ~separator: string,
    ~children: list('a) => list((string, node('source))),
    list('a)
  ) =>
  node('source);

let group:
  (
    ~reveal: bool=?,
    ~reference: string=?,
    ~noun: string=?,
    ~inline: int => option(string),
    ~opener: string,
    ~closer: string,
    ~separator: string,
    ~child: 'a => (string, node('source)),
    list('a)
  ) =>
  node('source);

type body('source) =
  | Text(string, option('source))
  | Segment(Segment.t)
  | Summary(string, string)
  | Reference(string, string, option(Segment.t), option('source))
  | Pretty(string, Segment.t, int)
  | More(string, int, int, string);
type out('source) =
  | Row(string, option((Segment.t, string)), body('source), string)
  | Block(block('source))
and block('source) = {
  key: string,
  label: string,
  label_seg: option((Segment.t, string)),
  opener: string,
  kids: list(out('source)),
  closer: string,
  suffix: string,
};
let rows: out('source) => int;
let layout:
  (~width: int, ~rows: int, ~folds: folds, node('source)) => out('source);
