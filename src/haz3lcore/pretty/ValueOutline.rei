/* A view-local choice, at a path from one root. */
type choice =
  | Open(bool)
  | Show(int);
type folds;
let no_folds: folds;
let change: (folds, string, choice) => folds;
let count_note: int => string;
let row_count: Segment.t => int;

/* [inline] can decline before printing if the one-line budget runs out.
   [child] supplies the prefix and subtree of a visible entry. */
type node;
let leaf: (~inline: int => option(string), int => Segment.t) => node;
let group:
  (
    ~reference: string=?,
    ~inline: int => option(string),
    ~opener: string,
    ~closer: string,
    ~separator: string,
    ~child: 'a => (string, node),
    list('a)
  ) =>
  node;

type body =
  | Text(string)
  | Summary(string, string)
  | Pretty(string, Segment.t, int)
  | More(string, int, int);
type out =
  | Row(string, body, string)
  | Block(block)
and block = {
  key: string,
  label: string,
  opener: string,
  kids: list(out),
  closer: string,
  suffix: string,
};
let rows: out => int;
let layout: (~width: int, ~rows: int, ~folds: folds, node) => out;
