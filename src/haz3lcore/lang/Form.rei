module P = Precedence;
include (module type of Language.FormId);
[@deriving (show({ with_path: false }), sexp, yojson)]
type expansion =
  | Non
  | L
  | LT;
[@deriving (show({ with_path: false }), sexp, yojson)]
type expansions = list((Token.t, (FormLabel.t, Util.Direction.t)));
[@deriving (show({ with_path: false }), sexp, yojson)]
type sorted_expansions =
  list((Token.t, Sort.t, FormLabel.t, Util.Direction.t));
[@deriving (show({ with_path: false }), sexp, yojson)]
type def = {
  label: FormLabel.t,
  mold: Mold.t,
  expansion,
};
type row = (expansion, Mold.t);
let same_label_rank: (family, Sort.t) => int;
let forms: list((family, def));
/* Punctuation that cannot be part of a longer operator. */
let is_separator: Token.t => bool;

/* Whether typing, deletion and paste make one token of this string: the one
 * place that says where a run of symbols comes apart. */
let is_potential_token: Token.t => bool;
let tokens_of_run: string => list(Token.t);
/* The quoted texts and runs from Language.QuotedText.split, as tokens. */
let exposed_tokens: list(string) => list(Token.t);
let is_annoying_delim: string => bool;
/* Returns a list of all strings which are proper prefixes of
 * a non-leading alphanumeric concave delimiter of a compount form.
 * These are assigned a special backup infix-op mode, so that
 * when you're entering e.g. the `in` in a let, you don't get
 * disruptive switching between a convex variable and concaved
 * delimiter */
let infix_delimiter_ops_prefixes: list(string);
let symbolic_delim_prefixes: list(Token.t);
let is_infix_delimiter_op_prefix: Token.t => bool;
let is_op_lexeme: Token.t => bool;
let is_infix_delimiter_prefix_mold: Mold.t => bool;
let is_ambiguous_polymorph: Token.t => bool;
let get_atomic_form: atomic_form => (Token.t => bool, list(Mold.t));
module Expansion: {
  let expanding_of: def => option(expansions);
  let sorted_expanding_of: def => option(sorted_expansions);
  let expansions: expansions;
  let sorted_expansions: sorted_expansions;
  let try_get: (Sort.t, Token.t) => option((FormLabel.t, Util.Direction.t));
  let get: (Sort.t, Token.t) => (FormLabel.t, Util.Direction.t);
  type place = {
    local: Sort.t,
    parent: Sort.t,
    in_case: Lazy.t(bool),
  };
  let at_root: Sort.t => place;
  let typed: (place, Token.t) => (Sort.t, FormLabel.t, Util.Direction.t);
  let is_leading: Token.t => bool;
  /* Whether `t`, a later delimiter that a form waits for, goes to that form.
     One that can also start a form or stand alone, as the `test` of
     `hint … test … end` or the `->` of several forms, goes only to the form that
     waits for it next (`is_next`): behind others it is its own. Typing asks it,
     and so does who reads a finished text (Reassociate). */
  let is_taken: (~is_next: bool, Token.t) => bool;
};
let compound_defs: FormLabel.t => list((family, Mold.t));
let base_candidates: FormLabel.t => list((t, Mold.t));
/* Put the answer for a token into a table, which is emptied when it has grown
   large, and give it. */
let remember: (Core.Hashtbl.t(Token.t, 'a), Token.t, 'a) => 'a;
/* Entries in the atomic and base candidate tables, respectively. */
let remembered_tokens: unit => (int, int);
let base_molds: FormLabel.t => list(Mold.t);
/* A delimiter of a multi-token form, and the ordinary words that
   reassociation and molding can recognize in its absence. */
let in_long_label: Token.t => bool;
let is_ordinary_word: Token.t => bool;
let same_word_molds: (Token.t, Token.t) => bool;
let defs_of: family => list(def);
let mold_of: (t, Sort.t) => Mold.t;
let is_compound: (FormLabel.t, Sort.t) => bool;
let hides_opener: (Expansion.place, Token.t) => bool;
let classify_label: (Sort.t, FormLabel.t) => (t, Sort.t);
let parens_form: Sort.t => (t, Sort.t);
let remold_candidates: (FormLabel.t, Sort.t) => list((t, Sort.t));
