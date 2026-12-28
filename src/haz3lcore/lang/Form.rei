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
let is_annoying_delim: string => bool;
/* Words that continue a form, like `then` and `else`. */
let infix_delimiter_words: list(string);

/* Including the complete words. While typing, all of these can
   take the backup infix mold between operands. */
let infix_delimiter_ops_prefixes: list(Token.t);
let symbolic_delim_prefixes: list(Token.t);
let is_infix_delimiter_op_prefix: Token.t => bool;
let is_compound_delimiter_prefix: Token.t => bool;
let is_op_lexeme: Token.t => bool;
let is_infix_delimiter_prefix_mold: Mold.t => bool;
let is_ambiguous_polymorph: Token.t => bool;
let get_atomic_form: atomic_form => (Token.t => bool, list(Mold.t));
let atomic_classes: (Token.t, Mold.t) => list(atomic_form);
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
  let typed: (place, Token.t) => (Sort.t, FormLabel.t, Util.Direction.t);
  let is_leading: Token.t => bool;
};
let compound_defs: FormLabel.t => list((family, Mold.t));
let base_candidates: FormLabel.t => list((t, Mold.t));
/* Includes the token used for grout while reading forms. */
let is_hole_label: Token.t => bool;
/* a form only a member level holds */
let is_member_label: FormLabel.t => bool;
/* How many tokens' candidates are kept, which has a bound. */
let remembered_tokens: unit => int;
let base_molds: FormLabel.t => list(Mold.t);
let arity_of_family: family => int;
let ends_with_in_family: family => bool;
let defs_of: family => list(def);
let mold_of: (t, Sort.t) => Mold.t;
let is_compound: (FormLabel.t, Sort.t) => bool;
let classify_label: (Sort.t, FormLabel.t) => (t, Sort.t);
let parens_form: Sort.t => (t, Sort.t);
let remold_candidates: (FormLabel.t, Sort.t) => list((t, Sort.t));
/* Like remold_candidates, but compound forms only: a single token never
   resolves to an atomic form (a variable) here. */
let compound_remold_candidates: (FormLabel.t, Sort.t) => list(t);
