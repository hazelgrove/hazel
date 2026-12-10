module P = Precedence;
include (module type of {
  include Language.FormId;
});
[@deriving (show({with_path: false}), sexp, yojson)]
type expansion =
  | Non
  | L
  | LT;
[@deriving (show({with_path: false}), sexp, yojson)]
type expansions = list((Token.t, (Label.t, Util.Direction.t)));
[@deriving (show({with_path: false}), sexp, yojson)]
type sorted_expansions = list((Token.t, Sort.t, Label.t, Util.Direction.t));
[@deriving (show({with_path: false}), sexp, yojson)]
type def = {
  label: Label.t,
  mold: Mold.t,
  expansion,
};
type row = (expansion, Mold.t);
let mk: (expansion, Mold.t) => row;
let op: Sort.t => Mold.t;
let mk_infix: (Sort.t, ~l: Sort.t=?, ~r: Sort.t=?, Precedence.t) => row;
let mk_prefix: (Sort.t, Precedence.t) => row;
let mk_pre_c: (expansion, Precedence.t, Sort.t, list(Sort.t)) => row;
let mk_pre_c': (expansion, Precedence.t, Sort.t, list(Sort.t), Sort.t) => row;
let mk_op_c: (expansion, Sort.t, list(Sort.t)) => row;
let mk_post_c: (expansion, Precedence.t, Sort.t, list(Sort.t)) => row;
let mk_parens: Sort.t => row;
let rows_of: family => list(row);
let defs_of_rows: family => list(def);
let same_label_rank: (family, Sort.t) => int;
let forms: list((family, def));
let annoying_delims: list(string);
let is_annoying_delim: string => bool;
let infix_delimiter_ops_prefixes: list(Token.t);
let symbolic_delim_prefixes: list(Token.t);
let is_infix_delimiter_op_prefix: Token.t => bool;
let infix_delimiter_prefix_molds: list(Mold.t);
let is_infix_delimiter_prefix_mold: Mold.t => bool;
let amiguous_polymorphs: list(Token.t);
let is_ambiguous_polymorph: Token.t => bool;
let get_atomic_form: atomic_form => (Token.t => bool, list(Mold.t));
module Expansion: {
  let expanding_of: def => option(expansions);
  let sorted_expanding_of: def => option(sorted_expansions);
  let expansions: expansions;
  let sorted_expansions: sorted_expansions;
  let try_get: (Sort.t, Token.t) => option((Label.t, Util.Direction.t));
  let get: (Sort.t, Token.t) => (Label.t, Util.Direction.t);
  let is_leading: Token.t => bool;
};
let atomic_defs: list((atomic_form, (Token.t => bool, list(Mold.t))));
let atomic_candidates_uncached: Token.t => list((t, Mold.t));
let atomic_candidates_tbl: Core.Hashtbl.t(Token.t, list((t, Mold.t)));
let atomic_candidates: Token.t => list((t, Mold.t));
let compound_defs: Label.t => list((family, Mold.t));
let base_candidates: Label.t => list((t, Mold.t));
let base_molds: Label.t => list(Mold.t);
let defs_tbl: Core.Hashtbl.t(family, list(def));
let defs_of: family => list(def);
let family_mold_tbl: Core.Hashtbl.t((family, Sort.t), Mold.t);
let unmolded_mold: (Label.t, Sort.t) => Mold.t;
let mold_of: (t, Sort.t) => Mold.t;
let classify_label: (Sort.t, Label.t) => (t, Sort.t);
let parens_form: Sort.t => (t, Sort.t);
let remold_candidates: (Label.t, Sort.t) => list((t, Sort.t));
