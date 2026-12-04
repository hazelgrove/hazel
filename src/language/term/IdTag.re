open Util;

/* The annotation on every term node: its ids, plus the surface details
   (secondary, completed shards, lexeme) needed to print it back as written. */

/* Secondary runs stored as (before, after) pairs.
   - before: secondary immediately before this term (after preceding delimiter or sibling)
   - after: secondary immediately after this term (before following delimiter or sibling) */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type secondary_runs = (list(Secondary.t), list(Secondary.t));

let empty_secondary: secondary_runs = ([], []);

/* A partially-typed shard: the user's token witnesses the first
   `len` chars of the shard's text (`i` for `in`); token_id is the
   original token piece's id so printing reconstructs that exact
   piece (roundtrip). */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type shard_prefix = {
  shard: int,
  len: int,
  token_id: Id.t,
  /* concave junction grout adjacent to the witness token in the
     buffer (leading witnesses sit in operand position, so their
     brokenness leaves real grout): recorded so the reprint
     reproduces the buffer's layout exactly */
  debris: option(Id.t),
};

/* Shard provenance for canonical completion: for each tile of this term
   that was completed, the shard indices physically present in the visible
   segment (missing shards were synthesized). Empty for fully-typed terms.
   Printing emits only the listed shards; see ExpToSegment. */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type incomplete_mask = {
  present: list(int),
  prefixes: list(shard_prefix),
};

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type incomplete_tiles = list((Id.t, incomplete_mask));

/* Copy semantics: every field must declare what happens under the
   copy/re-id operations (fast_copy, Exp.replace_all_ids, replace_temp).
   Two axes decide it:
   - id-bearing? secondary entries and incomplete masks reference ids,
     so value copies must DROP them (or remap, which nothing needs yet);
     naively preserving them would duplicate ids one level down.
   - source- or value-meaning? lexeme is id-free and carries semantics
     into values (hole flavor, stuck unknown ops), so copies KEEP it;
     literal spellings are gated at display instead
     (ExpToSegment.Settings.use_literal_lexemes).
   Cache/recompute gates comparing terms must not use annotation-blind
   equality — see Exp.fast_equal_with_lexemes. */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t = {
  [@show.opaque]
  ids: list(Id.t),
  secondary: secondary_runs,
  incomplete: incomplete_tiles,
  /* Surface spelling of single-token terms whose canonical print
     differs (int/float spellings, quoted labels, explicit/LLM hole
     tokens). Printing uses it verbatim after validating it still
     matches the term's value; None for rebuilt/internal terms. */
  lexeme: option(string),
};

/* Constructors for IdTag.t */

/* Create annotation with fresh id and empty secondary */
let fresh = (): t => {
  ids: [Id.mk()],
  secondary: empty_secondary,
  incomplete: [],
  lexeme: None,
};

/* Create annotation with invalid id and empty secondary (for temporary terms) */
let temp = (): t => {
  //TODO(andrew): understand why this is thunked
  ids: [Id.invalid],
  secondary: empty_secondary,
  incomplete: [],
  lexeme: None,
};

/* Create annotation with specific ids and empty secondary.
   Use for internally-generated terms that don't touch surface syntax. */
let mk_internal = (ids: list(Id.t)): t => {
  ids,
  secondary: empty_secondary,
  incomplete: [],
  lexeme: None,
};

/* Create annotation with specific ids and secondary.
   Use for terms from surface syntax where formatting should be preserved. */
let mk =
    (
      ~incomplete: incomplete_tiles=[],
      ~lexeme: option(string)=None,
      ids: list(Id.t),
      secondary,
    )
    : t => {
  ids,
  secondary,
  incomplete,
  lexeme,
};

let rep_id = ({ids, _}: t) => List.hd(ids);
