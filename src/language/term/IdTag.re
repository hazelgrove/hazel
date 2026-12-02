open Util;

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

/* What only a written term's tag has: the formatting around it and the
   shards it was completed from. Both reference the ids of the text it was
   parsed from, so a copy with new ids has none. */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type written = {
  secondary: secondary_runs,
  incomplete: incomplete_tiles,
};

let no_written: written = {
  secondary: empty_secondary,
  incomplete: [],
};

/* A term's tag: its ids, its spelling, and what its stage adds ('w). A
   written term's tag has [written]; an internal term's has nothing more.
   The lexeme is id-free and carries meaning into values (hole flavor,
   stuck unknown ops), so copies keep it; literal spellings are gated at
   display (ExpToSegment.Settings.use_literal_lexemes). Cache/recompute
   gates comparing terms must not use annotation-blind equality — see
   Exp.fast_equal_with_lexemes. */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type tag('w) = {
  [@show.opaque]
  ids: list(Id.t),
  /* Surface spelling of single-token terms whose canonical print
     differs (int/float spellings, quoted labels, explicit/LLM hole
     tokens). Printing uses it verbatim after validating it still
     matches the term's value; None for rebuilt terms. */
  lexeme: option(string),
  written: 'w,
};

/* A written term's tag */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t = tag(written);

/* An internal term's tag */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type internal = tag(unit);

let rep_id = ({ids, _}: tag(_)) => List.hd_exn(ids);

/* A stage's addition to the tag, and its value on a term built rather
   than parsed */
module type Stage = {
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type w;
  let none: w;
  /* What the printer reads of it: none at a stage that has no formatting */
  let as_written: w => written;
};

module WrittenStage = {
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type w = written;
  let none = no_written;
  let as_written = Fn.id;
};

module InternalStage = {
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type w = unit;
  let none = ();
  let as_written = () => no_written;
};

module Make = (W: Stage) => {
  /* A fresh id */
  let fresh = (): tag(W.w) => {
    ids: [Id.mk()],
    lexeme: None,
    written: W.none,
  };

  /* The invalid id, for a temporary term */
  let temp = (): tag(W.w) => {
    ids: [Id.invalid],
    lexeme: None,
    written: W.none,
  };

  /* Given ids, for a term built rather than parsed */
  let mk_internal = (ids: list(Id.t)): tag(W.w) => {
    ids,
    lexeme: None,
    written: W.none,
  };

  /* The same ids and spelling, at this stage */
  let of_tag = ({ids, lexeme, _}: tag(_)): tag(W.w) => {
    ids,
    lexeme,
    written: W.none,
  };
};

module Written = Make(WrittenStage);
module Internal = Make(InternalStage);

let fresh = Written.fresh;
let temp = Written.temp;
let mk_internal = Written.mk_internal;

/* A written term's tag, with its formatting */
let mk =
    (
      ~incomplete: incomplete_tiles=[],
      ~lexeme: option(string)=None,
      ids: list(Id.t),
      secondary,
    )
    : t => {
  ids,
  lexeme,
  written: {
    secondary,
    incomplete,
  },
};
