/* RULE (the page, §6, branches). Which thing it is that has no name any more. After an
   `if` or a `case` it is a vector, with a place for each branch: `[h|k]` is h where the
   first ran and k where the second did. What only the first has is `[h|·]`, with a gap:
   where the second ran there is none, or it depends on a hole which one it is. A thing
   that is in scope outside is no vector: it is one, whichever branch ran. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  /* What a scope hid, by its name. */
  | One(TyVar.t)
  /* Of this branching. None is a gap. */
  | Vector(Id.t, list(option(t)))
  /* What a place has where the branch has no value of such a thing, and no hole for one:
     `[-|k]` is k beside `[]`. It is joined to any thing there, and is no gap, as
     nothing can fill it: where there is a thing, it is k. */
  | No_thing
  /* `[·]`, nothing but gaps: a hidden thing, not known which. What has a gap is this
     where its name ends. */
  | Some_hidden;

/* The vector of a thing that one of the branches hides, the one at this place. */
let at_place: (~branching: Id.t, ~has_holes: list(bool), int, t) => t;
let is_of: (Id.t, t) => bool;
/* [of_other]: a gap that a place of this branching has only because it is another
   branch's is none. */
let has_a_gap: (~of_other: Id.t=?, t) => bool;
/* Whether a place of it has [No_thing]. */
let has_an_empty_place: t => bool;
let is_vector: t => bool;

/* RULE. Two agree if they have the same at each place, or one has a gap there. Then they
   can be one, and are joined to what has all that both have. None: they are different,
   and stay so whatever a hole is filled with, as that only puts things into gaps.

   This is no equality: `[h|·]` agrees with `[h|k]` and with `[h|k']`. */
let union: (t, t) => option(t);

/* What it is called by: a vector as the last thing in it that a branch hides. Two have
   one name only if they are the same. */
let name: t => TyVar.t;
