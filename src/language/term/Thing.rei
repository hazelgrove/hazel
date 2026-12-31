/* RULE (the page, §6, branches). Which thing it is that has no name any more. After an
   `if` or a `case` it is a vector, with a place for each branch: `[h|k]` is h where the
   first ran and k where the second did. What only the first has is `[h|·]`, with a gap:
   where the second ran there is none, or it depends on a hole which one it is. A thing
   that is in scope outside is no vector: it is one, whichever branch ran. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  /* What a scope hid, by its name. In a place also what is there instead of a thing that
     another branch hides, and of which no type says anything, by its path: a name
     without a site. */
  | One(TyVar.t)
  /* Of this branching. None is a gap. */
  | Vector(Id.t, list(option(t)));

/* The vector of a thing that one of the branches hides. */
let at_place: (~branching: Id.t, ~of_: int, int, t) => t;
let is_of: (Id.t, t) => bool;
let has_a_gap: t => bool;
/* Whether a scope hid what is at one of its places. */
let hides: t => bool;

/* RULE. Two agree if they have the same at each place, or one has a gap there. Then they
   can be one, and are joined to what has all that both have. None: they are different.

   This is no equality: `[h|·]` agrees with `[h|k]` and with `[h|k']`. */
let union: (t, t) => option(t);
/* They agree, and the second has nothing where the first has a gap. */
let has_all_of: (t, t) => bool;

/* RULE. Whether something with a gap, that is the first now, is not the second instead
   when it is filled, the second having no gap itself. What is there instead of a hidden
   thing is nothing that a gap is filled with. */
let no_other: (t, t) => bool;

/* What it is called by: a vector as the last thing in it that a branch hides. Two have
   one name only if they are the same. */
let name: t => TyVar.t;
