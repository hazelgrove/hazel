/* The outline of a program, in source order. Neither a type check nor
   evaluation is needed. The id is a place to put the caret, including
   for a statement (its first piece, not its semicolon). */
type kind =
  | Module
  | Function
  | Value
  | Type
  | Theorem
  | Test
  | Use
  | Statement
  | Result;

type entry = {
  id: Id.t,
  kind,
  label: string,
  children: list(entry),
  /* The pieces in this item outside any of its children's items. */
  owned: list(Id.t),
};
type t = list(entry);

/* A cache may be shared by successive editions of a program. Unchanged
   items keep the same entries, even amongst the members of a changed
   module. A new cache gives a cold build. */
type cache;
let create: unit => cache;
/* An editor with no missing shards can supply its existing term map.
   Otherwise use the parser's canonical completion for the names. */
let build: (~terms: TermMap.t=?, cache, Segment.t) => t;
/* How many entries the cache has made, for locality tests. */
let built: cache => int;
