/* The outline of a program, in source order. Neither a type check nor
   evaluation is needed. The id is a place to put the caret, including
   for a statement (the first piece of its own). */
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
  /* As named by the cursor inspector. A result has no enclosing form. */
  cls: option(Language.Cls.t),
  children: list(entry),
  /* The brace of the module literal, when this row has one. */
  body: option(Id.t),
  /* Whether this row is the fixed final result (cannot be moved or deleted). */
  fixed: bool,
  /* The pieces in this item outside any of its children's items. */
  owned: list(Id.t),
};
type t = list(entry);

/* A cache may be shared by successive editions of a program. Unchanged
   items keep the same entries, even amongst the members of a changed
   module. A new cache gives a cold build. */
type cache;
let create: unit => cache;
/* Read an expression (the default) or a module's members at [root].
   A final expression without a separator gets the result row. When
   there are no missing shards the caller may pass the terms parsed at
   that root. Open ends still go through the semantic reader. */
let build: (~root: Sort.t=?, ~terms: TermMap.t=?, cache, Segment.t) => t;
/* How many entries the cache has made, for locality tests. */
let built: cache => int;
