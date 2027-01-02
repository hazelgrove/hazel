/* Rows and cell keys are places in the written program. Names may repeat. */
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
  cls: option(Language.Cls.t),
  children: list(entry),
  /* Implementation brace, only if both ends are written. */
  body: option(Id.t),
  /* Pieces of this item outside the children. */
  owned: list(Id.t),
};
type t = list(entry);
type cache;
let create: unit => cache;
let built: cache => int;
let build: (~root: Sort.t=?, cache, Segment.t) => t;

/* At the top of a program or inside a module. Joining the pieces in
   this order gives the exact input, including gaps and comments. */
let items: (~root: Sort.t, Segment.t) => list((Id.t, Segment.t));
