/* The one place where code is settled after an edit. An edit only puts pieces in
 * or takes them out, and may leave what is around them as it was: forms whose
 * delimiters are there but apart, tokens with the molds of another place, holes
 * that nothing needs. Perform.go settles what an action left, whatever it did,
 * and what types several keys settles each of them (type_text), as the next
 * reads the code before it. */

/* `z`, that an edit made of the settled `was`, settled. New holes go to the `d`
 * side of the caret. Free if no code changed. `reassociate` is what else the
 * edit wants once it is settled (Reassociate). `settled` are new pieces whose
 * children are settled already. */
let go:
  (
    ~was: Zipper.t,
    ~settled: Segment.t=?,
    ~d: Util.Direction.t=?,
    ~reassociate: Zipper.t => Zipper.t=?,
    Zipper.t,
    ~root: Sort.t
  ) =>
  Zipper.t;
/* What a key that was typed and settled sets off: a projector or a probe that is
 * now written out. That reads the terms in the code it takes, so it comes when
 * they are settled, and is settled itself. [statics_at] gives the program's
 * statics, which a defined livelit's new use needs to run init; without it,
 * none is started. */
let trigger:
  (
    ~ci: option(Language.Info.t)=?,
    ~statics_at: Util.Id.t => option(Language.Info.t)=?,
    Zipper.t,
    ~root: Sort.t
  ) =>
  Zipper.t;
/* Type the characters `cs` one by one, as the user would. `was` is the settled
 * code before, if some of it is gone since. */
let type_text:
  (
    ~was: Zipper.t=?,
    ~auto_indent: bool=?,
    list(string),
    Zipper.t,
    ~root: Sort.t
  ) =>
  option(Zipper.t);
