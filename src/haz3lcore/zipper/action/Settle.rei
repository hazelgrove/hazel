/* The one place where code is settled after an edit. An edit only puts pieces in
 * or takes them out, and may leave what is around them as it was: forms whose
 * delimiters are there but apart, touching symbols cut otherwise than their text
 * is read, tokens with the molds of another place, holes that nothing needs.
 * Perform.go settles what an action left, whatever it did, and what types several
 * keys settles each of them (type_text), as the next reads the code before it. */

/* `z`, that an edit made of the settled `was`, settled. New holes go to the `d`
 * side of the caret. Free if no code changed. `settled` are new pieces whose
 * children are settled already. If the text is finished now, the code is what
 * typing it makes (Reassociate). */
let go:
  (
    ~writes_hash: bool=?,
    ~was: Zipper.t,
    ~settled: Segment.t=?,
    ~d: Util.Direction.t=?,
    /* Keep the hole introduced for an argument, as in B(?). */
    ~merge_tokens: bool=?,
    /* Only a new hole at the deletion can inherit its id. */
    ~grout_id: Util.Id.t=?,
    ~deleted: bool=?,
    Zipper.t,
    ~root: Sort.t
  ) =>
  Zipper.t;
/* The same for a part of an edit, as a key of a text that is typed: the text is read
 * when the edit is done. */
let step: (~was: Zipper.t, Zipper.t, ~root: Sort.t) => Zipper.t;
/* What a key that was typed and settled sets off: a projector or a probe that is
 * now written out. That reads the terms in the code it takes, so it comes when
 * they are settled, and is settled itself. Only a leading tuple trigger
 * asks whether anything else in the file is outside this run. */
let trigger:
  (
    ~file_end: unit => bool=?,
    ~on_projector: (Util.Id.t, Util.Id.t) => unit=?,
    ~loading: bool=?,
    ~ci: option(Language.Info.t)=?,
    Zipper.t,
    ~root: Sort.t
  ) =>
  Zipper.t;
/* A closing quote or the end of a probe invocation separates the
 * next key in a text from the preceding operand. */
let ended_operand: (~last: string, Zipper.t) => bool;
/* Type the characters `cs` one by one, as the user would. `was` is the settled
 * code before, if some of it is gone since. */
let type_text:
  (
    ~file_end: unit => bool=?,
    ~loading: bool=?,
    ~was: Zipper.t=?,
    ~auto_indent: bool=?,
    /* Keep the preceding token separate. */
    ~apart: bool=?,
    /* Leave expansion to Perform while holes are temporarily marked. */
    ~defer_triggers: bool=?,
    ~partner: Util.Id.t=?,
    ~on_projector: (Util.Id.t, Util.Id.t) => unit=?,
    list(string),
    Zipper.t,
    ~root: Sort.t
  ) =>
  option(Zipper.t);
