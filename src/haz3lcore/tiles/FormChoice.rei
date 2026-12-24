/* Which form a token belongs to is chosen when it is typed, by what is before
 * it and around it (Form.Expansion.typed). An edit elsewhere can change that: a
 * `;` typed before the second `let` of `{ let x = 1 let y = 2 }` makes an item
 * of it, which has no `in`. */

/* The settled code after an edit with those forms chosen again whose first token
 * would open another now than it would have in `was`, the code before; or None if
 * there are none. `edited` is what the edit left, before it was settled. The
 * result is molded, but its holes are not put right. */
let again:
  (~was: Segment.t, ~edited: Segment.t, ~root: Sort.t, Segment.t) =>
  option(Segment.t);
/* How many forms were chosen again, for the performance budgets. */
let forms_chosen: ref(int);
