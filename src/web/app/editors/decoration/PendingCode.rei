/* Which waiting code to highlight. With `visible`, a first and a last row, only
   what touches those rows. Given the same syntax and a worklist that lost some
   ids since the last call, only what was lost is placed again; beyond that it
   looks once at each id that waits above the last visible row. */
type to_draw = {
  /* in the order of the text */
  inactive: list(Util.Id.t),
  /* the first in the text of all that wait, if it is to be shown as active
     and is visible */
  active: option(Util.Id.t),
};
let to_draw:
  (
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~visible: option((int, int)),
    ~show_active: bool,
    Language.EvalWorklist.t
  ) =>
  to_draw;
/* How many ids were placed or removed so far. The performance budgets count
   it. */
let moved: ref(int);
