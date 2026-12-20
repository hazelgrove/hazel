let alias_view: string => Util.WebUtil.Node.t;
/* About how many columns of code an entry shows on its one line */
let line_columns: int;
/* How many columns an unfolded entry lays its type out to */
let unfold_columns: Globals.t => int;
/* Adds a row to a bounded cache, emptying it first when full */
let remember:
  (Stdlib.Hashtbl.t(string, 'row), ~bound: int, string, 'row) => unit;
/* Which entry an unfold is for */
let entry_key:
  (~name: string, ~sep: string, Language.Ctx.entry) => string;
let ctx_view: (~globals: Globals.t, Language.Ctx.t) => Util.WebUtil.Node.t;
let view:
  (~globals: Globals.t, option(Language.Statics.Info.t)) =>
  Util.WebUtil.Node.t;
