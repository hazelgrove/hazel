/* TableRenderer - A reusable module for rendering interactive tables with column operations */
type v = (list(option(string)), list(list(Language.Exp.t))); /* (headers, rows) */

include
  RichProbe.RichProbe with
    type model = unit and type action = unit and type value = v;

/* The menu of a column (by index) in this probe's table for `scope`. */
let column_menu: (Language.Id.t, ~scope: string, int) => Util.OpenMenu.owner;

/* Cells are kept once drawn. Call when the font's metrics change. */
let forget_cells: unit => unit;
