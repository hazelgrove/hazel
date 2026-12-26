/* a bounded table for per-item results: at the bound, entries no recent
   pass touched go, and a table still half full doubles its bound, which comes
   down again when hardly any is left */
type t('k, 'v) = {
  tbl: Stdlib.Hashtbl.t('k, ('v, ref(int))),
  least: int,
  mutable bound: int,
  mutable pass: int,
};
let mk: (~bound: int=?, unit) => t('k, 'v);
/* one pass over an editor's items; several editors take turns */
let next_pass: t('k, 'v) => unit;
/* Like next_pass, with periodic pruning for caches of views. */
let next_view: t('k, 'v) => unit;
let find_opt: (t('k, 'v), 'k) => option('v);
let replace: (t('k, 'v), 'k, 'v) => unit;
let clear: t('k, 'v) => unit;
