/* a bounded table for per-item results: at the bound, entries no recent
   pass touched go (superseded versions of edited items), and a table
   still half full doubles its bound, so a live set past it (a huge
   program, many editors) can't empty the table every pass. The bound comes
   down again, not below where it started, when hardly any is left */
type t('k, 'v) = {
  tbl: Stdlib.Hashtbl.t('k, ('v, ref(int))),
  least: int,
  mutable bound: int,
  mutable pass: int,
};
let mk = (~bound=4096, ()): t(_) => {
  tbl: Stdlib.Hashtbl.create(256),
  least: bound,
  bound,
  pass: 0,
};
/* one pass over an editor's items; several editors take turns */
let recent = 64;
let next_pass = (t: t(_)): unit => t.pass = t.pass + 1;
let find_opt = (t: t('k, 'v), k: 'k): option('v) =>
  switch (Stdlib.Hashtbl.find_opt(t.tbl, k)) {
  | Some((v, seen)) =>
    seen := t.pass;
    Some(v);
  | None => None
  };
/* A view entry can hold a whole statics map. Those clients also
   prune periodically when nothing new is being inserted. */
let prune = (~recent, t: t(_)) =>
  Stdlib.Hashtbl.filter_map_inplace(
    (_, (_, seen) as e) => seen^ > t.pass - recent ? Some(e) : None,
    t.tbl,
  );
/* A discarded view can keep its maps alive even far below the bound.
   Sweep views regularly, allowing for several editors per frame. */
let next_view = t => {
  next_pass(t);
  if (t.pass mod 8 == 0) {
    prune(~recent=24, t);
  };
};
let clear = (t: t(_)) => Stdlib.Hashtbl.clear(t.tbl);
let replace = (t: t('k, 'v), k: 'k, v: 'v): unit => {
  if (Stdlib.Hashtbl.length(t.tbl) >= t.bound) {
    prune(~recent, t);
    let left = Stdlib.Hashtbl.length(t.tbl);
    if (2 * left >= t.bound) {
      t.bound = 2 * t.bound;
    } else if (8 * left < t.bound) {
      t.bound = max(t.least, t.bound / 2);
    };
  };
  Stdlib.Hashtbl.replace(t.tbl, k, (v, ref(t.pass)));
};
