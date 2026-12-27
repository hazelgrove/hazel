/* Scope the deleted piece's id to this edit, including settlement. */
let with_id_transfer: (unit => 'a) => 'a;
/* What it leaves is not settled: see Settle. */
let go: (Action.destruct, Zipper.t, ~root: Sort.t) => option(Zipper.t);
