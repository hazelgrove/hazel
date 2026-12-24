let capture: Zipper.t => Zipper.t;
/* What it leaves is not settled: see Settle. */
let go: (Action.destruct, Zipper.t, ~root: Sort.t) => option(Zipper.t);
