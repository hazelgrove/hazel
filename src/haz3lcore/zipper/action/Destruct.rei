let capture: Zipper.t => Zipper.t;
let go: (Action.destruct, Zipper.t, ~root: Sort.t) => option(Zipper.t);
