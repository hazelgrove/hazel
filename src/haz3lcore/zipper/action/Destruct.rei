let capture: Zipper.t => Zipper.t;
/* Delete without the keystroke path's token merge, which [go] adds */
let destruct: (Util.Direction.t, Zipper.t, ~root: Sort.t) => option(Zipper.t);
let go: (Action.destruct, Zipper.t, ~root: Sort.t) => option(Zipper.t);
