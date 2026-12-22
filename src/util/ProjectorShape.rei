/* The space a projector takes, and how text flows around it. A projector is
   `horizontal` characters wide. Vertically it is one line (Inline), or it
   adds line breaks either right after itself (Block) or at the next line
   break (Tab); several Tab projectors on one line add the most any of them
   needs. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type vertical =
  | Inline
  | Tab(int)
  | Block(int);

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  horizontal: int,
  vertical,
};

/* The name of the vertical flow, used as a CSS class. */
let s: t => string;
let inline: int => t;
let default: t;

[@deriving (show({ with_path: false }), sexp, yojson)]
type shape = t;

/* Projector shapes by id. */
module Map: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Id.Map.t(shape);
  let empty: t;
  /* `default` for an id with no shape. */
  let lookup: (Id.t, t) => shape;
};
