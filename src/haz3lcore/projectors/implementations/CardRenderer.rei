[@deriving (show({ with_path: false }), sexp, yojson)]
type mode =
  | Show
  | Choose
  | Flipped;

[@deriving (show({ with_path: false }), sexp, yojson)]
type m = {mode};
[@deriving (show({ with_path: false }), sexp, yojson)]
type a =
  | SetMode(mode);

include
  RichProbe.RichProbe with
    type model = m and type action = a and type value = CardTypes.collection;

/* The syntax that picking `card` in the renderer sends as SetSyntax
   (exposed for tests). */
let put: (ProjectorBase.info, CardTypes.card) => option(Base.segment);
