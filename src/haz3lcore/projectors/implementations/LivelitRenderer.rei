/* Shows a sampled value through the view of a user-defined livelit whose
   expansion type is the value's type. */

/* A livelit that draws the value, and the lines it takes: in the drawer, and
   in a chip on the line. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type drawn = {
  name: string,
  rows: int,
  line_rows: int,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type v = {
  first: drawn,
  /* the raw sample term */
  raw: Language.Exp.t,
  /* a list of the livelit's type, each element drawn by the livelit */
  [@default false]
  as_list: bool,
  /* the other livelits that draw the value, innermost first */
  [@default []]
  alts: list(drawn),
};

/* The model is the name of the livelit chosen in the "View as" list; None:
   the first that renders. */
include
  RichProbe.RichProbe with type model = option(string) and type value = v;

/* The probed site's context and type. */
let site:
  option(Language.Info.t) => option((Language.Ctx.t, Language.Typ.t));
/* The livelits in scope whose expansion type is the site's, innermost first. */
let candidates:
  option(Language.Info.t) => list(Language.LivelitCtx.raw_livelit);
/* A value drawn by a livelit's view; None if the view doesn't draw it. */
let html_of:
  (
    ~ctx: Language.Ctx.t,
    ~room: Language.UserLivelit.room=?,
    Language.LivelitCtx.raw_livelit,
    Language.Exp.t
  ) =>
  option(Language.Exp.t);
/* The lines a livelit's view takes in a sample chip on the line. */
let line_rows_of: Language.LivelitCtx.raw_livelit => int;
