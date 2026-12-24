let token_to_left: Zipper.t => option(string);
let mk_unparsed_buffer: Token.t => Segment.t;
let get_unparsed_buffer: Zipper.t => option(Language.Token.t);
let set_buffer: (~ci: option(Language.Info.t), Zipper.t) => option(Zipper.t);

/* ~prefix: the caller keeps only suggestions starting with it, so the
 * expensive ones that cannot are not computed. */
let suggest:
  (~prefix: string=?, Language.Info.t, ZipperBase.t) => list(TyDiSuggestion.t);
