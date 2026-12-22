let token_to_left: Zipper.t => option(string);
let anchor_to_left: Zipper.t => option((Language.Id.t, string));
let suggestion:
  (~ci: option(Language.Info.t), Zipper.t) =>
  option((Language.Token.t, int, list(TyDiSuggestion.tail_delim)));

/* ~prefix: the caller keeps only suggestions starting with it, so the
 * expensive ones that cannot are not computed. */
let suggest:
  (~prefix: string=?, Language.Info.t, ZipperBase.t) => list(TyDiSuggestion.t);
