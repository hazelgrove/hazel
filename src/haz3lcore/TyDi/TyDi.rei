let token_to_left: Zipper.t => option(string);
/* Completing a label that needs backticks, e.g. `a b` from the typed `a`,
   cannot extend the typed token: the whole quoted label replaces it */
let quoted_label_completion:
  (~ci: option(Language.Info.t), Zipper.t, Language.Token.t) =>
  option(Language.Token.t);
let get_unparsed_buffer: Zipper.t => option(Language.Token.t);
let set_buffer: (~ci: option(Language.Info.t), Zipper.t) => option(Zipper.t);
/* All that could complete the token left of the caret, best first; set_buffer
   offers the first, unless one is the token itself and the first is not a
   delimiter that the syntax expects. */
let suggestions:
  (~ci: option(Language.Info.t), Zipper.t) => list(TyDiSuggestion.t);
