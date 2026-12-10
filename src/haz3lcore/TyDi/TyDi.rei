let min_prefix_len: int;
let suggest_witnesses: Zipper.t => list(TyDiSuggestion.t);
let has_unknown_expectation: Language.Info.t => bool;
let suggest: (Language.Info.t, Zipper.t) => list(TyDiSuggestion.t);
let token_to_left: Zipper.t => option(string);
let mk_unparsed_buffer: Language.Token.t => Segment.t;
let suffix_of:
  (Language.Token.t, Language.Token.t) => option(Language.Token.t);
let get_unparsed_buffer: Zipper.t => option(Language.Token.t);
let set_buffer: (~ci: option(Language.Info.t), Zipper.t) => option(Zipper.t);
