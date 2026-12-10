let strip_wraps_exp: Language.Exp.t => Language.Exp.t;
let strip_wraps_pat: Language.Pat.t => Language.Pat.t;
let string_to_suit: string => option(CardTypes.suit);
let string_to_rank: string => option(CardTypes.rank);
let exp_to_card: Language.Exp.t => option(CardTypes.card);
let pat_to_card: Language.Pat.t => option(CardTypes.card);
let any_to_state: Language.Any.t => option(CardTypes.state);
let card_to_exp: CardTypes.card => Language.IdTagged.FreshGrammar.exp;
let card_to_pat: CardTypes.card => Language.IdTagged.FreshGrammar.pat;
let collection_to_exp:
  CardTypes.collection => Language.IdTagged.FreshGrammar.exp;
let collection_to_pat:
  CardTypes.collection => Language.IdTagged.FreshGrammar.pat;
let state_to_any: CardTypes.state => Language.Any.t;
