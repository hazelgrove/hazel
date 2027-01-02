let exp_to_card: Language.Exp.t => option(CardTypes.card);
let pat_to_card: Language.Pat.t => option(CardTypes.card);
let any_to_state: Language.Any.t => option(CardTypes.state);
let card_to_exp: CardTypes.card => Language.IdTagged.FreshGrammar.exp;
let state_to_any: CardTypes.state => Language.Any.t;
