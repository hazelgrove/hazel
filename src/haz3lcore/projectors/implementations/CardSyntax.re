open Util;
open Language;
open OptUtil.Syntax;
open CardTypes;

let string_to_suit = (s: string): option(suit) =>
  switch (s |> Sexplib.Sexp.of_string |> suit_of_sexp) {
  | s => Some(s)
  | exception _ => None
  };

let string_to_rank = (s: string): option(rank) =>
  switch (s |> Sexplib.Sexp.of_string |> rank_of_sexp) {
  | r => Some(r)
  | exception _ => None
  };

/* Parens and projectors are transparent to the cards a term spells: at
   every layer, so the hand itself, each card in it (a card projected inside
   a projected hand, say) and each card's suit and rank are all read through
   them. */
let exp_to_card = (term: Exp.t): option(card) =>
  switch (Exp.strip_wrappers(term).term) {
  | Tuple([t1, t2]) =>
    switch (Exp.strip_wrappers(t1).term, Exp.strip_wrappers(t2).term) {
    | (Constructor(suit, _), Constructor(rank, _)) =>
      switch (string_to_suit(suit), string_to_rank(rank)) {
      | (Some(s), Some(r)) => Some((s, r))
      | _ => None
      }
    | _ => None
    }
  | _ => None
  };

let pat_to_card = (term: Pat.t): option(card) =>
  switch (Pat.strip_wrappers(term).term) {
  | Tuple([p1, p2]) =>
    switch (Pat.strip_wrappers(p1).term, Pat.strip_wrappers(p2).term) {
    | (Constructor(suit, _), Constructor(rank, _)) =>
      let* s = string_to_suit(suit);
      let* r = string_to_rank(rank);
      Some((s, r));
    | (Constructor(suit, _), Wild) =>
      let* s = string_to_suit(suit);
      Some((s, UnknownR));
    | (Wild, Constructor(rank, _)) =>
      let* r = string_to_rank(rank);
      Some((UnknownS, r));
    | (Wild, Wild) => Some((UnknownS, UnknownR))
    | _ => None
    }
  | _ => None
  };

let any_to_state = (term: Any.t): option(state) =>
  switch (term) {
  | Exp(term) =>
    switch (Exp.strip_wrappers(term).term) {
    | ListLit(terms) =>
      let+ cards = terms |> List.map(~f=exp_to_card) |> OptUtil.sequence;
      (Exp, Hand(cards));
    | _ =>
      let+ card = exp_to_card(term);
      (Exp, Card(card));
    }
  | Pat(term) =>
    switch (Pat.strip_wrappers(term).term) {
    | ListLit(terms) =>
      let+ cards = terms |> List.map(~f=pat_to_card) |> OptUtil.sequence;
      (Pat, Hand(cards));
    | _ =>
      let+ card = pat_to_card(term);
      (Pat, Card(card));
    }
  | Typ(_)
  | TPat(_)
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | MPat(_)
  | Any(_) => None
  };

let card_tuple_exp = ((suit, rank): card): Language.Exp.t =>
  IdTagged.FreshGrammar.Exp.(
    tuple([
      constructor(Sexplib.Sexp.to_string(sexp_of_suit(suit)), None),
      constructor(Sexplib.Sexp.to_string(sexp_of_rank(rank)), None),
    ])
  );

let card_to_exp = (card: card): Language.Exp.t =>
  IdTagged.FreshGrammar.Exp.parens(card_tuple_exp(card));

let card_tuple_pat = ((suit, rank): card): Language.Pat.t =>
  IdTagged.FreshGrammar.Pat.(
    tuple([
      switch (suit) {
      | UnknownS => wild()
      | Hearts
      | Diamonds
      | Clubs
      | Spades =>
        constructor(Sexplib.Sexp.to_string(sexp_of_suit(suit)), None)
      },
      switch (rank) {
      | UnknownR => wild()
      | Ace
      | Two
      | Three
      | Four
      | Five
      | Six
      | Seven
      | Eight
      | Nine
      | Ten
      | Jack
      | Queen
      | King =>
        constructor(Sexplib.Sexp.to_string(sexp_of_rank(rank)), None)
      },
    ])
  );

let card_to_pat = (card: card): Language.Pat.t =>
  IdTagged.FreshGrammar.Pat.parens(card_tuple_pat(card));

let collection_to_exp = (collection: collection): Language.Exp.t =>
  switch (collection) {
  | Card(card) => card_to_exp(card)
  | Hand(hand) =>
    IdTagged.FreshGrammar.Exp.list_lit(List.map(~f=card_to_exp, hand))
  };

let collection_to_pat = (collection: collection): Language.Pat.t =>
  switch (collection) {
  | Card(card) => card_to_pat(card)
  | Hand(hand) =>
    IdTagged.FreshGrammar.Pat.list_lit(List.map(~f=card_to_pat, hand))
  };

let state_to_any = ((sort, collection): state): Any.t =>
  switch (sort) {
  | Exp => Exp(collection_to_exp(collection))
  | Pat => Pat(collection_to_pat(collection))
  };

/* Targeted write-backs following the shared projector write-back rule (also
   used by `ColorProj`): write back only the subterm whose value changed,
   under its `Parens` and `Projector` wrappers, leaving sibling cards (with
   their ids, parens, and projectors) untouched. */
let replace_card_exp = (card: card, term: Language.Exp.t): Language.Exp.t => {
  let (core, rewrap) = Language.Exp.through_wrappers(term);
  switch (core.term) {
  | Tuple([_, _]) =>
    let replacement =
      Language.Exp.has_paren_wrapper(term)
        ? card_tuple_exp(card) : card_to_exp(card);
    rewrap(replacement);
  | _ => term
  };
};

let replace_card_pat = (card: card, term: Language.Pat.t): Language.Pat.t => {
  let (core, rewrap) = Language.Pat.through_wrappers(term);
  switch (core.term) {
  | Tuple([_, _]) =>
    let replacement =
      Language.Pat.has_paren_wrapper(term)
        ? card_tuple_pat(card) : card_to_pat(card);
    rewrap(replacement);
  | _ => term
  };
};

let replace_nth_card_exp =
    (i: int, card: card, term: Language.Exp.t): Language.Exp.t => {
  let (core, rewrap) = Language.Exp.through_wrappers(term);
  switch (core.term) {
  | ListLit(elems) =>
    rewrap({
      ...core,
      term: ListLit(ListUtil.update_nth(i, elems, replace_card_exp(card))),
    })
  | _ => term
  };
};

let replace_nth_card_pat =
    (i: int, card: card, term: Language.Pat.t): Language.Pat.t => {
  let (core, rewrap) = Language.Pat.through_wrappers(term);
  switch (core.term) {
  | ListLit(elems) =>
    rewrap({
      ...core,
      term: ListLit(ListUtil.update_nth(i, elems, replace_card_pat(card))),
    })
  | _ => term
  };
};
