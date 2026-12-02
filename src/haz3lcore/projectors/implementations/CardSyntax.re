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

/* Cards read off a term at a stage: what is written, or a value */
module Read = (S: Stage.S) => {
  module Tagged = IdTagged.Make(S.Tag);
  module G = Grammar.Make(S);
  module TupleEntry = TupleEntry.Make(S);
  type exp = G.exp_t(IdTag.tag(S.Tag.w));
  type pat = G.pat_t(IdTag.tag(S.Tag.w));

  let rec strip_wraps_exp = (e: exp): exp =>
    switch (e.term) {
    | Parens(inner) =>
      switch (inner.term) {
      | Tuple(_) => e
      | _ => strip_wraps_exp(inner)
      }
    | _ => e
    };

  let rec strip_wraps_pat = (p: pat): pat =>
    switch (p.term) {
    | Parens(inner) =>
      switch (inner.term) {
      | Tuple(_) => p
      | _ => strip_wraps_pat(inner)
      }
    | _ => p
    };

  let rec exp_to_card = (term: exp): option(card) =>
    switch (term.term) {
    | Parens(inner) => exp_to_card(inner)
    | Tuple([t1, t2]) =>
      switch (TupleEntry.value(t1).term, TupleEntry.value(t2).term) {
      | (Constructor(suit, _), Constructor(rank, _)) =>
        switch (
          string_to_suit(Constructor.to_string(suit)),
          string_to_rank(Constructor.to_string(rank)),
        ) {
        | (Some(s), Some(r)) => Some((s, r))
        | _ => None
        }
      | _ => None
      }
    | _ => None
    };

  let rec pat_to_card = (term: pat): option(card) =>
    switch (term.term) {
    | Parens(p) => pat_to_card(p)
    | Tuple([p1, p2]) =>
      switch (TupleEntry.value(p1).term, TupleEntry.value(p2).term) {
      | (Constructor(suit, _), Constructor(rank, _)) =>
        let* s = string_to_suit(Constructor.to_string(suit));
        let* r = string_to_rank(Constructor.to_string(rank));
        Some((s, r));
      | (Constructor(suit, _), Wild) =>
        let* s = string_to_suit(Constructor.to_string(suit));
        Some((s, UnknownR));
      | (Wild, Constructor(rank, _)) =>
        let* r = string_to_rank(Constructor.to_string(rank));
        Some((UnknownS, r));
      | (Wild, Wild) => Some((UnknownS, UnknownR))
      | _ => None
      }
    | _ => None
    };

  let any_to_state = (term: G.any_t(IdTag.tag(S.Tag.w))): option(state) =>
    switch (term) {
    | Exp(term) =>
      switch (strip_wraps_exp(term).term) {
      | ListLit(terms) =>
        let+ cards = terms |> List.map(~f=exp_to_card) |> OptUtil.sequence;
        (Exp, Hand(cards));
      | _ =>
        let+ card = exp_to_card(term);
        (Exp, Card(card));
      }
    | Pat(term) =>
      switch (strip_wraps_pat(term).term) {
      | ListLit(terms) =>
        let+ cards = terms |> List.map(~f=pat_to_card) |> OptUtil.sequence;
        (Pat, Hand(cards));
      | _ =>
        let+ card = pat_to_card(term);
        (Pat, Card(card));
      }
    | _ => None
    };
};
include Read(Stage.Internal);
module Written = Read(Stage.Syntax);

/* Cards written as code */
open SyntaxTerm.Fresh;

let card_to_exp = ((suit, rank): card): exp =>
  Exp.parens(
    Exp.tuple([
      Exp.constructor(
        Constructor.of_literal(Sexplib.Sexp.to_string(sexp_of_suit(suit))),
        (),
      ),
      Exp.constructor(
        Constructor.of_literal(Sexplib.Sexp.to_string(sexp_of_rank(rank))),
        (),
      ),
    ]),
  );

let card_to_pat = ((suit, rank): card): pat =>
  Pat.parens(
    Pat.tuple([
      switch (suit) {
      | UnknownS => Pat.wild()
      | _ =>
        Pat.constructor(
          Constructor.of_literal(
            Sexplib.Sexp.to_string(sexp_of_suit(suit)),
          ),
          (),
        )
      },
      switch (rank) {
      | UnknownR => Pat.wild()
      | _ =>
        Pat.constructor(
          Constructor.of_literal(
            Sexplib.Sexp.to_string(sexp_of_rank(rank)),
          ),
          (),
        )
      },
    ]),
  );

let collection_to_exp = (collection: collection): exp =>
  switch (collection) {
  | Card(card) => card_to_exp(card)
  | Hand(hand) => Exp.list_lit(List.map(~f=card_to_exp, hand))
  };

let collection_to_pat = (collection: collection): pat =>
  switch (collection) {
  | Card(card) => card_to_pat(card)
  | Hand(hand) => Pat.list_lit(List.map(~f=card_to_pat, hand))
  };

let state_to_any = ((sort, collection): state): SyntaxTerm.any =>
  switch (sort) {
  | Exp => Exp(collection_to_exp(collection))
  | Pat => Pat(collection_to_pat(collection))
  };
