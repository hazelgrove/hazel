open Alcotest;
open Haz3lcore;

/* The card projector reads a card or a hand through Parens and through any
   projector already on a card, so projecting a hand that holds a projected
   card does not fail to initialise. */

let state =
  testable(CardTypes.pp_state, (a, b) =>
    String.equal(CardTypes.show_state(a), CardTypes.show_state(b))
  );

let parse = (s: string): Language.Exp.t =>
  switch (Parser.to_term(s, ~root=Language.Sort.Exp)) {
  | Some(e) => e
  | None => fail("failed to parse " ++ s)
  };

let parse_pat = (s: string): Language.Pat.t =>
  switch (
    Parser.to_segment(s, ~root=Language.Sort.Pat)
    |> Option.bind(~f=ProjectorInfo.utility.seg_to_term)
  ) {
  | Some(Pat(p)) => p
  | _ => fail("failed to parse pattern " ++ s)
  };

let info_of_seg = (syntax: Segment.t): ProjectorBase.info => {
  id: Id.invalid,
  syntax,
  statics: None,
  dynamics: None,
  elaborated: None,
  utility: ProjectorInfo.utility,
};

let info_of_any = (any: Language.Any.t): ProjectorBase.info =>
  info_of_seg(ProjectorInfo.utility.term_to_seg(~inline=true, any));

let exp_of_seg = (seg: Segment.t): Language.Exp.t =>
  switch (ProjectorInfo.utility.seg_to_term(seg)) {
  | Some(Exp(e)) => e
  | _ => fail("segment is not an expression")
  };

let pat_of_seg = (seg: Segment.t): Language.Pat.t =>
  switch (ProjectorInfo.utility.seg_to_term(seg)) {
  | Some(Pat(p)) => p
  | _ => fail("segment is not a pattern")
  };

let id_testable = testable(Id.pp, Id.equal);

/* Projects a card over the first card-shaped tuple, the way projecting one
   card of a hand in the editor leaves it. */
let project_first_card = (e: Language.Exp.t): Language.Exp.t => {
  let (module P) = ProjectorInit.to_module(Card);
  let done_ = ref(false);
  Language.Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Parens({term: Tuple([_, _]), _}) when ! done_^ =>
          done_ := true;
          let model =
            switch (P.init(Exp(e))) {
            | Some(m) => m
            | None => fail("card should init on a card")
            };
          Language.Exp.fresh(
            Projector(
              {
                kind: Card,
                model,
              },
              e,
            ),
          );
        | _ => continue(e)
        },
    e,
  );
};

let project_first_card_pat = (p: Language.Pat.t): Language.Pat.t => {
  let (module P) = ProjectorInit.to_module(Card);
  let done_ = ref(false);
  Language.Pat.map_term(
    ~f_pat=
      (continue, p) =>
        switch (p.term) {
        | Parens({term: Tuple([_, _]), _}) when ! done_^ =>
          done_ := true;
          let model =
            switch (P.init(Pat(p))) {
            | Some(m) => m
            | None => fail("card should init on a pattern card")
            };
          Language.Pat.fresh(
            Projector(
              {
                kind: Card,
                model,
              },
              p,
            ),
          );
        | _ => continue(p)
        },
    p,
  );
};

let list_elems_exp = (e: Language.Exp.t): list(Language.Exp.t) =>
  switch (Language.Exp.strip_wrappers(e).term) {
  | ListLit(elems) => elems
  | _ => fail("expected ListLit expression")
  };

let list_elems_pat = (p: Language.Pat.t): list(Language.Pat.t) =>
  switch (Language.Pat.strip_wrappers(p).term) {
  | ListLit(elems) => elems
  | _ => fail("expected ListLit pattern")
  };

let is_card_projector_exp = (e: Language.Exp.t): bool =>
  switch (e.term) {
  | Projector({kind: Card, _}, _) => true
  | _ => false
  };

let is_card_projector_pat = (p: Language.Pat.t): bool =>
  switch (p.term) {
  | Projector({kind: Card, _}, _) => true
  | _ => false
  };

let is_single_paren_tuple_exp = (e: Language.Exp.t): bool =>
  switch (e.term) {
  | Parens({term: Tuple([_, _]), _}) => true
  | _ => false
  };

let is_single_paren_tuple_pat = (p: Language.Pat.t): bool =>
  switch (p.term) {
  | Parens({term: Tuple([_, _]), _}) => true
  | _ => false
  };

let edit_exp_hand_preserves_other_card = () => {
  let info =
    info_of_any(
      Exp(project_first_card(parse("[(Hearts, Ace), (Spades, Two)]"))),
    );
  let before_elems = list_elems_exp(exp_of_seg(info.syntax));
  let card0_before = List.nth_exn(before_elems, 0);
  check(
    bool,
    "fixture card 0 has card projector",
    true,
    is_card_projector_exp(card0_before),
  );
  let card0_id = Language.Exp.rep_id(card0_before);
  let updated_seg =
    switch (
      CardProj.SyntaxTerm.put(info, ReplaceCardInHand(1, (Diamonds, King)))
    ) {
    | Some(seg) => seg
    | None => fail("ReplaceCardInHand failed")
    };
  let after = exp_of_seg(updated_seg);
  check(
    option(state),
    "hand reflects updated card 1",
    Some((Exp, Hand([(Hearts, Ace), (Diamonds, King)]))),
    CardSyntax.any_to_state(Exp(after)),
  );
  let after_elems = list_elems_exp(after);
  let card0_after = List.nth_exn(after_elems, 0);
  let card1_after = List.nth_exn(after_elems, 1);
  check(
    bool,
    "card 0 keeps its projector",
    true,
    is_card_projector_exp(card0_after),
  );
  check(
    id_testable,
    "card 0 keeps its id",
    card0_id,
    Language.Exp.rep_id(card0_after),
  );
  check(
    bool,
    "card 1 does not double parens",
    true,
    is_single_paren_tuple_exp(card1_after),
  );
};

let edit_pat_hand_preserves_other_card = () => {
  let info =
    info_of_any(
      Pat(
        project_first_card_pat(parse_pat("[(Hearts, _), (Spades, Two)]")),
      ),
    );
  let before_elems = list_elems_pat(pat_of_seg(info.syntax));
  let card0_before = List.nth_exn(before_elems, 0);
  check(
    bool,
    "pat fixture card 0 has card projector",
    true,
    is_card_projector_pat(card0_before),
  );
  let card0_id = Language.Pat.rep_id(card0_before);
  let updated_seg =
    switch (
      CardProj.SyntaxTerm.put(
        info,
        ReplaceCardInHand(1, (Diamonds, UnknownR)),
      )
    ) {
    | Some(seg) => seg
    | None => fail("ReplaceCardInHand on Pat failed")
    };
  let after = pat_of_seg(updated_seg);
  check(
    option(state),
    "pat hand reflects updated card 1 with UnknownR",
    Some((Pat, Hand([(Hearts, UnknownR), (Diamonds, UnknownR)]))),
    CardSyntax.any_to_state(Pat(after)),
  );
  let after_elems = list_elems_pat(after);
  let card0_after = List.nth_exn(after_elems, 0);
  let card1_after = List.nth_exn(after_elems, 1);
  check(
    bool,
    "pat card 0 keeps its projector",
    true,
    is_card_projector_pat(card0_after),
  );
  check(
    id_testable,
    "pat card 0 keeps its id",
    card0_id,
    Language.Pat.rep_id(card0_after),
  );
  check(
    bool,
    "pat card 1 does not double parens",
    true,
    is_single_paren_tuple_pat(card1_after),
  );
};

let edit_lone_card_preserves_wrappers = () => {
  let info = info_of_any(Exp(project_first_card(parse("(Hearts, Ace)"))));
  let before = exp_of_seg(info.syntax);
  let proj_id = Language.Exp.rep_id(before);
  check(
    bool,
    "fixture lone card has projector",
    true,
    is_card_projector_exp(before),
  );
  let updated_seg =
    switch (CardProj.SyntaxTerm.put(info, ReplaceCard((Clubs, Queen)))) {
    | Some(seg) => seg
    | None => fail("ReplaceCard failed")
    };
  let after = exp_of_seg(updated_seg);
  check(
    option(state),
    "lone card reflects new value",
    Some((Exp, Card((Clubs, Queen)))),
    CardSyntax.any_to_state(Exp(after)),
  );
  check(
    bool,
    "lone card keeps its projector",
    true,
    is_card_projector_exp(after),
  );
  check(
    id_testable,
    "lone card keeps its projector id",
    proj_id,
    Language.Exp.rep_id(after),
  );
};

let hand: CardTypes.state = (Exp, Hand([(Hearts, Ace), (Spades, Two)]));

let tests = [
  (
    "CardSyntax",
    [
      test_case("plain hand", `Quick, () =>
        check(
          option(state),
          "hand",
          Some(hand),
          CardSyntax.any_to_state(
            Exp(parse("[(Hearts, Ace), (Spades, Two)]")),
          ),
        )
      ),
      test_case("hand holding a projected card", `Quick, () =>
        check(
          option(state),
          "hand",
          Some(hand),
          CardSyntax.any_to_state(
            Exp(
              project_first_card(parse("[(Hearts, Ace), (Spades, Two)]")),
            ),
          ),
        )
      ),
      test_case("parenthesized hand", `Quick, () =>
        check(
          option(state),
          "hand",
          Some(hand),
          CardSyntax.any_to_state(
            Exp(parse("([(Hearts, Ace), (Spades, Two)])")),
          ),
        )
      ),
      test_case(
        "editing one card in Exp hand preserves sibling projector and id",
        `Quick,
        edit_exp_hand_preserves_other_card,
      ),
      test_case(
        "editing one card in Pat hand with UnknownR preserves sibling projector and id",
        `Quick,
        edit_pat_hand_preserves_other_card,
      ),
      test_case(
        "editing lone card preserves wrappers",
        `Quick,
        edit_lone_card_preserves_wrappers,
      ),
    ],
  ),
];
