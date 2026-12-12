open Alcotest;
open Haz3lcore;
open Language;
open CardTypes;

/* Exercise the same read -> choose -> SetSyntax -> read path as the card
   picker. Projector syntax has a storage wrapper in addition to any
   parentheses needed by the value itself (notably a card's tuple). */
let info = p =>
  ProjectorInfo.mk_info(
    p,
    ~sample_focus=Sample.Focus.init,
    ~statics=Statics.Map.empty,
    ~dynamics=Dynamics.Map.empty,
    ~elaborated=None,
  );

let state = testable(Fmt.of_to_string(show_state), Poly.equal);

let parse = text =>
  PersistentZipper.parse_text(~source="card picker", ~root=Exp, text)
  |> Option.value_exn;

/* The card state of the idx-th projector in z, and its id. */
let read = (z, idx) => {
  let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let id = List.nth_exn(parsed.projector_list, idx);
  (id, CardProj.SyntaxTerm.get(info(Id.Map.find(id, parsed.projectors))));
};

let edit_card = (~idx, z, update) => {
  let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let id = List.nth_exn(parsed.projector_list, idx);
  let before_info = info(Id.Map.find(id, parsed.projectors));
  let expected =
    CardProj.update(CardProj.SyntaxTerm.get(before_info), update);
  let seg =
    CardProj.SyntaxTerm.put(before_info, expected) |> Option.value_exn;
  let z =
    ProjectorPerform.go(
      parsed.term_data,
      SetSyntax(idx, Card, seg),
      z,
      parsed.projector_list,
      [],
      ~elaborated=parsed.term,
      ~root=Exp,
    )
    |> Result.ok
    |> Option.value_exn;
  let (after_id, actual) = read(z, idx);
  check(bool, "projector identity retained", true, Id.equal(id, after_id));
  check(state, "chosen card remains readable", expected, actual);
  /* Save and reload: the stored syntax must survive printing and parsing. */
  let (_, reloaded) = read(parse(PersistentZipper.to_string(z)), idx);
  check(state, "chosen card survives save and reload", expected, reloaded);
  z;
};

let case_ = (~idx=0, name, source, updates) =>
  test_case(name, `Quick, () =>
    ignore(List.fold(updates, ~init=parse(source), ~f=edit_card(~idx)))
  );

/* Re-set a projector's syntax to its own lifted-and-lowered syntax, as the
   Table/CSV operations do (lift_syntax ~inline=false appends a trailing
   newline that SetSyntax must trim). Refractors take the other branch of
   SetSyntax, which drops a paren layer, wraps the new syntax in one, and
   re-registers (so the refractor's contents gain a paren layer). */
let resyntax_case = (name, kind, source, inner, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = parse(source);
      let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
      let refractor_list =
        List.map(~f=fst, z.refractors.manuals)
        @ List.map(~f=fst, Id.Map.to_list(z.refractors.multis.ephemerals));
      let syntax = Zipper.unselect_and_zip(parse(inner));
      let seg =
        ProjectorInfo.utility.lift_syntax(~inline=false, Fun.id, syntax)
        |> Option.value_exn;
      let z' =
        ProjectorPerform.go(
          parsed.term_data,
          SetSyntax(0, kind, seg),
          z,
          parsed.projector_list,
          refractor_list,
          ~elaborated=parsed.term,
          ~root=Exp,
        )
        |> Result.ok
        |> Option.value_exn;
      check(
        string,
        "program text after SetSyntax",
        expected,
        PersistentZipper.to_string(z'),
      );
    },
  );

let tests = (
  "Projector edits",
  [
    case_(
      "single card can be changed repeatedly",
      "^^card((Spades, Jack))",
      [ReplaceCard((Clubs, Ace)), ReplaceCard((Hearts, Two))],
    ),
    case_(
      "hand changes only the chosen card",
      "^^card([(Spades, Jack), (Diamonds, Queen), (Hearts, Two)])",
      [
        ReplaceCardInHand(1, (Clubs, Ace)),
        ReplaceCardInHand(0, (Hearts, King)),
      ],
    ),
    case_(
      "single-card hand keeps its list",
      "^^card([(Spades, Jack)])",
      [ReplaceCardInHand(0, (Clubs, Ace))],
    ),
    case_(
      "pattern card supports wildcard suit and rank",
      "fun card -> case card | ^^card((Hearts, _)) => true | _ => false end",
      [ReplaceCard((UnknownS, Ace)), ReplaceCard((Clubs, UnknownR))],
    ),
    case_(
      "pattern hand preserves the other cards",
      "fun hand -> case hand | ^^card([(Hearts, _), (Clubs, _)]) => true | _ => false end",
      [ReplaceCardInHand(1, (UnknownS, Ace))],
    ),
    case_(
      ~idx=1,
      "second of two cards can be changed",
      "(^^card((Spades, Jack)), ^^card((Hearts, Two)))",
      [ReplaceCard((Clubs, Ace)), ReplaceCard((Diamonds, King))],
    ),
    resyntax_case(
      "CSV syntax rewrite (~inline=false)",
      Csv,
      "let rows = ^^csv([]) in rows",
      "[]",
      "let rows = ^^csv([]) in rows",
    ),
    resyntax_case(
      "probe refractor SetSyntax",
      Probe,
      "^^probe(1 + 2)",
      "1 + 2",
      "^^probe((1 + 2))",
    ),
  ],
);
