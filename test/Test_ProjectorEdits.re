open Alcotest;
open Haz3lcore;
open Language;
open CardTypes;

/* Exercise the same read -> choose -> SetSyntax -> read path as the card
   picker. Projector syntax has a storage wrapper in addition to any
   parentheses needed by the value itself (notably a card's tuple). */
let info = p =>
  ProjectorInfo.mk_info(
    ~show_implicit_quantifiers=false,
    p,
    ~sample_focus=Sample.Focus.init,
    ~statics=Statics.Map.empty,
    ~dynamics=Dynamics.Map.empty,
    ~elaborated=None,
  );

let state = testable(Fmt.of_to_string(show_state), Poly.equal);
let projector_id = testable(Fmt.of_to_string(Id.show), Id.equal);

let parse = text =>
  PersistentZipper.parse_text(~source="card picker", ~root=Exp, text)
  |> Option.value_exn;

/* The card state of the idx-th projector in z, and its id. */
let read = (z, idx) => {
  let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let id = List.nth_exn(parsed.projector_list, idx);
  (
    id,
    CardProj.SyntaxTerm.get(info(Id.Map.find_exn(parsed.projectors, id))),
  );
};

let edit_card = (~idx, z, update) => {
  let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let id = List.nth_exn(parsed.projector_list, idx);
  let before_info = info(Id.Map.find_exn(parsed.projectors, id));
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
  check(projector_id, "projector identity retained", id, after_id);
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
   newline that SetSyntax must trim). */
let resyntax_case = (name, kind, source, inner, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = parse(source);
      let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
      let refractor_list = ProjectorPerform.refractor_list(z);
      let syntax = Zipper.unselect_and_zip(parse(inner));
      let seg =
        ProjectorInfo.utility_shown.lift_syntax(~inline=false, Fun.id, syntax)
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

/* Edit a probe through one of its renderers, as a click in the probe's view
   does. Production refractor SetSyntax callers are the card renderer (a
   pick, via CardRenderer.put with ~inline=true) and the table renderer (a
   column operation, via TableTransforms.to_segment with ~inline=false).
   Build the probe's info as RefractorView.mk_data does, move the caret onto
   the probe as the click's Focus action does, then route the renderer's
   segment through the refractor branch of SetSyntax. `times` repeats the edit,
   each time on the program the last one left. */
let probe_edit_case = (~times=1, name, source, put, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let edit = (z, _) => {
        let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
        let refractors =
          z.refractors.manuals
          @ Id.Map.to_alist(z.refractors.multis.ephemerals);
        let (id, entry) = List.hd_exn(refractors);
        let syntax =
          CachedSyntax.refractor_syntax_piece(id, parsed.term_data);
        let seg =
          put(info(Refractors.to_projector(syntax, id, entry)))
          |> Option.value_exn;
        let z = Move.jump_to_id_indicated(z, id) |> Option.value_exn;
        ProjectorPerform.go(
          parsed.term_data,
          SetSyntax(0, Probe, seg),
          z,
          parsed.projector_list,
          List.map(~f=fst, refractors),
          ~elaborated=parsed.term,
          ~root=Exp,
        )
        |> Result.ok
        |> Option.value_exn;
      };
      check(
        string,
        "program text after the renderer's edit",
        expected,
        PersistentZipper.to_string(
          List.fold(List.range(0, times), ~init=parse(source), ~f=edit),
        ),
      );
    },
  );

/* A tuple-valued probe must keep its parens in the renderer's syntax, or
   put has no term to lift. */
let probe_card_case = (name, source, card, expected) =>
  probe_edit_case(
    name,
    source,
    info => CardRenderer.put(info, card),
    expected,
  );

let model_save_case = (source, kind) =>
  test_case(
    "save a model edit in " ++ source,
    `Quick,
    () => {
      let original = parse(source);
      let parsed = MakeTerm.from_zip_for_sem(original, ~root=Exp);
      let model = z => {
        let syntax = MakeTerm.from_zip_for_sem(z, ~root=Exp);
        ProjectorPerform.model_at(
          ~projector_list=syntax.projector_list,
          ~projectors=syntax.projectors,
          z,
          kind,
          0,
        )
        |> Option.value_exn;
      };
      let save = PersistentZipper.persist_changed(~original);
      check(bool, "unchanged", true, Option.is_none(save(original)));
      let changed = model(original) ++ " ";
      let edited =
        ProjectorPerform.go(
          parsed.term_data,
          SetModel(0, kind, changed),
          original,
          parsed.projector_list,
          ProjectorPerform.refractor_list(original),
          ~elaborated=parsed.term,
          ~root=Exp,
        )
        |> Result.ok
        |> Option.value_exn;
      check(
        string,
        "same text",
        PersistentZipper.to_string(original),
        PersistentZipper.to_string(edited),
      );
      check(
        string,
        "model after reload",
        changed,
        save(edited)
        |> Option.value_exn
        |> PersistentZipper.unpersist(~root=Exp)
        |> model,
      );
    },
  );

/* The ids of an exercise that is kept as text are new on every load, so a
   saved cell and the exercise agree on the program and not on the ids. */
let reload_case = source =>
  test_case(
    "a reload changes nothing in " ++ source,
    `Quick,
    () => {
      let save = PersistentZipper.persist_changed(~original=parse(source));
      check(bool, "unchanged", true, Option.is_none(save(parse(source))));
    },
  );

let reload_law =
  QuickAndSlow.law(
    ~quick=10,
    ~count=200,
    "a reload changes nothing, and a new probe model does",
    Test_MenhirFuzz.arb_fuzzed,
    ((text, choices)) => {
      let source =
        "let x = ^^probe("
        ++ Test_MenhirFuzz.fuzz_whitespace(choices, text)
        ++ ") in\n^^probe(^^fold(x))";
      let original = parse(source);
      /* else the program does not print its probes */
      QCheck.assume(
        String.equal(PersistentZipper.to_string(original), source),
      );
      let save = PersistentZipper.persist_changed(~original);
      let reloaded = parse(source);
      let with_model_changed = i =>
        ZipperBase.update_manuals(
          List.mapi(~f=(j, (id, entry: Refractors.entry)) =>
            (
              id,
              i == j
                ? {
                  ...entry,
                  model: entry.model ++ " ",
                }
                : entry,
            )
          ),
          reloaded,
        );
      Option.is_none(save(reloaded))
      && List.for_all([0, 1], ~f=i =>
           Option.is_some(save(with_model_changed(i)))
         );
    },
  );

/* `manuals` lists the latest probe first, wherever it is in the program. */
let probe_order_case =
  test_case(
    "the order in which probes were added is no change",
    `Quick,
    () => {
      let original = parse("let x = ^^probe(1) in\n^^probe(x)");
      let reordered = ZipperBase.update_manuals(List.rev, original);
      check(
        bool,
        "unchanged",
        true,
        Option.is_none(
          PersistentZipper.persist_changed(~original, reordered),
        ),
      );
    },
  );

let tests = (
  "Projector edits",
  reload_law
  @ [
    reload_case("1 + 2"),
    reload_case("(^^fold(1))"),
    reload_case("^^probe(1)"),
    reload_case("let x = ^^probe(1) in\n^^probe_table(x)"),
    probe_order_case,
    model_save_case("^^probe(1)", Probe),
    model_save_case("(^^fold(1))", Fold),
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
    probe_card_case(
      "probe card renderer pick",
      "^^probe((Spades, Jack))",
      (Hearts, Four),
      "^^probe((Hearts, Four))",
    ),
    probe_card_case(
      "probe card renderer pick after a let",
      "let c = 1 in ^^probe((Spades, Jack))",
      (Hearts, Four),
      "let c = 1 in ^^probe((Hearts, Four))",
    ),
    probe_card_case(
      "probe card renderer pick on an operand",
      "1 + ^^probe(c)",
      (Hearts, Four),
      "1 + ^^probe((Hearts, Four))",
    ),
    probe_edit_case(
      "probe table renderer drop column (~inline=false)",
      "^^probe([(a=1, b=2)])",
      info =>
        TableTransforms.to_segment(
          info,
          [TableTransforms.drop_column("a")],
        ),
      "^^probe(([(a=1, b=2)]\n|> map(_, omit_labels(_, `a`))))",
    ),
    probe_edit_case(
      ~times=2,
      "probe rewrite ending in a line break gains no parentheses",
      "^^probe((1, 2))",
      info => info.utility.lift_syntax(~inline=false, Fun.id, info.syntax),
      "^^probe((1, 2))",
    ),
  ],
);
