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
  let (sort, cards) = CardProj.SyntaxTerm.get(before_info);
  let (index, card) =
    switch ((update: CardProj.update)) {
    | ReplaceCard(card) => (None, card)
    | ReplaceCardInHand(i, card) => (Some(i), card)
    };
  let expected =
    switch (cards, index) {
    | (Card(_), None) => (sort, Card(card))
    | (Hand(hand), Some(i)) =>
      ignore(List.nth_exn(hand, i));
      (sort, Hand(List.mapi(hand, ~f=(j, c) => i == j ? card : c)));
    | (Card(_), Some(_))
    | (Hand(_), None) => fail("pick must address an existing card")
    };
  let sent = ref([]);
  let parent = action => {
    switch (action) {
    | ProjectorBase.SetSyntax(seg) => sent := [seg, ...sent^]
    | SampleFocus(_)
    | Probe(_)
    | Remove
    | Escape(_)
    | EscapeToLineEnd(_)
    | JoinTextLines(_)
    | FocusById(_) => fail("expected a card edit")
    };
    Ui_effect.Ignore;
  };
  ignore(CardProj.Chooser.on_pick(before_info, parent, index, card));
  check(int, "one pick sends one edit", 1, List.length(sent^));
  let seg = List.hd_exn(sent^);
  let z = Test_Editing.perform(z, [Project(SetSyntax(idx, Card, seg))]);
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
        |> Option.value_exn
        |> Settle.go(~was=z, ~root=Exp);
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
        |> Option.value_exn
        |> Settle.go(~was=z, ~root=Exp);
      };
      let z = List.fold(List.range(0, times), ~init=parse(source), ~f=edit);
      let text = PersistentZipper.to_string(z);
      check(string, "program text after the renderer's edit", expected, text);
      /* A compound operand can use the invocation's parentheses.
         Reloading must recover the complete, still grouped operand. */
      let operand = (z: Zipper.t) => {
        let (id, _) = List.hd_exn(z.refractors.manuals);
        let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
        CachedSyntax.refractor_syntax_piece(id, parsed.term_data)
        |> (p => Printer.of_segment([p]));
      };
      check(string, "saved operand", operand(z), operand(parse(text)));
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

/* SetModel stops at the outer projector. Edit the nested piece directly. */
let set_nested = (id, model, z) => {
  let inner =
    Base.map_piece(~f_piece=(descend, piece) =>
      switch (piece) {
      | Projector(p) when Id.equal(id, p.id) =>
        Base.Projector({
          ...p,
          model,
        })
      | _ => descend(piece)
      }
    );
  ZipperBase.MapPiece.go(
    fun
    | Projector(p) => [
        Projector({
          ...p,
          syntax: inner(p.syntax),
        }),
      ]
    | piece => [piece],
    z,
  );
};

let set_model = (parsed: MakeTerm.t, kind, idx, z, model) => {
  let nested =
    if (ProjectorCore.Kind.is_refractor(kind)) {
      None;
    } else {
      let id = List.nth_exn(parsed.projector_list, idx);
      List.mem(Segment.ids(Zipper.zip(z)), id, ~equal=Id.equal)
        ? None : Some(id);
    };
  switch (nested) {
  | Some(id) => set_nested(id, model, z)
  | None =>
    ProjectorPerform.go(
      parsed.term_data,
      SetModel(idx, kind, model),
      z,
      parsed.projector_list,
      ProjectorPerform.refractor_list(z),
      ~elaborated=parsed.term,
      ~root=Exp,
    )
    |> Result.ok
    |> Option.value_exn
  };
};

/* As in Test_Undo, a trailing space changes only the stored model. */
let model_survives = (save, z, parsed: MakeTerm.t, kind, idx) => {
  let model = (syntax: MakeTerm.t, z) =>
    ProjectorPerform.model_at(
      ~projector_list=syntax.projector_list,
      ~projectors=syntax.projectors,
      z,
      kind,
      idx,
    )
    |> Option.value_exn;
  let initial = model(parsed, z);
  let changed = initial ++ " ";
  let set = set_model(parsed, kind, idx);
  let edited = set(z, changed);
  String.equal(
    PersistentZipper.to_string(edited),
    PersistentZipper.to_string(z),
  )
  && Option.exists(
       save(edited),
       ~f=saved => {
         let restored = PersistentZipper.unpersist(saved, ~root=Exp);
         String.equal(
           changed,
           model(MakeTerm.from_zip_for_sem(restored, ~root=Exp), restored),
         )
         && Option.is_none(save(set(restored, initial)));
       },
     );
};

let transient_changes = (save, z) => {
  let id = Piece.id(List.hd_exn(Zipper.zip(z)));
  let ephemeral =
    Zipper.update_ephemerals(
      map => Id.Map.set(map, ~key=id, ~data=Refractors.mk_entry(Probe)),
      z,
    );
  Option.is_none(save(Zipper.move(Right, z) |> Option.value_exn))
  && Option.is_none(
       save(Select.local(ByToken, Right, z) |> Option.value_exn),
     )
  && Option.is_none(save(ephemeral));
};

let multi_survives = (save, original, z) => {
  let toggle = z =>
    Test_Editing.perform_one(Probe(ToggleManual), z)
    |> Result.ok
    |> Option.value_exn;
  let added = toggle(z);
  let ids = (z: Zipper.t) => z.refractors.multis.ids;
  check(bool, "multi added", false, Id.Map.is_empty(ids(added)));
  check(
    bool,
    "same placement after reparse",
    true,
    Option.is_none(
      PersistentZipper.persist_changed(~original=toggle(original), added),
    ),
  );
  let automatic =
    Zipper.update_refractors(added, r =>
      {
        ...r,
        autoprobe_target: List.map(Id.Map.to_alist(ids(added)), ~f=fst),
      }
    );
  check(bool, "automatic anchor", true, Option.is_none(save(automatic)));
  let saved = save(added) |> Option.value_exn;
  let restored = PersistentZipper.unpersist(saved, ~root=Exp);
  check(
    bool,
    "multi restored",
    true,
    Id.Map.equal(Poly.equal, ids(added), ids(restored)),
  );
  Option.is_none(save(toggle(restored)));
};

/* Every generated source must print unchanged before the first save. */
let parse_losslessly = source => {
  let original = parse(source);
  check(
    string,
    "program before saving",
    source,
    PersistentZipper.to_string(original),
  );
  original;
};

/* The same printed program gets new ids on reload. The manuals list is
   ordered by when the probes were added, independently of their position. */
let reload_law = {
  let changed = QuickAndSlow.aim("sources changed by the initial parse");
  QuickAndSlow.law(
    ~aims=[changed],
    ~parts=20,
    ~quick=1,
    ~count=200,
    ~slow_cases=
      QCheck.pair(QCheck.always(false), Test_MenhirFuzz.arb_fuzzed_full()),
    "a reload changes nothing, and changing any model survives a save",
    QCheck.pair(QCheck.always(true), Test_MenhirFuzz.arb_fuzzed),
    ((exact, (text, choices))) => {
      let source =
        "let a = 1 in\nlet x = ^^probe("
        ++ QCheck_Util.fuzz_whitespace(choices, text)
        ++ ") in\n^^probe_table(^^fold(x)) + (^^fold(^^probe(2) + ^^fold(1)))";
      let original = exact ? parse_losslessly(source) : parse(source);
      /* Both reloads read the same input, even if typing normalizes it. */
      if (!String.equal(PersistentZipper.to_string(original), source)) {
        QuickAndSlow.reach(changed);
      };
      let save = PersistentZipper.persist_changed(~original);
      let reloaded = parse(PersistentZipper.to_string(original));
      let reordered = ZipperBase.update_manuals(List.rev, reloaded);
      let parsed = MakeTerm.from_zip_for_sem(reordered, ~root=Exp);
      let survives = model_survives(save, reordered, parsed);
      Option.is_none(save(reloaded))
      && Option.is_none(save(reordered))
      && transient_changes(save, reloaded)
      && List.for_all([0, 1, 2], ~f=i =>
           survives(Probe, i) && survives(Fold, i)
         )
      && multi_survives(save, original, reloaded);
    },
  );
};

/* Ask for the same three parts of a projector as the editor. */
let draw = (p: Piece.projector) => {
  let (module P) = ProjectorInit.to_module(p.kind);
  let info = info(p);
  ignore((P.placeholder(p.model, info), P.error(p.model, info)));
  ignore(
    P.view({
      model: p.model,
      info,
      local: _ => Ui_effect.Ignore,
      parent: _ => Ui_effect.Ignore,
      view_seg: ProjectorStubs.view_seg,
      view_typ: ProjectorStubs.view_typ,
      status: {
        kind: p.kind,
        sort: Exp,
        editor_active: true,
        indication: None,
        selected: false,
        error: false,
        warning: false,
      },
      core_settings: CoreSettings.on,
    }),
  );
};

/* Integer sliders follow a promoted result. Both sliders save unit. */
let displayed_kind = (kind: ProjectorCore.Kind.t, value: Exp.t) =>
  switch (kind, value.term) {
  | (Slider, Atom(Float(_))) => ProjectorCore.Kind.SliderF
  | _ => kind
  };

/* A projector that survives printing must draw on the printed term. */
let draws_on = (kind, model, term: Exp.t) => {
  let printed =
    QCheck_Util.editable_segment(
      Exp.fresh(
        Projector(
          {
            kind,
            model,
          },
          term,
        ),
      ),
    );
  let plain = MakeTerm.go(QCheck_Util.editable_segment(term)).term;
  check(
    bool,
    "same operand",
    true,
    Test_MenhirFuzz.equal_terms(plain, MakeTerm.go(printed).term),
  );
  switch (printed) {
  | [Projector(p)] =>
    check(string, "saved model", model, p.model);
    check(
      string,
      "projector kind",
      ProjectorCore.Kind.name(displayed_kind(kind, plain)),
      ProjectorCore.Kind.name(p.kind),
    );
    draw(p);
    true;
  | [Tile(_) | Grout(_)] => false
  | [Secondary(_)]
  | [] => fail("lost the projected term")
  | [_, _, ..._] => fail("expected a single printed piece")
  };
};

let control_samples =
  IdTagged.FreshGrammar.Exp.[int(1), float(1.), bool(true), string("x")];

/* A saved control can still draw exactly when a fresh one would
   accept the displayed value. Either way the operand must survive. */
let controls_follow_value = value => {
  let plain = MakeTerm.go(QCheck_Util.editable_segment(value)).term;
  List.for_all(
    [ProjectorCore.Kind.Slider, SliderF, Checkbox, TextArea],
    ~f=kind => {
      let (module P) = ProjectorInit.to_module(kind);
      let model =
        List.find_map_exn(control_samples, ~f=sample => P.init(Exp(sample)));
      Bool.equal(
        draws_on(kind, model, value),
        {
          let (module Display) =
            ProjectorInit.to_module(displayed_kind(kind, plain));
          Option.is_some(Display.init(Exp(plain)));
        },
      )
      || QCheck.Test.fail_report(ProjectorCore.Kind.name(kind));
    },
  );
};

let control_law =
  QuickAndSlow.law(
    ~quick=5,
    ~count=150,
    "controls_follow_value",
    QCheck.make(
      ~print=QCheck_Util.show_core_exp,
      Test_Abbreviate.source_atom,
    ),
    controls_follow_value,
  );

let on_any_term =
  test_case(
    "a projector is printed only on a term that it can draw",
    `Quick,
    () => {
      let texts = [
        "3",
        "3.",
        "true",
        "\"a\"",
        "x",
        "(1, 2)",
        "(Hearts, Two)",
        "[]",
        "[(a=1), (a=2)]",
        "Rgb(1, 2, 3)",
        "Unbound",
        "^slider(3)",
      ];
      let terms =
        List.map(texts, ~f=text =>
          (text, Option.value_exn(Parser.to_term(text, ~root=Exp)))
        );
      let accepted = [
        (ProjectorCore.Kind.Fold, texts),
        (Slider, ["3", "3."]),
        (SliderF, ["3."]),
        (Checkbox, ["true"]),
        (TextArea, ["\"a\""]),
        (Card, ["(Hearts, Two)", "[]"]),
        (Keybinding, ["Unbound"]),
        (Color, ["Rgb(1, 2, 3)"]),
        (Livelit, ["^slider(3)"]),
        (Csv, texts),
        (Table, texts),
      ];
      List.iter(
        accepted,
        ~f=((kind, expected)) => {
          let (module P) = ProjectorInit.to_module(kind);
          let model =
            List.find_map_exn(terms, ~f=((_, term)) => P.init(Exp(term)));
          let actual =
            List.filter_map(terms, ~f=((text, term)) =>
              draws_on(kind, model, term) ? Some(text) : None
            );
          check(
            list(string),
            ProjectorCore.Kind.name(kind),
            expected,
            actual,
          );
        },
      );
    },
  );

let nested_livelit =
  test_case(
    "what a livelit accepts as its printed operand",
    `Quick,
    () => {
      let (module P) = ProjectorInit.to_module(Livelit);
      let parse = text => Option.value_exn(Parser.to_term(text, ~root=Exp));
      let model = Option.value_exn(P.init(Exp(parse("^slider(3)"))));
      let layers = text => {
        let term =
          Exp.fresh(
            Projector(
              {
                kind: Livelit,
                model,
              },
              parse(text),
            ),
          );
        let printed = MakeTerm.go(QCheck_Util.editable_segment(term));
        List.map(printed.projector_list, ~f=id =>
          ProjectorCore.Kind.name(
            Id.Map.find_exn(printed.projectors, id).kind,
          )
        )
        |> List.sort(~compare=String.compare);
      };
      check(
        list(string),
        "both livelits and the fold survive",
        ["fold", "livelit", "livelit"],
        layers("^^fold((^^livelit(^slider(3))))"),
      );
      check(
        list(string),
        "a folded number is still just a number",
        ["fold"],
        layers("^^fold((3))"),
      );
      let inner = "^^livelit(^slider(3))";
      List.iter(
        [
          ("a livelit in a model", "^slider(" ++ inner ++ ")", 2),
          ("a deferred argument", "^slider(_, " ++ inner ++ ")", 1),
          ("a livelit as the function", inner ++ "(4)", 1),
        ],
        ~f=((name, text, livelits)) =>
        check(
          int,
          name,
          livelits,
          List.count(layers(text), ~f=String.equal("livelit")),
        )
      );
    },
  );

let tests = (
  "Projector edits",
  control_law
  @ [on_any_term, nested_livelit, ...reload_law]
  @ [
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
