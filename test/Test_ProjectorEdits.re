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
    |> Option.value_exn
    |> Settle.go(~was=z, ~root=Exp);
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
  && Option.is_none(save(Select.local(Right, z) |> Option.value_exn))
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

/* The same printed program gets new ids on reload. The manuals list is
   ordered by when the probes were added, independently of their position. */
let reload_law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=200,
    "a reload changes nothing, and changing any model survives a save",
    Test_MenhirFuzz.arb_fuzzed,
    ((text, choices)) => {
      let source =
        "let a = 1 in\nlet x = ^^probe("
        ++ QCheck_Util.fuzz_whitespace(choices, text)
        ++ ") in\n^^probe_table(^^fold(x)) + (^^fold(^^probe(2) + ^^fold(1)))";
      let original = parse(source);
      QCheck.assume(
        String.equal(PersistentZipper.to_string(original), source),
      );
      let save = PersistentZipper.persist_changed(~original);
      let reloaded = parse(source);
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

let tests = (
  "Projector edits",
  reload_law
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
    resyntax_case(
      "a loaded CSV holds its rows",
      Csv,
      "^^csv([])",
      "[(a=1, b=2)]",
      "^^csv([(a=1, b=2)])",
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
    resyntax_case(
      "a probe follows the exposed operand",
      Checkbox,
      "^^probe(^^check(true))",
      "x",
      "^^probe(x)",
    ),
    test_case(
      "delayed probe SetSyntax does not overwrite a statics refractor",
      `Quick,
      () => {
        let z = parse("^^statics(1)");
        let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
        let seg = Zipper.unselect_and_zip(parse("2"));
        let res =
          ProjectorPerform.go(
            parsed.term_data,
            SetSyntax(0, Probe, seg),
            z,
            parsed.projector_list,
            ProjectorPerform.refractor_list(z),
            ~elaborated=parsed.term,
            ~root=Exp,
          );
        check(
          bool,
          "mismatched refractor rejected",
          true,
          Result.is_error(res),
        );
      },
    ),
    test_case(
      "delayed SetSyntax rejects a mismatched syntax projector kind",
      `Quick,
      () => {
        let z = parse("^^check(true)");
        let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
        let seg = Zipper.unselect_and_zip(parse("5"));
        let res =
          ProjectorPerform.go(
            parsed.term_data,
            SetSyntax(0, Slider, seg),
            z,
            parsed.projector_list,
            ProjectorPerform.refractor_list(z),
            ~elaborated=parsed.term,
            ~root=Exp,
          );
        check(
          bool,
          "mismatched syntax projector rejected",
          true,
          Result.is_error(res),
        );
      },
    ),
    test_case(
      "unwrapping to an empty segment settles to a hole",
      `Quick,
      () => {
        let z = parse("1+^^check(true)");
        let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
        let z' =
          ProjectorPerform.go(
            parsed.term_data,
            SetSyntax(0, Checkbox, []),
            z,
            parsed.projector_list,
            ProjectorPerform.refractor_list(z),
            ~elaborated=parsed.term,
            ~root=Exp,
          )
          |> Result.ok
          |> Option.value_exn
          |> Settle.go(~was=z, ~root=Exp);
        check(
          string,
          "empty replacement leaves a hole",
          "1+?",
          Printer.of_zipper(~holes="?", z'),
        );
      },
    ),
    test_case(
      "elaborated syntax admits a table projector on unlabeled rows",
      `Quick,
      () => {
        let z =
          parse({|let rows : [(a=Int, b=String)] = [(1, "x")] in rows|});
        let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
        let statics =
          CachedStatics.init_from_term(
            ~settings=CoreSettings.on,
            ~is_dynamic_term=false,
            parsed.term,
          );
        let list_id =
          switch (parsed.term.term) {
          | Let(_, def, _) => Exp.rep_id(def)
          | _ => fail("expected let binding")
          };
        let seg =
          Select.term(
            ~defs_exclude_bodies=false,
            ~case_rules=false,
            parsed.term_data,
            list_id,
            z,
          )
          |> Option.value_exn
          |> (z => z.selection.content);
        check(
          bool,
          "raw syntax alone is not a table",
          false,
          ProjectorPerform.can_show(
            Table,
            seg,
            ~elaborated=CachedStatics.empty.elaborated,
          ),
        );
        check(
          bool,
          "elaborated syntax admits table",
          true,
          ProjectorPerform.can_show(
            Table,
            seg,
            ~elaborated=statics.elaborated,
          ),
        );
      },
    ),
    test_case(
      "nested revalidation keeps valid projectors and preserves surviving outer id and model",
      `Quick,
      () => {
        let valid_z = parse("^^fold(1 + ^^slider(5))");
        let valid_seg = Zipper.unselect_and_zip(valid_z);
        let (_, kept_seg, kept_changed) =
          ProjectorPerform.revalidate_projectors_in_segment(
            ~elaborated=CachedStatics.empty.elaborated,
            valid_z,
            valid_seg,
          );
        check(bool, "valid nested segment unchanged", false, kept_changed);
        check(
          bool,
          "valid nested segment preserves identity",
          true,
          phys_equal(valid_seg, kept_seg),
        );

        let x_seg = Zipper.unselect_and_zip(parse("x"));
        let x_id = Piece.id(List.hd_exn(x_seg));
        let bad_child =
          ProjectorCore.mk(Checkbox, Segment.parenthesize(x_seg), "()");
        let list_with_bad =
          switch (Zipper.unselect_and_zip(parse("[true]"))) {
          | [Tile(t)] => [
              Base.Tile({
                ...t,
                children: [[Projector(bad_child)]],
              }),
            ]
          | _ => fail("expected list tile")
          };
        let outer =
          ProjectorCore.mk(
            Fold,
            Segment.parenthesize(list_with_bad),
            "custom-fold",
          );
        let z0 = ZipperBase.add_manual(bad_child.id, Probe, parse("1"));
        let (z1, cleaned, changed) =
          ProjectorPerform.revalidate_projectors_in_segment(
            ~elaborated=CachedStatics.empty.elaborated,
            z0,
            [Projector(outer)],
          );
        check(bool, "invalid child triggers change", true, changed);
        switch (cleaned) {
        | [Projector(outer')] =>
          check(projector_id, "outer id preserved", outer.id, outer'.id);
          check(string, "outer model preserved", outer.model, outer'.model);
          check(
            string,
            "invalid child unwrapped",
            "[x]",
            Printer.of_segment(Piece.unparenthesize(outer'.syntax)),
          );
        | _ => fail("expected surviving outer fold projector")
        };
        check(
          bool,
          "probe migrated to exposed operand",
          true,
          Option.is_some(
            List.Assoc.find(z1.refractors.manuals, x_id, ~equal=Id.equal),
          ),
        );
        check(
          bool,
          "old probe id removed",
          true,
          Option.is_none(
            List.Assoc.find(
              z1.refractors.manuals,
              bad_child.id,
              ~equal=Id.equal,
            ),
          ),
        );
      },
    ),
    ...List.map(
         [
           (ProjectorCore.Kind.Checkbox, "true"),
           (Slider, "5"),
           (SliderF, "0.5"),
           (Color, "Rgb(1, 2, 3)"),
           (Card, "(Spades, Jack)"),
           (Csv, "[]"),
         ],
         ~f=((kind, operand)) => {
           let name = ProjectorCore.Kind.name(kind);
           resyntax_case(
             "expose an incompatible edit under " ++ name,
             kind,
             "1 + ^^" ++ name ++ "(" ++ operand ++ ")",
             "x",
             "1 + x",
           );
         },
       ),
  ],
);
