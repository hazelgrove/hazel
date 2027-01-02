open Web;
open Haz3lcore;

type contents =
  | Program({
      source: string,
      stepper: bool,
      reply: option(string),
    })
  | Derivation({setup: string})
  /* A slide of Documentation that was never opened. */
  | BuiltIn({derivation: bool});

type sample = {
  folder: int,
  contents,
  /* What another deck holds under the same name when this one is imported. */
  replaces: option(contents),
};

let is_built_in = sample =>
  switch (sample.contents) {
  | BuiltIn(_) => true
  | Program(_)
  | Derivation(_) => false
  };

/* Observe the live zippers, including their projectors and refractors. Text
   alone would miss falling back to parsing the backup and losing their ids.
   The conversation must still belong to this slide. The result view is a
   per-cell setting. Calculated results are transient. A built-in slide is
   parsed whenever it is opened and gets a new conversation, so only the texts
   stay the same. */
let observe = (~built_in, slide: Slide.t): Sexplib.Sexp.t =>
  switch (slide.dormant, slide.kind) {
  | (true, Code(_) | Drv(_)) => Alcotest.fail("expected an open slide")
  | (false, Code({ editor, agent })) when built_in =>
    let said =
      Id.Map.data(agent.chat_system.chat_map)
      |> List.concat_map(~f=Chat.Utils.linearize)
      |> List.map(~f=(m: Message.Model.t) => Sexplib.Sexp.Atom(m.content));
    List([Atom(CellEditor.Model.to_string(editor)), ...said]);
  | (false, Code({ editor, agent })) =>
    List([
      Agent.Persistent.(sexp_of_t(persist(agent))),
      Atom(CellEditor.Model.to_string(editor)),
      Zipper.sexp_of_t(editor.editor.editor.state.zipper),
      Atom(
        switch (editor.result.display) {
        | Stepper(_) => "stepper"
        | Evaluation(_) => "evaluation"
        },
      ),
    ])
  | (false, Drv(m)) =>
    let cell = (editor: Editor.t) => {
      let zipper = editor.state.zipper;
      built_in
        ? Sexplib.Sexp.Atom(MarkerParse.to_text(zipper))
        : Zipper.sexp_of_t(zipper);
    };
    DerivationExercise.(sexp_of_p(Fn.id, map(m.editors, cell)));
  };

let parse = (~source, ~root, text) =>
  PersistentZipper.parse_text(~source, ~root, text) |> Option.value_exn;

let name_of = (i, { folder, contents, replaces: _ }) =>
  switch (contents) {
  | Program(_)
  | Derivation(_) =>
    "Group " ++ Int.to_string(folder) ++ " / " ++ Int.to_string(i)
  | BuiltIn({ derivation }) =>
    let names =
      derivation
        ? Init.documentation_drv_slide_names()
        : List.map(Init.documentation_slides, ~f=fst);
    List.nth_exn(names, i);
  };

let make_slide = (~settings, name, contents): Slide.t =>
  switch (contents) {
  | Program({ source, stepper, reply }) =>
    let cell =
      parse(~source=name, ~root=Exp, source)
      |> Editor.Model.mk(~root=Exp)
      |> CellEditor.Model.mk;
    let editor =
      stepper
        ? {
          ...cell,
          result: {
            ...cell.result,
            display: Stepper(StepperView.Model.init),
          },
        }
        : cell;
    let agent = Agent.Utils.init();
    let agent =
      Option.fold(reply, ~init=agent, ~f=(agent, text) =>
        Agent.Utils.append_message(
          ~chat_id=agent.chat_system.current,
          Message.Utils.mk_agent_message(text, None),
          agent,
        )
      );
    Slide.mk_code(~name, ~editor, ~agent, ());
  | Derivation({ setup }) =>
    let root = DerivationExercise.root_of_pos(Setup);
    Slide.mk_drv(
      ~settings,
      name,
      {
        ...DerivationExercise.blank_spec(~title=name, ~module_name=name),
        setup: parse(~source=name, ~root, setup),
      },
    );
  | BuiltIn(_) => Slide.dormant_code(name)
  };

/* What opening the slide should show. */
let expected = (~settings, sample, slide: Slide.t): Slide.t =>
  switch (sample.contents) {
  | Program(_)
  | Derivation(_) => slide
  | BuiltIn({ derivation: true }) =>
    Init.find_documentation_drv_spec(slide.name)
    |> Option.value_exn
    |> Slide.mk_drv(~settings, slide.name)
  | BuiltIn({ derivation: false }) =>
    Slide.mk_code(
      ~name=slide.name,
      ~editor=
        Init.default_documentation_slide_name(slide.name)
        |> CellEditor.Model.unpersist,
      (),
    )
  };

let round_trip = (((documentation, line_numbers, index), (first, rest))) => {
  let settings = {
    ...Settings.Model.init,
    line_numbers,
  };
  let mode: SlideStore.mode = documentation ? Documentation : Scratch;
  let samples = [first, ...rest];
  let make_slide = make_slide(~settings=settings.core);
  let slides =
    List.mapi(samples, ~f=(i, s) => make_slide(name_of(i, s), s.contents));
  let current = index mod List.length(slides);
  let deck: SlideDeck.t = {
    current,
    slides,
  };
  /* Each slide has been on screen and saved, the selected one last. Saving
     passes over the built-in ones, which were not opened. */
  let save = (deck: SlideDeck.t) => {
    let save_at = current => {
      let deck = {
        ...deck,
        current,
      };
      let editors: Editors.Model.t =
        documentation ? Documentation(deck) : Scratch(deck);
      Page.Store.save({
        editors,
        globals: Globals.Model.init(~settings, ()),
        selection: Editors.Selection.default_selection(editors),
        explain_this: ExplainThisModel.init,
      });
    };
    List.iteri(deck.slides, ~f=(i, _) =>
      if (i != deck.current) {
        save_at(i);
      }
    );
    save_at(deck.current);
  };
  save(deck);
  let page = Page.Store.load();
  let check = (loaded: SlideDeck.t) => {
    Alcotest.(check(int, "current slide", current, loaded.current));
    Alcotest.(
      check(
        list(string),
        "names in order",
        SlideDeck.names(deck),
        SlideDeck.names(loaded),
      )
    );
    List.iteri(
      List.zip_exn(samples, slides),
      ~f=(i, (sample, slide)) => {
        let opened =
          SlideStore.hydrate_current(
            ~settings=settings.core,
            mode,
            {
              ...loaded,
              current: i,
            },
          );
        let observe = observe(~built_in=is_built_in(sample));
        if (!
              Sexplib.Sexp.equal(
                observe(expected(~settings=settings.core, sample, slide)),
                observe(SlideDeck.current(opened)),
              )) {
          QCheck.Test.fail_report("changed slide " ++ slide.name);
        };
      },
    );
  };
  if (!Poly.equal(page.globals.settings, settings)) {
    QCheck.Test.fail_report("changed page settings");
  };
  switch (page.editors, documentation) {
  | (Scratch(loaded), false)
  | (Documentation(loaded), true) => check(loaded)
  | (Scratch(_), true)
  | (Documentation(_), false)
  | (Tutorial(_) | Exercises(_) | Config(_), _) =>
    QCheck.Test.fail_report("changed mode")
  };
  /* Export from the store with all but the selected slide still dormant. */
  let data =
    SlideStore.export_all(mode, ~default_current=0, ~default_names=[]);
  HazelDB.kv_clear();
  /* The import replaces another deck, which may have slides of these names. */
  save({
    current: 0,
    slides: [
      Slide.blank_code("Not in the export"),
      ...List.filter_mapi(samples, ~f=(i, s) =>
           Option.map(s.replaces, ~f=make_slide(name_of(i, s)))
         ),
    ],
  });
  SlideStore.import_all(mode, data);
  List.iter(
    [
      SlideStore.slide_key(mode, "Not in the export"),
      SlideStore.agent_key(mode, "Not in the export"),
    ],
    ~f=key =>
    if (Option.is_some(HazelDB.kv_get(key))) {
      QCheck.Test.fail_report("survived import: " ++ key);
    }
  );
  check(
    SlideStore.load_all(
      mode,
      ~settings=settings.core,
      ~default_current=0,
      ~default_names=[],
    ),
  );
  true;
};

let sample = {
  open QCheck.Gen;
  let source = QCheck.gen(QCheck_Util.arb_editor_source(3));
  let program =
    map3(
      (source, stepper, reply) =>
        Program({
          source,
          stepper,
          reply,
        }),
      source,
      bool,
      option(string_small_of(printable)),
    );
  let derivation = map(setup => Derivation({ setup: setup }), source);
  let built_in =
    map(derivation => BuiltIn({ derivation: derivation }), bool);
  let edited = oneof_weighted([(3, program), (1, derivation)]);
  map3(
    (folder, contents, replaces) =>
      {
        folder,
        contents,
        replaces,
      },
    int_bound(9),
    oneof_weighted([(2, edited), (1, built_in)]),
    option(edited),
  );
};

let print_contents = contents =>
  switch (contents) {
  | Program({ source, stepper, reply }) =>
    Printf.sprintf(
      "program (stepper: %b, reply: %S)\n%s",
      stepper,
      Option.value(reply, ~default=""),
      source,
    )
  | Derivation({ setup }) => "derivation\n" ++ setup
  | BuiltIn({ derivation }) =>
    Printf.sprintf("unopened (derivation: %b)", derivation)
  };

let print = ({ folder, contents, replaces }) =>
  Printf.sprintf(
    "in group %d: %s%s",
    folder,
    print_contents(contents),
    Option.value_map(replaces, ~default="", ~f=contents =>
      "\nimported over " ++ print_contents(contents)
    ),
  );

/* Keep the deck nonempty even when the list shrinks to nothing. */
let slide = QCheck.make(~print, sample);

/* Keep all slides live here. This gives us an independent source for the
   contents of every slide, including one that undo changed off screen.
   SaveLeft exercises the same actions with dormant placeholders. */
module Edits = {
  open Test_SaveLeft;
  let settings = Language.CoreSettings.on;
  let save = SlideStore.save_current(~autosave=false, Scratch);
  let load = () => {
    let stored =
      SlideStore.load_all(
        Scratch,
        ~settings,
        ~default_names=[],
        ~default_current=0,
      );
    (
      stored.current,
      List.map(SlideDeck.names(stored), ~f=name =>
        (
          name,
          observe(
            ~built_in=false,
            SlideStore.load_slide(~settings, Scratch, name),
          ),
        )
      ),
    );
  };
  /* Compare the keys as well as the visible deck. A dangling record can
     otherwise stay hidden until its old name is taken. Fresh body ids
     differ, but the number of reachable bodies must be the same. */
  let footprint = () => {
    /* Added slides have fresh keys. Compare them under their visible
       names and keep every unaccounted-for key in the comparison. */
    let meta = Option.value_exn(SlideStore.load_meta(Scratch));
    let known =
      List.concat_map(meta.names, ~f=name =>
        [
          (SlideStore.slide_key(Scratch, name), "program " ++ name),
          (SlideStore.agent_key(Scratch, name), "chat " ++ name),
        ]
      );
    HazelDB.kv_keys()
    |> List.filter_map(~f=k =>
         if (String.is_prefix(k, ~prefix=SlideStore.slide_key(Scratch, ""))) {
           Some(
             Option.value(
               List.Assoc.find(known, k, ~equal=String.equal),
               ~default=k,
             ),
           );
         } else if (String.is_prefix(k, ~prefix="item:")) {
           Some("item");
         } else {
           None;
         }
       )
    |> List.sort(~compare=String.compare);
  };
  let check = page => {
    let live = deck(page);
    save(live);
    let actual = load();
    let keys = footprint();
    HazelDB.kv_clear();
    /* A full save into an empty store, with fresh objects, so even a
       per-slide identity cache cannot turn it into another incremental save. */
    let all =
      List.map(live.slides, ~f=(s: Slide.t) =>
        switch (s.kind) {
        | Code({ editor, agent }) =>
          Slide.mk_code(
            ~name=s.name,
            ~editor=CellEditor.Model.(unpersist(persist(editor))),
            ~agent=Agent.Persistent.(unpersist(persist(agent))),
            (),
          )
        | Drv(_) => s
        }
      );
    List.iteri(all, ~f=(current, _) =>
      save({
        current,
        slides: all,
      })
    );
    save({
      current: live.current,
      slides: all,
    });
    let expected = load();
    let original = (
      live.current,
      List.map(live.slides, ~f=(s: Slide.t) =>
        (s.name, observe(~built_in=false, s))
      ),
    );
    if (!Poly.equal(expected, original)) {
      QCheck.Test.fail_report("the full save changed a slide");
    };
    if (!Poly.equal(expected, actual)) {
      QCheck.Test.fail_report(
        "incremental reload differs from saving every slide",
      );
    };
    if (!List.equal(String.equal, keys, footprint())) {
      QCheck.Test.fail_report(
        "keys left by incremental saving: "
        ++ String.concat(~sep=", ", keys)
        ++ " vs "
        ++ String.concat(~sep=", ", footprint()),
      );
    };
  };

  let programs = [|
    "let a = 1 in\nlet b = 2 in\na + b",
    "let a = ^^fold(^^slider(3)) in\nlet b = ^^probe(a) in\nb",
    "let x = 1 ⧖ 2 in\nlet y = (3 + in\nx + y",
  |];
  let file = source => {
    let editor = parse(~source="slide import", ~root=Exp, source);
    editor
    |> Editor.Model.mk(~root=Exp)
    |> CellEditor.Model.mk
    |> CellEditor.Model.persist
    |> CellEditor.Model.sexp_of_persistent
    |> Sexplib.Sexp.to_string;
  };
  let perform = (a): Page.Update.t =>
    Editors(Scratch(CellAction(MainEditor(Perform(a)))));
  let import = (source): Page.Update.t =>
    Editors(Scratch(FinishImportScratchpad(Some(file(source)))));
  let rename = (page, name) =>
    SlideStore.keys_are_free(
      Scratch,
      ~names=
        List.filteri(SlideDeck.names(deck(page)), ~f=(i, _) =>
          i != deck(page).current
        ),
      name,
    )
      ? answering([name], () => run(page, Editors(Scratch(RenameSlide))))
      : page;
  let start = source =>
    run_all(
      open_in(Scratch),
      [
        import(source),
        perform(
          Move(
            Point(
              {
                row: 0,
                col: 9,
              },
              None,
            ),
          ),
        ),
        Save,
      ],
    );

  /* RoundtripFuzz's same draws choose an editor action, or an action on
     the deck, and independently whether the autosave alarm then fires. */
  let history = ((source, (i, left, ns))) => {
    /* As on the page, a failed move or edit leaves the program alone. */
    let try_action = (page, action) =>
      try(run(page, action)) {
      | Action.Failure.Exception(_)
      | Updated.InvalidAction => page
      };
    let yes = Js_of_ocaml.Js.(wrap_callback(_ => _true));
    let take = (page, n) => {
      let k = n / 32;
      let page =
        switch (n mod 16) {
        | 0 => run(page, Editors(Scratch(AddSlide)))
        | 1 => run(page, Editors(Scratch(DeleteSlide)))
        | 2 =>
          rename(
            page,
            [|"A:items:1", "Scratchpad 1", "A", "Scratchpad 1:agent"|][k mod 4],
          )
        | 3 => run(page, slide(k mod List.length(deck(page).slides)))
        | 4
        | 5 => List.is_empty(page.undo_stack) ? page : run(page, undo)
        | 6 => List.is_empty(page.redo_stack) ? page : run(page, redo)
        | 7 => run(page, import(source))
        | 8 => say(page)
        | 9 =>
          /* An assistant replacement has a target. Selecting the program
             first also lets the suggestion span several definitions. */
          run_all(
            page,
            [
              perform(Select(All)),
              perform(Buffer(Set(LLM("let m = 1 in m + 42")))),
            ],
          )
        | _ =>
          let a = Test_RoundtripFuzz.wide_action_of(k);
          /* SaveLeft steps the model without rendering between actions.
             A click needs the page to have measured the last edit. */
          let page =
            switch (a) {
            | Move(Point(_)) =>
              /* Take a pending replacement before clicking. A direct
                 click that clears it can put the caret beside a fresh
                 hole absent from the measured program. */
              let z =
                Page.Update.get_editor(page.current).editor.state.zipper;
              let page =
                Selection.non_empty_parsed_buffer(z.selection)
                  ? try_action(page, perform(Buffer(Accept))) : page;
              History.Update.calculate(
                ~schedule_action=_ => (),
                ~is_edited=true,
                ~dynamics=false,
                page,
              );
            | _ => page
            };
          try_action(page, perform(a));
        };
      n land 16 == 0 ? page : run(page, Save);
    };
    FakePage.with_props(
      FakePage.window, [("confirm", Js_of_ocaml.Js.Unsafe.inject(yes))], () =>
      with_clean_store(
        () => {
          let page = start(programs[i]);
          let page =
            List.fold(
              List.init(left, ~f=_ => perform(Move(Local(Right, ByToken)))),
              ~init=page,
              ~f=try_action,
            );
          check(List.fold(ns, ~init=page, ~f=take));
        },
        (),
      )
    );
    true;
  };

  let example = (name, f) =>
    Alcotest.test_case(
      name,
      `Quick,
      with_clean_store(() => check(f(start(programs[0])))),
    );
  let edit = perform(Insert("9"));
  let tests = [
    example("write a changed definition", page => run(page, edit)),
    example("drop definitions absent from the import", page =>
      run(page, import("a"))
    ),
    example("bring a saved definition back on undo", page =>
      run_all(page, [edit, Save, undo])
    ),
    example("undo a saved rename", page =>
      run_all(rename(page, "A:items:1"), [Save, undo])
    ),
    example("rename over the old conversation key, then undo", page => {
      let renamed =
        answering(["Scratchpad 1:agent"], () =>
          run(say(page), Editors(Scratch(RenameSlide)))
        );
      let page = run(renamed, Save);
      Alcotest.(
        check(
          bool,
          "only the new name",
          true,
          Option.is_none(
            HazelDB.kv_get(SlideStore.slide_key(Scratch, "Scratchpad 1")),
          ),
        )
      );
      run(page, undo);
    }),
    example("delete a slide, undo, redo and use its name again", page => {
      let added =
        run_all(page, [Editors(Scratch(AddSlide)), import(programs[1])])
        |> say;
      let deleted =
        cancelling(() =>
          run_all(added, [Save, Editors(Scratch(DeleteSlide)), undo, redo])
        );
      let key = SlideStore.agent_key(Scratch, "Scratchpad 2");
      Alcotest.(
        check(
          option(string),
          "no chat to inherit",
          None,
          HazelDB.kv_get(key),
        )
      );
      let blank = run(deleted, Editors(Scratch(AddSlide)));
      Alcotest.(
        check(
          bool,
          "a fresh conversation",
          false,
          marked(
            conversation_text(
              Agent.Persistent.persist(conversation(blank)),
            ),
          ),
        )
      );
      blank;
    }),
    example("a colon does not make a slide part of another", page => {
      let first = rename(page, "A");
      let second =
        rename(run(first, Editors(Scratch(AddSlide))), "A:items:1");
      let page = run_all(second, [import(programs[1]), Save, slide(0)]);
      cancelling(() => run(page, Editors(Scratch(DeleteSlide))));
    }),
    example("redo after switching slides", page =>
      run_all(
        page,
        [
          Editors(Scratch(AddSlide)),
          slide(0),
          edit,
          Save,
          undo,
          slide(1),
          redo,
        ],
      )
    ),
    Alcotest.test_case(
      "close during a save, recover, clear and save the same editor",
      `Quick,
      () =>
      Test_HazelDB.DB.run(() => {
        let name = "A:B";
        let slide = (source, reply) =>
          make_slide(
            ~settings,
            name,
            Program({
              source,
              stepper: true,
              reply: Some(reply),
            }),
          );
        let store = s =>
          save({
            current: 0,
            slides: [s],
          });
        let read = () => SlideStore.load_slide(~settings, Scratch, name);
        let expect = (label, s) => {
          let observe = observe(~built_in=false);
          Alcotest.(
            check(
              bool,
              label,
              true,
              Sexplib.Sexp.equal(observe(s), observe(read())),
            )
          );
        };
        let old = slide(programs[0], "old");
        let next = slide(programs[1], "new");
        store(old);
        Test_HazelDB.DB.commit();
        store(slide(programs[2], "in flight"));
        HazelDB.kv_journal(() => store(next));
        Test_HazelDB.DB.crash();
        Test_HazelDB.DB.commit();
        expect("whole new version, including the chat", next);
        let reopened = read();
        HazelDB.kv_journal(() => store(old));
        store(reopened);
        Test_HazelDB.DB.drain();
        Alcotest.(
          check(
            int,
            "returning undoes the hide",
            0,
            Test_HazelDB.DB.entries(),
          )
        );
        HazelDB.kv_clear();
        Test_HazelDB.DB.commit();
        store(reopened);
        Test_HazelDB.DB.commit();
        Test_HazelDB.DB.load();
        expect("a clear invalidates the gate", reopened);
        /* Only the conversation changes in this tab. If a second tab
           replaces the program, the conversation no longer belongs to it. */
        let reopened = read();
        let another_chat =
          switch (reopened.kind, old.kind) {
          | (Code({ editor, _ }), Code({ agent, _ })) =>
            Slide.mk_code(~name, ~editor, ~agent, ())
          | _ => assert(false)
          };
        let chat = SlideStore.agent_key(Scratch, name);
        let before = HazelDB.kv_get(chat);
        HazelDB.kv_journal(() => store(another_chat));
        Test_HazelDB.DB.foreign_set("scratch:A:B", "other");
        Test_HazelDB.DB.crash();
        Test_HazelDB.DB.commit();
        Alcotest.(
          check(
            bool,
            "no stale conversation",
            true,
            Option.equal(String.equal, before, HazelDB.kv_get(chat)),
          )
        );
      })
    ),
    ...QuickAndSlow.law(
         ~quick=6,
         ~count=240,
         "edits, slide actions and saves reload as a full save into an empty store",
         QCheck.pair(
           QCheck_Util.arb_editor_source(2),
           Test_RoundtripFuzz.edits_of(~max_edits=24, programs),
         ),
         history,
       ),
  ];
};

/* The same let chain as the editor benchmarks. Set the caret directly
   beside the last number on the line, then type one character as usual. */
module Work = {
  let name = "Large";
  let make = (lines, row) => {
    let z = EditorWork.(let_chain(lines - 1) |> zipper_of);
    let items = Segment.top_items(Zipper.zip(z));
    let (before, rest) = List.split_n(items, row + 1);
    let z: Zipper.t = {
      ...z,
      relatives: {
        siblings: (List.concat(before), List.concat(rest)),
        ancestors: [],
      },
    };
    let z =
      row == lines - 1
        ? z
        : EditorWork.perform(
            z,
            [Move(Local(Left, ByToken)), Move(Local(Left, ByToken))],
          );
    let editor = CellEditor.Model.mk(Editor.Model.mk(z, ~root=Exp));
    Slide.mk_code(~name, ~editor, ());
  };
  let act = (a, slide: Slide.t): Slide.t =>
    switch (slide.kind) {
    | Code({ editor, agent }) =>
      let editor =
        CellEditor.Update.update(
          ~mode=Editable,
          ~settings=Settings.Model.init,
          MainEditor(Perform(a)),
          editor,
        ).
          model;
      Slide.mk_code(~name, ~editor, ~agent, ());
    | Drv(_) => assert(false)
    };
  let type_key = act(Insert("2"));
  let save = (slide: Slide.t) =>
    SlideStore.save_current(
      ~autosave=true,
      Scratch,
      {
        current: 0,
        slides: [slide],
      },
    );
  let load = () =>
    SlideStore.load_slide(~settings=Language.CoreSettings.on, Scratch, name);
};

/* Count actual IndexedDB requests. Timings are diagnostic only. */
let time = f => {
  let start = Util.JsUtil.precise_timestamp();
  let result = f();
  (result, Util.JsUtil.precise_timestamp() -. start);
};

let size_case = lines =>
  Alcotest.test_case(
    Printf.sprintf("one typed digit at three positions in %d lines", lines),
    lines <= 6 ? `Quick : `Slow,
    () => {
    Alcotest.(
      Test_HazelDB.DB.(
        List.iter([0, lines / 2, lines - 1], ~f=row =>
          run(() => {
            let initial = Work.make(lines, row);
            Work.save(initial);
            commit();
            reset_count();
            Work.save(initial);
            check(int, "idle", 0, pending());
            let (edited, edit) = time(() => Work.type_key(initial));
            let ((), save) = time(() => Work.save(edited));
            check(int, "one transaction", 1, pending());
            let bytes =
              count("writes.reduce((n,[k,v])=>n+Buffer.byteLength(k+v),0)");
            let head =
              count(
                "writes.filter(([k])=>k==='scratch:Large').reduce((n,[k,v])=>n+Buffer.byteLength(k+v),0)",
              );
            check(
              int,
              "one put for the list, one for the item and one delete",
              3,
              count("writes.length"),
            );
            check(
              bool,
              "list bounded by one UUID per line and a fixed header",
              true,
              head <= 37 * lines + 800,
            );
            check(
              bool,
              "at most one small body including its keys",
              true,
              bytes - head <= 1200,
            );
            commit();
            let size =
              count(
                "[...disk].reduce((n,[k,v])=>n+Buffer.byteLength(k+v),0)",
              );
            let (opened, opening) =
              time(() => {
                load();
                Work.load();
              });
            commit();
            let text = (s: Slide.t) =>
              switch (s.kind) {
              | Code({ editor, _ }) => CellEditor.Model.to_string(editor)
              | Drv(_) => assert(false)
              };
            let expected = text(edited);
            check(
              bool,
              "reloaded",
              true,
              String.equal(text(opened), expected),
            );
            let rows = String.split(expected, ~on='\n');
            check(int, "line count", lines, List.length(rows));
            let before = String.split(text(initial), ~on='\n');
            check(
              bool,
              "changed the requested line",
              true,
              !
                String.equal(
                  List.nth_exn(before, row),
                  List.nth_exn(rows, row),
                ),
            );
            Work.save(opened);
            check(int, "idle after reload", 0, pending());
            Printf.printf(
              "lines=%d row=%d edit=%.2fms save=%.2fms bytes=%d head=%d body+keys=%d open=%.2fms store=%d\n%!",
              lines,
              row + 1,
              edit,
              save,
              bytes,
              head,
              bytes - head,
              opening,
              size,
            );
          })
        )
      )
    )
  });

let click_case =
  Alcotest.test_case("click across definitions before typing", `Quick, () => {
    Test_HazelDB.DB.(
      run(() => {
        let initial = Work.make(6, 5);
        Work.save(initial);
        commit();
        let click = (slide, (row, col)) => {
          reset_count();
          let goal: Util.Point.t = {
            row,
            col,
          };
          let moved = Work.act(Move(Point(goal, None)), slide);
          if (row == 4) {
            /* A save can also fall between the click and the key. */
            Work.save(moved);
            Alcotest.check(
              Alcotest.int,
              "just the caret",
              1,
              count("writes.length"),
            );
            commit();
            reset_count();
          };
          let edited = Work.type_key(moved);
          Work.save(edited);
          Alcotest.check(
            Alcotest.int,
            "only the edited definition",
            3,
            count("writes.length"),
          );
          commit();
          let opened = Work.load();
          Alcotest.check(
            Alcotest.bool,
            "the complete zipper",
            true,
            Poly.equal(
              observe(~built_in=false, edited),
              observe(~built_in=false, opened),
            ),
          );
          opened;
        };
        ignore(
          List.fold([(0, 10), (4, 15), (2, 15)], ~init=initial, ~f=click),
        );
      })
    )
  });

let tests = (
  "SlideRoundTrip",
  Edits.tests
  @ List.map([1000, 4000, 6], ~f=size_case)
  @ QuickAndSlow.law(
      ~quick=5,
      ~count=80,
      "save, reload and transfer a deck without changing its slides or settings",
      QCheck.(
        pair(
          triple(bool, bool, int_bound(5)),
          pair(slide, list_size(Gen.int_bound(2), slide)),
        )
      ),
      sample => {
        HazelDB.kv_clear();
        Exn.protect(~f=() => round_trip(sample), ~finally=HazelDB.kv_clear);
      },
    )
  @ [click_case],
);
