open Alcotest;
open Web;

/* Undo and redo stay within the slide they are asked in, and no order of
   typing, switching, undo, redo, saving and reloading loses text. */

let slide_of = (m: History.Model.t): string =>
  switch (m.current.editors) {
  /* by name, as deleting one moves the others */
  | Scratch(s) => "scratch:" ++ List.nth_exn(s.scratchpads, s.current).name
  | Documentation(_)
  | Tutorial(_)
  | Exercises(_)
  | Config(_) => Editors.Model.editor_key(m.current.editors)
  };

/* The text of the editor the tests type in. */
let text_of = (m: History.Model.t): string => {
  let zipper =
    switch (m.current.editors) {
    | Tutorial(t) =>
      TutorialsMode.Model.get_current(t).editors.your_impl.state.zipper
    | Exercises(e) =>
      switch (ExercisesMode.Model.get_current(e)) {
      | Code(e) => e.editors.your_impl.state.zipper
      | Derivation(_)
      | Theorem(_) => fail("expected a code exercise")
      }
    | Scratch(_)
    | Documentation(_)
    | Config(_) => Page.Update.get_editor(m.current).editor.state.zipper
    };
  Haz3lcore.(
    Printer.of_segment(~holes="?", ~refractors=[], Zipper.zip(zipper))
  );
};

/* What clicking into that editor selects. */
let click = (m: History.Model.t): History.Model.t => {
  let selection: Editors.Selection.t =
    switch (m.current.editors) {
    | Scratch(_)
    | Documentation(_) => Scratch(Cell(MainEditor))
    | Config(_) => Configuration(Cell(MainEditor))
    | Tutorial(_) => Tutorial(Cell(YourImpl, MainEditor))
    | Exercises(_) => Exercises(Code(Cell(YourImpl, MainEditor)))
    };
  Test_Undo.apply(m, MakeActive(selection));
};

let save = (m: History.Model.t): unit => Page.Store.save(m.current);

/* None if the action was refused. */
let try_ = (m: History.Model.t, a: Page.Update.t): option(History.Model.t) =>
  switch (Test_Undo.apply(m, a)) {
  | m => Some(m)
  | exception Updated.InvalidAction => None
  };

type place =
  | Scratchpad(int) /* counted round, as there may be fewer */
  | Doc(int)
  | Lesson(int)
  | ProbesLesson
  | CodeExercise
  | Setting(ConfigurationMode.Model.config_type);

[@deriving show({ with_path: false })]
type op =
  | Type(string)
  | Erase
  | Go(int) /* an index into the places */
  | AddSlide
  | DeleteSlide
  | Toggle /* a setting, which is a step too */
  | Undo
  | Redo
  | Save
  | Reload;

let code_exercise = lazy(Test_SaveLeft.index_of_kind(`Code));
/* One that sets Auto Probe when it is opened. */
let probes_lesson =
  lazy(
    List.findi_exn(
      TutorialSettings.lessons,
      ~f=(_, l) => {
        let l = Lazy.force(l.spec);
        Tutorial.is_probes_lesson(l)
        && Option.is_some(
             TutorialProbeConfig.of_slide(l.module_name).initial.autoprobe,
           );
      },
    )
    |> fst
  );

/* The scratchpads come first. */
let quick_places: Lazy.t(list(place)) =
  lazy([Scratchpad(0), Scratchpad(1), Doc(0), Doc(1)]);
/* Opening one of the other modes loads all its slides, for up to a second. */
let all_places: Lazy.t(list(place)) =
  lazy(
    Lazy.force(quick_places)
    @ [
      Setting(ColorScheme),
      Setting(Shortcuts),
      Lesson(0),
      ProbesLesson,
      CodeExercise,
    ]
  );

/* Opens a place as the menus do: first its mode, then the slide. */
let go = (m: History.Model.t, place: place): History.Model.t => {
  let act = (m, a) => Test_Undo.apply(m, Page.Update.Editors(a));
  let in_mode = (mode: Editors.Model.mode, m: History.Model.t) =>
    Poly.equal(Editors.Model.mode_of(m.current.editors), mode)
      ? m : act(m, SwitchMode(mode));
  (
    switch (place) {
    | Scratchpad(i) =>
      let m = in_mode(Scratch, m);
      let n =
        Test_Undo.in_mode(
          ~scratch=s => List.length(s.scratchpads),
          m.current.editors,
        );
      act(m, Scratch(SwitchSlide(i % n)));
    | Doc(i) => act(in_mode(Documentation, m), Scratch(SwitchSlide(i)))
    | Lesson(i) => act(in_mode(Tutorial, m), Tutorial(SwitchExercise(i)))
    | ProbesLesson =>
      act(
        in_mode(Tutorial, m),
        Tutorial(SwitchExercise(Lazy.force(probes_lesson))),
      )
    | CodeExercise =>
      act(
        in_mode(Exercises, m),
        Exercises(SwitchExercise(Lazy.force(code_exercise))),
      )
    | Setting(config) => act(m, ShowConfig(config))
    }
  )
  |> click;
};

/* What the page should do: each slide's text, and for each step the slide it
   was made on and how to take it back or do it again. */
module Expected = {
  type change =
    | Text(string, string, string) /* slide, before, after */
    | Added(string, string) /* the slide it was added from, and the new one */
    | Deleted(string, string, string) /* slide, its text, the one shown next */
    | Nothing;
  type step = {
    on: string,
    change,
  };
  type t = {
    texts: Map.M(String).t(string),
    undo: list(step),
    redo: list(step),
  };
  let init = {
    texts: Map.empty((module String)),
    undo: [],
    redo: [],
  };
  let step = (~on, change, t) => {
    ...t,
    undo: [
      {
        on,
        change,
      },
      ...t.undo,
    ],
    redo: [],
  };
};

let blank =
  lazy(
    Haz3lcore.(
      Printer.of_segment(
        ~holes="?",
        ~refractors=[],
        Zipper.zip(Zipper.init()),
      )
    )
  );

let expect_text =
    (~what: string, t: Expected.t, m: History.Model.t): Expected.t => {
  let slide = slide_of(m);
  let text = text_of(m);
  switch (Map.find(t.texts, slide)) {
  | Some(expected) when !String.equal(expected, text) =>
    let start = String.prefix(_, 60);
    failf(
      "after %s, %s has %S, not %S",
      what,
      slide,
      start(text),
      start(expected),
    );
  | Some(_) => t
  /* the first visit */
  | None => {
      ...t,
      texts: Map.set(t.texts, ~key=slide, ~data=text),
    }
  };
};

let run_op =
    (~places: list(place), (m, t): (History.Model.t, Expected.t), op: op)
    : (History.Model.t, Expected.t) => {
  let slide = slide_of(m);
  let edited = m' => {
    let after = text_of(m');
    (
      m',
      {
        ...
          Expected.step(
            ~on=slide,
            Text(slide, Map.find_exn(t.texts, slide), after),
            t,
          ),
        texts: Map.set(t.texts, ~key=slide, ~data=after),
      },
    );
  };
  let navigated = (name, action, source: list(Expected.step), ~take) =>
    switch (source, try_(m, action)) {
    | ([{ on, _ } as step, ...rest], Some(m')) when String.equal(on, slide) => (
        m',
        take(step, rest),
      )
    | ([{ on, _ }, ..._], None) when !String.equal(on, slide) => (m, t)
    | ([], None) => (m, t)
    | (_, Some(_)) => failf("%s on %s should be refused", name, slide)
    | (_, None) => failf("%s on %s was refused", name, slide)
    };
  let set = (key, data, t: Expected.t) => Map.set(t.texts, ~key, ~data);
  let (m, t) =
    switch (op) {
    | Type(text) =>
      /* one word, so one step */
      let (m, _) =
        String.foldi(
          text,
          ~init=(m, ()),
          ~f=(i, (m, ()), c) => {
            let a = Test_Undo.insert(String.make(1, c));
            (
              i == 0 ? Test_Undo.apply(m, a) : Test_Undo.apply_soon(m, a),
              (),
            );
          },
        );
      edited(m);
    | Erase =>
      let erase = Page.Update.Globals(ActiveEditor(Destruct(Line(Left))));
      switch (Test_Undo.apply(m, erase)) {
      | m => edited(m)
      | exception (Haz3lcore.Action.Failure.Exception(_)) => (m, t)
      };
    | Go(i) => (go(m, List.nth_exn(places, i)), t)
    | AddSlide =>
      switch (m.current.editors) {
      | Scratch(s) when List.length(s.scratchpads) < 5 =>
        let m = click(Test_Undo.apply(m, Editors(Scratch(AddSlide))));
        let added = slide_of(m);
        (
          m,
          {
            ...Expected.step(~on=added, Added(slide, added), t),
            texts: Map.set(t.texts, ~key=added, ~data=Lazy.force(blank)),
          },
        );
      | Scratch(_)
      | Documentation(_)
      | Tutorial(_)
      | Exercises(_)
      | Config(_) => (m, t)
      }
    | DeleteSlide =>
      switch (m.current.editors) {
      | Scratch(s) when List.length(s.scratchpads) > 1 =>
        let m = click(Test_Undo.apply(m, Editors(Scratch(DeleteSlide))));
        let next = slide_of(m);
        let text = Map.find_exn(t.texts, slide);
        (
          m,
          {
            ...Expected.step(~on=next, Deleted(slide, text, next), t),
            texts: Map.remove(t.texts, slide),
          },
        );
      | Scratch(_)
      | Documentation(_)
      | Tutorial(_)
      | Exercises(_)
      | Config(_) => (m, t)
      }
    | Toggle => (
        Test_Undo.apply(m, Globals(Set(SecondaryIcons))),
        Expected.step(~on=slide, Nothing, t),
      )
    | Undo =>
      navigated(
        "undo", Test_Undo.undo, t.undo, ~take=({ change, _ } as step, undo) =>
        switch (change) {
        | Text(slide, before, _) => {
            texts: set(slide, before, t),
            undo,
            redo: [step, ...t.redo],
          }
        | Deleted(slide, text, _) => {
            texts: set(slide, text, t),
            undo,
            redo: [
              {
                on: slide,
                change,
              },
              ...t.redo,
            ],
          }
        | Added(from, added) => {
            texts: Map.remove(t.texts, added),
            undo,
            redo: [
              {
                on: from,
                change,
              },
              ...t.redo,
            ],
          }
        | Nothing => {
            ...t,
            undo,
            redo: [step, ...t.redo],
          }
        }
      )
    | Redo =>
      navigated(
        "redo", Test_Undo.redo, t.redo, ~take=({ change, _ } as step, redo) =>
        switch (change) {
        | Text(slide, _, after) => {
            texts: set(slide, after, t),
            undo: [step, ...t.undo],
            redo,
          }
        | Deleted(slide, _, next) => {
            texts: Map.remove(t.texts, slide),
            undo: [
              {
                on: next,
                change,
              },
              ...t.undo,
            ],
            redo,
          }
        | Added(_, added) => {
            texts: set(added, Lazy.force(blank), t),
            undo: [
              {
                on: added,
                change,
              },
              ...t.undo,
            ],
            redo,
          }
        | Nothing => {
            ...t,
            undo: [step, ...t.undo],
            redo,
          }
        }
      )
    | Save =>
      save(m);
      (m, t);
    /* The page is saved as it is left (Main). */
    | Reload =>
      save(m);
      (
        click(History.Model.load()),
        {
          ...t,
          undo: [],
          redo: [],
        },
      );
    };
  (m, expect_text(~what=show_op(op), t, m));
};

/* Every question of the page is answered with yes. */
let confirming = (f: unit => 'a): 'a =>
  FakePage.with_props(
    FakePage.window,
    [("confirm", FakePage.Js.(Unsafe.inject(wrap_callback(_ => _true))))],
    f,
  );

/* Leave the mode switches and saves real, but keep the two documents small. */
let short_docs = () =>
  List.iteri(List.take(snd(Editors.Store.doc_defaults()), 2), ~f=(i, name) =>
    TestStore.save_code_slide("doc", name, Int.to_string(i))
  );

let holds = (places: list(place), ops: list(op)): bool =>
  Test_Undo.with_store(() =>
    confirming(() => {
      short_docs();
      let run_op = run_op(~places);
      let start = Test_Undo.mk_model();
      let start = go(start, Scratchpad(0));
      let two = Test_Undo.apply(start, Editors(Scratch(AddSlide)));
      let start =
        go(
          {
            ...two,
            undo_stack: [],
            tail: None,
          },
          Scratchpad(0),
        );
      let state = (
        start,
        expect_text(~what="the start", Expected.init, start),
      );
      let state = List.fold(ops, ~init=state, ~f=run_op);
      /* and every slide, once more */
      let _ =
        List.foldi(places, ~init=state, ~f=(i, state, _) =>
          run_op(state, Go(i))
        );
      true;
    })
  );

let arb_ops = (n: int): QCheck.arbitrary(list(op)) => {
  open QCheck.Gen;
  let op =
    oneof_weighted([
      (6, map(s => Type(s), oneof_list(["a", "bc", "1", "xyz"]))),
      (1, return(Erase)),
      (4, map(i => Go(i), int_range(0, 1))),
      (3, map(i => Go(i), int_range(2, n - 1))),
      (1, return(AddSlide)),
      (1, return(DeleteSlide)),
      (1, return(Toggle)),
      (7, return(Undo)),
      (6, return(Redo)),
      (2, return(Save)),
      (1, return(Reload)),
    ]);
  QCheck.make(
    ~print=ops => String.concat(~sep="; ", List.map(ops, ~f=show_op)),
    ~shrink=QCheck.Shrink.list,
    list_size(int_range(5, 40), op),
  );
};

/* Check every place again at the end, including ones left before autosave. */
let stored_text = ops => holds(Lazy.force(quick_places), ops);
let all_modes = ops => holds(Lazy.force(all_places), ops);

/* Type, leave, undo and redo there, come back. */
let refused_elsewhere =
    (~speed=`Quick, name: string, away: History.Model.t => History.Model.t) =>
  test_case(
    name,
    speed,
    () => {
      short_docs();
      let empty = Test_Undo.mk_model();
      let typed =
        Test_Undo.apply(empty, Test_Undo.insert("a"))
        |> Test_Undo.apply_soon(_, Test_Undo.insert("b"))
        |> Test_Undo.apply_soon(_, Test_Undo.insert("c"));
      let save = m => {
        save(m);
        m;
      };
      let refused = (what, m, a) =>
        check(bool, what, true, Option.is_none(try_(m, a)));
      let elsewhere = save(away(save(typed)));
      refused("undo refused", elsewhere, Test_Undo.undo);
      refused("no redo created", save(elsewhere), Test_Undo.redo);
      ignore(save(elsewhere));
      let back = save(go(elsewhere, Scratchpad(0)));
      check(string, "nothing lost", text_of(typed), text_of(back));
      let undone = save(Test_Undo.apply(back, Test_Undo.undo));
      check(string, "undone here", text_of(empty), text_of(undone));
      let elsewhere = save(away(undone));
      refused("redo refused", elsewhere, Test_Undo.redo);
      let back = save(go(elsewhere, Scratchpad(0)));
      check(
        string,
        "redone here",
        text_of(typed),
        text_of(Test_Undo.apply(back, Test_Undo.redo)),
      );
    },
  );

let tests = (
  "UndoPlaces",
  Test_Undo.with_stores(
    [
      refused_elsewhere("undo and redo are refused in another mode", m =>
        go(m, Doc(0))
      ),
      refused_elsewhere(~speed=`Slow, "and on a configuration page", m =>
        go(m, Setting(ColorScheme))
      ),
      refused_elsewhere(
        ~speed=`Slow, "and in a Probes lesson, which sets Auto Probe", m =>
        go(m, Lesson(Lazy.force(probes_lesson)))
      ),
      test_case(
        "and on another scratchpad",
        `Quick,
        () => {
          let two =
            Test_Undo.apply(
              Test_Undo.mk_model(),
              Editors(Scratch(AddSlide)),
            );
          let typed = Test_Undo.apply(two, Test_Undo.insert("a"));
          let elsewhere = go(typed, Scratchpad(0));
          check(
            bool,
            "refused",
            true,
            Option.is_none(try_(elsewhere, Test_Undo.undo)),
          );
          let back = go(elsewhere, Scratchpad(1));
          check(
            string,
            "undone there",
            text_of(two),
            text_of(Test_Undo.apply(back, Test_Undo.undo)),
          );
        },
      ),
      test_case(
        "a slide is saved as it is left",
        `Quick,
        () => {
          short_docs();
          /* no autosave in between */
          let typed =
            Test_Undo.apply(Test_Undo.mk_model(), Test_Undo.insert("a"));
          let back = go(go(typed, Doc(0)), Scratchpad(0));
          check(string, "kept", text_of(typed), text_of(back));
        },
      ),
      test_case(
        "opening a Probes lesson is no step and keeps what can be redone",
        `Slow,
        () => {
          let scheduled = ref([]);
          let act = (m, a) =>
            History.Update.update(
              ~import_log=_ => (),
              ~get_log_and=_ => (),
              ~schedule_action=a => scheduled := scheduled^ @ [a],
              ~now=0.,
              a,
              m,
            ).
              model;
          let m =
            Test_Undo.apply(Test_Undo.mk_model(), Test_Undo.insert("a"));
          let m = Test_Undo.apply(m, Test_Undo.undo);
          let m = act(m, Editors(SwitchMode(Tutorial)));
          let m =
            act(
              m,
              Editors(Tutorial(SwitchExercise(Lazy.force(probes_lesson)))),
            );
          check(bool, "Auto Probe is set", false, List.is_empty(scheduled^));
          let actions = scheduled^;
          let m = List.fold(actions, ~init=m, ~f=act);
          check(int, "no step", 0, Test_Undo.undo_len(m));
          check(int, "redo kept", 1, Test_Undo.redo_len(m));
          /* leave the folder, as its settings are kept in a ref */
          ignore(act(m, Editors(SwitchMode(Scratch))));
        },
      ),
      /* The slide left by the second undo was saved with the text that the first
         one took back, and is loaded again on return. Deleting the first slide
         leaves the index as it was. */
      test_case("undoing a deletion saves the slide it leaves", `Quick, () =>
        List.iter([(1, 0), (0, 1)], ~f=((deleted, other)) =>
          check(
            bool,
            "holds",
            true,
            holds(
              List.take(Lazy.force(quick_places), 2),
              [
                Go(deleted),
                Reload,
                DeleteSlide,
                Type("a"),
                Save,
                Undo,
                Undo,
                Go(other),
              ],
            ),
          )
        )
      ),
    ]
    @ QuickAndSlow.law(
        ~quick=1,
        ~count=30,
        "no order of typing, switching, undo, redo and saving loses text",
        arb_ops(List.length(Lazy.force(quick_places))),
        stored_text,
      )
    @ QuickAndSlow.law(
        ~count=10,
        ~parts=5,
        "undo and redo preserve the text in every mode",
        arb_ops(List.length(Lazy.force(all_places))),
        all_modes,
      ),
  ),
);
