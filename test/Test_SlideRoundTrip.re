open Web;
open Haz3lcore;

/* Observe the live zipper, including its projectors and refractors. Text
   alone would miss falling back to parsing the backup and losing their ids.
   The chat must still belong to this slide. The result view is a per-cell setting. Calculated results are transient. */
let observe = (slide: Slide.t) =>
  switch (slide.dormant, slide.kind) {
  | (false, Code({ editor, agent })) => (
      agent.chat_system.current,
      CellEditor.Model.to_string(editor),
      Zipper.sexp_of_t(editor.editor.editor.state.zipper),
      switch (editor.result.display) {
      | Stepper(_) => true
      | Evaluation(_) => false
      },
    )
  | (false, Drv(_))
  | (true, Code(_) | Drv(_)) => Alcotest.fail("expected an open code slide")
  };

let make_slide = (i, (source, stepper, n)) => {
  let name = "Group " ++ Int.to_string(n) ++ " / " ++ Int.to_string(i);
  let cell =
    PersistentZipper.parse_text(~source=name, ~root=Exp, source)
    |> Option.value_exn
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
  Slide.mk_code(~name, ~editor, ());
};

let round_trip = (((documentation, line_numbers, index), (first, rest))) => {
  let settings = {
    ...Settings.Model.init,
    line_numbers,
  };
  let prefix = documentation ? "doc" : "scratch";
  let slides = List.mapi([first, ...rest], ~f=make_slide);
  let current = index mod List.length(slides);
  let deck: SlideDeck.t = {
    current,
    slides,
  };
  let save = current => {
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
  /* Each slide has been on screen and saved, the selected one last. */
  List.iteri(slides, ~f=(i, _) =>
    if (i != current) {
      save(i);
    }
  );
  save(current);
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
      slides,
      ~f=(i, expected) => {
        let opened =
          SlideStore.hydrate_current(
            ~settings=settings.core,
            prefix,
            {
              ...loaded,
              current: i,
            },
          );
        let actual = SlideDeck.current(opened);
        if (!Poly.equal(observe(expected), observe(actual))) {
          QCheck.Test.fail_report("changed slide " ++ expected.name);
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
    SlideStore.export_all(prefix, ~default_current=0, ~default_names=[]);
  HazelDB.kv_clear();
  SlideStore.import_all(prefix, data);
  check(
    SlideStore.load_all(
      prefix,
      ~settings=settings.core,
      ~default_current=0,
      ~default_names=[],
    ),
  );
  true;
};

/* Keep the deck nonempty even when the list shrinks to nothing. */
let program =
  QCheck.(triple(QCheck_Util.arb_editor_source(3), bool, int_bound(9)));

let tests = (
  "SlideRoundTrip",
  QuickAndSlow.law(
    ~quick=3,
    ~count=80,
    "save, reload and transfer a deck without changing its programs or settings",
    QCheck.(
      pair(
        triple(bool, bool, int_bound(5)),
        pair(program, list_size(Gen.int_bound(2), program)),
      )
    ),
    sample => {
      HazelDB.kv_clear();
      Exn.protect(~f=() => round_trip(sample), ~finally=HazelDB.kv_clear);
    },
  ),
);
