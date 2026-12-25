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
   parsed whenever it is opened, so only its text stays the same. */
let observe = (~built_in, slide: Slide.t): Sexplib.Sexp.t =>
  switch (slide.dormant, slide.kind) {
  | (true, Code(_) | Drv(_)) => Alcotest.fail("expected an open slide")
  | (false, Code({ editor, agent: _ })) when built_in =>
    Atom(CellEditor.Model.to_string(editor))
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

let make_slide = (~settings, i, { folder, contents }): Slide.t => {
  let name = "Group " ++ Int.to_string(folder) ++ " / " ++ Int.to_string(i);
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
  | BuiltIn({ derivation }) =>
    let names =
      derivation
        ? Init.documentation_drv_slide_names()
        : List.map(Init.documentation_slides, ~f=fst);
    Slide.dormant_code(List.nth_exn(names, i));
  };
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
  let prefix = documentation ? "doc" : "scratch";
  let samples = [first, ...rest];
  let slides = List.mapi(samples, ~f=make_slide(~settings=settings.core));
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
  /* Each slide has been on screen and saved, the selected one last. Saving
     passes over the built-in ones, which were not opened. */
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
      List.zip_exn(samples, slides),
      ~f=(i, (sample, slide)) => {
        let opened =
          SlideStore.hydrate_current(
            ~settings=settings.core,
            prefix,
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
  map2(
    (folder, contents) =>
      {
        folder,
        contents,
      },
    int_bound(9),
    oneof_weighted([(3, program), (1, derivation), (1, built_in)]),
  );
};

let print = ({ folder, contents }) =>
  Printf.sprintf(
    "in group %d: %s",
    folder,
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
    },
  );

/* Keep the deck nonempty even when the list shrinks to nothing. */
let slide = QCheck.make(~print, sample);

let tests = (
  "SlideRoundTrip",
  QuickAndSlow.law(
    ~quick=3,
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
  ),
);
