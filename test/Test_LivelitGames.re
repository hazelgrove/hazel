open Alcotest;
open Haz3lcore;
open Language;

/* Pinball and Gnome Dig, the two games whose state is foreign data: init
   is foreign_new, update is a JS computation that reads the state with
   foreign_get, steps it with a pure step_state and writes it with
   foreign_set, and view reads the state with foreign_get. Each program
   must check with no errors; each game's definition must run, as the
   editor runs it (UserLivelitEval), and its init store a state; a few
   updates must run, the store changing at each; and the view must draw. */

module F = IdTagged.FreshGrammar.Exp;
module T = IdTagged.FreshGrammar.Typ;

/* A program of the corpus, found where the corpus is
   (Test_MenhirCorpus.corpus_roots). */
let read = (file: string): string => {
  let paths =
    List.map(Test_MenhirCorpus.corpus_roots, ~f=root =>
      root ++ "/docs/livelits/" ++ file
    );
  let path =
    List.find(paths, ~f=Stdlib.Sys.file_exists)
    |> Option.value(~default=List.hd_exn(paths));
  In_channel.read_all(path);
};

/* The program's term, with `^name` bound, and the id of the body of the
   definition's let, where the livelit is in the ctx. */
let term = (text: string, ~name: string): (Exp.t, Util.Id.t) => {
  let parsed =
    switch (
      FastParse.parsed_of_text(
        ~materialize=Triggers.invoked_projector,
        ~collect_refractors=true,
        ~root=Exp,
        ParsedCorpus.normalize(text),
      )
    ) {
    | Ok({ segment, _ }) =>
      MakeTerm.from_zip_for_sem(Zipper.unzip(segment), ~root=Exp).term
    | Error(why) => fail("the program does not read at once: " ++ why)
    };
  let body = ref(None);
  let f_exp = (continue, e: Exp.t): Exp.t => {
    switch (e.term) {
    | Let({ term: Var(x), _ }, _, b) when String.equal(x, "^" ++ name) =>
      body := Some(Exp.rep_id(b))
    | _ => ()
    };
    continue(e);
  };
  let term = TermBase.Exp.map_term(~f_exp, parsed);
  switch (body^) {
  | Some(id) => (term, id)
  | None => fail("no definition of ^" ++ name)
  };
};

let errors = (text: string, ~name: string): list(string) =>
  ErrorPrint.all(
    Test_Statics_Prelude.statics_unchecked(fst(term(text, ~name))),
  )
  |> List.dedup_and_sort(~compare=String.compare);

let program_checks = (file, ~name, ()) =>
  check(list(string), file ++ " checks", [], errors(read(file), ~name));

let require_ok = result =>
  switch (result) {
  | Ok(x) => x
  | Error(why) => fail(why)
  };

/* The definition's value, run as the editor runs it, from the statics of
   the program at the body of the definition's let, and its Action type. */
let definition = (text: string, name: string) => {
  let (term, body) = term(text, ~name);
  let statics = Test_Statics_Prelude.statics_unchecked(term);
  let ctx =
    switch (Statics.Map.lookup_exp(body, statics)) {
    | Some(info: Info.exp) => info.ctx
    | None => fail("no statics at the definition's body")
    };
  switch (Ctx.lookup_livelit(ctx, name)) {
  | Some({ impl: Defined(Some(def)), id, action_t, _ }) =>
    switch (
      UserLivelitEval.definition(
        ~statics_at=id => Statics.Map.lookup(id, statics),
        ~binder=id,
        def,
      )
    ) {
    | Ok(value) =>
      let closed =
        UserLivelitEval.closed_definition(
          ~statics_at=i => Statics.Map.lookup(i, statics),
          ~binder=id,
          def,
        )
        |> require_ok;
      let compiled =
        HazelJitValue.view_of_def(~env=Builtins.env_init, closed)
        |> require_ok;
      (value, action_t, compiled);
    | Error(e) => fail(name ++ "'s definition did not run: " ++ e)
    }
  | Some({ impl: Defined(None) | Builtin(_), _ })
  | None => fail("no defined livelit " ++ name)
  };
};

/* An action, a constructor of the game's Action, given that type, typed
   as the editor's are. A constructor with no type is cast to Action where
   update takes it, and a case cannot see through that cast: the update
   was left a case, unrun, which the store kept and the next update
   wrapped again. */
let action =
    (name: string, arg: option((Exp.t, Typ.t)), action_t: Typ.t): Exp.t =>
  switch (arg) {
  | None => F.constructor(name, Some(Some(action_t)))
  | Some((a, t)) =>
    F.ap(
      Operators.Forward,
      F.constructor(name, Some(Some(T.arrow(t, action_t)))),
      a,
    )
  };

let ref_id = (model: Exp.t): string =>
  switch (UserLivelitEval.of_foreign_ref(model)) {
  | Some((id, _)) => id
  | None => fail("the model is not a ForeignRef: " ++ Exp.show(model))
  };

let field = (v, name) =>
  Test_Evaluator_Prelude.evaluate(
    F.dot(v, IdTagged.FreshGrammar.Label.label(name)),
  );
let apply = (f, x) =>
  Test_Evaluator_Prelude.evaluate(F.ap(Operators.Forward, f, x));

/* Read the same projection as the program, using the state after the
   actions rather than the initial snapshot inside the foreign ref. */
let check_query = (name, value, model, id) => {
  let expanded = apply(field(value, "expand"), model);
  let pinball = String.equal(name, "pinball");
  let query = pinball ? apply(expanded, F.float(2.)) : expanded;
  check(
    string,
    "query watches this game",
    id,
    ref_id(field(query, "foreign_ref")),
  );
  check(
    Test_Evaluator_Prelude.dhexp_typ,
    "query period",
    F.float(2.),
    field(query, "period"),
  );
  let state = ForeignStore.find(id) |> Option.value_exn;
  let result = apply(field(query, "project"), state);
  let current = pinball ? field(result, "current") : result;
  let expect = (key, x) =>
    check(
      Test_Evaluator_Prelude.dhexp_typ,
      key,
      F.float(x),
      field(current, key),
    );
  expect("score", 0.);
  if (pinball) {
    expect("balls", 3.);
    expect("games", 0.);
    check(
      Test_Evaluator_Prelude.dhexp_typ,
      "history",
      field(field(state, "log"), "history"),
      field(result, "history"),
    );
  } else {
    expect("lives", 3.);
    expect("level", 0.);
  };
};

let history = () => {
  let (value, action_t, _) =
    definition(read("pinball-aside.hz"), "history");
  let (model, _) = UserLivelitEval.init_effects(value) |> require_ok;
  let zone = ref_id(field(model, "zone"));
  let check_zone = expected => {
    let current = ForeignStore.find(zone) |> Option.value_exn;
    check(
      option(string),
      "stored zone",
      Some(expected),
      Option.map(HazelDOM.constructor_of(current), ~f=fst),
    );
  };
  check_zone("Boulder");
  let (rows, _) =
    UserLivelitEval.of_splice_ref(field(model, "rows")) |> Option.value_exn;
  let called = ref(false);
  let handlers: UserLivelitEval.view_handlers = {
    eval_splice: r => {
      let (id, _) = UserLivelitEval.of_splice_ref(r) |> Option.value_exn;
      check(string, "reads the rows splice", rows, id);
      called := true;
      let ctr = (name, arg) =>
        F.ap(Operators.Forward, F.constructor(name, None), arg);
      Ok(
        ctr(
          "Some",
          ctr(
            "Val",
            Test_Evaluator_Prelude.parse_and_evaluate(
              {|[(start_ms = 65000., simulated = true, board = "Test board", seconds = 2., score = 123.), (start_ms = 1704067200000., simulated = false, board = "UTC board", seconds = 5., score = 2.)]|},
            ),
          ),
        ),
      );
    },
    editor: (_, _) => Error("unexpected editor"),
    result_view: (_, _) => Error("unexpected result view"),
  };
  let check_rows = (model, calendar) => {
    called := false;
    let html =
      UserLivelitEval.view(~handlers, ~use=Util.Id.mk(), value, model)
      |> require_ok;
    check(bool, "requested rows", true, called^);
    let drawn = Test_HazelDOM.draw(html);
    List.iter(["Test board", "Sim +1:05", calendar], ~f=substring =>
      check(bool, substring, true, String.is_substring(drawn, ~substring))
    );
    check(
      bool,
      "no invalid cells",
      false,
      String.is_substring(drawn, ~substring="hazel-dom-error"),
    );
  };
  check_rows(model, "2023-12-31 17:00 MST");
  List.iter(
    [
      ("AnnArbor", "2023-12-31 19:00 EST"),
      ("California", "2023-12-31 16:00 PST"),
      ("Cambridge", "2024-01-01 00:00 GMT"),
    ],
    ~f=((name, calendar)) => {
      let (updated, _) =
        UserLivelitEval.update_effects(
          value,
          model,
          action(name, None, action_t),
        )
        |> require_ok;
      check(
        string,
        "zone reference survives update",
        zone,
        ref_id(field(updated, "zone")),
      );
      check_zone(name);
      check_rows(updated, calendar);
    },
  );
};

/* Put the last ball below the drain. Both normal play and Make History
   then finish deterministically without playing thousands of frames. */
let check_finished_game = (value, model, id, action_t) => {
  let state = () => ForeignStore.find(id) |> Option.value_exn;
  let change = (v, key, f) =>
    switch (Exp.term_of(v)) {
    | Tuple(items) =>
      F.tuple_entries(
        List.map(items, ~f=e =>
          switch (TupleEntry.label_status(e)) {
          | Named(k) when String.equal(k, key) => TupleEntry.map(f, e)
          | Named(_)
          | NoLabel
          | UnknownLabel => e
          }
        ),
      )
    /* Only tuples have named entries to edit. */
    | _ => fail("expected record containing " ++ key)
    };
  let drain = () => {
    let updated =
      change(state(), "play", play =>
        switch (Exp.term_of(play)) {
        | Ap(Forward, c, { term: Tuple([board, game]), _ }) =>
          F.ap(
            Forward,
            c,
            F.tuple_entries([
              board,
              TupleEntry.map(
                g =>
                  change(change(g, "balls", _ => F.float(1.)), "y", _ =>
                    F.float(2000000.)
                  ),
                game,
              ),
            ]),
          )
        /* Only Playing(board, game) has a ball to drain. */
        | _ => fail("expected a running game")
        }
      );
    ForeignStore.set(id, updated);
  };
  /* A new row contains whole Floats with no previous store values
     to supply their types. Exercise the editor's interpreter path. */
  let send = a =>
    ignore(UserLivelitEval.update_effects(value, model, a) |> require_ok);
  let frame = () =>
    send(action("Frames", Some((F.float(1.), T.float())), action_t));
  let rows = () => field(field(state(), "log"), "history");
  let count = n =>
    switch (Exp.term_of(rows())) {
    | ListLit((items, _)) =>
      check(int, "finished games", n, List.length(items))
    /* The stored history is an evaluated list, so its length is known. */
    | _ => fail("expected history list")
    };
  let newest_is_simulated = expected =>
    switch (Exp.term_of(rows())) {
    | ListLit(([first, ..._], _)) =>
      check(
        Test_Evaluator_Prelude.dhexp_typ,
        "start time base",
        F.bool(expected),
        field(first, "simulated"),
      )
    /* The row is available only after the update has logged a finish. */
    | _ => fail("expected a finished game")
    };
  drain();
  frame();
  count(1);
  newest_is_simulated(false);
  let first = rows();
  send(action("History", None, action_t));
  frame();
  check(
    Test_Evaluator_Prelude.dhexp_typ,
    "finished game logged once",
    first,
    rows(),
  );
  check(
    Test_Evaluator_Prelude.dhexp_typ,
    "next board",
    F.float(1.),
    field(state(), "board"),
  );
  frame();
  drain();
  frame();
  count(2);
  newest_is_simulated(true);
  frame();
  send(action("NewGame", Some((F.float(0.), T.float())), action_t));
  count(3);
  newest_is_simulated(true);
};

/* The first robot launch creates a strike. Its fading lines require
   opacity formatting that the resting board never evaluates. */
let check_strike = (value, action_t, compiled) => {
  let (model, _) = UserLivelitEval.init_effects(value) |> require_ok;
  let send = a =>
    ignore(
      HazelJitValue.with_budget(() =>
        HazelJitValue.call_update(compiled, model, a)
      )
      |> require_ok,
    );
  let frames = n =>
    send(action("Frames", Some((F.float(n), T.float())), action_t));
  frames(1.);
  send(action("Robot", None, action_t));
  frames(1.);
  let state = ForeignStore.find(ref_id(model)) |> Option.value_exn;
  switch (Exp.term_of(field(state, "strikes"))) {
  | ListLit(([_, ..._], _)) => ()
  /* A resting board would leave the opacity path untested. */
  | _ => fail("expected a visible strike")
  };
  switch (
    HazelJitValue.with_budget(() =>
      HazelJitValue.call_view_why(compiled, model)
    )
  ) {
  | Ok(_) => ()
  | Error(Model(why) | Call(why)) => fail("drawing the strike: " ++ why)
  };
};

/* Clicking Step transfers focus to a button. Its keyup bubbles to
   the game container, bypassing the ground where the key went down. */
let check_dig_release = (html, compiled, model, id) => {
  let fields =
    List.Assoc.add(
      Test_HazelDOM.event_fields,
      ~equal=String.equal,
      "key",
      Test_HazelDOM.Js.Unsafe.inject(Test_HazelDOM.Js.string("ArrowDown")),
    );
  let direction = () =>
    field(ForeignStore.find(id) |> Option.value_exn, "dir");
  check(
    Test_Evaluator_Prelude.dhexp_typ,
    "moving down",
    F.float(2.),
    direction(),
  );
  let (sent, _) =
    Test_HazelDOM.fire(html, (node, extra) =>
      Test_HazelDOM.H.trigger(
        node,
        ~event_name="onkeyup",
        ~extra_fields=extra @ fields,
      )
    );
  let release = List.hd_exn(sent);
  ignore(
    HazelJitValue.with_budget(() =>
      HazelJitValue.call_update(compiled, model, release)
    )
    |> require_ok,
  );
  check(
    Test_Evaluator_Prelude.dhexp_typ,
    "release over Step clears the direction",
    F.float(4.),
    direction(),
  );
};

/* Run init, then each action's update in order (each must change what
   the store holds under init's ref, and answer that ref), then the view. */
let play = (~file: string, ~name: string, ~actions, ()) => {
  let (value, action_t, compiled) = definition(read(file), name);
  let model =
    switch (UserLivelitEval.init_effects(value)) {
    | Ok((model, _)) => model
    | Error(e) => fail(name ++ "'s init did not run: " ++ e)
    };
  let id = ref_id(model);
  check(
    bool,
    "init stored a state",
    true,
    Option.is_some(ForeignStore.find(id)),
  );
  /* Reopen the program without the transient store. The first compiled
     update has only the initializer carried in the reference. */
  Test_LivelitProj.forget_foreign([id]);
  List.iter(
    actions,
    ~f=((label, a)) => {
      let a = a(action_t);
      let before = ForeignStore.find(id);
      switch (
        HazelJitValue.with_budget(() =>
          HazelJitValue.call_update(compiled, model, a)
        )
      ) {
      | Error(e) => fail("update " ++ label ++ ": " ++ e)
      | Ok(answer) =>
        check(
          string,
          "update " ++ label ++ " answers the ref",
          id,
          ref_id(answer),
        )
      };
      check(
        bool,
        "update " ++ label ++ " changes the store",
        false,
        Option.equal(Exp.fast_equal, before, ForeignStore.find(id)),
      );
    },
  );
  check_query(name, value, model, id);
  let js =
    switch (
      HazelJitValue.with_budget(() =>
        HazelJitValue.call_view_why(compiled, model)
      )
    ) {
    | Ok(x) => x
    | Error(Model(why) | Call(why)) => fail(why)
    };
  let cmd = HazelJitValue.answer_of(compiled, js) |> require_ok;
  switch (UserLivelitEval.view_of_command(cmd)) {
  | Error(e) => fail("the view did not run: " ++ e)
  | Ok(h) =>
    check(
      bool,
      "the view draws a div",
      true,
      switch (HazelDOM.constructor_of(h)) {
      | Some(("Div", _)) => true
      | _ => false
      },
    );
    if (String.equal(name, "dig")) {
      check_dig_release(h, compiled, model, id);
    };
  };
  if (String.equal(name, "pinball")) {
    check_finished_game(value, model, id, action_t);
    check_strike(value, action_t, compiled);
  };
};

let tests = (
  "LivelitGames",
  [
    test_case("Pinball history reads the zone and rows", `Quick, history),
    test_case(
      "Pinball: the program checks",
      `Quick,
      program_checks("pinball-aside.hz", ~name="pinball"),
    ),
    test_case(
      "Gnome Dig: the program checks",
      `Quick,
      program_checks("gnome-dig-aside.hz", ~name="dig"),
    ),
    /* Call the compiled paths directly. Interpreting these workloads
       exceeds the editor limits, and fallback must fail this test. */
    test_case(
      "Gnome Dig: init stores a state, updates change it, and the view draws",
      `Quick,
      play(
        ~file="gnome-dig-aside.hz",
        ~name="dig",
        ~actions=[
          (
            "NewGame(7.)",
            action("NewGame", Some((F.float(7.), T.float()))),
          ),
          (
            "KeyDown(\"ArrowDown\")",
            action("KeyDown", Some((F.string("ArrowDown"), T.string()))),
          ),
          (
            "Frames(10.)",
            action("Frames", Some((F.float(10.), T.float()))),
          ),
        ],
      ),
    ),
    /* Pinball's definition builds no board (a game builds its own), so it
       runs within the 100,000 steps the editor allows a livelit
       (UserLivelitEval.step_limit): past them, definition fails. */
    test_case(
      "Pinball: init stores a state, updates change it, and the view draws",
      `Quick,
      play(
        ~file="pinball-aside.hz",
        ~name="pinball",
        ~actions=[
          (
            "Tick(1000.)",
            action("Tick", Some((F.float(1000.), T.float()))),
          ),
          (
            "Frames(10.)",
            action("Frames", Some((F.float(10.), T.float()))),
          ),
          (
            "KeyDown(\"ArrowLeft\")",
            action("KeyDown", Some((F.string("ArrowLeft"), T.string()))),
          ),
        ],
      ),
    ),
  ],
);
