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

let read = (file: string): string => {
  let path =
    List.find(
      [
        "hazel-programs/docs/livelits/" ++ file,
        "../hazel-programs/docs/livelits/" ++ file,
        "../../../hazel-programs/docs/livelits/" ++ file,
      ],
      ~f=Stdlib.Sys.file_exists,
    )
    |> Option.value(~default="hazel-programs/docs/livelits/" ++ file);
  In_channel.read_all(path);
};

/* The program's term, read at once (FastParse), as a slide is. If it
   cannot be, this fails with why, and does not fall back on typing the
   text, which is quadratic in its length and runs past the timeout on a
   program this long. */
let term = (text: string): Exp.t =>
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

let errors = (text: string): list(string) =>
  ErrorPrint.all(Test_Statics_Prelude.statics_unchecked(term(text)))
  |> List.dedup_and_sort(~compare=String.compare);

let program_checks = (file, ()) =>
  check(list(string), file ++ " checks", [], errors(read(file)));

/* The definition's value, run as the editor runs it, from the statics at
   the program's first livelit use, which is the game's. */
let definition = (text: string, name: string): Exp.t => {
  let (_, info) = Test_LivelitProj.info_of_first_projector(text);
  switch (Ctx.lookup_livelit(Test_LivelitProj.exp_info(info).ctx, name)) {
  | Some({ impl: Defined(Some(def)), id, _ }) =>
    switch (
      UserLivelitEval.definition(~statics_at=info.statics_at, ~binder=id, def)
    ) {
    | Ok(value) => value
    | Error(e) => fail(name ++ "'s definition did not run: " ++ e)
    }
  | Some({ impl: Defined(None) | Builtin(_), _ })
  | None => fail("no defined livelit " ++ name)
  };
};

/* An action, a constructor of the game's Action. */
let action = (name: string, arg: option(Exp.t)): Exp.t =>
  switch (arg) {
  | None => F.constructor(name, None)
  | Some(a) => F.ap(Operators.Forward, F.constructor(name, None), a)
  };

let ref_id = (model: Exp.t): string =>
  switch (UserLivelitEval.of_foreign_ref(model)) {
  | Some((id, _)) => id
  | None => fail("the model is not a ForeignRef: " ++ Exp.show(model))
  };

/* Run init, then each action's update in order (each must change what
   the store holds under init's ref, and answer that ref), then the view. */
let play = (~file: string, ~name: string, ~actions, ()) => {
  let value = definition(read(file), name);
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
  List.iter(
    actions,
    ~f=((label, a)) => {
      let before = ForeignStore.find(id);
      switch (UserLivelitEval.update_effects(value, model, a)) {
      | Error(e) => fail("update " ++ label ++ ": " ++ e)
      | Ok((answer, _)) =>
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
  switch (UserLivelitEval.view(~use=Util.Id.mk(), value, model)) {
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
    )
  };
};

let tests = (
  "LivelitGames",
  [
    test_case(
      "Pinball: the program checks",
      `Quick,
      program_checks("pinball-aside.hz"),
    ),
    test_case(
      "Gnome Dig: the program checks",
      `Quick,
      program_checks("gnome-dig-aside.hz"),
    ),
    test_case(
      "Gnome Dig: init stores a state, updates change it, and the view draws",
      `Slow,
      play(
        ~file="gnome-dig-aside.hz",
        ~name="dig",
        ~actions=[
          ("NewGame(7.)", action("NewGame", Some(F.float(7.)))),
          (
            "KeyDown(\"ArrowDown\")",
            action("KeyDown", Some(F.string("ArrowDown"))),
          ),
          ("Frames(10.)", action("Frames", Some(F.float(10.)))),
        ],
      ),
    ),
    test_case(
      "Pinball: init stores a state, updates change it, and the view draws",
      `Slow,
      play(
        ~file="pinball-aside.hz",
        ~name="pinball",
        ~actions=[
          ("Tick(1000.)", action("Tick", Some(F.float(1000.)))),
          ("Frames(10.)", action("Frames", Some(F.float(10.)))),
          (
            "KeyDown(\"ArrowLeft\")",
            action("KeyDown", Some(F.string("ArrowLeft"))),
          ),
        ],
      ),
    ),
  ],
);
