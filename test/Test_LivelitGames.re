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

/* Menhir, and so FastParse, does not yet read `let ^name = { ... }`, and
   the editor's fallback, typing the text, is quadratic in its length and
   runs past the timeout on programs this long. So each definition's
   binder is read as a stand-in variable and put back as the editor's term
   has it, the pattern `Var("^name")` (MakeTerm). */
let stand_in = "livelit_binder_";

/* The program's term, with `^name` bound, and the id of the body of the
   definition's let, where the livelit is in the ctx. */
let term = (text: string, ~name: string): (Exp.t, Util.Id.t) => {
  let text =
    String.substr_replace_all(
      text,
      ~pattern="let ^",
      ~with_="let " ++ stand_in,
    );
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
    | Let({ term: Var(x), _ }, _, b) when String.equal(x, stand_in ++ name) =>
      body := Some(Exp.rep_id(b))
    | _ => ()
    };
    continue(e);
  };
  let f_pat = (continue, p: Pat.t): Pat.t =>
    switch (p.term) {
    | Var(x) when String.is_prefix(x, ~prefix=stand_in) => {
        ...p,
        term: Var("^" ++ String.chop_prefix_exn(x, ~prefix=stand_in)),
      }
    | _ => continue(p)
    };
  let term = TermBase.Exp.map_term(~f_exp, ~f_pat, parsed);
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

/* The definition's value, run as the editor runs it, from the statics of
   the program at the body of the definition's let, and its Action type. */
let definition = (text: string, name: string): (Exp.t, Typ.t) => {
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
    | Ok(value) => (value, action_t)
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

/* Run init, then each action's update in order (each must change what
   the store holds under init's ref, and answer that ref), then the view. */
let play = (~file: string, ~name: string, ~actions, ()) => {
  let (value, action_t) = definition(read(file), name);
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
      let a = a(action_t);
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
      program_checks("pinball-aside.hz", ~name="pinball"),
    ),
    test_case(
      "Gnome Dig: the program checks",
      `Quick,
      program_checks("gnome-dig-aside.hz", ~name="dig"),
    ),
    /* Measured with no limit (CI, 2026-12-27): Gnome Dig's NewGame(7.)
       takes 21,754,530 steps and its Frames(10.) 1,984,572; Pinball's
       Frames(10.) 2,647,243. Past an update's 1,000,000
       (UserLivelitEval.update_step_limit), and both views past the
       100,000 a view is allowed. These runs are in the full tests until
       the limits are decided (3446). */
    test_case(
      "Gnome Dig: init stores a state, updates change it, and the view draws",
      `Slow,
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
      `Slow,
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
