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
   the program at the body of the definition's let. */
let definition = (text: string, name: string): Exp.t => {
  let (term, body) = term(text, ~name);
  let statics = Test_Statics_Prelude.statics_unchecked(term);
  let ctx =
    switch (Statics.Map.lookup_exp(body, statics)) {
    | Some(info: Info.exp) => info.ctx
    | None => fail("no statics at the definition's body")
    };
  switch (Ctx.lookup_livelit(ctx, name)) {
  | Some({ impl: Defined(Some(def)), id, _ }) =>
    switch (
      UserLivelitEval.definition(
        ~statics_at=id => Statics.Map.lookup(id, statics),
        ~binder=id,
        def,
      )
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


/* BISECT SCAFFOLDING, to be removed. */
let rec shape = (e: Exp.t, d: int): string =>
  if (d <= 0) {
    "..";
  } else {
    switch (e.term) {
    | Tuple(es) =>
      "("
      ++ String.concat(
           ~sep=",",
           List.map(List.take(es, 8), ~f=en =>
             switch (en) {
             | Grammar.Labeled(_, _, v)
             | Unlabeled(v) => shape(v, d - 1)
             }
           ),
         )
      ++ ")"
    | ListLit((es, _)) => "[" ++ Int.to_string(List.length(es)) ++ "]"
    | Ap(_, f, a) => shape(f, d - 1) ++ "(" ++ shape(a, d - 1) ++ ")"
    | Constructor(n, _) => n
    | Closure(_, b) => "Closure<" ++ shape(b, d - 1) ++ ">"
    | Fun(_) => "fun"
    | FixF(_) => "fix"
    | Var(x) => "$" ++ x
    | Asc(i, _) => shape(i, d)
    | Parens(i) => shape(i, d)
    | Atom(_) => "a"
    | Dot(i, _) => shape(i, d - 1) ++ ".l"
    | Match(scrut, rules) =>
      "case<"
      ++ shape(scrut, d - 1)
      ++ " | "
      ++ Int.to_string(List.length(rules))
      ++ " rules>"
    | _ => "?" ++ Exp.show_cls(Exp.cls_of_term(e.term))
    };
  };

let stamp = (label, f) => {
  let t0 = Stdlib.Sys.time();
  Printf.eprintf("BISECT start %s\n%!", label);
  let r = f();
  Printf.eprintf(
    "BISECT done %s %.2fs\n%!",
    label,
    Stdlib.Sys.time() -. t0,
  );
  r;
};

let probe_parse = (file, ~name, ()) =>
  ignore(stamp(file ++ " parse", () => term(read(file), ~name)));

let probe_statics = (file, ~name, ()) => {
  let (t, _) = stamp(file ++ " parse", () => term(read(file), ~name));
  ignore(
    stamp(file ++ " statics", () =>
      Test_Statics_Prelude.statics_unchecked(t)
    ),
  );
};

let probe_play = (~file, ~name, ~upto, ~actions, ()) => {
  let value = stamp("definition", () => definition(read(file), name));
  if (upto >= 1) {
    let model =
      stamp("init", () =>
        switch (UserLivelitEval.init_effects(value)) {
        | Ok((model, _)) => model
        | Error(e) => fail(e)
        }
      );
    List.iteri(actions, ~f=(i, (label, a)) =>
      if (upto >= i + 2) {
        ignore(
          stamp("update " ++ label, () =>
            switch (UserLivelitEval.update_effects(value, model, a)) {
            | Ok(_) =>
              switch (UserLivelitEval.of_foreign_ref(model)) {
              | Some((id, _)) =>
                switch (ForeignStore.find(id)) {
                | Some(v) =>
                  Printf.eprintf(
                    "BISECT stored: %s\n%!",
                    shape(v, 9),
                  )
                | None => ()
                }
              | None => ()
              }
            | Error(e) => fail(e)
            }
          ),
        );
      }
    );
    if (upto >= List.length(actions) + 2) {
      ignore(
        stamp("view", () =>
          UserLivelitEval.view(~use=Util.Id.mk(), value, model)
        ),
      );
    };
  };
};

let dig_actions = [
  ("NewGame(7.)", action("NewGame", Some(F.float(7.)))),
  ("KeyDown(\"ArrowDown\")", action("KeyDown", Some(F.string("ArrowDown")))),
  ("Frames(10.)", action("Frames", Some(F.float(10.)))),
];

let probes =
  [
    test_case("P pinball parse", `Slow, probe_parse("pinball-aside.hz", ~name="pinball")),
    test_case("P pinball statics", `Slow, probe_statics("pinball-aside.hz", ~name="pinball")),
    test_case("P pinball errors", `Slow, () => ignore(stamp("errors", () => errors(read("pinball-aside.hz"), ~name="pinball")))),
    test_case("P dig statics", `Slow, probe_statics("gnome-dig-aside.hz", ~name="dig")),
  ]
  @ [
    test_case(
      "P pinball play",
      `Slow,
      probe_play(
        ~file="pinball-aside.hz",
        ~name="pinball",
        ~upto=5,
        ~actions=[
          ("Tick(1000.)", action("Tick", Some(F.float(1000.)))),
          ("Frames(10.)", action("Frames", Some(F.float(10.)))),
          ("KeyDown", action("KeyDown", Some(F.string("ArrowLeft")))),
        ],
      ),
    ),
  ]
  @ List.map([0, 1, 2, 3, 4, 5], ~f=upto =>
      test_case(
        "P dig play " ++ Int.to_string(upto),
        `Slow,
        probe_play(~file="gnome-dig-aside.hz", ~name="dig", ~upto, ~actions=dig_actions),
      )
    );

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
    test_case(
      "Gnome Dig: init stores a state, updates change it, and the view draws",
      `Quick,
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
      `Quick,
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
  ]
  @ probes,
);
