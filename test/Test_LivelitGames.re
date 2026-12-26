open Alcotest;
open Haz3lcore;
open Language;

/* Pinball and Gnome Dig, the two games whose state is foreign data:
   init is foreign_new, update is foreign_get, a pure step_state and
   foreign_set, and view reads the state with foreign_get. Each slide
   must check with no errors; a few updates must run, the store changing
   at each; and the view must draw. The games are large, so each program
   is checked once and its commands are run from the one evaluation. */

let read = (file: string): string => {
  let path =
    List.find(
      [
        "hazel-programs/docs/livelits/" ++ file,
        "../../../hazel-programs/docs/livelits/" ++ file,
      ],
      ~f=Stdlib.Sys.file_exists,
    )
    |> Option.value(~default="hazel-programs/docs/livelits/" ++ file);
  In_channel.read_all(path);
};

let check_text = (source: string, text: string) =>
  switch (PersistentZipper.parse_text(~source, ~root=Exp, text)) {
  | None => fail(source ++ " did not parse")
  | Some(z) =>
    let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  };

/* The index of [sub] in [s] at or after [from]. */
let find_from = (s: string, sub: string, from: int): int => {
  let n = String.length(sub);
  let rec go = i =>
    if (i + n > String.length(s)) {
      fail("not found: " ++ sub);
    } else if (String.equal(String.sub(s, ~pos=i, ~len=n), sub)) {
      i;
    } else {
      go(i + 1);
    };
  go(from);
};

/* The slide's text through the game's definition (its `} in`), and the
   state literal its use starts from: the use is
   `^^livelit(^name(ForeignRef("id", STATE)))) in`. */
let parts = (text: string, ~name: string, ~use: string) => {
  let def = find_from(text, "let ^" ++ name ++ " = {", 0);
  let close = find_from(text, "\n} in\n", def) + String.length("\n} in\n");
  let u = find_from(text, use, close);
  let start = find_from(text, "\", ", u) + 3;
  let stop = find_from(text, ")))) in", start) + 1;
  (
    String.sub(text, ~pos=0, ~len=close),
    String.sub(text, ~pos=start, ~len=stop - start),
  );
};

let glimpse = (s: string) =>
  String.length(s) > 300 ? String.sub(s, ~pos=0, ~len=300) : s;

/* A command as the evaluator leaves it, evaluated again whole. */
let whole = (d: Exp.t): Exp.t =>
  switch (Haz3lcore.MvuShape.safe_evaluate(d)) {
  | Ok(v) => v
  | Error(e) => fail("the command did not evaluate: " ++ e)
  };

/* Run a command as it is, or else evaluated whole, as the editor does. */
let run_update = d =>
  switch (Haz3lcore.UpdateCmdRunner.run(d)) {
  | Ok(_) as ok => ok
  | Error(_) => Haz3lcore.UpdateCmdRunner.run(whole(d))
  };
let run_view = d =>
  switch (Haz3lcore.ViewCmdRunner.run(d)) {
  | Ok(_) as ok => ok
  | Error(_) => Haz3lcore.ViewCmdRunner.run(whole(d))
  };

/* Each mark's message, with a glimpse of the term it is on. */
let errors = (m: Statics.Map.t): list(string) => {
  Id.Map.fold(m, ~init=[], ~f=(~key as _, ~data as info, acc) =>
    switch (Info.marks_of(info)) {
    | [] => acc
    | marks =>
      let at =
        switch ((info: Info.t)) {
        | InfoExp({ user_term, _ }) => Exp.show(user_term)
        | InfoPat({ user_term, _ }) => Pat.show(user_term)
        | InfoTyp({ user_term, _ }) => Typ.show(user_term)
        | _ => ""
        };
      [
        Haz3lcore.ErrorPrint.string_of_marks(info, marks)
        ++ " AT "
        ++ glimpse(at),
        ...acc,
      ];
    }
  )
  |> List.dedup_and_sort(~compare=String.compare);
};

let now = () => Stdlib.Sys.time();

let ms = (t0: float): string =>
  Printf.sprintf("%.0f ms", (now() -. t0) *. 1000.);

let elements = (d: Exp.t): list(Exp.t) =>
  switch (d.term) {
  | Tuple(ds) => ds
  | Parens({ term: Tuple(ds), _ }) => ds
  | _ => fail("expected a tuple of commands, got " ++ Exp.show(d))
  };

/* A thunk the program answered, applied to (), its functions left as
   closures. An update reads the store when it is evaluated, so each is
   evaluated only when its turn comes, after the update before it ran. */
let force = (thunk: Exp.t): Exp.t =>
  Evaluator.evaluate_open(
    ~env=Builtins.env_init,
    IdTagged.FreshGrammar.Exp.ap(
      Forward,
      thunk,
      IdTagged.FreshGrammar.Exp.tuple([]),
    ),
  );

/* Check the program [prefix ++ body], evaluate it to a tuple of thunks,
   each an update's command and the last the view's, then run the updates
   in order (each must change what the store holds for [id]) and run the
   view. */
let play =
    (~file: string, ~name: string, ~use: string, ~actions: list(string), ()) => {
  let text = read(file);
  let (prefix, state) = parts(text, ~name, ~use);
  let id = "test-" ++ name;
  let r = "ForeignRef(\"" ++ id ++ "\", " ++ state ++ ")";
  let body =
    "let r = "
    ++ r
    ++ " in ("
    ++ String.concat(
         ~sep=", ",
         List.map(actions, ~f=a =>
           "fun _u -> ^" ++ name ++ ".update(r)(" ++ a ++ ")"
         ),
       )
    ++ ", fun _u -> ^"
    ++ name
    ++ ".view(r))";
  let t0 = now();
  let (m, elab) = check_text(file, prefix ++ body);
  check(list(string), "the program checks", [], errors(m));
  Printf.eprintf("[%s] check: %s\n%!", name, ms(t0));
  let t1 = now();
  let cmds =
    Evaluator.evaluate_open(~env=Builtins.env_init, elab) |> elements;
  Printf.eprintf("[%s] evaluate: %s\n%!", name, ms(t1));
  let n = List.length(actions);
  check(int, "a command per action, and the view", n + 1, List.length(cmds));
  let _ =
    List.foldi(
      List.take(cmds, n),
      ~init=None,
      ~f=(i, before, cmd) => {
        let t = now();
        let cmd = force(cmd);
        switch (run_update(cmd)) {
        | Error(e) =>
          fail(
            "update "
            ++ List.nth_exn(actions, i)
            ++ ": "
            ++ e
            ++ " ON "
            ++ glimpse(Exp.show(cmd)),
          )
        | Ok(_) => ()
        };
        Printf.eprintf(
          "[%s] update %s (evaluated and run): %s\n%!",
          name,
          List.nth_exn(actions, i),
          ms(t),
        );
        let after = ForeignStore.find(id);
        check(bool, "the store holds a state", true, Option.is_some(after));
        check(
          bool,
          "update " ++ List.nth_exn(actions, i) ++ " changes the store",
          false,
          Option.equal(DHExp.fast_equal, before, after),
        );
        after;
      },
    );
  let t2 = now();
  switch (run_view(force(List.last_exn(cmds)))) {
  | Error(e) => fail("the view did not run: " ++ e)
  | Ok(h) =>
    Printf.eprintf("[%s] view: %s\n%!", name, ms(t2));
    check(
      bool,
      "the view draws a div",
      true,
      switch (Haz3lcore.MvuShape.of_constructor_raw(h)) {
      | Some(("Div", _)) => true
      | _ => false
      },
    );
  };
};

let slide_checks = (file, ()) => {
  let t0 = now();
  let (m, _) = check_text(file, read(file));
  check(list(string), "no errors", [], errors(m));
  Printf.eprintf("[%s] slide check: %s\n%!", file, ms(t0));
};

let tests = (
  "LivelitGames",
  [
    test_case(
      "Pinball: the slide checks",
      `Quick,
      slide_checks("pinball-aside.hz"),
    ),
    test_case(
      "Gnome Dig: the slide checks",
      `Quick,
      slide_checks("gnome-dig-aside.hz"),
    ),
    test_case(
      "Gnome Dig: updates change the store, and the view draws",
      `Quick,
      play(
        ~file="gnome-dig-aside.hz",
        ~name="dig",
        ~use="let dig = ^^livelit(^dig(ForeignRef(",
        ~actions=["NewGame(7.)", "KeyDown(\"ArrowDown\")", "Frames(10.)"],
      ),
    ),
    test_case(
      "Pinball: updates change the store, and the view draws",
      `Quick,
      play(
        ~file="pinball-aside.hz",
        ~name="pinball",
        ~use="let score = ^^livelit(^pinball(ForeignRef(",
        ~actions=["Tick(1000.)", "Frames(10.)", "KeyDown(\"ArrowLeft\")"],
      ),
    ),
  ],
);
