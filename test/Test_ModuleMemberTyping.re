open Alcotest;
open Haz3lcore;

/* Typing among a module's members, key by key, with the editor's default
   settings. Each test says what the program should be. The groups "members
   after an open form", "an unfinished member", "a letter before an
   unfinished form", "a delimiter retyped" and "forms of an expression" show
   problems of modules-ii/1-sig-types and fail there. Their twins outside a
   module tell which of the problems are the modules' own. */

type step =
  | Type(string)
  | Delete
  | Caret(int, int); /* row, column */

let action = (a: Action.t, z: Zipper.t): Zipper.t =>
  switch (
    Perform.go(
      ~settings=Language.CoreSettings.on,
      ~statics=CachedStatics.empty,
      ~syntax=CachedSyntax.init(z),
      ~root=Exp,
      a,
      {
        zipper: z,
        col_target: None,
      },
    )
  ) {
  | Ok(z) => z
  | Error(e) => fail(Action.Failure.show(e))
  };

let term = (z: Zipper.t) => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;

/* [step] from [z]. The editor reads the term after every key, so a state
   without one fails the test here. */
let step = (z: Zipper.t, s: step): Zipper.t => {
  let actions =
    switch (s) {
    | Type(text) => List.map(Token.to_list(text), ~f=c => Action.Insert(c))
    | Delete => [Action.Destruct(Local(Left, ByChar))]
    | Caret(row, col) => [Test_Editing.move_point(~row, ~col, ())]
    };
  List.fold_left(
    actions,
    ~init=z,
    ~f=(z, a) => {
      let z = action(a, z);
      switch (term(z)) {
      | _ => z
      | exception e =>
        fail("no term after " ++ Action.show(a) ++ ": " ++ Exn.to_string(e))
      };
    },
  );
};

/* [marked] with the caret at ¦, then [steps] */
let after = (marked: string, steps: list(step)): Zipper.t =>
  List.fold_left(
    steps,
    ~init=Test_TabDispatch.padding_zipper(marked),
    ~f=step,
  );

let value = (z: Zipper.t): Language.Exp.t => {
  let (_, elab) =
    Language.Statics.mk(
      Language.CoreSettings.on,
      Language.Builtins.ctx_init(Some(Int)),
      term(z),
    );
  fst(Language.Evaluator.evaluate(~env=Language.Builtins.env_init, elab));
};

/* the program after [steps] has the value 3 */
let is_3 = (name, marked, steps) =>
  test_case(name, `Quick, () =>
    check(
      bool,
      "the program is 3",
      true,
      Language.Equality.syntactic.exp(
        value(after(marked, steps)),
        Language.IdTagged.FreshGrammar.Exp.int(3),
      ),
    )
  );

/* every state on the way has a term ([step] checks it) */
let no_crash = (name, marked, steps) =>
  test_case(name, `Quick, () => ignore(after(marked, steps): Zipper.t));

/* Every tile's text, sort and children. A tile still missing a delimiter is
   marked `...`. */
let rec show_tiles = (seg: Segment.t): string =>
  List.filter_map(seg, ~f=Piece.is_tile)
  |> List.map(~f=(t: Tile.t) =>
       String.concat(~sep=" ", Tile.effective_label(t))
       ++ (Tile.is_complete(t) ? ":" : "...:")
       ++ Language.Sort.show(t.sort)
       ++ (
         List.is_empty(t.children)
           ? ""
           : "<"
             ++ String.concat(
                  ~sep=" / ",
                  List.map(t.children, ~f=show_tiles),
                )
             ++ ">"
       )
     )
  |> String.concat(~sep="  ");

/* the program after [steps] has the tiles of [text] parsed whole */
let as_whole = (name, marked, steps, text) =>
  test_case(name, `Quick, () =>
    switch (FastParse.of_text(~root=Exp, text)) {
    | None => fail("does not parse whole: " ++ text)
    | Some(whole) =>
      check(
        string,
        "tiles",
        show_tiles(whole),
        show_tiles(Zipper.unselect_and_zip(after(marked, steps))),
      )
    }
  );

let opened = ["(1", "[1", "case 1 | _ => 2", "fun x", "let q = (1"];

let tests = (
  "ModuleMemberTyping",
  /* While a form above is open, a member typed below it is still one. */
  List.concat_map(opened, ~f=form =>
    [
      is_3(
        "members after an open form: a new one below `" ++ form ++ "`",
        "module M = {\n  ¦;\n  \n  let c = 1\n} in M.d",
        [Type(form), Caret(2, 2), Type("let d = 3;")],
      ),
      is_3(
        "members after an open form: the old ones, with a new one below `"
        ++ form
        ++ "`",
        "module M = {\n  ¦;\n  \n  let c = 3\n} in M.c",
        [Type(form), Caret(2, 2), Type("let d = 1;")],
      ),
      is_3(
        "members after an open form: annotated, below a type and `"
        ++ form
        ++ "`",
        "module M = {\n  "
        ++ form
        ++ ";\n  type S = Int;\n  let c : S = ¦\n} in M.c",
        [Type("3")],
      ),
    ]
  )
  @ [
    is_3(
      "outside a module: a definition below an open form",
      "let q = ¦ in\n\nd",
      [Type("(1"), Caret(1, 0), Type("let d = 3 in")],
    ),
    /* An unfinished member without its `;` ends at its line. #2935 and #2936
       make these pass. */
    is_3(
      "an unfinished member: `let q = 1 +` above a member",
      "module M = {\n  ¦\n  let c = 3\n} in M.c",
      [Type("let q = 1 +")],
    ),
    is_3(
      "an unfinished member: `let q` above a member",
      "module M = {\n  ¦\n  let c = 3\n} in M.c",
      [Type("let q")],
    ),
    is_3(
      "an unfinished member: no `;` before the next line",
      "module M = {\n  ¦\n} in M.c",
      [Type("let q = 2\nlet c = 3")],
    ),
    /* A letter beside a form that lacks a later delimiter. */
    no_crash(
      "a letter before an unfinished form: a member typed below `(1;`",
      "module M = {\n  ¦;\n  \n} in M",
      [
        Type("(1"),
        Caret(2, 2),
        Type("let c = 3"),
        Caret(2, 2),
        Type("x"),
      ],
    ),
    no_crash(
      "a letter before an unfinished form: outside a module",
      "¦",
      [Type("let c = 3"), Caret(0, 0), Type("x")],
    ),
    no_crash(
      "a letter before an unfinished form: its first letter deleted",
      "¦",
      [Type("let c = 3"), Caret(0, 1), Delete],
    ),
    as_whole(
      "a delimiter retyped: the `n` of `end`, in a module",
      "module M = {case 1 | _ => 2 en¦d; let c = 3} in M.c",
      [Delete, Type("n")],
      "module M = {case 1 | _ => 2 end; let c = 3} in M.c",
    ),
    as_whole(
      "a delimiter retyped: the `n` of `end`, outside a module",
      "let q = case 1 | _ => 2 en¦d in let c = 3 in c",
      [Delete, Type("n")],
      "let q = case 1 | _ => 2 end in let c = 3 in c",
    ),
    as_whole(
      "a delimiter retyped: the `e` of `let`, in a module",
      "module M = {le¦t c = 3; let e = 4} in M.c",
      [Delete, Type("e")],
      "module M = {let c = 3; let e = 4} in M.c",
    ),
    as_whole(
      "forms of an expression: a `let` in a case's scrutinee, in a module",
      "module M = {¦} in M",
      [Type("case let a = 1 in a | 1 => 2 end")],
      "module M = {case let a = 1 in a | 1 => 2 end} in M",
    ),
    as_whole(
      "forms of an expression: a `let` in a case's scrutinee, outside",
      "¦",
      [Type("case let a = 1 in a | 1 => 2 end")],
      "case let a = 1 in a | 1 => 2 end",
    ),
    as_whole(
      "forms of an expression: `=` after a member's `=`, and deleted",
      "module M = {let p =¦ 1, b=2} in M",
      [Type("="), Delete],
      "module M = {let p = 1, b=2} in M",
    ),
    as_whole(
      "forms of an expression: `=` after a definition's `=`, and deleted",
      "let p =¦ 1, b=2 in p",
      [Type("="), Delete],
      "let p = 1, b=2 in p",
    ),
    /* These hold already. */
    as_whole(
      "holds: the first rule of a case",
      "module M = {¦; let c = 3} in M.c",
      [Type("case 1 | 1 => 2 end")],
      "module M = {case 1 | 1 => 2 end; let c = 3} in M.c",
    ),
    as_whole(
      "holds: members typed inside an open form, then closed",
      "module M = {(1¦} in M.c",
      [Type("; type S = Int; let c : S = 3"), Caret(0, 14), Type(")")],
      "module M = {(1); type S = Int; let c : S = 3} in M.c",
    ),
  ],
);
