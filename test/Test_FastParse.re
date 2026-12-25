open Alcotest;
open Haz3lcore;
open Poly;

/* The fast path's contract: on success, the zipped segment IS the source —
   same tokens, same whitespace, same comments — with molds from
   ExpToSegment. Printing it back must reproduce the input verbatim, and
   the editor's own reader (MakeTerm) must see the same term it would have
   seen through the typing parser. */

let print_seg = seg => Printer.of_segment(~holes="?", ~refractors=[], seg);

/* A module chunk, the realistic agent insert: type members, annotated values
   and functions with a multi-line case. */
let graph_module = {|module Graph = {
  type Model = ([(Int, Int)], Int);
  type Action = + Down(Int, Int) + Clear;
  let init : Model = ([(40, 40), (150, 40)], -1);
  let len : [(Int, Int)] -> Int = fun xs -> case xs | [] => 0 | _ :: tl => 1 + len(tl) end;
  let update = fun (m, a) : (Model, Action) ->
    let (nodes, sel) = m in
    case a
    | Clear => ([], -1)
    | Down(x, y) => (nodes @ [(x, y)], len(nodes))
    end;
  let view = fun m : Model -> Text("graph");
  let expand = fun m : Model -> m
} in ?|};

let verbatim = (name, txt) =>
  test_case(name, `Quick, () => {
    switch (FastParse.of_text(~root=Exp, txt)) {
    | None =>
      fail(
        "fast path rejected: "
        ++ name
        ++ " — "
        ++ Option.value(FastParse.bail_note^, ~default="no note"),
      )
    | Some(seg) =>
      check(
        testable(Fmt.string, String.equal),
        "verbatim roundtrip: " ++ name,
        txt,
        print_seg(seg),
      )
    }
  });

let semantic = (name, txt) =>
  test_case(
    name ++ " (term parity)",
    `Quick,
    () => {
      let fast_term =
        FastParse.of_text(~root=Exp, txt)
        |> Option.map(~f=seg => MakeTerm.go(seg).term);
      let slow_term =
        Parser.to_segment(txt, ~root=Exp)
        |> Option.map(~f=seg => MakeTerm.go(seg).term);
      switch (fast_term, slow_term) {
      | (Some(f), Some(s)) =>
        check(
          bool,
          "MakeTerm reads both segments identically: " ++ name,
          true,
          Language.Equality.(
            equality({
              ...syntactic_settings,
              ignore_parens: false,
            }).
              exp
          )(
            f,
            s,
          ),
        )
      | _ => fail("a parser rejected: " ++ name)
      };
    },
  );

/* A module with an empty line, ¦, among its members, and the caret there. */
let member_line = "let m = {\n  let a = 1;\n  ¦\n} in m";
let at_member_line = () => Test_TabDispatch.padding_zipper(member_line);

/* The labels and sorts of the tiles at the members' level, in order, after
   typing `typed` key by key on the member line. */
let members_typed_in = (name, typed, expected) =>
  test_case(
    name ++ " (typed among members)",
    `Quick,
    () => {
      let z =
        Test_Editing.perform(
          at_member_line(),
          List.map(Token.to_list(typed), ~f=c => Action.Insert(c)),
        );
      let tiles = List.filter_map(~f=Piece.is_tile);
      let rec bodies = seg =>
        List.concat_map(tiles(seg), ~f=(t: Tile.t) =>
          Tile.label(t) == ["{", "}"]
            ? t.children : List.concat_map(t.children, ~f=bodies)
        );
      check(
        list(pair(string, testable(Sort.pp, Sort.equal))),
        "the members' tiles",
        [("let =", Sort.Mod), ("1", Exp), (";", Mod), ...expected],
        bodies(Zipper.unselect_and_zip(z))
        |> List.concat_map(~f=tiles)
        |> List.map(~f=(t: Tile.t) =>
             (String.concat(~sep=" ", Tile.label(t)), t.sort)
           ),
      );
    },
  );

/* Test_Editing.perform also derives the statics and the syntax cache after
   each action. These edits do not depend on them, and they take most of the
   time. */
let act = (~syntax=?, z: Zipper.t, a: Action.t): Zipper.t =>
  switch (
    Perform.go(
      ~settings=Test_Editing.default_settings,
      ~statics=CachedStatics.empty,
      ~syntax=
        Option.value_or_thunk(syntax, ~default=() => CachedSyntax.init(z)),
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

/* Type `keys` one by one. */
let type_keys = (z: Zipper.t, keys: string): Zipper.t => {
  let syntax = CachedSyntax.init(z);
  List.fold_left(Token.to_list(keys), ~init=z, ~f=(z, c) =>
    act(~syntax, z, Insert(c))
  );
};

/* Put the caret after `n` characters of the member line's text. */
let to_member_char = (z: Zipper.t, n: int): Zipper.t =>
  act(z, Test_Editing.move_point(~row=2, ~col=2 + n, ()));

/* Every tile's text, sort and children, without whitespace and grout. A
   tile still missing a delimiter is marked `...`. */
let rec show_tiles = (seg: Segment.t): string =>
  List.filter_map(seg, ~f=Piece.is_tile)
  |> List.map(~f=(t: Tile.t) =>
       String.concat(~sep=" ", Tile.effective_label(t))
       ++ (Tile.is_complete(t) ? ":" : "...:")
       ++ Sort.show(t.sort)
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

/* Checks that a program has the tiles and the term of `text` parsed whole. */
let as_whole = (text: string): ((string, Zipper.t) => unit) =>
  switch (FastParse.of_text(~root=Exp, text)) {
  | None => fail("does not parse whole: " ++ text)
  | Some(whole) =>
    let tiles = show_tiles(whole);
    let term = MakeTerm.go(whole).term;
    (
      (what, z) => {
        let typed = Zipper.unselect_and_zip(z);
        check(string, "tiles of " ++ what, tiles, show_tiles(typed));
        check(
          bool,
          "same term: " ++ what,
          true,
          Language.Equality.(
            equality({
              ...syntactic_settings,
              ignore_parens: false,
            }).
              exp
          )(
            MakeTerm.go(typed).term,
            term,
          ),
        );
      }
    );
  };
let check_as_whole = (z: Zipper.t, text: string): unit =>
  as_whole(text, text, z);

let program_with = (member: string): string =>
  String.substr_replace_first(member_line, ~pattern="¦", ~with_=member);

/* Type each member key by key on the member line, and compare with the text
   parsed whole twice: when the member is complete, and with a member after
   it. */
let members_as_whole = (name, members) =>
  test_case(
    name ++ " (typed among members, as parsed whole)",
    `Quick,
    () => {
      let start = at_member_line();
      List.iter(
        members,
        ~f=member => {
          let z = type_keys(start, member);
          check_as_whole(z, program_with(member));
          let next = "; let d = 2";
          check_as_whole(type_keys(z, next), program_with(member ++ next));
        },
      );
    },
  );

/* Type a member key by key on the member line, and check all its tiles when
   it is complete and with a member after it. For what the batch parser does
   not read, such as a bare `;` in a rule. */
let member_tiles = (typed, expected) =>
  test_case(
    typed ++ " (typed among members, tiles)",
    `Quick,
    () => {
      let check_tiles = (z, members) =>
        check(
          string,
          "the program's tiles",
          "let = in:Exp<m:Pat / { }:Exp<let =:Mod<a:Pat>  1:Exp  ;:Mod  "
          ++ members
          ++ ">>  m:Exp",
          show_tiles(Zipper.unselect_and_zip(z)),
        );
      let z = type_keys(at_member_line(), typed);
      check_tiles(z, expected);
      check_tiles(
        type_keys(z, "; let d = 2"),
        expected ++ "  ;:Mod  let =:Mod<d:Pat>  2:Exp",
      );
    },
  );

/* Forms for the hole of others, around a `;`. */
let exp_forms = [
  e => "(a; " ++ e ++ ")",
  e => "[a, " ++ e ++ "]",
  e => "if a then " ++ e ++ " else b",
  e => "case a | b => " ++ e ++ " | c => d end",
  e => "fun a -> " ++ e,
  e => "let a = " ++ e ++ " in b",
  e => "{let a = " ++ e ++ "; let b = c}",
];
let exps = List.map(exp_forms, ~f=form => form("(a; let b = c in d)"));
let nested_exps =
  List.concat_map(exp_forms, ~f=form => List.map(exps, ~f=form));
let nested_typs = {
  let forms = [
    t => "(" ++ t ++ ", Int)",
    t => "[" ++ t ++ "]",
    t => "Int -> " ++ t,
    t => "{type t = " ++ t ++ "; let b : t}",
    t => "{let a : " ++ t ++ "}",
    t => "{let (a, b) : " ++ t ++ "}",
  ];
  List.concat_map(forms, ~f=outer =>
    List.map(forms, ~f=inner => outer(inner("Bool")))
  );
};

/* Left out: a `let ... in` expression at the start of a member. Typed, its
   `let` is read as a member's `let =`, before any `in` could tell them
   apart. */
let not_a_let = List.filter(~f=e => !String.is_prefix(e, ~prefix="let"));

/* Delete and retype each character of each member. The program has to read
   the same, both with the caret still at the character, which can be inside
   a token, and after moving on to the member's end. */
let retyped_as_whole = (name, members) =>
  test_case(name ++ " (each character retyped, as parsed whole)", `Quick, () =>
    List.iter(
      members,
      ~f=member => {
        let typed = type_keys(at_member_line(), member);
        let check = as_whole(program_with(member));
        List.iteri(
          Token.to_list(member),
          ~f=(i, c) => {
            let what =
              String.prefix(member, i)
              ++ "¦"
              ++ String.drop_prefix(member, i);
            let z =
              act(
                to_member_char(typed, i + 1),
                Destruct(Local(Left, ByChar)),
              );
            let z = type_keys(z, c);
            check(what, z);
            check(
              "moved on, " ++ what,
              Fn.apply_n_times(
                ~n=String.length(member) - i - 1,
                act(_, Move(Local(Right, ByChar))),
                z,
              ),
            );
          },
        );
      },
    )
  );

/* At every caret position of each program, type each key and delete it again.
   The program has to read as before. `except` says where it does not yet, by
   the text before the caret and the key. */
let typed_and_deleted = (~except=(_, _) => false, name, programs) =>
  test_case(
    name ++ " (each key typed and deleted, as parsed whole)", `Quick, () =>
    List.iter(
      programs,
      ~f=text => {
        let start = Test_TabDispatch.padding_zipper("¦" ++ text);
        let check = as_whole(text);
        for (i in 0 to String.length(text)) {
          let before = String.prefix(text, i);
          let z = act(start, Test_Editing.move_point(~col=i, ()));
          List.iter(["=", "<", ">", "-", "|", ":", "+", ".", "x"], ~f=key =>
            if (!except(before, key)) {
              check(
                key ++ " at " ++ before ++ "¦" ++ String.drop_prefix(text, i),
                act(type_keys(z, key), Destruct(Local(Left, ByChar))),
              );
            }
          );
        };
      },
    )
  );

/* Members with a form for each keyword, and members after it. */
let edited_members = [
  "(a); let d = 2; let e = 3",
  "[a]; type t = Int; let d = 2",
  "case a | b => c end; let d = 2",
  "if a then b else c; type t = Int",
  "let f = if a then b else c; type t = Int",
  "fun x -> x; let d = 2",
  "test a end; let d = 2",
  "typfun t -> a; type u = Int",
  "fix f -> a; let u = b",
  "(a); module M = {let x = 1}; let d = 2",
  "let f = (a; let x = 1 in x); let d = 2",
  "let (a, b) : (t, t) = c; type u = Int; let d = 2",
  "let b : {let (a, c) : t; type t = Int -> t} = c; let d = 2",
  "let f = (a; type t = Int in let y = (b) in y); let d = 2",
  "let f = fun x -> case x | (a, b) => {let y = a; b} | c => d end; let d = 2",
];

/* typed key by key at the caret (¦) of a loaded program: each `(`, `[`
   or `{` typed opens its delimited form */
let delims_typed_in = (name, marked, typed) =>
  test_case(
    name ++ " (typed in place)",
    `Quick,
    () => {
      let z =
        Test_Editing.perform(
          Test_TabDispatch.padding_zipper(marked),
          List.map(Token.to_list(typed), ~f=c => Action.Insert(c)),
        );
      let rec lone = seg =>
        List.exists(seg, ~f=(p: Piece.t) =>
          switch (p) {
          | Tile(t) =>
            List.mem([["("], ["["], ["{"]], Tile.label(t), ~equal=(==))
            || List.exists(t.children, ~f=lone)
          | _ => false
          }
        );
      check(
        bool,
        "an opening delimiter without its form",
        false,
        lone(Zipper.unselect_and_zip(z)),
      );
    },
  );

let rejected = (name, txt) =>
  test_case(name ++ " (falls back)", `Quick, () => {
    check(
      bool,
      "fast path bails: " ++ name,
      true,
      FastParse.of_text(~root=Exp, txt) == None,
    )
  });

/* A letter typed directly before a member that follows an open form is a
   piece of its own, and the member stays one. */
let typed_before_member = (opened, member) =>
  test_case(
    "a letter typed before `"
    ++ member
    ++ "`, after an open `"
    ++ opened
    ++ "`",
    `Quick,
    () => {
      let z =
        Test_Editing.perform(
          Test_TabDispatch.padding_zipper(
            "let m = {\n  " ++ opened ++ ";\n  ¦" ++ member ++ "\n} in m.c",
          ),
          [Insert("x")],
        );
      check(
        bool,
        "the letter is a tile",
        true,
        String.is_substring(
          show_tiles(Zipper.unselect_and_zip(z)),
          ~substring=";:Exp  x:",
        ),
      );
      let (_, elab) =
        Language.Statics.mk(
          Language.CoreSettings.on,
          Language.Builtins.ctx_init(Some(Int)),
          MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
        );
      let (value, _) =
        Language.Evaluator.evaluate(~env=Language.Builtins.env_init, elab);
      check(
        bool,
        "the program is 3",
        true,
        Language.Equality.syntactic.exp(
          value,
          Language.IdTagged.FreshGrammar.Exp.int(3),
        ),
      );
    },
  );

/* Edits that leave a form without its first delimiter while its last is
   also missing. Test_Editing.perform fails if the result has no term. */
let first_delimiter_broken = (marked, action: Action.t) =>
  test_case(
    Action.show(action) ++ " at " ++ String.escaped(marked),
    `Quick,
    () => {
      let start = Test_TabDispatch.padding_zipper(marked);
      let _: Zipper.t = Test_Editing.perform(start, [action]);
      ();
    },
  );

let tests = (
  "FastParse",
  [
    verbatim("simple binding", "let x = 1 in x + 1"),
    verbatim(
      "multiline with comment",
      "let x = 1 in # a comment #\nlet y = 2 in\n\nx + y",
    ),
    verbatim(
      "module with members",
      "let m = {\n  let a = 1;\n\n  let b = fun x, y -> x + y\n} in m",
    ),
    verbatim(
      "module binders",
      "module M : A : Int = { module ? = 1; module _ = 2 } in module Void = 3 in 4",
    ),
    semantic(
      "module binders",
      "module M : A : Int = { module ? = 1; module _ = 2 } in module Void = 3 in 4",
    ),
    test_case("\xc2\xbf as a module binder lands as Grout", `Quick, () =>
      check(
        option(string),
        "printed",
        Some("module \xc2\xbf = 1 in 2"),
        FastParse.of_text(~root=Exp, "module \xc2\xbf = 1 in 2")
        |> Option.map(
             ~f=Printer.of_segment(~holes="\xc2\xbf", ~refractors=[]),
           ),
      )
    ),
    verbatim("hole", "let x = ? in x"),
    test_case(
      "float spellings match by the float they spell",
      `Quick,
      () => {
        let matches = (expected, a, b) =>
          check(
            bool,
            a ++ " and " ++ b,
            expected,
            FastParse.float_equal_toks(a, b),
          );
        matches(true, "400.000", "400.0");
        matches(false, "-0.0", "0.0");
      },
    ),
    test_case(
      "? lands as explicit tile, \xc2\xbf as Grout",
      `Quick,
      () => {
        let has = (pred, seg) => {
          let rec go = s =>
            List.exists(
              ~f=
                (p: Piece.t) =>
                  pred(p)
                  || (
                    switch (p) {
                    | Tile({ children, _ }) => List.exists(~f=go, children)
                    | _ => false
                    }
                  ),
              s,
            );
          go(seg);
        };
        let is_grout = (p: Piece.t) =>
          switch (p) {
          | Grout(_) => true
          | _ => false
          };
        let is_hole_tile = (p: Piece.t) =>
          switch (p) {
          | Tile(t) => Tile.is_explicit_hole(t)
          | _ => false
          };
        let explicit =
          FastParse.of_text(~root=Exp, "let x = ? in x") |> Option.value_exn;
        check(bool, "? gives a tile", true, has(is_hole_tile, explicit));
        check(bool, "? gives no Grout", false, has(is_grout, explicit));
        let implicit =
          FastParse.of_text(~root=Exp, "let x = \xc2\xbf in x")
          |> Option.value_exn;
        check(bool, "\xc2\xbf gives Grout", true, has(is_grout, implicit));
        check(
          bool,
          "\xc2\xbf gives no hole tile",
          false,
          has(is_hole_tile, implicit),
        );
      },
    ),
    verbatim("binding-chain fragment", "let helper = fun x -> x * 2 in"),
    verbatim(
      "multiline fragment",
      "let a = 1 in\nlet b = fun x, y ->\n  x + y\nin",
    ),
    verbatim("string with tricky content", {|let s = "a # b { c" in s|}),
    verbatim("paren tuple in exp position", "let x = (1, 2) in x"),
    verbatim(
      "funlet named-function form",
      "let f(x: Int, y: Int): Int = x + y in f(1, 2)",
    ),
    verbatim(
      "funlet module member",
      "let m = {\n  let g(x: Int): Int = x + 1\n} in m.g(2)",
    ),
    semantic("funlet named-function form", "let f(x, y) = x + y in f(1, 2)"),
    verbatim(
      "float literals keep their source spelling",
      "let x = 400.0 in let y = 250. in x +. y *. 2.",
    ),
    verbatim(
      "type alias keeps aliased-type parens",
      "type Model = ([Int], [(Int, Int)]) in 1",
    ),
    semantic("simple binding", "let x = 1 in x + 1"),
    semantic(
      "type alias with paren tuple type",
      "type T = (Int, Bool) in let x : T = (1, true) in x",
    ),
    semantic("module with members", "let m = { let a = 1; let b = 2 } in m"),
    semantic(
      "a module's last member a hole",
      "let m = {\n  let a = 1;\n  ?\n} in m",
    ),
    semantic(
      "bare tuples at a member",
      "let m = {\n  let a, b = 1, 2;\n  let c = a, b\n} in m",
    ),
    semantic("a labeled bare tuple at a let", "let a = x=1, y=2 in a.y"),
    semantic(
      "a labeled bare tuple at a member",
      "let m = {\n  let a = x=1, y=2;\n  let b, c = 1, z=3\n} in m",
    ),
    semantic(
      "a member destructuring a labeled tuple",
      "let m = {\n  let (a, b=c) = (1, b=2)\n} in m",
    ),
    test_case(
      "the typing parser's pieces end at a member's `;`",
      `Quick,
      () => {
        let name = "a_name_long_enough_that_the_typing_parser_splits_its_text_after_it";
        let src =
          "let f = fun x ->\n  let "
          ++ name
          ++ " = x + 1 in\n  let b = "
          ++ name
          ++ " + 2 in\n  b;\nf(1)";
        let members =
          List.filter(
            Option.value_exn(Parser.to_segment(src, ~root=Mod)),
            ~f=(p: Piece.t) =>
            switch (p) {
            | Tile(t) => Tile.label(t) == ["let", "="]
            | _ => false
            }
          );
        check(int, "members", 1, List.length(members));
      },
    ),
    test_case(
      "at a Mod root the typing parser still splits after a member's `;`",
      `Quick,
      () => {
        let settled = txt =>
          Parser.to_zipper(~root=Mod, txt)
          |> Option.value_exn
          |> Parser.split_settled(~root=Mod)
          |> Option.map(~f=((seg, _)) =>
               Printer.of_segment(~holes="?", ~refractors=[], seg)
             );
        check(
          option(string),
          "after `;`",
          Some("let a = 1;"),
          settled("let a = 1; "),
        );
        check(
          option(string),
          "in a definition",
          None,
          settled("let a = 1 + "),
        );
      },
    ),
    delims_typed_in(
      "a case's scrutinee in parens, among members",
      "let m = {\n  let a = 1;\n  ¦\n} in m",
      "case (a)",
    ),
    delims_typed_in(
      "a case's scrutinee a list, among members",
      "let m = {\n  let a = 1;\n  ¦\n} in m",
      "case [a]",
    ),
    delims_typed_in(
      "a case's scrutinee a module, among members",
      "let m = {\n  let a = 1;\n  ¦\n} in m",
      "case {let b = a}",
    ),
    members_typed_in(
      "a case's first rule",
      "case a |",
      [("case end", Exp), ("a", Exp), ("| =>", Rul)],
    ),
    members_typed_in(
      "a case's second rule",
      "case a | b => c |",
      [
        ("case end", Exp),
        ("a", Exp),
        ("| =>", Rul),
        ("c", Exp),
        ("| =>", Rul),
      ],
    ),
    /* While a form is open, the members typed after it are part of it, so
       these check it closed. */
    members_as_whole(
      "a form through to its closing delimiter",
      [
        "case a | b => c end",
        "let b = case a | b => c end",
        "(a)",
        "let b = 1",
        "let (b) = 1",
        "type t = Int",
        "type t = (Int)",
        "fun x -> x",
        "(case a | b => c end)",
        "let b : { type t = (Int); type u = Int } = c",
        "let b : ({ type t = Int; type u = Int }) = c",
      ],
    ),
    members_as_whole(
      "a `;` inside a form",
      [
        "(a; b)",
        "let f = (a; b)",
        "(a; let x = 1 in x)",
        "let f = fun u -> (a; let x = 1 in x)",
        "let g = let y = (a; let x = 1 in x) in y",
      ],
    ),
    member_tiles(
      "case a | b => c; k | e => g end",
      "case end:Exp<a:Exp  | =>:Rul<b:Pat>  c:Exp  ;:Exp  k:Exp  | =>:Rul<e:Pat>  g:Exp>",
    ),
    member_tiles(
      "let f = case a | b => c; k | e => g end",
      "let =:Mod<f:Pat>  case end:Exp<a:Exp  | =>:Rul<b:Pat>  c:Exp  ;:Exp  k:Exp  | =>:Rul<e:Pat>  g:Exp>",
    ),
    members_as_whole(
      "definitions of nested forms",
      List.map(nested_exps, ~f=e => "let f = " ++ e),
    ),
    members_as_whole("nested forms as members", not_a_let(nested_exps)),
    members_as_whole(
      "forms opening a case and a module",
      List.concat_map(exps, ~f=e =>
        [
          "case " ++ e ++ " | a => b end",
          "let f = case " ++ e ++ " | a => b end",
        ]
      )
      @ List.map(not_a_let(exps), ~f=e => "let f = {" ++ e ++ "; b}"),
    ),
    members_as_whole(
      "nested types and signatures",
      List.concat_map(nested_typs, ~f=t =>
        ["type u = " ++ t, "let b : " ++ t ++ " = c"]
      ),
    ),
    retyped_as_whole("members after a form", edited_members),
    test_case(
      "a `=` typed before a definition's `=` and deleted",
      `Quick,
      () => {
        /* The label's `=` must not become the definition's meanwhile. */
        let member = "let p = 1, b=2; let d = 2";
        let z = to_member_char(type_keys(at_member_line(), member), 6);
        let z = act(type_keys(z, "="), Destruct(Local(Left, ByChar)));
        check_as_whole(z, program_with(member));
      },
    ),
    test_case(
      "a second `=` typed before a definition's `=`",
      `Quick,
      () => {
        /* This failed when the `let` took the label's `=` as well. */
        let press = (z, actions) =>
          List.fold_left(actions, ~init=z, ~f=(z, a) => act(z, a));
        let right: Action.t = Move(Local(Right, ByChar));
        let left: Action.t = Move(Local(Left, ByChar));
        let delete: Action.t = Destruct(Local(Left, ByChar));
        let z = Test_TabDispatch.padding_zipper("let p¦ = 1, b=2 in p");
        let z = press(z, [Insert("="), right, right, Insert("=")]);
        let z = press(z, [delete, left, left, delete]);
        check_as_whole(z, "let p = 1, b=2 in p");
      },
    ),
    test_case(
      "a `<` typed before a definition's `=` and deleted",
      `Quick,
      () => {
        /* `<=` is a delimiter, but not one that the `let` is missing. */
        let z = Test_TabDispatch.padding_zipper("let p ¦= 1, b=2 in p");
        let z = act(type_keys(z, "<"), Destruct(Local(Left, ByChar)));
        check_as_whole(z, "let p = 1, b=2 in p");
      },
    ),
    test_case(
      "a `=` typed after a definition's `=` and deleted",
      `Quick,
      () => {
        /* Same as above with the caret right after the `=` (Outer): while
           `==` exists, `let` must not take the label's `=`. */
        let text = "let m = {let p = 1, b=2; let d = 2} in m";
        let z =
          Test_TabDispatch.padding_zipper(
            "let m = {let p =¦ 1, b=2; let d = 2} in m",
          );
        let z = act(type_keys(z, "="), Destruct(Local(Left, ByChar)));
        check_as_whole(z, text);
      },
    ),
    typed_and_deleted(
      "programs with labels, rules and members",
      [
        "let p = 1, b=2 in p",
        "let m = {let a = 1; let p = 1, b=2; let d = 2} in m",
        "case a | b => c | d => e end",
        "if a then b else c",
        "let m = {let a = 1; type t = Int; let b = [a, 2]; let c = (x=1, y=2)} in m",
      ],
    ),
  ]
  @ List.concat_map(["(1", "case 1 | _ => 3", "if true", "fun x"], ~f=opened =>
      List.map(
        [
          "let c = 3",
          "type S = Int;\n  let c = 3",
          "type S = Int;\n  let c : Int = 3",
          "module N = {let z = 1};\n  let c = 3",
        ],
        ~f=typed_before_member(opened),
      )
    )
  @ [
    first_delimiter_broken("¦type S = Int", Insert("x")),
    first_delimiter_broken("t¦ype S = Int", Insert("x")),
    first_delimiter_broken("t¦ype S = Int", Destruct(Local(Left, ByChar))),
    first_delimiter_broken(
      "let m = {\n  (1;\n  l¦et c = 3\n} in m.c",
      Destruct(Local(Left, ByChar)),
    ),
    test_case(
      "definitions typed below an open form and a type evaluate to 3",
      `Quick,
      () => {
        let check_is_3 = (msg, z) => {
          let (_, elab) =
            Language.Statics.mk(
              Language.CoreSettings.on,
              Language.Builtins.ctx_init(Some(Int)),
              MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
            );
          let (value, _) =
            Language.Evaluator.evaluate(
              ~env=Language.Builtins.env_init,
              elab,
            );
          check(
            bool,
            msg,
            true,
            Language.Equality.syntactic.exp(
              value,
              Language.IdTagged.FreshGrammar.Exp.int(3),
            ),
          );
        };
        let defs = [
          ("let c = (fun (x : Int) -> x)(3)", "m.c"),
          ("let c = let (y : Int) = 3 in y", "m.c"),
          ("module N = {let z : Int = 3}", "m.N.z"),
        ];
        List.iter(
          ["(1;", "[1;", "case 1 | _ => 3;", "if true;", "test 1;"], ~f=opened =>
          List.iter(
            defs,
            ~f=((def, access)) => {
              let text =
                Printf.sprintf(
                  "let m = {\n  %s\n  type S = Int;\n  %s\n} in %s",
                  opened,
                  def,
                  access,
                );
              let z = Test_TabDispatch.padding_zipper(text ++ "¦");
              check_is_3(opened ++ " / " ++ def ++ " (open)", z);
              if (String.equal(opened, "(1;")) {
                let text_at_1 =
                  Printf.sprintf(
                    "let m = {\n  (1¦;\n  type S = Int;\n  %s\n} in %s",
                    def,
                    access,
                  );
                let z_closed =
                  act(
                    Test_TabDispatch.padding_zipper(text_at_1),
                    Insert(")"),
                  );
                check_is_3(opened ++ " / " ++ def ++ " (closed)", z_closed);
              };
            },
          )
        );
      },
    ),
    test_case(
      "extra `=` before an unclosed let's own `=` does not duplicate shards or crash",
      `Quick,
      () => {
        /* Module repro: type `=` after `c`, `)` between `}` and `in`, then
           forward-delete after the first `=`. */
        let z =
          Test_TabDispatch.padding_zipper(
            "let m = {\n  (1;\n  let c¦ = 3\n} in m.c",
          );
        let z = act(z, Insert("="));
        let z = act(z, Test_Editing.move_point(~row=3, ~col=1, ()));
        let z = act(z, Insert(")"));
        let z = act(z, Test_Editing.move_point(~row=2, ~col=8, ()));
        let z = act(z, Destruct(Local(Right, ByChar)));
        ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp));
        /* Top-level repro: `let c = 3` (no `in`), `=` after `c`, space +
           backspace at start (triggers rescan), forward-delete after the
           first `=`. */
        let z2 = Test_TabDispatch.padding_zipper("let c¦ = 3");
        let z2 = act(z2, Insert("="));
        let z2 = act(z2, Test_Editing.move_point(~row=0, ~col=0, ()));
        let z2 = act(z2, Insert(" "));
        let z2 = act(z2, Destruct(Local(Left, ByChar)));
        let z2 = act(z2, Test_Editing.move_point(~row=0, ~col=6, ()));
        let z2 = act(z2, Destruct(Local(Right, ByChar)));
        ignore(MakeTerm.from_zip_for_sem(z2, ~root=Exp));
      },
    ),
    semantic("case with ctor pats", "case a | Down(x, y) => x | Up => 0 end"),
    rejected("unbalanced brace", "let m = { let a = 1 in m"),
    test_case("projector trigger materializes", `Quick, () => {
      switch (
        FastParse.of_text(
          ~materialize=Triggers.invoked_projector,
          ~root=Exp,
          "let x = ^^slider(50) in x",
        )
      ) {
      | None =>
        fail(
          "trigger should fast-path: "
          ++ Option.value(FastParse.bail_note^, ~default=""),
        )
      | Some(seg) =>
        let has_projector =
          List.exists(
            ~f=
              (p: Piece.t) =>
                switch (p) {
                | Tile({ children, _ }) =>
                  List.exists(
                    ~f=
                      List.exists(~f=q =>
                        switch ((q: Piece.t)) {
                        | Projector(_) => true
                        | _ => false
                        }
                      ),
                    children,
                  )
                | Projector(_) => true
                | _ => false
                },
            seg,
          );
        check(bool, "projector piece present", true, has_projector);
      }
    }),
    test_case(
      "fragment load regrouts: pins reprint, save is a fixed point (#2450)",
      `Quick,
      () => {
        let text = "let f = fun x -> x + 1 in\n^^probe(f(1));\n^^probe(f(2));";
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        check(int, "two manual pins", 2, List.length(z.refractors.manuals));
        let out = String.strip(MarkerParse.to_text(z));
        check(
          bool,
          "reprint ends with the materialized hole marker",
          true,
          String.is_suffix(out, ~suffix="\xc2\xbf"),
        );
        let z2 = PersistentZipper.from_backup_text(out, ~root=Exp);
        check(
          int,
          "pins survive reload",
          2,
          List.length(z2.refractors.manuals),
        );
        check(
          string,
          "fixed point",
          out,
          String.strip(MarkerParse.to_text(z2)),
        );
      },
    ),
    test_case(
      "refractor pins collected and reprinted",
      `Quick,
      () => {
        let text = "let a = 1 in\n^^probe(a + 1)";
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        check(int, "one manual pin", 1, List.length(z.refractors.manuals));
        let (_, entry: ZipperBase.Refractor.entry) =
          List.hd_exn(z.refractors.manuals);
        check(
          bool,
          "pin is a Probe",
          true,
          entry.kind == Language.ProjectorKind.Probe,
        );
        check(
          string,
          "pin reprints as its trigger",
          text,
          String.strip(MarkerParse.to_text(z)),
        );
      },
    ),
    test_case(
      "nested triggers: refractor pinned on a projector",
      `Quick,
      () => {
        let text = "let a = ^^probe(^^slider(50)) in a";
        /* the fast path itself must handle the nest, not the fallback */
        let parsed: FastParse.parsed =
          switch (
            FastParse.parsed_of_text(
              ~materialize=Triggers.invoked_projector,
              ~collect_refractors=true,
              ~root=Exp,
              text,
            )
          ) {
          | Ok(p) => p
          | Error(why) => failwith("nested trigger bailed fast path: " ++ why)
          };
        check(
          int,
          "one refractor collected",
          1,
          List.length(parsed.refractors),
        );
        check(
          bool,
          "wrapped projector materialized",
          true,
          List.exists(parsed.segment, ~f=(p: Piece.t) =>
            switch (p) {
            | Tile({ children, _ }) =>
              List.exists(children, ~f=child =>
                List.exists(child, ~f=(p: Piece.t) =>
                  switch (p) {
                  | Projector({ kind: Slider, _ }) => true
                  | _ => false
                  }
                )
              )
            | _ => false
            }
          ),
        );
        /* end-to-end: the load path pins the probe and reprints verbatim */
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        check(int, "one manual pin", 1, List.length(z.refractors.manuals));
        check(
          string,
          "nest reprints as written",
          text,
          String.strip(MarkerParse.to_text(z)),
        );
      },
    ),
    test_case(
      "probe_table renderer option round-trips",
      `Quick,
      () => {
        let text = "let a = 1 in\n^^probe_table(a + 1)";
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        let (_, entry: ZipperBase.Refractor.entry) =
          List.hd_exn(z.refractors.manuals);
        check(
          bool,
          "model selects the table renderer",
          true,
          Util.StringUtil.plain_search("table", entry.model, 0) >= 0,
        );
        check(
          string,
          "_table reprints",
          text,
          String.strip(MarkerParse.to_text(z)),
        );
      },
    ),
    test_case(
      "edge whitespace: writer's final newline stripped, blank lines kept",
      `Quick,
      () => {
        /* one final newline = the writer's artifact; the second trailing
           newline and the leading blank line + indent are content */
        let text = "\n  1 + 2\n\n";
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        check(
          string,
          "persist round-trips edge whitespace",
          text,
          PersistentZipper.persist(z).backup_text,
        );
        /* the doc-slide unchanged-check compares this print against the
           stored text minus its final newline (ScratchMode.persist) */
        let seg = Zipper.unselect_and_zip(z);
        check(
          string,
          "print equals stored text minus final newline",
          Util.StringUtil.strip_final_newline(text),
          MarkerParse.seg_to_text(~refractors=z.refractors.manuals, seg),
        );
      },
    ),
    test_case("refractor trigger still bails", `Quick, () => {
      check(
        bool,
        "probe trigger bails",
        true,
        FastParse.of_text(
          ~materialize=Triggers.invoked_projector,
          ~root=Exp,
          "let x = ^^probe(1 + 2) in x",
        )
        == None,
      )
    }),
    test_case(
      "text slide loads with caret at the top",
      `Quick,
      () => {
        let z =
          PersistentZipper.unpersist(
            PersistentZipper.of_text("let x = 1 in\nlet y = 2 in\nx + y"),
            ~root=Exp,
          );
        let (before_caret, _) = z.relatives.siblings;
        check(bool, "nothing precedes the caret", true, before_caret == []);
      },
    ),
    test_case("mod root wraps and unwraps", `Quick, () => {
      check(
        bool,
        "member chunk fast-paths at Mod root",
        true,
        FastParse.of_text(~root=Mod, "let x = 1") != None,
      )
    }),
    test_case(
      "graph module chunk: verbatim + fast",
      `Quick,
      () => {
        let t0 = Stdlib.Sys.time();
        switch (FastParse.of_text(~root=Exp, graph_module)) {
        | None => fail("fast path rejected the graph program")
        | Some(seg) =>
          let ms = (Stdlib.Sys.time() -. t0) *. 1000.;
          printf("FASTPARSE-PERF: graph program in %.1fms\n", ms);
          check(
            testable(Fmt.string, String.equal),
            "graph module chunk verbatim",
            graph_module,
            print_seg(seg),
          );
          check(bool, "under 250ms", true, ms < 250.);
        };
      },
    ),
  ],
);
