open Alcotest;
open Haz3lcore;
open Poly;

/* ---- the law, on programs with a delimiter or two deleted ---- */

module Broken = {
  type token = {
    text: string,
    delimiter: bool,
  };
  let word = (text): list(token) => [
    {
      text,
      delimiter: false,
    },
  ];
  let delim = (text): list(token) => [
    {
      text,
      delimiter: true,
    },
  ];

  let pick = (r, xs) =>
    List.nth_exn(xs, Stdlib.Random.State.int(r, List.length(xs)));
  let int = Stdlib.Random.State.int;

  /* what follows a separator, on its line or on the next, at the level's
     indentation */
  let gap = (r, indent) =>
    word(pick(r, [" ", " ", "\n" ++ String.make(indent, ' ')]));

  let rec expression = (r, ~indent, depth): list(token) => {
    let sub = () => expression(r, ~indent, depth - 1);
    switch (depth <= 0 ? 0 : int(r, 12)) {
    | 1 => delim("(") @ sub() @ delim(")")
    | 2 => delim("[") @ sub() @ word(", ") @ sub() @ delim("]")
    | 3
    | 4 => sub() @ delim(";") @ gap(r, indent) @ sub()
    | 5
    | 6
    | 7 =>
      delim("let")
      @ word(" " ++ pick(r, ["x", "y"]) ++ " ")
      @ delim("=")
      @ word(" ")
      @ sub()
      @ word(" ")
      @ delim("in")
      @ gap(r, indent)
      @ sub()
    | 8 =>
      delim("if")
      @ word(" x ")
      @ delim("then")
      @ word(" ")
      @ sub()
      @ word(" ")
      @ delim("else")
      @ word(" ")
      @ sub()
    | 9 => sub() @ word(" + ") @ sub()
    | 11 =>
      delim("case")
      @ word(" ")
      @ sub()
      @ word(" | 1 => ")
      @ sub()
      @ word(" ")
      @ delim("end")
    | 10 => delim("fun") @ word(" x ") @ delim("->") @ word(" ") @ sub()
    | _ => word(pick(r, ["1", "2", "x"]))
    };
  };

  let members = (r, ~indent, depth): list(token) =>
    List.init(
      1 + int(r, 3),
      ~f=k => {
        let body = expression(r, ~indent=indent + 2, depth);
        (k == 0 ? [] : word("\n" ++ String.make(indent, ' ')))
        @ (
          switch (int(r, 6)) {
          | 0 => body
          | 1 =>
            delim("test") @ word(" ") @ body @ word(" ") @ delim("end")
          | 2 =>
            delim("module")
            @ word(" N ")
            @ delim("=")
            @ word(" { let c = 1 }")
          | _ =>
            delim("let")
            @ word(" " ++ pick(r, ["a", "b"]) ++ " ")
            @ delim("=")
            @ word(" ")
            @ body
          }
        )
        @ delim(";");
      },
    )
    |> List.concat;

  let program = (r, ~root: Sort.t): list(token) =>
    switch (root, int(r, 4)) {
    | (Mod, _) => members(r, ~indent=0, 2)
    | (_, 0) =>
      delim("module")
      @ word(" M ")
      @ delim("=")
      @ word(" ")
      @ delim("{")
      @ word("\n  ")
      @ members(r, ~indent=2, 2)
      @ word("\n")
      @ delim("}")
      @ word(" ")
      @ delim("in")
      @ word("\n")
      @ expression(r, ~indent=0, 1)
    | _ => expression(r, ~indent=0, 4)
    };

  let opens = token =>
    List.mem(
      ["(", "[", "let", "if", "fun", "case", "test", "module"],
      token,
      ~equal=String.equal,
    );

  /* the `end` of the `case` or `test` at [i] */
  let end_of = (tokens: list(token), i: int): option(int) => {
    let rec go = (j, depth, ts: list(token)) =>
      switch (ts) {
      | [] => None
      | [{ text: "case" | "test", _ }, ...ts] => go(j + 1, depth + 1, ts)
      | [{ text: "end", _ }, ...ts] =>
        depth == 0 ? Some(j) : go(j + 1, depth - 1, ts)
      | [_, ...ts] => go(j + 1, depth, ts)
      };
    go(i + 1, 0, List.drop(tokens, i + 1));
  };

  /* a program, and which of its tokens to delete: one or two openers, and
     of a `case` its `end` too, or not */
  let source = (~root, seed: int): (list(token), list(int)) => {
    let r = Stdlib.Random.State.make([|seed|]);
    let tokens = program(r, ~root);
    let at =
      List.filter_mapi(tokens, ~f=(i, t) =>
        t.delimiter && opens(t.text) ? Some(i) : None
      );
    (
      tokens,
      List.is_empty(at)
        ? []
        : List.init(
            1 + int(r, 2),
            ~f=_ => {
              let i = pick(r, at);
              let both =
                String.equal(List.nth_exn(tokens, i).text, "case")
                && Stdlib.Random.State.bool(r);
              both ? [i, ...Option.to_list(end_of(tokens, i))] : [i];
            },
          )
          |> List.concat
          |> List.dedup_and_sort(~compare=Int.compare),
    );
  };

  let text = (~without=[], tokens) =>
    String.concat(
      List.mapi(tokens, ~f=(i, t) =>
        List.mem(without, i, ~equal=Int.equal) ? "" : t.text
      ),
    );

  /* [tokens] read whole, then the ones at [gone] deleted key by key, the
     last first: the forms they opened keep their other delimiters, where
     typing the rest would make names of `end` and `then` */
  let deleted = (~root, tokens, gone): Segment.t => {
    let z = Zipper.unzip(CorpusUtil.seg_of(~root, text(tokens)));
    let act = (z, a) =>
      switch (
        Perform.go(
          ~settings=Test_Editing.default_settings,
          ~statics=CachedStatics.empty,
          ~syntax=CachedSyntax.init(~root, z),
          ~root,
          a,
          {
            zipper: z,
            col_target: None,
          },
        )
      ) {
      | Ok(z) => z
      /* the caret is there already */
      | Error(Cant_move) => z
      | Error(_) => fail("inapplicable: " ++ text(tokens))
      };
    List.fold_right(
      gone,
      ~f=
        (i, z) => {
          let lines =
            String.split(text(List.take(tokens, i + 1)), ~on='\n');
          let after: Util.Point.t = {
            row: List.length(lines) - 1,
            col: String.length(List.last_exn(lines)),
          };
          let n = String.length(List.nth_exn(tokens, i).text);
          List.fold_left(
            ~f=act,
            ~init=z,
            [
              Action.Move(Point(after, None)),
              ...List.init(n, ~f=_ => Action.Destruct(Local(Left, ByChar))),
            ],
          );
        },
      ~init=z,
    )
    |> MakeTerm.semantic_source;
  };
};

let typed = (~root, src): Segment.t =>
  switch (CorpusUtil.typed_seg(~root, src)) {
  | Some(seg) => seg
  | None => fail("untypeable: " ++ src)
  };

let open_module = (seg: Segment.t): bool =>
  List.exists(Segment.incomplete_tiles_deep(seg), ~f=t =>
    Tile.label(t) == ["{", "}"] && Tile.r_shard(t) == 0
  );

/* completing item by item (complete_items) reads a segment as completing it
   whole (complete_segment_deep) does. LayerCheck.completion leaves open what
   the design does. On forms that lost their opening word or bracket, whose
   place is found by reading back over the items before; what is left of them
   typed, and deleted from the finished program. Not where that leaves a
   module's `{` open: the two add the `in`s it then lacks at other places */
let law = (~speed_level, ~count) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level,
    QCheck.Test.make(
      ~name="completion by items is completion, openers deleted",
      ~count,
      QCheck.(pair(bool, int_bound(0xffffff))),
      ((mod_root, seed)) => {
        let root: Sort.t = mod_root ? Mod : Exp;
        let (tokens, gone) = Broken.source(~root, seed);
        let src = Broken.text(~without=gone, tokens);
        List.for_all(
          [
            ("typed", typed(~root, src)),
            ("deleted", Broken.deleted(~root, tokens, gone)),
          ],
          ~f=((how, seg)) =>
          switch (LayerCheck.completion(~root, seg)) {
          | [] => true
          | _ when open_module(seg) => true
          | diffs =>
            QCheck.Test.fail_report(
              how ++ ":\n" ++ src ++ "\n" ++ LayerCheck.show(diffs),
            )
          }
        );
      },
    ),
  );

/* the smallest of each kind, and where the opener goes */
let openers: list((string, Sort.t, string, string)) = [
  ("over a `;`", Exp, "1;\n2)", "(1;\n2)"),
  ("over a `;` in a list", Exp, "1; 2]", "[1; 2]"),
  ("over an `in` on its line", Exp, "let x = 1 in 2)", "(let x = 1 in 2)"),
  (
    "over an `in`, to a list's start",
    Exp,
    "let x = 1 in x, 2]",
    "[let x = 1 in x, 2]",
  ),
  ("not over a line's `let`", Exp, "let x = 1 in\n2)", "let x = 1 in\n(2)"),
  (
    "over the second `let` of a line, not the first",
    Exp,
    "let x = 1 in let y = 2 in\n3)",
    "let x = 1 in (let y = 2 in\n3)",
  ),
];

/* compared without the spaces, which an inserted word has none of */
let completes = (~root, seg, want) => {
  let squash = String.filter(~f=c => !Char.is_whitespace(c));
  check(
    string,
    "alike",
    "",
    LayerCheck.show(LayerCheck.completion(~root, seg)),
  );
  let got = CanonicalCompletion.complete_items(~sort=root, seg);
  check(
    string,
    "completed",
    squash(want),
    squash(Printer.of_segment(~holes="?", got.completed_seg)),
  );
};

let opener_case = ((name, root, src, want)) =>
  test_case("a lost opener: " ++ name, `Quick, () =>
    completes(~root, typed(~root, src), want)
  );

/* the opener of a member deleted: it goes back into its own member, not over
   the `;` that ends the one above */
let member_openers = [
  ("let a = [1];\n", "test", " 1 == 1 end;\nlet b = 2"),
  ("let a = 1; ", "test", " 1 == 1 end; let b = 2"),
  ("let a = 1;\n", "module", " N = { let c = 1 };\nlet b = 2"),
  ("let a = 1;\n", "case", " 2 | 1 => 2 end;\nlet b = 2"),
  ("let a = 1;\n", "(", "2 + 1);\nlet b = 2"),
  ("let a = 1;\n", "let", " b = (let c = 2 in\n  c);\n3"),
];

let member_case = ((above, opener, below)) =>
  test_case(
    "a member's lost opener: " ++ opener ++ below,
    `Quick,
    () => {
      let tokens = Broken.(word(above) @ delim(opener) @ word(below));
      completes(
        ~root=Mod,
        Broken.deleted(~root=Mod, tokens, [1]),
        Broken.text(tokens),
      );
    },
  );

/* a member that lost its `let` too: the bracket stays in its definition */
let member_two_case =
  test_case("a member's two lost openers", `Quick, () =>
    completes(
      ~root=Mod,
      Broken.deleted(
        ~root=Mod,
        Broken.(
          word("let a = 1;\n")
          @ delim("let")
          @ word(" b = ")
          @ delim("(")
          @ word("let c = 2 in\n  c);\n3")
        ),
        [1, 3],
      ),
      "let a = 1;\nlet b = let c = 2 in\n  (c);\n3",
    )
  );

/* a case that lost both its words: it takes the level its rule is on, not
   the item its rule is in */
let orphaned_rules = [
  ("alone", "", " x | 1 => 2 ", "", "case x | 1 => 2 end"),
  (
    "below a `let`",
    "let f = 1 in\n",
    " x | 1 => 2 ",
    "",
    "case let f = 1 in x | 1 => 2 end",
  ),
  (
    "between `;`s",
    "a;\n",
    " x | 1 => 2 ",
    ";\nb",
    "case a; x | 1 => 2; b end",
  ),
  (
    "in a definition",
    "let y = 1 in\nlet f = ",
    " x | 1 => 2 ",
    " in\nf",
    "let y = 1 in let f = case x | 1 => 2 end in f",
  ),
];
let orphaned_rule = ((name, above, rule, below, want)) =>
  test_case("a rule without its case, " ++ name, `Quick, () =>
    completes(
      ~root=Exp,
      Broken.(
        deleted(
          ~root=Exp,
          word(above)
          @ delim("case")
          @ word(rule)
          @ delim("end")
          @ word(below),
          [1, 3],
        )
      ),
      want,
    )
  );

/* a member at a Mod root that is a `let ... in`, its body deleted */
let chain_bodies = [
  ("let x = let a = 1 in ", "let x = let a = 1 in ?;\nlet y = 2;?"),
  ("let a = 1 in ", "let a = 1 in ?;\nlet y = 2;?"),
];
let chain_body = ((above, want)) =>
  test_case("a member's lost body: " ++ above, `Quick, () =>
    completes(
      ~root=Mod,
      Broken.(
        deleted(
          ~root=Mod,
          word(above) @ delim("a;") @ word("\nlet y = 2;"),
          [1],
        )
      ),
      want,
    )
  );

/* an unclosed module holds the members a blank line parts, and what is
   unfinished in one ends with it */
let open_lists: list((string, Sort.t, string, string)) = [
  (
    "a blank line, then a member",
    Exp,
    "module N = {\n  let a = 1;\n\n  let b = 2;\nN.a",
    "module N = {let a = 1; let b = 2;?} in N.a",
  ),
  (
    "a bracket open in a member, then a blank line",
    Exp,
    "module N = {\n  let x = (1 + 2\n\n  let y = 3;",
    "module N = {let x = (1 + 2); let y = 3;?} in ?",
  ),
  (
    "a bracket open in a member, then a blank line, in a module's cell",
    Mod,
    "module N = {\n  let x = (1 + 2\n\n  let y = 3;",
    "module N = {let x = (1 + 2); let y = 3;?}",
  ),
  (
    "a bracket open in a member, then a member",
    Mod,
    "module N = {\n  let x = (1 + 2\n  let y = 3;",
    "module N = {let x = (1 + 2); let y = 3;?}",
  ),
  (
    "a signature",
    Mod,
    "type S = {\n  let a : (Int\n\n  let b : Int;",
    "type S = {let a : (Int); let b : Int;?}",
  ),
];
let open_list = ((name, root, src, want)) =>
  test_case("an open module, " ++ name, `Quick, () =>
    completes(~root, typed(~root, src), want)
  );

/* Tab on one word puts it where completion shows it */
let one_in_open_list = () => {
  let seg =
    typed(~root=Mod, "module N = {\n  let x = (1 + 2\n\n  let y = 3;");
  let paren =
    List.find_exn(Segment.incomplete_tiles(seg), ~f=t =>
      Tile.label(t) == ["(", ")"]
    );
  check(
    option(string),
    "`)` alone",
    Some("module N = {\n  let x = (1 + 2);\n\n  let y = 3;?"),
    Option.map(
      ~f=Printer.of_segment(~holes="?", ~concave_holes="~"),
      CanonicalCompletion.materialize_one(~sort=Mod, seg, paren.id),
    ),
  );
};

/* a line of spaces is a blank line */
let blank_lines = () => {
  let completed = blank =>
    typed(~root=Exp, "let x = (\n    1 +\n" ++ blank ++ "\n    2");
  let want = "let x = (1 + ?) in 2";
  completes(~root=Exp, completed(""), want);
  completes(~root=Exp, completed("    "), want);
};

let tests = (
  "CompletionLaw",
  List.map(~f=opener_case, openers)
  @ List.map(~f=member_case, member_openers)
  @ List.map(~f=orphaned_rule, orphaned_rules)
  @ List.map(~f=chain_body, chain_bodies)
  @ List.map(~f=open_list, open_lists)
  @ [
    test_case("an open module, one word of it", `Quick, one_in_open_list),
    test_case("a blank line with spaces", `Quick, blank_lines),
    member_two_case,
    law(~speed_level=`Quick, ~count=100),
    law(~speed_level=`Slow, ~count=2000),
  ],
);
