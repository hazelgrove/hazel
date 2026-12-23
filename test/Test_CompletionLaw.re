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
    switch (depth <= 0 ? 0 : int(r, 11)) {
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
          int(r, 4) == 0
            ? body
            : delim("let")
              @ word(" " ++ pick(r, ["a", "b"]) ++ " ")
              @ delim("=")
              @ word(" ")
              @ body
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

  /* [tokens] without [n] of the delimiters [which] takes */
  let delete = (r, ~which, n, tokens: list(token)): string => {
    let at =
      List.filter_mapi(tokens, ~f=(i, t) =>
        t.delimiter && which(t.text) ? Some(i) : None
      );
    let gone = List.is_empty(at) ? [] : List.init(n, ~f=_ => pick(r, at));
    String.concat(
      List.mapi(tokens, ~f=(i, t) =>
        List.mem(gone, i, ~equal=Int.equal) ? "" : t.text
      ),
    );
  };

  let opens = token =>
    List.mem(
      ["(", "[", "{", "let", "if", "fun"],
      token,
      ~equal=String.equal,
    );

  let source = (~root, ~which, seed: int): string => {
    let r = Stdlib.Random.State.make([|seed|]);
    let tokens = program(r, ~root);
    delete(r, ~which, 1 + int(r, 2), tokens);
  };
};

/* completing item by item (complete_items) reads [src] as completing it
   whole (complete_segment_deep) does. LayerCheck.completion leaves open what
   the design does */
let differences = (~root: Sort.t, src: string): list(LayerCheck.diff) =>
  switch (CorpusUtil.typed_seg(~root, src)) {
  | Some(seg) => LayerCheck.completion(~root, seg)
  | None => fail("untypeable: " ++ src)
  };

/* forms that lost their opening word or bracket, whose place is found by
   reading back over the items before */
let law = (~speed_level, ~count) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level,
    QCheck.Test.make(
      ~name="completion by items is completion, openers deleted",
      ~count,
      QCheck.(pair(bool, int_bound(0xffffff))),
      ((mod_root, seed)) => {
        let root: Sort.t = mod_root ? Mod : Exp;
        let src = Broken.source(~root, ~which=Broken.opens, seed);
        switch (differences(~root, src)) {
        | [] => true
        | diffs =>
          QCheck.Test.fail_report(src ++ "\n" ++ LayerCheck.show(diffs))
        };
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

let opener_case = ((name, root, src, want)) =>
  test_case(
    "a lost opener: " ++ name,
    `Quick,
    () => {
      check(string, "alike", "", LayerCheck.show(differences(~root, src)));
      let seg = Option.value_exn(CorpusUtil.typed_seg(~root, src));
      let got = CanonicalCompletion.complete_items(~sort=root, seg);
      check(
        string,
        "completed",
        want,
        Printer.of_segment(~holes="?", got.completed_seg),
      );
    },
  );

let tests = (
  "CompletionLaw",
  List.map(~f=opener_case, openers)
  @ [
    law(~speed_level=`Quick, ~count=100),
    law(~speed_level=`Slow, ~count=2000),
  ],
);
