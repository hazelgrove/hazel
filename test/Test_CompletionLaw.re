open Alcotest;
open Haz3lcore;
open Poly;

let rec without_space = (seg: Segment.t): Segment.t =>
  List.filter_map(
    seg,
    ~f=
      fun
      | Piece.Secondary(_) => None
      | Tile(t) =>
        Some(
          Piece.Tile({
            ...t,
            children: List.map(~f=without_space, t.children),
          }),
        )
      | (Grout(_) | Projector(_)) as p => Some(p),
  );

/* the completion kept per item against the whole segment's. Design leaves
   open: the ids of the grout each run mints. Not compared: on which side of
   a space or line break a restored word goes, which can differ, and which
   the term doesn't show */
let completion = (~root: Sort.t, source: Segment.t): list(string) => {
  let items = CanonicalCompletion.complete_items(~sort=root, source);
  let whole = CanonicalCompletion.complete_segment_deep(~sort=root, source);
  let text = Printer.of_segment(~holes="?", ~concave_holes="~");
  (
    Segment.equiv_mod_grout(
      without_space(whole.completed_seg),
      without_space(items.completed_seg),
    )
      ? []
      : [
        (
          Segment.equiv_mod_grout(
            ~mold_sorts=false,
            without_space(whole.completed_seg),
            without_space(items.completed_seg),
          )
            ? "sorts only, " : ""
        )
        ++ "whole:\n"
        ++ text(whole.completed_seg)
        ++ "\nper item:\n"
        ++ text(items.completed_seg),
      ]
  )
  @ (
    Test_CompletionItems.records_sorted(whole.shard_records)
    == Test_CompletionItems.records_sorted(items.shard_records)
      ? [] : ["shard records"]
  );
};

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

  /* a program, and which of its tokens to delete: one or two openers */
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
        : List.init(1 + int(r, 2), ~f=_ => pick(r, at))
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
          ~syntax=CachedSyntax.init(z),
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
   whole (complete_segment_deep) does. completion leaves open what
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
          switch (completion(~root, seg)) {
          | [] => true
          | _ when open_module(seg) => true
          | diffs =>
            QCheck.Test.fail_report(
              how ++ ":\n" ++ src ++ "\n" ++ String.concat(~sep="\n", diffs),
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
    String.concat(~sep="\n", completion(~root, seg)),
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

let tests = (
  "CompletionLaw",
  List.map(~f=opener_case, openers)
  @ List.map(~f=member_case, member_openers)
  @ [
    member_two_case,
    law(~speed_level=`Quick, ~count=100),
    law(~speed_level=`Slow, ~count=2000),
  ],
);
