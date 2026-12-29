open Haz3lcore;
open Util;
open Poly;

/* Model VS Code's cursorWordOperations.ts (deleteWordLeft/Right).
   Its default separators are the ASCII punctuation except underscore.
   Group a line into runs, then choose which runs a key takes. */
let kind = c =>
  switch (c.[0]) {
  | ' '
  | '\t' => `Space
  | '\n'
  | '\r' => `Break
  | '!' .. '/'
  | ':' .. '@'
  | '[' .. '^'
  | '`'
  | '{' .. '~' => `Separator
  | _ => `Word
  };

let count = (d: Direction.t, chars) => {
  let runs =
    List.group(chars, ~break=(a, b) =>
      kind(a) == `Break || kind(a) != kind(b)
    );
  switch (runs) {
  | [] => 0
  | [[x], [y, ...ys], ..._]
      when
        d == Left
        && kind(x) == `Space
        && kind(y) != `Break
        || d == Right
        && kind(x) == `Break
        && kind(y) == `Space =>
    2 + List.length(ys)
  | [run, ..._] => List.length(run)
  };
};

/* Count removable bytes on the chosen side. Loaded strings and labels
   can span lines, and the delimiters are bytes even if they share a
   grapheme with content. */
let model = (token, pos, d: Direction.t) => {
  let (l, r) = Unicode.split_nth(token, pos);
  let q = token.[0];
  let quoted =
    String.contains({|"`#|}, q)
    && token.[String.length(token) - 1] == q
    && String.count(token, ~f=c => c == q) == 2;
  let chars =
    switch (d) {
    | Left =>
      String.drop_prefix(l, quoted ? 1 : 0) |> Unicode.to_list |> List.rev
    | Right => String.drop_suffix(r, quoted ? 1 : 0) |> Unicode.to_list
    };
  let n = quoted ? count(d, chars) : List.length(chars);
  let bytes = List.take(chars, n) |> String.concat |> String.length;
  let (pre, post) =
    d == Left
      ? (String.drop_suffix(l, bytes), r)
      : (l, String.drop_prefix(r, bytes));
  let kept = pre ++ post;
  /* If the seam is inside a new cluster, take its far edge unless
     that would cross the closing quote. */
  let rec boundary = (at, cs) =>
    switch (cs) {
    | []
    | [_] when quoted => at
    | [c, ...cs] when at < String.length(pre) =>
      boundary(at + String.length(c), cs)
    | []
    | [_, ..._] => at
    };
  (String.length(l), kept, boundary(0, Unicode.to_list(kept)), n);
};

/* Character keys are a reference only while each step removes the
   intended grapheme. Deleting the space in 🇦 🇧 joins the indicators. */
let replayable = (token, pos, d: Direction.t, n, kept) => {
  let chars = Unicode.to_list(token);
  List.for_all(
    List.init(n, ~f=i => i + 1),
    ~f=k => {
      let start = d == Left ? pos - k : pos;
      let rest = List.take(chars, start) @ List.drop(chars, start + k);
      let text = String.concat(rest);
      Unicode.to_list(text) == rest && (k < n || text == kept);
    },
  );
};

/* Reach a caret as an arrow key would, including in a shard or after
   a projector. Draw from the interiors so both directions get a cut. */
let interiors = z => {
  let rec go = (found, z: Zipper.t) => {
    let found =
      switch (z.caret, Zipper.generalized_neighbor(Right, z)) {
      | (Inner(i), Some(p)) =>
        let t = Option.value_exn(Piece.token_of(p));
        [(z, t, i + 1), ...found];
      | (Inner(_), None) => failwith("inner caret without a right neighbor")
      | (Outer, _) => found
      };
    switch (Move.by_char(Right, z)) {
    | Some(next) => go(found, next)
    | None => found
    };
  };
  go([], Move.to_start(Move.unselect_at_focus(z)));
};

/* Walk into nested forms. Record positions as offsets in the same
   grout-free spelling on both sides, including projectors. */
let pieces = z => {
  let rec walk = (at, z) =>
    switch (Zipper.generalized_neighbor(Right, z), Zipper.move(Right, z)) {
    /* A hole has no spelling of its own but can hold typed spaces. */
    | (Some(Grout(g)), Some(next)) => walk(at + g.spaces, next)
    | (Some(p), Some(next)) =>
      let text =
        Option.value_or_thunk(Piece.token_of(p), ~default=() =>
          Printer.of_segment(~holes="", ~concave_holes="", [p])
        );
      [(at, Piece.id(p), text), ...walk(at + String.length(text), next)];
    | (None, None) => []
    | (Some(_), None) => failwith("cannot move over a visible piece")
    | (None, Some(_)) => failwith("moved without a right neighbor")
    };
  walk(0, Move.to_start(z));
};

let compared = QuickAndSlow.aim(~minimum=900, "word cuts checked");
let replayed = QuickAndSlow.aim(~minimum=500, "compared to character keys");
let joined = QuickAndSlow.aim("grapheme changes");
let splits = QuickAndSlow.aim("operator splits");
let empty = QuickAndSlow.aim("empty cuts");
let fragments = QuickAndSlow.aim("fragment cuts");
let repeated = QuickAndSlow.aim(~minimum=10, "second-cut positions");
let dots = QuickAndSlow.aim("all-dot cuts");
let forms = QuickAndSlow.aim("form and hole comparisons");

let check = ((z: Zipper.t, token, pos), d: Direction.t) => {
  let (prefix, remainder, caret, n) = model(token, pos, d);
  let (text, offset) as before = Test_Editing.text_and_caret(z);
  let at = offset - prefix;
  let expected = (
    String.prefix(text, at)
    ++ remainder
    ++ String.drop_prefix(text, at + String.length(token)),
    at + caret,
  );
  let a = Action.Destruct(Local(d, ByToken));
  let fail = msg =>
    QCheck.Test.fail_reportf(
      "%s in %s, expected %s, %s",
      Action.show(a),
      Test_Editing.marked(before),
      Test_Editing.marked(expected),
      msg,
    );
  let after =
    switch (Test_Editing.perform_one(a, z)) {
    | Error(Cant_destruct) when n == 0 => z
    | Ok(_) when n == 0 => fail("recorded an empty edit")
    | Ok(result) => result
    | Error(err) => fail(Action.Failure.show(err))
    };
  if (!Test_SelectionEdits.caret_is_in_a_token(after)) {
    fail("caret is outside its token");
  };
  let actual = Test_Editing.text_and_caret(after);
  if (actual != expected) {
    fail("got " ++ Test_Editing.marked(actual));
  };

  QuickAndSlow.reach(compared);
  let original = pieces(z);
  let result = pieces(after);
  /* A keyword exposed by the cut can take its opener's ID. Check
     the pairing against character deletion, including the old closer. */
  let delimiter =
    Token.is_potential_operand(remainder)
    && List.mem(Form.delims, remainder, ~equal=String.equal);
  /* When only dots remain, character deletion can join the last dot to the preceding operator too. */
  let all_dots = String.for_all(token, ~f=c => c == '.');
  if (all_dots) {
    QuickAndSlow.reach(dots);
  };
  /* A character edit may split a fractional operand and lose its probe.
     At a grapheme join the next key could remove different characters.
     In both cases require each original piece, shifted by the cut. */
  let fragment =
    token.[0] == '.'
    && !Token.is_potential_operator(token)
    && !delimiter
    || Token.is_potential_operand(token)
    && !Token.is_potential_operand(remainder);
  let (manuals, wanted) =
    if (fragment || !replayable(token, pos, d, n, remainder)) {
      QuickAndSlow.reach(fragment ? fragments : joined);
      let delta = String.length(remainder) - String.length(token);
      let shifted = ((i, id, t)) =>
        i == at ? (i, id, remainder) : (i > at ? i + delta : i, id, t);
      (z.refractors.manuals, List.map(original, ~f=shifted));
    } else {
      let by_char =
        Test_Editing.perform(
          z,
          List.init(n, ~f=_ => Action.Destruct(Local(d, ByChar))),
        );
      let split =
        Token.is_potential_operator(remainder)
        && !Form.is_potential_token(remainder);
      if (n == 0) {
        QuickAndSlow.reach(empty);
      } else if (split) {
        QuickAndSlow.reach(splits);
      } else {
        QuickAndSlow.reach(replayed);
        if (delimiter || Token.is_potential_operator(token)) {
          QuickAndSlow.reach(forms);
          if (!
                EditingPrelude.equal_segment(
                  Zipper.zip(by_char),
                  Zipper.zip(after),
                )) {
            fail("character keys gave different forms or holes");
          };
        };
        if (Test_Editing.text_and_caret(by_char) != actual) {
          fail("by character gave " ++ Test_Editing.text_at_caret(by_char));
        };
      };
      /* In lxl¦et the character keys briefly spell let, which can
         reassign = and in. Compare surviving pieces, not fresh shards. */
      let cut =
        Piece.id(Option.value_exn(Zipper.generalized_neighbor(Right, z)));
      let survives = ((_, id, t)) =>
        List.exists(original, ~f=((_, old, text)) => id == old && t == text)
        || id == cut
        && !split
        && (t == remainder || Token.is_potential_operator(token));
      (
        by_char.refractors.manuals,
        List.filter(pieces(by_char), ~f=survives),
      );
    };
  if (manuals != after.refractors.manuals) {
    fail("changed probes");
  };
  /* A hole can release an owed space as a new piece. */
  List.iter(wanted, ~f=((at, _, text) as piece) =>
    if (!List.mem(result, piece, ~equal=Poly.equal)) {
      fail(Printf.sprintf("lost %s or its id at %d", text, at));
    }
  );
  after;
};

let both = pick => {
  ignore(check(pick, Left));
  ignore(check(pick, Right));
};

let programs = [|
  "let total = 123 in total + 1",
  "x abc",
  "x+abc",
  "x=>>y",
  "^^fold(x)&&yz",
  "test 1 end",
  "test 1 xend",
  "test test 1 endx end",
  "1 <!= 2",
  "1. +-. 2.",
  "f@<Int**->",
  "test 1 endx",
  "if x then y else z",
  "case xyz | Some(foo) => foo | None => 1 end",
  "type T = [Int] in fun (xs : T) -> xs",
  "{ let number = 11; type Pair = (Int, Int) }",
  "x + \"hi there, now!\"",
  "x #a word\nseveral words# + 123",
  "(`the label`=somebody)",
  "^^probe(100) + ^^fold(foo) + variable",
  "let long_name = 123.45 in \"café tea\"",
  "xlet x = 1 in x",
  "test case end",
  "test test end",
  "test end end",
  "x + \"red♥️blue\"",
  "x>>>.y",
  "1<=.2",
  "123.45>",
  "let a =1.2 in a",
  "let a =12.34 in a",
  "fun x ->1.2",
  "case x | 1 =>1.2 end",
  "(a=1.2)",
  "1 :1.2",
  "{ 1.let x = 1 }",
  "1 : 1.poly a -> a",
  "^^probe(1.23)",
  "^^probe(12.34)",
  "let a =1. in a",
  "fun x ->1.",
  "lxlet x = 1 in x",
  "x+1.23",
  "fun x -> x",
  "let x = 1 in x",
  "()",
  "[]",
  "{}",
  "a + () + [()]",
  "let x = 1 inner x",
  "\"hello, world!  two?!\"",
  "\"aⒶ élan, ♥️red\"",
  "#foo\n  bar\n\naa#",
  "(`a_b?! c`=12)",
  "#á\tb - c#",
  "^^probe(\"élan aa\")",
|];

let loaded = [|
  "\"ab\n  cd\"",
  "`ab\n  cd`",
  "#ab\n  cd#",
  "\"🇦 🇧\"",
  "\"ᄀ ᅡ\"",
  "\"a¦b\"",
|];

/* Reach the fraction by editing, since loading .23 would split it. */
let decimals = [|
  "let a =^^probe(1.23) in a",
  "test 1 1.end",
  "test 1 1...end",
  "let a = 1 1.in x",
  "let a =^^probe(1..23) in a",
  "let a =^^probe(1..) in a",
  "let a =1.23 in a",
  "fun x ->1.234",
  "case x | 1 =>1.23 end",
  "(a=1.2345)",
  "1 :1.23",
|];
let fraction = text => {
  let z = Test_Editing.parse_text(text);
  let (z, _, _) =
    List.find_exn(interiors(z), ~f=((_, t, i)) =>
      i == 1 && String.is_prefix(t, ~prefix="1.")
    );
  let z = Test_Editing.perform(z, [Destruct(Local(Left, ByToken))]);
  let choices = interiors(z) |> List.filter(~f=((_, t, _)) => t.[0] == '.');
  if (List.is_empty(choices)) {
    failwith("missing fractional remainder in " ++ text);
  };
  choices;
};

let law =
  QuickAndSlow.law(
    ~quick=40,
    ~count=600,
    ~aims=[
      compared,
      replayed,
      empty,
      splits,
      joined,
      fragments,
      repeated,
      dots,
      forms,
    ],
    "word deletion takes the modeled range and preserves surviving pieces and probes",
    QCheck.pair(
      Test_RoundtripFuzz.edits_of(programs),
      QCheck.int_bound(1000),
    ),
    (((start, _, _) as edits, n)) => {
      let choices =
        switch (n mod 8) {
        | 0 =>
          QuickAndSlow.reach(repeated);
          fraction(decimals[start mod Array.length(decimals)]);
        | 1 =>
          interiors(
            Test_Editing.parse_text(loaded[start mod Array.length(loaded)]),
          )
        | 2
        | 4
        | 6 => interiors(Test_Editing.parse_text(programs[start]))
        | _ =>
          let (_, z) =
            Test_RoundtripFuzz.edited(
              programs,
              ~edit=k => [Test_RoundtripFuzz.wide_action_of(k)],
              edits,
            );
          interiors(z);
        };
      QCheck.assume(!List.is_empty(choices));
      both(List.nth_exn(choices, n / 8 mod List.length(choices)));
      true;
    },
  );

/* Removing a space puts two leading shards together. Once case is
   shortened, the remaining end can complete test before test merges. */
let nested_end =
  Alcotest.test_case(
    "the same end survives next to a shortened keyword",
    `Quick,
    () => {
      let z =
        Test_Editing.perform(
          Test_Editing.parse_text("test case end"),
          Test_Editing.mv_l_token(4) @ [Destruct(Local(Left, ByChar))],
        );
      List.iter(interiors(z), ~f=both);
      let pick =
        List.find_exn(interiors(z), ~f=((z, _, _)) =>
          Test_Editing.text_at_caret(z) == "testcas¦e end"
        );
      let (z, _, _) = pick;
      let back = Action.Destruct(Local(Left, ByChar));
      let result = acts => Test_Editing.perform(z, acts) |> Zipper.zip;
      Alcotest.check(
        EditingPrelude.segment,
        "end completes test",
        result([back, back, back]),
        result([Destruct(Local(Left, ByToken))]),
      );
    },
  );

let wrapped_name =
  Alcotest.test_case(
    "shortening a name after wrapping a delimiter matches Backspace",
    `Quick,
    () => {
      /* Wrap just the opening parenthesis of (abc). This leaves two
         closing parentheses that a later structural repair can re-pair. */
      let z =
        Test_Editing.perform(
          Test_Editing.parse_with_caret("¦(abc)"),
          [Select(Resize(Local(Right, ByChar))), Insert("(")],
        );
      let pick = List.hd_exn(interiors(z));
      both(pick);
    },
  );

/* Enter a combining mark separately, as with a keyboard. Parsing a
   complete grapheme that spans a delimiter need not see that delimiter. */
let attached = (delim, body) =>
  Test_Editing.(
    perform(Zipper.init(), [Insert(delim), ...string_to_ltr_actions(body)])
  );

let unicode_cases = {
  open Action;
  open Test_Editing;
  let example = (init, d, goal, setup) =>
    Alcotest.test_case(
      init,
      `Quick,
      () => {
        let z = setup();
        Alcotest.(check(string))("before", init, text_at_caret(z));
        let pick =
          List.find_exn(interiors(z), ~f=((z, _, _)) =>
            text_at_caret(z) == init
          );
        let z = check(pick, d);
        Alcotest.(check(bool))(
          "valid caret",
          true,
          Test_SelectionEdits.caret_is_in_a_token(z),
        );
        Alcotest.(check(string))("after", goal, text_at_caret(z));
        ignore(perform(z, [Destruct(Local(Right, ByChar))]));
      },
    );
  let prepend = tail =>
    example(
      "#\xd8\x80¦\n" ++ tail ++ "#",
      Right,
      tail == "" ? "#¦\xd8\x80#" : "#\xd8\x80a¦#",
      () =>
      perform(
        attached("#", "x\n" ++ tail),
        [Move(Start), ...mv_r(2)]
        @ [
          Insert("\xd8\x80"),
          Move(Local(Left, ByChar)),
          Destruct(Local(Left, ByChar)),
          Move(Local(Right, ByChar)),
        ],
      )
    );
  let leading = delim =>
    example(delim ++ "\xcc\x81abc¦" ++ delim, Left, delim ++ "¦" ++ delim, () =>
      perform(
        attached(delim, "abc"),
        mv_l(3) @ [Insert("\xcc\x81"), ...mv_r(3)],
      )
    );
  [
    prepend("a"),
    prepend(""),
    leading("\""),
    leading("#"),
    leading("`"),
    example("\"a¦bc\xd8\x80\"", Right, "\"a¦\"", () =>
      perform(attached("\"", "abc"), [Insert("\xd8\x80"), ...mv_l(3)])
    ),
  ];
};

let literal_bar =
  Alcotest.test_case(
    "a literal broken bar is text at every caret position",
    `Quick,
    () => {
      let text = {|"a¦b"|};
      let positions = interiors(Test_Editing.parse_text(text)) |> List.rev;
      Alcotest.(check(list(int)))(
        "byte offsets",
        [1, 2, 4, 5],
        List.map(positions, ~f=((z, _, _)) =>
          snd(Test_Editing.text_and_caret(z))
        ),
      );
      List.iter(positions, ~f=both);
    },
  );

/* Walk real intermediate states. Parsing .end or .. from scratch would
   start with different pieces. Each step must find its own inner caret. */
let successive = (start, steps) =>
  Alcotest.test_case(start, `Quick, () =>
    ignore(
      List.fold(
        steps,
        ~init=Test_Editing.parse_text(start),
        ~f=(z, (token, pos, d)) => {
          let pick =
            List.find_exn(interiors(z), ~f=((_, t, i)) =>
              t == token && i == pos
            );
          check(pick, d);
        },
      ),
    )
  );

let tests = (
  "Editing.DeleteWord",
  [
    Alcotest.test_case("cut the fractional remainder again", `Quick, () =>
      Array.iter(decimals, ~f=text => List.iter(fraction(text), ~f=both))
    ),
    Alcotest.test_case("loaded quotes and joined graphemes", `Quick, () =>
      Array.iter(loaded, ~f=s =>
        List.iter(interiors(Test_Editing.parse_text(s)), ~f=both)
      )
    ),
    successive("test 1 1.end", [("1.end", 1, Left), (".end", 1, Left)]),
    successive(
      "test 1 1...end",
      [("1...end", 2, Left), ("..end", 2, Left)],
    ),
    successive("let a = 1 1.in x", [("1.in", 1, Left), (".in", 1, Left)]),
    successive(
      "let a =^^probe(1..23) in a",
      [
        ("1..23", 1, Left),
        ("..23", 3, Right),
        ("..2", 2, Right),
        ("..", 1, Right),
      ],
    ),
    successive(
      "let a =^^probe(1.2345) in a",
      [("1.2345", 1, Left), (".2345", 4, Right), (".234", 3, Right)],
    ),
    successive("1 <!= 2", [("!=", 1, Left)]),
    successive("1. +-. 2.", [("-.", 1, Left)]),
    successive("f@<Int**->", [("->", 1, Left)]),
    successive("test test 1 endx end", [("endx", 3, Right)]),
    successive("test test 1 xend end", [("xend", 1, Left)]),
    successive("let x = let y = 1 inx y in x", [("inx", 2, Right)]),
    successive(
      "if true then if true then 1 elsex 2 else 3",
      [("elsex", 4, Right)],
    ),
    successive("xlet ^^probe(=)^^probe(in)", [("xlet", 1, Left)]),
    literal_bar,
    wrapped_name,
    nested_end,
    ...unicode_cases,
  ]
  @ law,
);
