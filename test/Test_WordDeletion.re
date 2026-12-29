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

let word = (token, pos) => {
  let n = Unicode.length(token);
  let quote = token.[0];
  if (String.contains({|"`#|}, quote)
      && Char.equal(quote, token.[String.length(token) - 1])
      && String.count(token, ~f=c => c == quote) == 2
      && (quote == '#' || !String.contains(token, '\n'))) {
    let (left, right) = Unicode.split_nth(token, pos);
    let left = String.drop_prefix(left, 1) |> Unicode.to_list |> List.rev;
    let right = String.drop_suffix(right, 1) |> Unicode.to_list;
    (pos - count(Left, left), pos + count(Right, right));
  } else {
    (0, n);
  };
};

/* Reach a caret as an arrow key would, including in a shard or after
   a projector. Draw from the interiors so both directions get a cut. */
let interiors = z => {
  let rec go = (found, z: Zipper.t) => {
    let found =
      switch (z.caret, Zipper.generalized_neighbor(Right, z)) {
      | (Inner(i), Some(p)) =>
        let t = Option.value_exn(Piece.token_of(p));
        let (lo, hi) = word(t, i + 1);
        [(z, i + 1 - lo, hi - i - 1), ...found];
      | _ => found
      };
    switch (Move.by_char(Right, z)) {
    | Some(next) => go(found, next)
    | None => found
    };
  };
  go([], Move.to_start(Move.unselect_at_focus(z)));
};

let check = ((z: Zipper.t, left, right), d: Direction.t) => {
  let before = Test_Editing.text_at_caret(z);
  let (l, r) =
    switch (StringUtil.plain_split(before, "¦")) {
    | [l, r] => (l, r)
    | _ => failwith(before)
    };
  let expected =
    d == Left
      ? fst(Unicode.split_nth(l, Unicode.length(l) - left)) ++ "¦" ++ r
      : l ++ "¦" ++ snd(Unicode.split_nth(r, right));
  let a = Action.Destruct(Local(d, ByToken));
  let fail = msg =>
    QCheck.Test.fail_reportf(
      "%s in %s, expected %s, %s",
      Action.show(a),
      before,
      expected,
      msg,
    );
  let after =
    switch (Test_Editing.perform_one(a, z)) {
    | Ok(result) => result
    | Error(err) => fail(Action.Failure.show(err))
    };
  let actual = Test_Editing.text_at_caret(after);
  if (actual != expected) {
    fail("got " ++ actual);
  };
  let steps =
    List.init(d == Left ? left : right, ~f=_ =>
      Action.Select(Resize(Local(d, ByChar)))
    );
  let by_selection =
    Test_Editing.perform(z, steps @ [Destruct(Local(Left, ByChar))]);
  /* A selection leaves its remainder in one piece, even if typing it
     would give several (e.g. >>). Compare the visible result and which
     original ids survive. The typing tests check the new pieces. */
  if (Test_Editing.text_at_caret(by_selection) != expected) {
    fail("different from selecting those characters and pressing Backspace");
  };
  /* Compare ids only for pieces which are unchanged in both readings.
     In x+1¦.2 the dot joins + when typed and stays in .2 when selected. */
  let rec stable = (xs: Segment.t, ys: Segment.t) =>
    switch (xs, ys) {
    | ([x, ...xs], [y, ...ys]) when EditingPrelude.equal_piece(x, y) =>
      if (!Piece.is_grout(x)
          && List.mem(
               Segment.ids(Zipper.zip(z)),
               Piece.id(x),
               ~equal=Id.equal,
             )
          && Piece.id(x) != Piece.id(y)) {
        fail("lost the id of an unchanged piece");
      };
      stable(xs, ys);
    | _ => ()
    };
  let xs = Zipper.zip(by_selection);
  let ys = Zipper.zip(after);
  stable(xs, ys);
  stable(List.rev(xs), List.rev(ys));
  if (z.refractors.manuals != after.refractors.manuals) {
    fail("changed probes");
  };
};

let programs = [|
  "let total = 123 in total + 1",
  "x abc",
  "x+abc",
  "x=>>y",
  "^^fold(x)&&yz",
  "test 1 end",
  "test 1 xend",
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
|];

let law =
  QuickAndSlow.law(
    ~quick=40,
    ~count=600,
    "deleting inside a word stops at its edge and preserves everything else",
    QCheck.pair(
      Test_RoundtripFuzz.edits_of(programs),
      QCheck.int_bound(1000),
    ),
    (((start, _, _) as edits, n)) => {
      let z =
        n mod 2 == 0
          ? Test_Editing.parse_text(programs[start])
          : snd(
              Test_RoundtripFuzz.edited(
                programs,
                ~edit=k => [Test_RoundtripFuzz.wide_action_of(k)],
                edits,
              ),
            );
      let choices = interiors(z);
      QCheck.assume(!List.is_empty(choices));
      let pick = List.nth_exn(choices, n / 2 mod List.length(choices));
      check(pick, Left);
      check(pick, Right);
      true;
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
      check(pick, Left);
      check(pick, Right);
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
        let z = perform(z, [Destruct(Local(d, ByToken))]);
        Alcotest.(check(option(string)))(
          "valid caret",
          None,
          Test_SelectionEdits.caret_fault(z),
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
        mv_l(3) @ [Insert("\xcc\x81"), ...mv_r(2)],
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

let tests = ("Editing.DeleteWord", [wrapped_name, ...unicode_cases] @ law);
