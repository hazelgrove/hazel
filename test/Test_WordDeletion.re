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
        [(z, i + 1, lo, hi), ...found];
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
          Printer.of_segment([p])
        );
      [(at, Piece.id(p), text), ...walk(at + String.length(text), next)];
    | (None, None) => []
    | (Some(_), None) => failwith("cannot move over a visible piece")
    | (None, Some(_)) => failwith("moved without a right neighbor")
    };
  walk(0, Move.to_start(z));
};

let check = ((z: Zipper.t, pos, lo, hi), d: Direction.t) => {
  let (start, stop) = d == Left ? (lo, pos) : (pos, hi);
  let n = stop - start;
  let (text, offset) as before = Test_Editing.text_and_caret(z);
  let (l, r) = (
    String.prefix(text, offset),
    String.drop_prefix(text, offset),
  );
  let expected =
    d == Left
      ? {
        let l = fst(Unicode.split_nth(l, Unicode.length(l) - n));
        (l ++ r, String.length(l));
      }
      : (l ++ snd(Unicode.split_nth(r, n)), offset);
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

  let token = Zipper.caret_token(z) |> Option.value_exn;
  let remainder =
    fst(Unicode.split_nth(token, start))
    ++ snd(Unicode.split_nth(token, stop));
  let by_char =
    Test_Editing.perform(
      z,
      List.init(n, ~f=_ => Action.Destruct(Local(d, ByChar))),
    );
  let split =
    Token.is_potential_operator(remainder)
    && !Form.is_potential_token(remainder);
  if (!split && Test_Editing.text_and_caret(by_char) != actual) {
    fail("by character gave " ++ Test_Editing.text_at_caret(by_char));
  };
  if (by_char.refractors.manuals != after.refractors.manuals) {
    fail("changed probes");
  };
  /* A transient keyword can reassign a shard to another form. In
     lxl¦et, typing Backspace three times visits let and gives its id
     to = and in. Compare the pieces that survived, including a cut
     operand with the same id, not newly assembled shards. */
  let original = pieces(z);
  let result = pieces(after);
  let cut =
    Piece.id(Option.value_exn(Zipper.generalized_neighbor(Right, z)));
  /* Since #2888 the character path reads .23 as two tokens.
     A word cut must additionally keep that operand and its probe. */
  if (Token.is_potential_operand(token)
      && !Token.is_potential_operand(remainder)
      && !
           List.exists(result, ~f=((_, id, text)) =>
             id == cut && text == remainder
           )) {
    fail("lost the cut operand or its id");
  };
  List.iter(
    pieces(by_char),
    ~f=((at, id, text) as piece) => {
      let survives =
        List.exists(original, ~f=((_, old, t)) => id == old && text == t)
        || id == cut
        && !split
        && text == remainder;
      if (survives && !List.mem(result, piece, ~equal=Poly.equal)) {
        fail(Printf.sprintf("lost %s or its id at %d", text, at));
      };
    },
  );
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

let law =
  QuickAndSlow.law(
    ~quick=40,
    ~count=600,
    "word deletion takes the modeled range and preserves the same pieces as character deletion",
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
      List.iter(
        interiors(z),
        ~f=pick => {
          check(pick, Left);
          check(pick, Right);
        },
      );
      let pick =
        List.find_exn(interiors(z), ~f=((z, _, _, _)) =>
          Test_Editing.text_at_caret(z) == "testcas¦e end"
        );
      check(pick, Left);
      let (z, _, _, _) = pick;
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
        List.map(positions, ~f=((z, _, _, _)) =>
          snd(Test_Editing.text_and_caret(z))
        ),
      );
      List.iter(
        positions,
        ~f=pick => {
          check(pick, Left);
          check(pick, Right);
        },
      );
    },
  );

let tests = (
  "Editing.DeleteWord",
  [literal_bar, wrapped_name, nested_end, ...unicode_cases] @ law,
);
