open Haz3lcore;
open Util;
open Poly;

/* A code word is a token, including a single delimiter of a form.
   A text word lives inside a pair of delimiters. An unfinished tile
   starting with # can be left behind by wrapping just a closing #. */
let letter =
  StringUtil.(
    unicode_match(unicode_regexp({|^[_\p{Alphabetic}\p{Number}\p{Mark}]|}))
  );

let word = (token, pos) => {
  let chars = Unicode.to_array(token);
  let n = Array.length(chars);
  switch (chars[0]) {
  | "\""
  | "#"
  | "`"
      when
        chars[0] == chars[n - 1]
        && String.count(token, ~f=c => c == token.[0]) == 2
        && (chars[0] == "#" || !String.contains(token, '\n')) =>
    let rec left = i => i > 1 && letter(chars[i - 1]) ? left(i - 1) : i;
    let rec right = i => i < n - 1 && letter(chars[i]) ? right(i + 1) : i;
    (left(pos), right(pos));
  | _ => (0, n)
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
        lo < i + 1 && i + 1 < hi
          ? [(z, i + 1 - lo, hi - i - 1), ...found] : found;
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

let cluster_merge_caret_in_bounds =
  Alcotest.test_case(
    "deleting text that merges a cluster with a delimiter keeps caret in bounds",
    `Quick,
    () => {
      /* U+0600 (Prepend) before a newline is its own grapheme in `#\u0600\na#`.
         Deleting `\na` merges U+0600 with the closing `#`, shortening the token
         to 2 clusters; the caret must stay within bounds so further edits work. */
      let z =
        Test_Editing.perform(
          Zipper.init(),
          [
            Insert("#"),
            Insert("x"),
            Insert("\n"),
            Insert("a"),
            Move(Start),
            Move(Local(Right, ByChar)),
            Move(Local(Right, ByChar)),
            Insert("\xd8\x80"),
            Move(Local(Left, ByChar)),
            Destruct(Local(Left, ByChar)),
            Move(Local(Right, ByChar)),
          ],
        );
      let after =
        Test_Editing.perform(z, [Destruct(Local(Right, ByToken))]);
      Alcotest.(check(option(string)))(
        "no caret fault",
        None,
        Test_SelectionEdits.caret_fault(after),
      );
      ignore(
        Test_Editing.perform(after, [Destruct(Local(Right, ByChar))]),
      );
    },
  );

let delimiter_attached_content =
  Alcotest.test_case(
    "word deletion removes content attached to opening or closing delimiter",
    `Quick,
    () => {
      let check_open = (name, delim) => {
        /* Insert a combining acute accent (U+0301) right after the opening
           delimiter, then move before the closing delimiter and delete left. */
        let z =
          Test_Editing.perform(
            Zipper.init(),
            [
              Insert(delim),
              Insert("a"),
              Insert("b"),
              Insert("c"),
              Move(Local(Left, ByChar)),
              Move(Local(Left, ByChar)),
              Move(Local(Left, ByChar)),
              Insert("\xcc\x81"),
              Move(Local(Right, ByChar)),
              Move(Local(Right, ByChar)),
            ],
          );
        let after =
          Test_Editing.perform(z, [Destruct(Local(Left, ByToken))]);
        Alcotest.(check(string))(
          name,
          delim ++ "¦" ++ delim,
          Test_Editing.text_at_caret(after),
        );
      };
      check_open("string with leading combining mark", "\"");
      check_open("comment with leading combining mark", "#");
      check_open("quoted label with leading combining mark", "`");
      /* Prepend char (U+0600) immediately before closing quote: two forward
         word deletes clear `bc` and then U+0600, keeping the closing quote. */
      let z_close =
        Test_Editing.perform(
          Zipper.init(),
          [
            Insert("\""),
            Insert("a"),
            Insert("b"),
            Insert("c"),
            Insert("\xd8\x80"),
            Move(Local(Left, ByChar)),
            Move(Local(Left, ByChar)),
            Move(Local(Left, ByChar)),
          ],
        );
      let after_close =
        Test_Editing.perform(
          z_close,
          [
            Destruct(Local(Right, ByToken)),
            Destruct(Local(Right, ByToken)),
          ],
        );
      Alcotest.(check(string))(
        "string with trailing prepend character",
        "\"a¦\"",
        Test_Editing.text_at_caret(after_close),
      );
    },
  );

let tests = (
  "Editing.DeleteWord",
  [
    wrapped_name,
    cluster_merge_caret_in_bounds,
    delimiter_attached_content,
    ...law,
  ],
);
