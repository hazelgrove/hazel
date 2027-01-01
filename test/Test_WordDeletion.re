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
  let (pre, post) =
    List.mem(["()", "[]", "{}"], token, ~equal=String.equal)
      ? ("", "") : (pre, post);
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
      let compound =
        switch (p) {
        | Tile(t) => Tile.arity(t) > 1
        | Grout(_)
        | Secondary(_)
        | Projector(_) => false
        };
      [
        (at, Piece.id(p), text, compound),
        ...walk(at + String.length(text), next),
      ];
    | (None, None) => []
    | (Some(_), None) => failwith("cannot move over a visible piece")
    | (None, Some(_)) => failwith("moved without a right neighbor")
    };
  walk(0, Move.to_start(z));
};

let compared = QuickAndSlow.aim(~minimum=900, "word cuts checked");
let whole = QuickAndSlow.aim(~minimum=10, "whole tokens");
let empty = QuickAndSlow.aim("empty cuts");
let retained = QuickAndSlow.aim(~minimum=500, "retained IDs");
let probed = QuickAndSlow.aim(~minimum=5, "retained manual probes");
let forms = QuickAndSlow.aim(~minimum=50, "form and hole comparisons");

/* Only a nonempty cut succeeds, leaving the modeled text and caret. */
let cuts_range = (z, a, n, expected, fail) => {
  let after =
    switch (Test_Editing.perform_one(a, z)) {
    | Error(Cant_destruct) when n == 0 => z
    | Ok(_) when n == 0 =>
      fail("recorded an empty edit");
      z;
    | Ok(result) => result
    | Error(err) =>
      fail(Action.Failure.show(err));
      z;
    };
  if (!Test_SelectionEdits.caret_is_in_a_token(after)) {
    fail("caret is outside its token");
  };
  let actual = Test_Editing.text_and_caret(after);
  if (actual != expected) {
    fail("got " ++ Test_Editing.marked(actual));
  };

  QuickAndSlow.reach(compared);
  after;
};

/* A join or one-character delimiter edit gives the same forms as character keys. */
let same_forms = (z, d, n, token, remainder, merged, after, fail) =>
  /* Retyping a run may also replace a neighbor, like 2 in 1<=¦.=2.
     Compare that run to ordinary keys. For a newly exposed keyword
     compare one key only, to avoid unrelated intermediate pairings. */
  if (merged
      || n == 1
      && remainder != ""
      && (
        Token.is_potential_operator(token)
        || List.mem(Form.delims, remainder, ~equal=String.equal)
      )) {
    let by_char =
      Test_Editing.perform(
        z,
        List.init(n, ~f=_ => Action.Destruct(Local(d, ByChar))),
      );
    if (!
          EditingPrelude.equal_segment(
            Zipper.zip(by_char),
            Zipper.zip(after),
          )) {
      fail("character keys gave different forms or holes");
    };
    QuickAndSlow.reach(forms);
    Some(pieces(by_char));
  } else {
    None;
  };

/* Unchanged independent neighbors keep their IDs through the splice. */
let keeps_neighbors =
    (original, result, token, remainder, at, reference, fail) => {
  /* Track independent neighbors through the splice. Retokenization
     can join their text and delimiter pairing can change ownership. */
  let delta = String.length(remainder) - String.length(token);
  List.iter(
    original,
    ~f=((i, id, t, compound)) => {
      let index = i > at ? i + delta : i;
      let survives =
        switch (reference) {
        | None => true
        | Some(ps) =>
          List.mem(ps, (index, id, t, compound), ~equal=Poly.equal)
        };
      if (i != at && !compound && survives) {
        switch (List.find(result, ~f=((j, _, s, _)) => j == index && s == t)) {
        | Some((_, now, _, false)) when id != now => fail("lost ID of " ++ t)
        | Some(_)
        | None => ()
        };
      };
    },
  );
};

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
  let after = cuts_range(z, a, n, expected, fail);
  let original = pieces(z);
  let result = pieces(after);
  let (_, cut, _, was_delimiter) =
    List.find_exn(original, ~f=((i, _, _, _)) => i == at);
  let at_cut = ((i, _, t, _)) =>
    i < at + String.length(remainder) && i + String.length(t) > at;
  /* A retained run may split or join its neighbors. */
  let touched = List.filter(result, ~f=at_cut);
  let tokens = List.map(touched, ~f=((_, _, t, _)) => t);
  let merged = remainder != "" && tokens != [remainder];
  let reference = same_forms(z, d, n, token, remainder, merged, after, fail);
  /* A standalone remainder keeps its identity and manual probes. */
  let keeps_remainder = () => {
    if (n == 0) {
      QuickAndSlow.reach(empty);
    } else if (remainder == "") {
      QuickAndSlow.reach(whole);
    } else {
      if (List.is_empty(tokens)
          || !List.for_all(tokens, ~f=Form.is_potential_token)) {
        fail("invalid remaining token");
      };
      let owns = ps =>
        List.exists(ps, ~f=((_, id, _, _) as p) => at_cut(p) && id == cut);
      /* A compound owns its delimiters, even when only its opener is present. */
      let standalone =
        !was_delimiter
        && List.for_all(touched, ~f=((_, _, _, compound)) => !compound);
      let keep =
        standalone
        && (!merged || Zipper.has_manual(z, cut))
        || Option.exists(reference, ~f=owns);
      if (keep) {
        if (!owns(result)
            || Zipper.has_manual(z, cut) != Zipper.has_manual(after, cut)) {
          fail("lost the remainder, its ID or its probe");
        };
        QuickAndSlow.reach(retained);
        if (Zipper.has_manual(z, cut)) {
          QuickAndSlow.reach(probed);
        };
      };
    };
    if (z.refractors.manuals != after.refractors.manuals) {
      fail("changed probes");
    };
  };

  keeps_remainder();
  keeps_neighbors(original, result, token, remainder, at, reference, fail);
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
  "1.^^probe(xif)",
  "1.^^probe(xlet)",
  "1.^^probe(xfun)",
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
  "^^probe(lxlet) x = 1 in x",
  "let a =^^probe(1.234) in a",
  "test 1 1.22end",
  "test 1.xend",
  "test 1 1...end",
  "let a =^^probe(1..23) in a",
  "let a =^^probe(..) in a",
  "let a =-. in a",
  "1.234",
  "1..",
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

let law =
  QuickAndSlow.law(
    ~quick=8,
    ~count=600,
    ~aims=[compared, whole, empty, retained, probed, forms],
    "word deletion takes the modeled range and preserves surviving pieces and probes",
    QCheck.pair(
      Test_RoundtripFuzz.edits_of(programs),
      QCheck.int_bound(1000),
    ),
    (((start, _, _) as edits, n)) => {
      let choices =
        switch (n mod 8) {
        | 1 =>
          interiors(
            Test_Editing.parse_text(loaded[start mod Array.length(loaded)]),
          )
        | 0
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

/* A word reaching a delimiter stops on its inner side, even when
   that delimiter shares its grapheme with part of the content. */
let word_at_quote = (d, z, goal) => {
  let start = Test_Editing.text_at_caret(z);
  let move = Test_Editing.perform(z, [Move(Local(d, ByToken))]);
  let range =
    Test_Editing.perform(z, [Select(Resize(Local(d, ByToken)))]);
  let caret = z => Test_Editing.text_at_caret(Zipper.unselect(z));
  Alcotest.(check(string))(
    "word movement from " ++ start,
    goal,
    caret(move),
  );
  Alcotest.(check(string))("word focus", goal, caret(range));
  Alcotest.(check(string))(
    "word anchor",
    start,
    caret(Zipper.toggle_focus(range)),
  );
};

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
    example(
      delim ++ "\xcc\x81abc¦" ++ delim,
      Left,
      delim ++ "¦" ++ delim,
      () => {
        let z =
          perform(
            attached(delim, "abc"),
            mv_l(3) @ [Insert("\xcc\x81"), ...mv_r(3)],
          );
        word_at_quote(Left, z, delim ++ "\xcc\x81¦abc" ++ delim);
        z;
      },
    );
  [
    prepend("a"),
    prepend(""),
    leading("\""),
    leading("#"),
    leading("`"),
    example(
      "\"a¦bc\xd8\x80\"",
      Right,
      "\"a¦\"",
      () => {
        let z =
          perform(
            attached("\"", "abc"),
            [Insert("\xd8\x80"), ...mv_l(3)],
          );
        word_at_quote(Right, z, "\"abc¦\xd8\x80\"");
        z;
      },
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

/* Each cut must find its own interior position. */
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

/* Drive real page history. A key declined at the edge leaves the
   previous caret in place and must not stop the rest of the sequence. */
let after_word = (~observe, text, distance, d, follow) => {
  open Test_EditSequence;
  let cut = Edit(Destruct(Local(d, ByToken)));
  run(
    ~attempt=ignore,
    ~observe=
      (before, key, _, m) => {
        let z = zipper(m);
        if (!Test_SelectionEdits.caret_is_in_a_token(z)) {
          QCheck.Test.fail_reportf(
            "invalid caret after %s in %s",
            show_key(key),
            text,
          );
        };
        if (key == cut) {
          if (zipper(before).caret == Outer) {
            QCheck.Test.fail_reportf("missed the interior of %s", text);
          };
          observe(z);
        };
      },
    [Edit(Paste(text))]
    @ List.init(distance, ~f=_ => Edit(Move(Local(Left, ByChar))))
    @ [cut, ...follow],
  );
};

let split_float =
  Alcotest.test_case(
    "1¦.234, word Backspace, three Rights, two Backspaces",
    `Quick,
    () => {
      open Test_EditSequence;
      let right = Edit(Move(Local(Right, ByChar)));
      let back = Edit(Destruct(Local(Left, ByChar)));
      after_word(
        ~observe=
          z =>
            Alcotest.(check(string))(
              "suffix survives",
              "¦.234",
              Test_Editing.text_at_caret(z),
            ),
        "1.234",
        4,
        Left,
        [right, right, right, back, back],
      );
    },
  );

let follow_law = {
  open Test_EditSequence;
  let starts = [|
    "12345",
    "1.234",
    "1..23",
    "1.22end",
    "11.23",
    "lxlet",
    "endx",
    "abc",
    {|"ab cd"|},
    "#ab cd#",
    "`ab cd`",
  |];
  let keys = [|
    left,
    Edit(Move(Local(Right, ByChar))),
    backspace,
    Edit(Destruct(Local(Right, ByChar))),
    Edit(Insert("a")),
    Edit(Insert("x")),
    Undo,
    Redo,
  |];
  let steps = QuickAndSlow.aim(~minimum=60, "following keys");
  QuickAndSlow.law(
    ~quick=5,
    ~count=60,
    ~aims=[steps],
    "ordinary keys after a word cut keep the caret legal",
    QCheck.triple(
      QCheck.int_bound(Array.length(starts) - 1),
      QCheck.int_bound(1000),
      QCheck.list_size(
        QCheck.Gen.int_range(1, 8),
        QCheck.int_bound(Array.length(keys) - 1),
      ),
    ),
    ((i, n, ns)) => {
      let s = starts[i];
      let distance = 1 + n / 2 mod (Token.length(s) - 1);
      let follow = List.map(ns, ~f=k => keys[k]);
      after_word(
        ~observe=ignore,
        s,
        distance,
        n mod 2 == 0 ? Left : Right,
        follow,
      );
      List.iter(follow, ~f=_ => QuickAndSlow.reach(steps));
      true;
    },
  );
};

/* Transposition keeps the probe on the surviving token. */
let transpose_probe = (text, left, expected, kept) => {
  let z =
    Test_Editing.perform(
      Zipper.init(),
      [Paste(text), ...Test_Editing.mv_l(left)],
    );
  let probed_id = z => {
    let (_, id, token, _) =
      List.find_exn(pieces(z), ~f=((_, id, _, _)) =>
        Zipper.has_manual(z, id)
      );
    (id, token);
  };
  let (id, _) = probed_id(z);
  let after = Test_Editing.perform(z, [Transpose]);
  Alcotest.(check(string))(
    "caret",
    expected,
    Test_Editing.text_at_caret(after),
  );
  let (now, token) = probed_id(after);
  Alcotest.(check(string))("probed text", kept, token);
  Alcotest.(check(bool))("original ID", true, id == now);
};

let transpose_numbers = {
  open QCheck.Gen;
  let cases = {
    let* n = int_range(10, 9999);
    let+ op = oneof_list(["+", "*", "/"]);
    (Int.to_string(n), op);
  };
  QuickAndSlow.law(
    ~quick=4,
    ~count=60,
    "Transposing a digit past an operator preserves the probed remainder",
    QCheck.make(~print=((n, op)) => n ++ "¦" ++ op ++ "4", cases),
    ((n, op)) => {
      let prefix = String.drop_suffix(n, 1);
      transpose_probe(
        "^^probe(" ++ n ++ ")" ++ op ++ "4",
        2,
        prefix ++ op ++ String.suffix(n, 1) ++ "¦4",
        prefix,
      );
      let suffix = String.drop_prefix(n, 1);
      transpose_probe(
        "4" ++ op ++ "^^probe(" ++ n ++ ")",
        String.length(n),
        "4" ++ String.prefix(n, 1) ++ op ++ "¦" ++ suffix,
        suffix,
      );
      true;
    },
  );
};

let tests = (
  "Editing.DeleteWord",
  [
    Alcotest.test_case(
      "word deletion can join two graphemes into one", `Quick, () =>
      List.iter(["🇦 🇧", "ᄀ ᅡ"], ~f=body =>
        after_word(
          ~observe=
            z => {
              let joined =
                String.substr_replace_all(body, ~pattern=" ", ~with_="");
              Alcotest.check(
                Alcotest.string,
                "after the joined grapheme",
                {|"|} ++ joined ++ {|¦"|},
                Test_Editing.text_at_caret(z),
              );
            },
          {|"|} ++ body ++ {|"|},
          3,
          Right,
          [Edit(Destruct(Local(Right, ByChar)))],
        )
      )
    ),
    Alcotest.test_case(
      "transposing equal characters preserves the operator probe", `Quick, () =>
      List.iter(["==", "++", "&&", "||"], ~f=op =>
        transpose_probe("^^probe(" ++ op ++ ")", 1, op ++ "¦", op)
      )
    ),
    Alcotest.test_case(
      "transposing past a leading operator keeps the suffix probe", `Quick, () =>
      transpose_probe("+^^probe(123)", 3, "1+¦23", "23")
    ),
    split_float,
    Alcotest.test_case("loaded quotes and joined graphemes", `Quick, () =>
      Array.iter(loaded, ~f=s =>
        List.iter(interiors(Test_Editing.parse_text(s)), ~f=both)
      )
    ),
    successive("^^probe(1.)x", [("1.", 1, Right)]),
    successive("^^probe(1.)^^probe(x)", [("1.", 1, Right)]),
    successive("1x2.3", [("1x2", 1, Right)]),
    successive("1.^^probe(xif)", [("xif", 1, Left)]),
    successive("^^probe(lxlet) x = 1 in x", [("lxlet", 3, Left)]),
    successive("test 1 1.end", [("1.end", 1, Left)]),
    successive("test 1 1...end", [("1...end", 2, Left)]),
    successive("test 1 1.22end", [("1.22end", 1, Left)]),
    successive("test 1 1.22end", [("1.22end", 4, Left)]),
    successive("test 1.xend", [("1.xend", 1, Left)]),
    successive("let a = 1 1.in x", [("1.in", 1, Left)]),
    successive("let a =^^probe(1.234) in a", [("1.234", 1, Left)]),
    successive("let a =^^probe(1..23) in a", [("1..23", 1, Left)]),
    successive("let a =^^probe(..) in a", [("..", 1, Right)]),
    successive("let a =1.. in a", [("1..", 1, Left)]),
    successive("let a =-. in a", [("-.", 1, Left)]),
    successive(
      "let a =^^probe(11.2345) in a",
      [("11.2345", 1, Left), ("1.2345", 5, Right), ("1.234", 4, Right)],
    ),
    successive("1<=.=2", [("<=.=", 2, Left)]),
    successive(">1..", [("1..", 1, Left)]),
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
  @ law
  @ follow_law
  @ transpose_numbers,
);
