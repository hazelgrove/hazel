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
    | (Some(Grout(g)), Some(next)) => [
        (at, g.id, String.make(g.spaces, ' '), `Hole(g.shape)),
        ...walk(at + g.spaces, next),
      ]
    | (Some(p), Some(next)) =>
      let text =
        Option.value_or_thunk(Piece.token_of(p), ~default=() =>
          Printer.of_segment(~holes="", ~concave_holes="", [p])
        );
      let form =
        switch (p) {
        | Tile(t) when Tile.arity(t) > 1 =>
          `Form((Tile.label(t), Tile.l_shard(t)))
        | Tile(_)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => `Single
        };
      [
        (at, Piece.id(p), text, form),
        ...walk(at + String.length(text), next),
      ];
    | (None, None) => []
    | (Some(_), None) => failwith("cannot move over a visible piece")
    | (None, Some(_)) => failwith("moved without a right neighbor")
    };
  walk(0, Move.to_start(z));
};

let compared = QuickAndSlow.aim(~minimum=900, "word cuts checked");
let paired = QuickAndSlow.aim(~minimum=300, "character comparisons");
let local = QuickAndSlow.aim("original surroundings");
let preserved = QuickAndSlow.aim(~minimum=200, "same ID checks");
let splits = QuickAndSlow.aim("operator splits");
let empty = QuickAndSlow.aim("empty cuts");

let verify = ((z: Zipper.t, token, pos), d: Direction.t, edit) => {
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
    switch (edit) {
    | Some(_) when n == 0 => fail("recorded an empty edit")
    | Some(after) => after
    | None when n == 0 =>
      QuickAndSlow.reach(empty);
      z;
    | None => fail("declined a nonempty cut")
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
  let at_token = (ps, t) =>
    List.find(ps, ~f=((i, _, text, kind)) =>
      i == at
      && text == t
      && (
        switch (kind) {
        | `Hole(_) => false
        | `Single
        | `Form(_) => true
        }
      )
    );
  let (_, id, _, kind) = Option.value_exn(at_token(original, token));
  let kept = at_token(result, remainder);
  let split =
    Token.is_potential_operator(remainder)
    && !Form.is_potential_token(remainder);
  if (split) {
    QuickAndSlow.reach(splits);
  };
  if (z.refractors.manuals != after.refractors.manuals) {
    fail("changed probes");
  };
  /* A character key can itself split an operand or absorb a neighbor.
     Check the cut piece independently, even on the last cut of a run. */
  let standalone =
    kind == `Single
    && !split
    && !Token.is_opening_bracket(String.prefix(token, 1));
  let rec replay = (z, n) =>
    if (n == 0) {
      Some(z);
    } else if (!Test_SelectionEdits.caret_is_in_a_token(z) || z.caret == Outer) {
      None;
    } else {
      switch (Test_Editing.perform_one(Destruct(Local(d, ByChar)), z)) {
      | Ok(next) => replay(next, n - 1)
      | Error(_) => None
      };
    };
  let reference =
    replay(z, n)
    |> Option.bind(~f=by_char =>
         Test_SelectionEdits.caret_is_in_a_token(by_char)
         && fst(Test_Editing.text_and_caret(by_char)) == fst(expected)
           ? Some(pieces(by_char)) : None
       );
  /* A newly exposed delimiter can take a form's ID or join a
     neighbor. Only the actual character result can license that. */
  let new_delimiter =
    List.exists(Form.all_of_family, ~f=f =>
      switch (Form.label_of_family(f)) {
      | [first, _, ..._] => String.equal(first, remainder)
      | []
      | [_] => false
      }
    );
  if (standalone) {
    switch (kept) {
    | Some((_, _, _, `Form(_))) when Option.is_some(reference) => ()
    | None when new_delimiter && Option.is_some(reference) => ()
    | Some((_, key, _, `Single)) when id == key =>
      QuickAndSlow.reach(preserved)
    | Some(_)
    | None => fail("lost the remainder or its id")
    };
  };
  let contains = (ps, key) =>
    List.exists(ps, ~f=((_, id, _, _)) => id == key);
  /* Compare every surviving ID. For a new piece the two paths can
     mint different IDs, or reuse an unprobed ID that the character
     steps retired (two dots becoming one operator, or a remade hole).
     Compare sharing by the index of the first piece in the group. */
  let canonical = (ps, reference) =>
    List.map(
      ps,
      ~f=((i, key, t, role)) => {
        let survives =
          contains(reference, key)
          || Zipper.has_manual(z, key)
          || (
            switch (role) {
            | `Hole(_) => false
            | `Form(_) => true
            | `Single =>
              List.exists(original, ~f=((_, id, text, _)) =>
                id == key && t == text
              )
            }
          );
        let owner =
          if (standalone && i == at && t == remainder && role == `Single) {
            `Cut;
          } else if (contains(original, key) && survives) {
            `Old(key);
          } else {
            `Fresh(
              List.findi_exn(ps, ~f=(_, (_, id, _, _)) => id == key) |> fst,
            );
          };
        (i, owner, t, role);
      },
    );
  let dump = ps =>
    String.concat(
      ~sep=" ",
      List.map(ps, ~f=((i, id, t, role)) =>
        Printf.sprintf(
          "%d.%s/%s%s",
          i,
          t,
          String.prefix(Id.to_string(id), 5),
          switch (role) {
          | `Form(_) => "*"
          | `Single => ""
          | `Hole(Grout.Convex) => "?"
          | `Hole(Concave) => "!"
          },
        )
      ),
    );
  /* If the character steps reassign the operand (a name can briefly
     spell a keyword), keep the original context around the cut. */
  let intact = ps =>
    switch (at_token(ps, remainder)) {
    | Some((_, key, _, `Single)) =>
      key == id
      || Option.exists(
           Zipper.generalized_neighbor(Right, z),
           ~f=Piece.is_secondary,
         )
    | Some((_, _, _, `Form(_))) => true
    | Some(_)
    | None => false
    };
  switch (reference) {
  | Some(ps) when !standalone || new_delimiter || intact(ps) =>
    QuickAndSlow.reach(paired);
    if (canonical(ps, ps) != canonical(result, ps)) {
      fail(
        "word "
        ++ dump(result)
        ++ " character "
        ++ dump(ps)
        ++ " original "
        ++ dump(original),
      );
    };
  | Some(_)
  | None =>
    QuickAndSlow.reach(local);
    let delta = String.length(remainder) - String.length(token);
    List.iter(original, ~f=((i, key, t, role)) =>
      switch (role) {
      | `Hole(_) when !Zipper.has_manual(z, key) => ()
      | `Single
      | `Form(_) when i == at => ()
      | `Hole(_)
      | `Single
      | `Form(_) =>
        let j = i > at ? i + delta : i;
        if (!List.mem(result, (j, key, t, role), ~equal=Poly.equal)) {
          fail(
            "lost "
            ++ t
            ++ " or its id from "
            ++ dump(original)
            ++ " got "
            ++ dump(result)
            ++ " ref "
            ++ dump(Option.value(reference, ~default=[])),
          );
        };
      }
    );
  };
};

let check = ((z, _, _) as pick, d) => {
  let a = Action.Destruct(Local(d, ByToken));
  let after =
    switch (Test_Editing.perform_one(a, z)) {
    | Ok(after) => Some(after)
    | Error(Cant_destruct) => None
    | Error(err) => QCheck.Test.fail_report(Action.Failure.show(err))
    };
  verify(pick, d, after);
};

let both = pick => {
  check(pick, Left);
  check(pick, Right);
};

let programs = [|
  "let total = 123 in total + 1",
  "x abc",
  "x+abc",
  "x=>>y",
  "^^fold(x)&&yz",
  "test 1 end",
  "xlet=in",
  "xlet ^^probe(=)^^probe(in)",
  "xlet a ^^probe(=) 1 ^^probe(in) a",
  "let a =^^probe(1.2345) in a",
  "test 1 1.end",
  "let a = 1.in x",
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
  "^^probe(1.let) x = 1 in x",
  "x+...3",
  "test 1 1...end",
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
  "test 1 1.end",
  "let a = 1.in x",
  "let a =^^probe(1.23) in a",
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
    ~aims=[compared, paired, local, preserved, empty, splits],
    "word deletion takes the modeled range and preserves surviving pieces and probes",
    QCheck.pair(
      Test_RoundtripFuzz.edits_of(programs),
      QCheck.int_bound(1000),
    ),
    (((start, _, _) as edits, n)) => {
      let choices =
        switch (n mod 8) {
        | 0 => fraction(decimals[start mod Array.length(decimals)])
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
        check(pick, d);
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
        List.map(positions, ~f=((z, _, _)) =>
          snd(Test_Editing.text_and_caret(z))
        ),
      );
      List.iter(positions, ~f=both);
    },
  );

/* The page keeps the actual undo/redo stacks. Our two stacks hold only
   what a user observed immediately before each edit or history key. */
let cuts = QuickAndSlow.aim(~minimum=100, "cuts in histories");
let deeper = QuickAndSlow.aim(~minimum=10, "third or later cuts");
let undos = QuickAndSlow.aim(~minimum=10, "undo checks");
let redos = QuickAndSlow.aim(~minimum=1, "redo checks");

let sequence = (text, keys) => {
  open Test_Undo;
  let run = (page, a) => apply(page, edit(a));
  let snapshot = page => {
    let z = zipper(page);
    (Test_Editing.text_and_caret(z), pieces(z), z.refractors.manuals);
  };
  let restore = (page, action, expected) => {
    let next = apply(page, action);
    if (snapshot(next) != expected) {
      QCheck.Test.fail_report(
        "history changed the caret, pieces or probes in " ++ text,
      );
    };
    QuickAndSlow.reach(action == undo ? undos : redos);
    next;
  };
  let rec go = (page, past, future, depth, keys) =>
    switch (keys, past, future) {
    | ([], _, _) => ()
    | ([k, ...ks], [prev, ...past], _) when k mod 6 == 0 =>
      go(
        restore(page, undo, prev),
        past,
        [snapshot(page), ...future],
        depth - 1,
        ks,
      )
    | ([k, ...ks], _, [next, ...future]) when k mod 6 == 1 =>
      go(
        restore(page, redo, next),
        [snapshot(page), ...past],
        future,
        depth + 1,
        ks,
      )
    | ([k, ...ks], _, _) =>
      /* Keep cutting the same piece when the previous move exposed it,
         or choose freely across the program. */
      let z = zipper(page);
      let all = interiors(z);
      let nearby =
        List.filter(
          all,
          ~f=((target, _, _)) => {
            let here = Relatives.tokens_before(z.relatives);
            let there = Relatives.tokens_before(target.relatives);
            here == there || here == there + 1;
          },
        );
      let choices = k mod 3 != 0 && !List.is_empty(nearby) ? nearby : all;
      if (List.is_empty(choices)) {
        go(page, past, future, depth, ks);
      } else {
        let (target, t, pos) =
          List.nth_exn(choices, k / 12 mod List.length(choices));
        let position = (z: Zipper.t) => (
          Relatives.tokens_before(z.relatives),
          z.caret,
        );
        let rec seek = page => {
          let here = position(zipper(page));
          if (here == position(target)) {
            page;
          } else {
            let next = run(page, Move(Local(Right, ByChar)));
            if (here == position(zipper(next))) {
              failwith("unreachable inner caret");
            };
            seek(next);
          };
        };
        let page = seek(run(page, Move(Start)));
        let z = zipper(page);
        let d: Direction.t = k / 6 mod 2 == 0 ? Left : Right;
        let after =
          try(Some(run(page, Destruct(Local(d, ByToken))))) {
          | Action.Failure.Exception(Cant_destruct) => None
          };
        verify((z, t, pos), d, Option.map(after, ~f=zipper));
        switch (after) {
        | None => go(page, past, future, depth, ks)
        | Some(after) =>
          QuickAndSlow.reach(cuts);
          if (depth >= 2) {
            QuickAndSlow.reach(deeper);
          };
          go(after, [snapshot(page), ...past], [], depth + 1, ks);
        };
      };
    };
  go(run(mk_model(), Paste(text)), [], [], 0, keys);
};

/* Build unfinished numbers from digits and punctuation. The action
   stream independently chooses positions, directions and history keys. */
let histories =
  QuickAndSlow.law(
    ~quick=12,
    ~count=120,
    ~aims=[
      cuts,
      deeper,
      undos,
      redos,
      paired,
      local,
      preserved,
      empty,
      splits,
    ],
    "word cuts preserve their surroundings through movement, undo and redo",
    QCheck.(
      triple(
        int_bound(999),
        list_size(Gen.int_range(2, 10), int_bound(19)),
        list_size(Gen.int_range(5, 16), int_bound(10000)),
      )
    ),
    ((index, chars, keys)) => {
      let digits =
        List.map(chars, ~f=c => c < 10 ? "." : Int.to_string(c - 10))
        |> String.concat;
      let token = Int.to_string(index mod 10) ++ digits;
      let text =
        switch (index mod 6) {
        | 0 => programs[index / 6 mod Array.length(programs)]
        | 1 => loaded[index / 6 mod Array.length(loaded)]
        | 2 => "a=^^probe(" ++ token ++ ")"
        | 3 => "fun x ->" ++ token
        | 4 => "let a =^^probe(" ++ token ++ ") in a"
        | _ => "v+" ++ token
        };
      sequence(text, keys);
      true;
    },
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
    Alcotest.test_case(
      "two probes on delimiters joining one let",
      `Quick,
      () => {
        let z = Test_Editing.parse_text("xlet ^^probe(=)^^probe(in)");
        Alcotest.(check(int))(
          "manual probes",
          2,
          List.length(z.refractors.manuals),
        );
        let pick =
          List.find_exn(interiors(z), ~f=((_, t, i)) =>
            t == "xlet" && i == 1
          );
        check(pick, Left);
      },
    ),
    Alcotest.test_case(
      "an intermediate keyword moves the hole across a space",
      `Quick,
      () => {
        /* Backspace through ithen briefly exposes the infix delimiter in. */
        let z =
          Test_Editing.(
            perform(parse_with_caret("if x ¦then y else z"), [Insert("i")])
          );
        let pick =
          List.find_exn(interiors(z), ~f=((_, t, i)) =>
            t == "ithen" && i == 4
          );
        check(pick, Left);
      },
    ),
    literal_bar,
    wrapped_name,
    nested_end,
    ...unicode_cases,
  ]
  @ law
  @ histories,
);
