/* An independent text field. The only inputs from Hazel are the names of
   keys and points. Positions are offsets in the source, and a range has
   a fixed anchor even when the moving end crosses it. The field uses byte offsets.
   Literal selections also draw combining marks in single-column clusters. */
open Util;
open Haz3lcore;
open Test_EditSequence;
open Poly;

module Field = {
  type t = {
    text: string,
    anchor: int,
    focus: int,
    goal: option(int),
  };

  let range = (text, anchor, focus) => {
    text,
    anchor,
    focus,
    goal: None,
  };
  let at = (text, i) => range(text, i, i);
  let bounds = f => (min(f.anchor, f.focus), max(f.anchor, f.focus));
  let selected = f => {
    let (i, j) = bounds(f);
    String.sub(f.text, ~pos=i, ~len=j - i);
  };

  let replace = (f, word) => {
    let (i, j) = bounds(f);
    at(
      String.prefix(f.text, i) ++ word ++ String.drop_prefix(f.text, j),
      i + String.length(word),
    );
  };

  /* Wrapping leaves the original text selected inside the new pair. */
  let wrap = (f, l, r) => {
    let g = replace(f, l ++ selected(f) ++ r);
    let (i, j) = bounds(f);
    range(g.text, i + 1, j + 1);
  };

  /* A blank range or a lone quote under a quote key is replaced. */
  let surround = (f, key) => {
    let text = selected(f);
    let quote = s => List.mem(["'", "\"", "`"], s, ~equal=String.equal);
    /* A mark at either boundary can attach to the new delimiter. */
    let suffix = String.drop_prefix(f.text, snd(bounds(f)));
    if (Unicode.length("a" ++ text) == Unicode.length(text)
        || Unicode.length("a" ++ suffix) == Unicode.length(suffix)
        || String.for_all(text, ~f=c => c == ' ' || c == '\t')
        || quote(key)
        && quote(text)) {
      replace(f, key);
    } else {
      let close =
        switch (key) {
        | "(" => ")"
        | "[" => "]"
        | "{" => "}"
        | _ => key
        };
      wrap(f, key, close);
    };
  };

  let scan = (s, d, i, pred) => {
    let rec go = i => {
      let j = d == Direction.Left ? i - 1 : i;
      j >= 0 && j < String.length(s) && pred(s.[j])
        ? go(d == Left ? i - 1 : i + 1) : i;
    };
    go(i);
  };
  let edge = (s, d, i) => scan(s, d, i, c => c != '\n');
  let chars = (s, d, i) =>
    d == Direction.Left ? max(0, i - 1) : min(String.length(s), i + 1);
  /* Words in this alphabet are identifiers or numbers. Punctuation
     and white space each have their own stop. Inside double quotes,
     word stepping follows VS Code boundaries and stops at the inner
     quote edges before leaving the string. */
  let word = (s, d, i) => {
    let j = scan(s, d, i, Char.is_alphanum);
    j == i ? chars(s, d, i) : j;
  };
  let is_quoted_text = s =>
    String.length(s) >= 2 && s.[0] == '"' && s.[String.length(s) - 1] == '"';
  let string_word = (~for_delete, s, d, i) => {
    let lo = 1;
    let hi = String.length(s) - 1;
    let cls = c =>
      c == ' ' ? `Space : Char.is_alphanum(c) || c == '_' ? `Word : `Sep;
    let scan_in = (pos, pred) => {
      let rec go = k => {
        let j = d == Direction.Left ? k - 1 : k;
        j >= lo && j < hi && pred(s.[j]) ? go(d == Left ? k - 1 : k + 1) : k;
      };
      go(pos);
    };
    let at_edge = d == Direction.Left ? i <= lo : i >= hi;
    if (at_edge) {
      for_delete ? i : chars(s, d, i);
    } else {
      let first = s.[d == Left ? i - 1 : i];
      switch (cls(first)) {
      | `Space =>
        let j = scan_in(i, c => c == ' ');
        if (!for_delete || d == Left && i - j == 1) {
          let edge = d == Left ? j <= lo : j >= hi;
          if (edge) {
            j;
          } else {
            let next_cls = cls(s.[d == Left ? j - 1 : j]);
            scan_in(j, c => cls(c) == next_cls);
          };
        } else {
          j;
        };
      | (`Word | `Sep) as k => scan_in(i, c => cls(c) == k)
      };
    };
  };
  let word_step = (~for_delete, s, d, i) =>
    if (is_quoted_text(s)) {
      let len = String.length(s);
      if (i >= 1 && i <= len - 1) {
        string_word(~for_delete, s, d, i);
      } else if (d == Direction.Right && i == 0) {
        len;
      } else if (d == Direction.Left && i == len) {
        0;
      } else {
        i;
      };
    } else {
      word(s, d, i);
    };
  let point = (s, p: Util.Point.t) => {
    let rec row = (i, n) =>
      n <= 0 || i >= String.length(s)
        ? i : row(edge(s, Right, i) + 1, n - 1);
    let i = min(String.length(s), row(0, p.row));
    let line = String.sub(s, ~pos=i, ~len=edge(s, Right, i) - i);
    let col = min(p.col, Unicode.length(line));
    i + String.length(fst(Unicode.split_nth(line, col)));
  };

  let move = (f, extend, m: Action.move) => {
    let s = f.text;
    let (l, r) = bounds(f);
    let from = d => extend ? f.focus : d == Direction.Left ? l : r;
    let go_to = j => extend ? range(s, f.anchor, j) : at(s, j);
    switch (m) {
    | Start => go_to(0)
    | End => go_to(String.length(s))
    | Point(p, _) => go_to(point(s, p))
    | Local(d, ByChar) =>
      go_to(!extend && l != r ? from(d) : chars(s, d, f.focus))
    | Local(d, ByToken) =>
      go_to(word_step(~for_delete=false, s, d, from(d)))
    | Line(d) =>
      let end_ = edge(s, d, f.focus);
      /* Home skips indentation on a nonblank line; End includes trailing spaces. */
      let inner = scan(s, Right, end_, c => c == ' ');
      go_to(
        extend || d == Right || inner == edge(s, Right, end_) ? end_ : inner,
      );
    | Vertical(d, ByChar) =>
      let i = from(d == Up ? Left : Right);
      let a = edge(s, Left, i);
      let b = edge(s, Right, i);
      let col =
        Option.value(f.goal, ~default=f.focus - edge(s, Left, f.focus));
      let j =
        switch (d) {
        | Up => a == 0 ? 0 : min(a - 1, edge(s, Left, a - 1) + col)
        | Down =>
          b == String.length(s)
            ? b : min(edge(s, Right, b + 1), b + 1 + col)
        };
      {
        ...go_to(j),
        goal: Some(col),
      };
    | Goal(_)
    | Vertical(_, ByToken | BySmart)
    | Local(_, BySmart) =>
      invalid_arg("structural movement has no text-field equivalent")
    };
  };

  /* The first click places the caret at the nearer edge of the
     character under the pointer. Double-click takes its whole word. */
  let clicked_word = (f, side) => {
    let s = f.text;
    let l = side == Direction.Left ? chars(s, Left, f.focus) : f.focus;
    let r = side == Right ? chars(s, Right, f.focus) : f.focus;
    range(s, word(s, Left, r), word(s, Right, l));
  };

  /* In this alphabet hashes occur only as comment delimiters. */
  let in_comment = (s, i) =>
    String.count(String.prefix(s, i), ~f=c => c == '#') mod 2 == 1;

  let delete = (f, a: Action.destruct) => {
    let s = f.text;
    let i = f.focus;
    let to_ = j => range(s, i, j);
    let span =
      i != f.anchor
        ? f
        : (
          switch (a) {
          | Local(d, ByChar | BySmart) => to_(chars(s, d, i))
          | Line(Left) => to_(edge(s, Left, i))
          | Line(Right) =>
            let j = edge(s, Right, i);
            to_(j == i && i < String.length(s) ? i + 1 : j);
          | Local(d, ByToken) =>
            if (is_quoted_text(s)) {
              to_(word_step(~for_delete=true, s, d, i));
            } else if (d == Left) {
              /* VS Code Option+Backspace: a linebreak removes only that
                 linebreak; a single space preceded by a token removes both;
                 multiple spaces or a space after a linebreak remove spaces. */
              if (i > 0 && s.[i - 1] == '\n') {
                to_(i - 1);
              } else {
                let j = scan(s, Left, i, c => c == ' ');
                if (j < i) {
                  let k =
                    i - j == 1 && j > 0 && s.[j - 1] != '\n'
                      ? word(s, Left, j) : j;
                  to_(k);
                } else {
                  to_(word(s, Left, i));
                };
              };
            } else {
              to_(word(s, Right, i));
            }
          }
        );
    /* On a continuation line, delete the row prefix except for the
       closing hash. The caret goes where the first removed character was. */
    let (lo, _) = bounds(span);
    if (a == Line(Right)
        && f.anchor == i
        && in_comment(s, i)
        && String.contains(selected(span), '#')) {
      /* A partial cut keeps the comment closed at the caret. */
      at(
        replace(span, "#").text,
        i,
      );
    } else if (a == Line(Left)
               && f.anchor == i
               && String.contains(selected(span), '#')
               && in_comment(s, lo)) {
      let kept = replace(span, "#");
      at(kept.text, s.[lo] == '#' ? lo + 1 : lo);
    } else {
      replace(span, "");
    };
  };

  let transpose = f => {
    let s = f.text;
    let i = f.focus;
    let lo = edge(s, Left, i);
    let hi = edge(s, Right, i);
    let quoted = is_quoted_text(s);
    let min_i = quoted ? lo + 2 : lo + 1;
    let max_i = quoted ? hi - 2 : hi - 1;
    if (f.anchor != i || i == lo) {
      None;
    } else {
      let i = !quoted && i == hi ? i - 1 : i;
      if (i < min_i || i > max_i) {
        None;
      } else {
        let next =
          String.prefix(s, i - 1)
          ++ String.of_char(s.[i])
          ++ String.of_char(s.[i - 1])
          ++ String.drop_prefix(s, i + 1);
        Some(at(next, i + 1));
      };
    };
  };

  let start = (~offer, ()) => {
    let current = ref(at("", 0));
    let past = ref([]);
    let future = ref([]);
    let clipboard = ref("");
    let restore = (from, dest) =>
      switch (from^) {
      | [] => ()
      | [saved, ...rest] =>
        dest := [current^, ...dest^];
        from := rest;
        current := saved;
      };
    key => {
      let f = current^;
      let edit = g => {
        past := [f, ...past^];
        future := [];
        current := g;
      };
      switch (key) {
      | Undo => restore(past, future)
      | Redo => restore(future, past)
      /* The offered text is an input. Insert at the focus, even if
         some text on either side of that point is still selected. */
      | Tab => edit(replace(at(f.text, f.focus), offer))
      | Edit(Move(m)) => current := move(f, false, m)
      | Edit(Select(Resize(m))) => current := move(f, true, m)
      | Edit(Select(PointToPoint((p, q)))) =>
        current := range(f.text, point(f.text, p), point(f.text, q))
      | Edit(Select(Smart(2, side))) => current := clicked_word(f, side)
      /* Shrinking can remove the double-click that chose the token. */
      | Edit(Select(Smart(3, _))) when f.anchor == f.focus => ()
      | Edit(Select(Smart(3, _))) =>
        current :=
          range(
            f.text,
            edge(f.text, Left, f.focus),
            edge(f.text, Right, f.focus),
          )
      | Edit(Select(All)) =>
        current := range(f.text, 0, String.length(f.text))
      | Edit(Unselect) => current := at(f.text, f.focus)
      | Edit(Copy) => clipboard := selected(f)
      | Edit(Cut) =>
        clipboard := selected(f);
        edit(replace(f, ""));
      | Edit(Destruct(a)) =>
        let g = delete(f, a);
        if (g.text != f.text) {
          edit(g);
        };
      | Edit(Transpose) => Option.iter(transpose(f), ~f=edit)
      | Edit(Insert(("(" | "[" | "{" | "'" | "\"" | "`") as l))
          when f.anchor != f.focus =>
        edit(surround(f, l))
      | Edit(Insert("#")) when f.anchor != f.focus => edit(replace(f, "#"))
      | Edit(Insert("#")) =>
        /* The first hash supplies the pair. The second steps past it. */
        let s = in_comment(f.text, f.focus) ? f.text : replace(f, "##").text;
        edit(at(s, f.focus + 1));
      | Edit(Insert(s) | Paste(s)) => edit(replace(f, s))
      /* The code clipboard removes leading indentation on each line.
         Our copied selections are single lines without strings. */
      | PasteClipboard => edit(replace(f, String.lstrip(clipboard^)))
      /* The generator defines the subset this model supports. Any key
         without a field rule must fail here, since ignoring it would
         compare the editor and the field after different inputs. */
      | _ => invalid_arg("no text-field rule for " ++ show_key(key))
      };
      current^;
    };
  };
};

/* Read the two ends independently of movement and of clipboard formatting. */
let code = seg =>
  Printer.of_segment(~holes="", ~concave_holes="", ~refractors=[], seg);
let read = (z: Zipper.t) => {
  let z = Zipper.clear_buffer(z);
  let text = code(Zipper.unselect_and_zip(z));
  if (Selection.is_empty(z.selection)) {
    Field.at(text, Test_TypingOrder.offset_with(~print=code, z));
  } else {
    let start =
      Test_TypingOrder.offset_with(~print=code, Zipper.Caret.set(Outer, z));
    let (l, _) = Zipper.char_selection_offsets(z);
    let i = start + Option.value(l, ~default=-1) + 1;
    let selected = Zipper.trim_selected_text(z, code(z.selection.content));
    let j = i + String.length(selected);
    z.selection.focus == Right
      ? Field.range(text, i, j) : Field.range(text, j, i);
  };
};

let display = (f: Field.t) =>
  Printf.sprintf("%S [anchor %d, focus %d]", f.text, f.anchor, f.focus);
let compare_field = (key, expected: Field.t, got: Field.t) => {
  let report = kind =>
    wrong(
      kind,
      show_key(key),
      "expected " ++ display(expected) ++ "\n     got " ++ display(got),
    );
  if (expected.text != got.text) {
    report("text");
  } else if ((expected.anchor, expected.focus) != (got.anchor, got.focus)) {
    report("selection");
  };
};
let start = () => {
  /* The Tab histories here all complete a wrapped condition. Completion
     Law checks arbitrary offers and the plan for accept-all. */
  let field = Field.start(~offer=" then ", ());
  (_before, key, _clipboard, after) =>
    compare_field(key, field(key), read(zipper(after)));
};

let select = Edit(Select(All));
let reverse = (s, col) => [
  Edit(Paste(s)),
  click(at(col)),
  shift(Local(Left, ByChar)),
  shift(Line(Left)),
  shift(Line(Right)),
  backspace,
  Undo,
  Redo,
];
let examples =
  Alcotest.test_case(
    "Turn round inside then and undo the deletion", `Quick, () => {
    List.iter([10, 11], ~f=col =>
      run(
        ~observe=start(),
        ~attempt=_ => (),
        reverse("if true then else 1", col),
      )
    )
  });

let literal_history = (s, span, keys) =>
  [Edit(Paste(s)), Edit(Select(PointToPoint(span)))]
  @ List.concat_map(keys, ~f=key => [Edit(Insert(key)), Undo, Redo]);

let undo_wrap =
  Alcotest.test_case(
    "Undo a pair inside a literal in one step",
    `Quick,
    () => {
      let replay = (s, a, b, keys) =>
        run(
          ~observe=start(),
          ~attempt=_ => (),
          literal_history(s, (at(a), at(b)), keys),
        );
      replay("# abcdef #", 6, 4, ["(", "["]);
      replay({|"abcd"|}, 2, 4, ["["]);
      replay("# abcd #", 3, 5, ["\""]);
    },
  );

let at_boundary =
  Alcotest.test_case(
    "A line or word selection starts at the caret",
    `Quick,
    () => {
      let replay = keys => run(~observe=start(), ~attempt=_ => (), keys);
      let inside = [Edit(Paste("xy")), left];
      List.iter(
        Action.[
          Start,
          End,
          Line(Left),
          Line(Right),
          Local(Left, ByToken),
          Local(Right, ByToken),
        ],
        ~f=m =>
        replay(inside @ [shift(m), backspace, Undo, Redo])
      );
      replay(inside @ [Edit(Destruct(Line(Left))), Undo, Redo]);
      replay(inside @ [shift(Start), select, backspace, Undo, Redo]);
    },
  );

let word_history =
  Alcotest.test_case(
    "Word and line edits and transpose survive undo and redo",
    `Quick,
    () => {
      let replay = keys => run(~observe=start(), ~attempt=_ => (), keys);
      /* Issue #3520: word deletion inside a word removes only up to caret. */
      replay([
        Edit(Paste("x+abc")),
        click(at(3)),
        Edit(Destruct(Local(Left, ByToken))),
        Undo,
        Redo,
      ]);
      replay([
        Edit(Paste("x+abc")),
        click(at(3)),
        Edit(Destruct(Local(Right, ByToken))),
        Undo,
        Redo,
      ]);
      /* Issue #3693: Option+Backspace after 1 vs 2 spaces, Ctrl+K, Ctrl+T,
         End with trailing spaces, and word moves/selects/deletes in strings. */
      replay([
        Edit(Paste("ab   + cd")),
        click(at(3)),
        Edit(Destruct(Local(Left, ByToken))),
        Undo,
        Redo,
      ]);
      replay([
        Edit(Paste("ab   + cd")),
        click(at(5)),
        Edit(Destruct(Local(Left, ByToken))),
        Undo,
        Redo,
      ]);
      replay([
        Edit(Paste("abc+\ndef")),
        click(at(4)),
        Edit(Destruct(Line(Right))),
        Undo,
        Redo,
      ]);
      replay([
        Edit(Paste("abc  ")),
        click(at(1)),
        Edit(Move(Line(Right))),
        Edit(Destruct(Line(Left))),
        Undo,
        Redo,
      ]);
      replay([
        Edit(Paste("abc")),
        click(at(1)),
        Edit(Transpose),
        Edit(Move(End)),
        Edit(Transpose),
        Undo,
        Redo,
      ]);
      replay([
        Edit(Paste("\"one two\"")),
        click(at(7)),
        Edit(Move(Local(Left, ByToken))),
        Edit(Move(Local(Right, ByToken))),
        shift(Local(Left, ByToken)),
        backspace,
        Undo,
        Redo,
      ]);
    },
  );

let empty_delete =
  Alcotest.test_case(
    "Deleting nothing preserves both history stacks",
    `Quick,
    () => {
      List.iter(
        Action.[
          Line(Left),
          Line(Right),
          Local(Left, ByChar),
          Local(Right, ByChar),
          Local(Left, ByToken),
          Local(Right, ByToken),
        ],
        ~f=a => {
          let replay = keys => run(~observe=start(), ~attempt=_ => (), keys);
          let delete = Edit(Destruct(a));
          replay([Edit(Insert("x")), Undo, delete, Redo]);
          replay([Edit(Insert("x")), backspace, delete, Undo, Redo]);
        },
      );
      /* Transpose at start of line or on a 1-char line preserves Redo. */
      let replay = keys => run(~observe=start(), ~attempt=_ => (), keys);
      replay([Edit(Insert("x")), Undo, Edit(Transpose), Redo]);
      replay([Edit(Insert("x")), Edit(Transpose), Undo, Redo]);
      replay([
        Edit(Paste("ab")),
        click(at(0)),
        Edit(Transpose),
        Undo,
        Redo,
      ]);
      /* An empty word cut at a quote boundary leaves Redo intact. */
      let check_redo = keys =>
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, m) =>
              if (key == Redo) {
                Alcotest.(check(string))(
                  "redo reapplies the undone backspace",
                  "\"\"",
                  code(Zipper.unselect_and_zip(zipper(m))),
                );
              },
          keys,
        );
      check_redo([
        Edit(Paste("\"a\"")),
        click(at(2)),
        backspace,
        Undo,
        Edit(Destruct(Local(Right, ByToken))),
        Redo,
      ]);
      check_redo([
        Edit(Paste("\"a\"")),
        click(at(2)),
        backspace,
        Undo,
        click(at(1)),
        Edit(Destruct(Local(Left, ByToken))),
        Redo,
      ]);
    },
  );

let plain = {
  open QCheck.Gen;
  let* letters = bool;
  let names =
    letters
      ? ["xy", "wx", "xyz", "y", "zxyx"] : ["12", "345", "9", "111", "564"];
  let name = oneof_list(names);
  let* initial = name;
  let move =
    oneof_list(
      Action.[
        Start,
        End,
        Line(Left),
        Line(Right),
        Local(Left, ByChar),
        Local(Right, ByChar),
        Local(Left, ByToken),
        Local(Right, ByToken),
        Vertical(Up, ByChar),
        Vertical(Down, ByChar),
      ],
    );
  let one = key => [key];
  let point = int_bound(String.length(initial)) >|= at;
  let block =
    oneof_weighted([
      (5, move >|= (m => one(Edit(Move(m))))),
      (6, move >|= (m => one(shift(m)))),
      (2, point >|= (p => one(click(p)))),
      (
        2,
        pair(point, point)
        >|= (((p, q)) => one(Edit(Select(PointToPoint((p, q)))))),
      ),
      (
        2,
        oneof_list([
          [select],
          [Edit(Unselect)],
          [Undo],
          [Redo],
          [Undo, Redo],
        ]),
      ),
      (
        4,
        oneof_list([
          backspace,
          Edit(Destruct(Local(Right, ByChar))),
          Edit(Destruct(Local(Left, ByToken))),
          Edit(Destruct(Local(Right, ByToken))),
          Edit(Destruct(Line(Left))),
          Edit(Destruct(Line(Right))),
          Edit(Transpose),
        ])
        >|= one,
      ),
      (4, name >|= (s => one(Edit(Paste(s))))),
      (4, name >|= type_keys),
      (
        2,
        oneof_list([[Undo], [Undo, Undo, Redo], [Undo, Redo], [Redo]]),
      ),
    ]);
  let+ blocks = list_size(int_range(5, 20), block);
  [Edit(Paste(initial)), ...List.concat(blocks)];
};

/* Mixed code without implicit holes. A hole can itself be selected or
   stepped over, so its navigation belongs to History Law. Smart term
   drags, indentation inside a form, formatting and folds are structural
   operations too. Here a drag always specifies two exact text points. */
let gestures = {
  open QCheck.Gen;
  let* name = oneof_list(["abc", "xy", "answer", "limit", "numbers"]);
  let* number = oneof_list(["42", "5", "123"]);
  let* s =
    oneof_list([
      name ++ " + " ++ number,
      name ++ "   + " ++ name,
      number ++ " * " ++ name,
      "let " ++ name ++ " = " ++ number ++ " in " ++ name,
      "if true then " ++ name ++ " else " ++ number,
      name,
    ]);
  let* a = int_bound(String.length(s) - 1);
  let* b = int_range(a + 1, String.length(s));
  let* backwards = bool;
  let (i, j) = backwards ? (b, a) : (a, b);
  let span = Edit(Select(PointToPoint((at(i), at(j)))));
  let* l = oneof_list(["(", "[", "{"]);
  let* move =
    oneof_list(
      Action.[
        Start,
        End,
        Line(Left),
        Line(Right),
        Local(Left, ByChar),
        Local(Right, ByChar),
        Local(Left, ByToken),
        Local(Right, ByToken),
      ],
    );
  let+ edits =
    oneof_list([
      [span, backspace],
      [span, Edit(Destruct(Local(Right, ByChar)))],
      [span, Edit(Paste(name))],
      [span, Edit(Cut), PasteClipboard],
      [span, Edit(Copy), Edit(Move(End)), PasteClipboard],
      [select, Edit(Insert(l))],
      [
        click(at(i)),
        shift(move),
        shift(Line(Left)),
        shift(Line(Right)),
        backspace,
      ],
      [click(at(a)), Edit(Destruct(Line(Left)))],
      [click(at(a)), Edit(Destruct(Line(Right)))],
      [click(at(a)), Edit(Transpose)],
      [click(at(a)), Edit(Destruct(Local(Left, ByToken)))],
      [click(at(a)), Edit(Destruct(Local(Right, ByToken)))],
    ]);
  [Edit(Paste(s)), ...edits] @ [Undo, Redo];
};

let quoted_words = delimiter => {
  open QCheck.Gen;
  let+ parts =
    list_size(
      int_range(1, 6),
      oneof_list(["one", "two", "_", "42", " ", "  ", ".", "?!"]),
    );
  delimiter ++ String.concat(parts) ++ delimiter;
};

/* Word movement and selection reach the field's boundary even when
   the focus crosses the original anchor or lands exactly on it. */
let word_boundary = ((text, anchor, pos)) => {
  let (l, r) = Token.split_nth(text, anchor);
  let z = Test_Editing.parse_with_caret(l ++ "¦" ++ r);
  let dir = pos > anchor ? Direction.Right : Left;
  let range =
    Test_Editing.perform(
      z,
      List.init(abs(pos - anchor), ~f=_ =>
        Action.Select(Resize(Local(dir, ByChar)))
      ),
    );
  let check_range = (label, expected, actual) =>
    Alcotest.(
      check(string, label, display(expected), display(read(actual)))
    );
  check_range("starting range", Field.range(text, anchor, pos), range);
  let expect = (z, action, expected) =>
    check_range(
      Action.show(action),
      expected,
      Test_Editing.perform(z, [action]),
    );
  List.iter(
    [Direction.Left, Right],
    ~f=d => {
      let stop = Field.string_word(~for_delete=false, text, d, pos);
      expect(
        Zipper.unselect(range),
        Move(Local(d, ByToken)),
        Field.at(text, stop),
      );
      expect(
        range,
        Select(Resize(Local(d, ByToken))),
        Field.range(text, anchor, stop),
      );
    },
  );
  true;
};

let word_law = {
  open QCheck.Gen;
  let cases = {
    let* d = oneof_list(["\"", "#", "`"]);
    let* text = quoted_words(d);
    let offset = int_range(1, String.length(text) - 1);
    let* pos = offset;
    let+ anchor = oneof([return(pos), offset]);
    (text, anchor, pos);
  };
  QuickAndSlow.law(
    ~quick=6,
    ~count=200,
    "Word movement and selection reach the same boundary in quoted text",
    QCheck.make(
      ~print=((s, a, i)) => Printf.sprintf("%S from %d to %d", s, a, i),
      cases,
    ),
    word_boundary,
  );
};

/* Word gestures in a string and the history they leave. */
let string_words = {
  open QCheck.Gen;
  let* s = quoted_words("\"");
  let len = String.length(s);
  let* pos = int_range(1, len - 1);
  let* inner_pos = len > 3 ? int_range(2, len - 2) : return(1);
  let word_move =
    oneof_list([
      Edit(Move(Local(Left, ByToken))),
      Edit(Move(Local(Right, ByToken))),
    ]);
  let word_del =
    oneof_list([
      Edit(Destruct(Local(Left, ByToken))),
      Edit(Destruct(Local(Right, ByToken))),
    ]);
  let word_sel =
    oneof_list([
      shift(Local(Left, ByToken)),
      shift(Local(Right, ByToken)),
    ]);
  let+ actions =
    oneof([
      pair(word_move, word_move) >|= (((a, b)) => [click(at(pos)), a, b]),
      pair(word_move, word_del) >|= (((a, b)) => [click(at(pos)), a, b]),
      pair(word_del, word_del) >|= (((a, b)) => [click(at(pos)), a, b]),
      pair(word_sel, word_sel) >|= (((a, b)) => [click(at(pos)), a, b]),
      word_sel
      >|= (
        sel =>
          len > 3
            ? [click(at(inner_pos)), sel, backspace]
            : [click(at(pos)), sel]
      ),
      return([click(at(pos)), Edit(Transpose)]),
    ]);
  [Edit(Paste(s)), ...actions] @ [Undo, Redo];
};

/* Each clicked row holds one expression, or one statement ending
   in the clicked semicolon. The field can find either by scanning
   to the line breaks, without asking the editor for a term. */
let clicks = {
  open QCheck.Gen;
  let word = oneof_list(["abc", "numbers", "xy", "x", "42", "123"]);
  let* l = word;
  let* op = oneof_list(["+", "*"]);
  let* r = word;
  let line = l ++ op ++ r;
  let* row = int_bound(1);
  let* separator = bool;
  let* i =
    separator
      ? return(String.length(line)) : int_bound(String.length(line) - 1);
  let line = separator ? line ++ ";\ny" : line;
  let* side = oneof_list(Direction.[Left, Right]);
  let+ triple = bool;
  let col = side == Left ? i + 1 : i;
  [
    Edit(Paste((row == 0 ? "" : "x;\n") ++ line)),
    click(Point.mk(~row, ~col)),
    Edit(Select(Smart(2, side))),
  ]
  @ (triple ? [Edit(Select(Smart(3, side)))] : [])
  @ [backspace, Undo, Redo];
};

let lines = {
  open QCheck.Gen;
  let* a = oneof_list(["word;", "x;  ", "123; "]);
  let* b = oneof_list(["y", "more", "zz"]);
  let* m = oneof_list(Action.[Vertical(Up, ByChar), Line(Left), Start]);
  let* n = oneof_list(Action.[Vertical(Down, ByChar), Line(Right), End]);
  let+ tail =
    oneof_list([
      [Edit(Move(m)), shift(n), backspace],
      [
        Edit(Move(m)),
        Edit(Move(Line(Right))),
        Edit(Destruct(Line(Right))),
      ],
      [Edit(Move(m)), Edit(Transpose)],
    ]);
  [Edit(Paste(a)), Edit(Insert("\n")), Edit(Paste(b)), ...tail]
  @ [Undo, Redo];
};

/* A closing hash alone is no edit, so the pending Redo still applies. */
let comment_redo = {
  open QCheck.Gen;
  let* body = oneof_list(["", "a", "a b"]);
  let+ c = oneof_list(["z", " ", "!"]);
  type_keys("#" ++ body)
  @ [Edit(Insert(c)), Undo, Edit(Destruct(Line(Right))), Redo];
};

let comment_lines = {
  open QCheck.Gen;
  let* first = oneof_list([" first", "note", " xyz"]);
  let* last = oneof_list(["", "second ", "  "]);
  let* tail = oneof_list([" + 2", " x", " + abc"]);
  let s = "#" ++ first ++ "\n" ++ last ++ "#" ++ tail;
  let* enter = oneof_list([[Edit(Paste(s))], type_keys(s)]);
  let+ move = oneof_list([[], [left]]);
  enter @ move @ [Edit(Destruct(Line(Left))), Undo, Redo];
};

let complete_condition = {
  open QCheck.Gen;
  let* name = oneof_list(["a", "true", "value", "1 + 2"]);
  let* entry =
    oneof_list([type_keys("if " ++ name), [Edit(Paste("if " ++ name))]]);
  let+ wrap = oneof_list(["(", "["]);
  entry
  @ [
    select,
    Edit(Insert(wrap)),
    Tab,
    Undo,
    Redo,
    Undo,
    backspace,
    Undo,
    Tab,
  ];
};
let cases =
  QCheck.Gen.oneof_weighted([
    (5, plain),
    (4, gestures),
    (3, string_words),
    (2, clicks),
    (2, lines),
    (2, comment_lines),
    (1, comment_redo),
    (2, complete_condition),
  ]);

let tests = (
  "Text Field",
  [
    examples,
    undo_wrap,
    at_boundary,
    Alcotest.test_case(
      "Word selection crosses the original anchor in either direction",
      `Quick,
      () => {
        ignore(word_boundary(({|"abcd"|}, 2, 3)));
        ignore(word_boundary(({|"abcd"|}, 3, 2)));
      },
    ),
    word_history,
    empty_delete,
    ...law(
         ~cases,
         ~start,
         ~kinds=["text", "selection"],
         "Edits, selections and history agree with a text field",
       ),
  ]
  @ word_law,
);
