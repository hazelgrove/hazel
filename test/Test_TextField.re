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
    let before = String.prefix(f.text, i);
    let after = String.drop_prefix(f.text, j);
    let combined = before ++ word ++ after;
    /* A trailing combining mark in [after] fuses into the last grapheme of
       [word], so the caret lands after the combined cluster. */
    let focus =
      if (!String.is_empty(word)
          && !String.is_empty(after)
          && Unicode.length(word ++ after) < Unicode.length(word)
          + Unicode.length(after)) {
        String.length(
          fst(Unicode.split_nth(combined, Unicode.length(before ++ word))),
        );
      } else {
        i + String.length(word);
      };
    at(combined, focus);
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
     and white space each have their own stop. */
  let word = (s, d, i) => {
    let j = scan(s, d, i, Char.is_alphanum);
    j == i ? chars(s, d, i) : j;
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
    | Local(d, ByToken) => go_to(word(s, d, from(d)))
    | Line(d) =>
      let end_ = edge(s, d, f.focus);
      /* Home and End skip padding. Shift selects through it. */
      let inner = scan(s, Direction.toggle(d), end_, c => c == ' ');
      go_to(
        extend || inner == edge(s, Direction.toggle(d), end_) ? end_ : inner,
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
          | Line(d) => to_(edge(s, d, i))
          | Local(d, ByToken) =>
            let l = scan(s, Left, i, Char.is_alphanum);
            let r = scan(s, Right, i, Char.is_alphanum);
            /* Today word deletion inside a token takes the whole token,
               and backward deletion consumes spaces and at most one newline. */
            if (l < i && i < r) {
              range(s, l, r);
            } else {
              let spaces = j => scan(s, Left, j, c => c == ' ');
              let j = spaces(i);
              let k = j > 0 && s.[j - 1] == '\n' ? spaces(j - 1) : j;
              to_(d == Left && k < i ? k : word(s, d, i));
            };
          }
        );
    /* On a continuation line, delete the row prefix except for the
       closing hash. The caret goes where the first removed character was. */
    let (lo, _) = bounds(span);
    if (a == Line(Left)
        && f.anchor == i
        && String.is_prefix(s, ~prefix="#(")
        && String.is_substring(selected(span), ~substring=")#")) {
      let kept = replace(span, ")#");
      at(kept.text, s.[lo] == ')' ? lo + 2 : lo);
    } else {
      replace(span, "");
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
      | Edit(Insert(("(" | "[" | "{" | "'" | "\"" | "`") as l))
          when f.anchor != f.focus =>
        edit(surround(f, l))
      | Edit(Insert("#")) when f.anchor != f.focus => edit(replace(f, "#"))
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
let inner_bytes = (tok, n) =>
  switch (tok) {
  | Some(tok) => String.length(fst(Token.split_nth(tok, n + 1)))
  | None => n + 1
  };
let read = (z: Zipper.t) => {
  let z = Zipper.clear_buffer(z);
  let text = code(Zipper.unselect_and_zip(z));
  let start =
    Test_TypingOrder.offset_with(~print=code, Zipper.Caret.set(Outer, z));
  if (Selection.is_empty(z.selection)) {
    let inner =
      switch (z.caret) {
      | Outer => 0
      | Inner(n) => inner_bytes(Zipper.caret_token(z), n)
      };
    Field.at(text, start + inner);
  } else {
    let (l, _) = Zipper.char_selection_offsets(z);
    let first_tok =
      Option.bind(List.hd(z.selection.content), ~f=p =>
        Piece.token_of(Piece.l_shard_of(p))
      );
    let i =
      start
      + (
        switch (l) {
        | None => 0
        | Some(n) => inner_bytes(first_tok, n)
        }
      );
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
      replay("#( abcdef )#", 7, 5, ["(", "["]);
      replay("# abcdef", 6, 4, ["(", "["]);
      replay({|"abcd"|}, 2, 4, ["["]);
      replay("#( abcd )#", 4, 6, ["\""]);
      replay("# abcd", 3, 5, ["\""]);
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

let empty_delete =
  Alcotest.test_case(
    "Deleting nothing preserves both history stacks", `Quick, () => {
    List.iter(
      Action.[
        Line(Left),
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
    )
  });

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
      [click(at(a)), Edit(Destruct(Local(Left, ByToken)))],
    ]);
  [Edit(Paste(s)), ...edits] @ [Undo, Redo];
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
  let* a = oneof_list(["word;", "x;", "123;"]);
  let* b = oneof_list(["y", "more", "zz"]);
  let* m = oneof_list(Action.[Vertical(Up, ByChar), Line(Left), Start]);
  let+ n = oneof_list(Action.[Vertical(Down, ByChar), Line(Right), End]);
  [
    Edit(Paste(a)),
    Edit(Insert("\n")),
    Edit(Paste(b)),
    Edit(Move(m)),
    shift(n),
    backspace,
    Undo,
    Redo,
  ];
};

let comment_lines = {
  open QCheck.Gen;
  let* first = oneof_list([" first", "note", " xyz"]);
  let* last = oneof_list(["", "second ", "  "]);
  let* tail = oneof_list([" + 2", " x", " + abc"]);
  let s = "#(" ++ first ++ "\n" ++ last ++ ")#" ++ tail;
  let enter = [Edit(Paste(s))];
  let+ move = oneof_list([[], [left]]);
  enter @ move @ [Edit(Destruct(Line(Left))), Undo, Redo];
};

/* No automatic indentation in these fragments. Keep the caret in the
   source, so the field need not navigate through implicit holes. */
let erase_hashes = {
  open QCheck.Gen;
  /* A space always has text before it on its line, so clipboard
     dedent and indentation backspace do not change the keystrokes. */
  let* text = CommentExamples.fragments_with(["a ", "\n"]);
  /* Enter and brackets can add characters. Paste those literally
     here so we can check an arbitrary fragment against plain text. */
  let keys =
    Token.to_list(text)
    |> List.map(~f=c =>
         List.mem(["\n", "(", ")", "#"], c, ~equal=String.equal)
           ? Edit(Paste(c)) : Edit(Insert(c))
       );
  let* prefix = oneof_list([keys, [Edit(Paste(text))]]);
  let* side = bool;
  /* Deleting from the start past a bare `)` leaves an implicit hole before
     `)`, which a subsequent Delete hits instead of `)`. Stop before it. */
  let limit =
    side
      ? String.length(text)
      : Option.value(String.index(text, ')'), ~default=String.length(text));
  let+ n = int_range(1, max(1, limit));
  let enter = List.init(n, ~f=_ => backspace);
  side
    ? prefix @ enter @ [Undo, Redo]
    : prefix
      @ [Edit(Move(Start))]
      @ List.init(n, ~f=_ => Edit(Destruct(Local(Right, ByChar))));
};

/* Enter an issue reference with the keyboard, then take its
   characters back out. Paste also allows a literal hash in a body. */
let inside = {
  open QCheck.Gen;
  let* a = oneof_list(["", "see ", "1 + ", "a"]);
  let* b = oneof_list(["", " b", "x", "123"]);
  let* tail = oneof_list(["", " x", " #c# #d", "\ny", "##2#3#"]);
  let* (opening, closing) = oneof_list([("#", ""), ("#(", ")#")]);
  let text = opening ++ a ++ b ++ closing ++ tail;
  let enter = [Edit(Paste(text))];
  let* issue = oneof_list(["#", "#3", "#123"]);
  let+ keys = oneof_list([type_keys(issue), [Edit(Paste(issue))]]);
  enter
  @ [click(at(String.length(opening) + String.length(a)))]
  @ keys
  @ List.init(String.length(issue), ~f=_ => backspace)
  @ [Undo, Redo];
};

/* Erase and restore a single hash at arbitrary comment boundaries. */
let retype_hash = {
  open QCheck.Gen;
  /* A screen column is a source offset up to the first operand.
     Between two operands Hazel can display a missing operator with
     no corresponding character in the field. Aim at a delimiter in
     the leading comments, with arbitrary fragments to its right. */
  let* pairs =
    list_size(int_range(0, 3), oneof_list(["#()#", "#(a)# ", "#(123)#"]));
  let* partial = oneof_list(["", "#", "# a ", "#123"]);
  let before = String.concat(pairs) ++ partial;
  let* rest = CommentExamples.fragments_with(["a "]);
  let text = before ++ rest;
  let i = String.length(before);
  let select = (a, b) => Edit(Select(PointToPoint((at(a), at(b)))));
  let del = Edit(Destruct(Local(Right, ByChar)));
  let* erase =
    oneof_list([
      [click(at(i)), del],
      [click(at(i + 1)), backspace],
      [select(i, i + 1), backspace],
      [select(i + 1, i), del],
    ]);
  let+ restore = oneof_list([Edit(Paste("#")), Edit(Insert("#"))]);
  [Edit(Paste(text)), ...erase] @ [restore, Undo, Redo];
};

let hashes = QCheck.Gen.oneof([erase_hashes, inside, retype_hash]);

let repair =
  Alcotest.test_case(
    "Delete just the hash under the caret",
    `Quick,
    () => {
      let key = Edit(Insert("#"));
      let del = Edit(Destruct(Local(Right, ByChar)));
      List.iter(
        [
          type_keys("##x#") @ List.init(5, ~f=_ => backspace),
          [Edit(Paste("#")), Edit(Move(End)), backspace],
          [Edit(Paste("#abc#")), Edit(Move(End)), backspace, key],
          [Edit(Paste("#abc#")), Edit(Move(Start)), del, key],
        ],
        ~f=keys =>
        run(~observe=start(), ~attempt=_ => (), keys @ [Undo, Redo])
      );
      let replay = (text, col, key) =>
        run(
          ~observe=start(),
          ~attempt=_ => (),
          [
            Edit(Paste(text)),
            click(at(col)),
            key,
            Edit(Insert("#")),
            Undo,
            Redo,
          ],
        );
      run(
        ~observe=start(),
        ~attempt=_ => (),
        [
          Edit(Insert("#")),
          Edit(Paste(" see issue 123")),
          Edit(Insert("#")),
          backspace,
        ],
      );
      /* Removing a hash can leave a hole between two comments.
         The field has the same position as in the pasted spelling. */
      List.iter([(3, 2, del), (2, 3, backspace)], ~f=((i, j, erase)) =>
        run(
          ~observe=start(),
          ~attempt=_ => (),
          [
            Edit(Paste("####3#")),
            Edit(Select(PointToPoint((at(i), at(j))))),
            erase,
            key,
            Undo,
            Redo,
          ],
        )
      );
      List.iter(
        ["# a #3 b #\ny", "# a #3 b #", "# a #3#b#c#d#"],
        ~f=text => {
          replay(text, 5, backspace);
          replay(text, 4, del);
        },
      );
    },
  );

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
    (2, clicks),
    (1, lines),
    (2, comment_lines),
    (2, complete_condition),
  ]);

let tests = (
  "Text Field",
  [
    examples,
    undo_wrap,
    at_boundary,
    empty_delete,
    repair,
    ...law(
         ~cases,
         ~start,
         ~kinds=["text", "selection"],
         "Edits, selections and history agree with a text field",
       ),
  ]
  @ law(
      ~cases=hashes,
      ~start,
      ~count=120,
      ~kinds=["text", "selection"],
      "Each hash key and deletion agrees with a text field",
    ),
);
