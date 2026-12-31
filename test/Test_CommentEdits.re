open Alcotest;
open Util;
open Haz3lcore;
open Action;
open Test_MultilineComments;

let type_keys = Test_Editing.string_to_ltr_actions;
let back = Destruct(Local(Left, ByChar));
let del = Destruct(Local(Right, ByChar));
let load = s => PersistentZipper.from_backup_text(s ++ "\n", ~root=Exp);
let source = z => Printer.of_zipper(~holes="", ~concave_holes="", z);
let reading = z =>
  EditingPrelude.holes_before_layout(Zipper.unselect_and_zip(z));
let same = (s, z) => {
  check(string, "written text", s, source(z));
  check(EditingPrelude.segment, "reading", reading(parse(s)), reading(z));
  /* Hole markers can shift within one gap. Check the reading of
     the actual shared text, so a marker inside a string fails. */
  let shared = load(PersistentZipper.to_string(z));
  check(string, "shared source", s, source(shared));
  check(
    EditingPrelude.segment,
    "shared reading",
    reading(parse(s)),
    reading(shared),
  );
};

/* Which terms have a probe, by their places among the pieces */
let probes = z => {
  let ids = Segment.IDs.all(reading(z));
  List.map(z.refractors.manuals, ~f=((id, entry: Refractors.entry)) =>
    (List.findi(ids, ~f=(_, id') => Id.equal(id, id')), entry.kind)
  )
  |> List.map(~f=((place, kind)) => (Option.map(place, ~f=fst), kind))
  |> List.sort(~compare=Poly.compare);
};
let check_probes = (label, expected, z) =>
  check(bool, label, true, Poly.equal(expected, probes(z)));
let fold = Project(SetIndicated(Specific(Fold)));
let probe = Probe(ToggleManual);

let typed_pair = () => {
  let z = perform(Zipper.init(), [Insert("#")]);
  check(string, "paired", "##", source(z));
  check_point(0, 1, z);
  let z = perform(z, type_keys("a#"));
  check(string, "step past the closer", "#a#", source(z));
  check_point(0, 3, z);
  List.iter(
    ["#a\n\"b#", "#a\n`b#", "1 #a\n^^probe(2)# + 3"],
    ~f=text => {
      let expected =
        String.is_prefix(text, ~prefix="1 ")
          ? "1 #a\n  ^^probe(2)# + 3" : text;
      same(expected, perform(Zipper.init(), type_keys(text)));
    },
  );
};

let quoted = () =>
  List.iter(
    ["\"##\"", "\"#\"", "`#`", "`##`"],
    ~f=text => {
      let z = load(text);
      let z = perform(z, [Insert("#")]);
      check(string, "the new pair", "##" ++ text, source(z));
      let z = perform(z, [back]);
      /* The cut can expose a lone quote. A fresh typing parser would
         supply its partner (#3226), so check the raw source at the cut
         and the full reading after the inverse. */
      check(string, "one hash removed", "#" ++ text, source(z));
      same("##" ++ text, perform(z, [Paste("#")]));
      same(text, perform(z, [del]));
    },
  );

let paste = () =>
  List.iter(
    [
      "1 # \" # + 2 # \" # + 3",
      "1 # \" #\n+ 2 # \" # + 3",
      "a # `#` # ; # + 1",
    ],
    ~f=clip =>
    List.iter(
      ["#", "# left "],
      ~f=left => {
        let z = perform(load(left), [Move(End), Paste(clip)]);
        same(left ++ clip, z);
      },
    )
  );

let toggle = () => {
  let text = "1 #a\n+ 2\n+ 3";
  let both = select(text, (1, 0), (2, 3));
  List.iter(
    [at(text, 2, 1), both, Zipper.toggle_focus(both)],
    ~f=z => {
      let after = perform(z, [ToggleLineComment]);
      same(text, after);
      check(
        bool,
        "no change to the selection",
        true,
        Zipper.equal(z, after),
      );
    },
  );
  let before = at("1\n#note", 0, 0);
  let commented = perform(before, [ToggleLineComment]);
  same("#1#\n#note", commented);
  same("1\n#note", perform(commented, [ToggleLineComment]));
  let z = at("#123\n+ 2", 0, 2);
  let code = perform(z, [ToggleLineComment]);
  same("123\n+ 2", code);
  same("#123#\n+ 2", perform(code, [ToggleLineComment]));
};

let indented_rows = () => {
  let text = "let x =\n  1 +\n  2\nin x";
  let z = select(text, (1, 0), (2, 3));
  let toggled = perform(z, [ToggleLineComment]);
  same("let x =\n#  1 +#\n#  2#\nin x", toggled);
  same(text, perform(toggled, [ToggleLineComment]));
};

let wrap = () => {
  let text = "1 #abc";
  let z = select(text, (0, 0), (0, 6));
  same("(1 #abc#)", perform(z, [Insert("(")]));
  same(
    "(1 #abc\n+ 2)",
    perform(parse("1 #abc\n+ 2"), [Select(All), Insert("(")]),
  );
};

let inside = () =>
  List.iter([("(", ")"), ("[", "]"), ("{", "}")], ~f=((l, r)) =>
    List.iter(
      [(1, 3), (3, 1)],
      ~f=((i, j)) => {
        let z = select("#abc\n1", (0, i), (0, j));
        let z = perform(z, [Insert(l)]);
        same("#" ++ l ++ "ab" ++ r ++ "c\n1", z);
        check(string, "selection", "ab", Test_Editing.copy_selection(z));
      },
    )
  );

let indent = () =>
  List.iter(
    [
      ("[1, #abc", "2]"),
      ("let x = #abc", "2 in x"),
      ("type T = #abc", "Int in 1"),
      ("module M = #abc", "{} in 1"),
    ],
    ~f=((first, last)) => {
      let text = first ++ "\n  " ++ last;
      let z = at(text, 0, String.length(first));
      let z = perform(z, [del]);
      check(string, "join", first ++ "  " ++ last, source(z));
      same(text, perform(z, [Insert("\n")]));
    },
  );

let outside = () => {
  let text = "^^probe(1) + ^^fold(2)\n#ok#";
  let z = load(text);
  let ids = z =>
    Zipper.unselect_and_zip(z)
    |> List.filter(~f=p => !Piece.is_secondary(p))
    |> Segment.ids;
  let after = perform(z, type_keys("#a#"));
  check(string, "triggers", "#a#" ++ text, source(after));
  check(bool, "ids", true, List.equal(Id.equal, ids(z), ids(after)));
  check(
    bool,
    "probes",
    true,
    Poly.equal(z.refractors.manuals, after.refractors.manuals),
  );
  /* Removing a new pair one side at a time temporarily covers
     both operands. Their printed invocations must come back. */
  same(text, perform(z, [Insert("#"), back, del]));
  same(text, perform(z, [Insert("#"), del, back]));
  let joined = "#memo\n^^probe(1) + ^^fold(2)";
  /* Jump by token so this model check needs no projector widths. */
  same(
    joined,
    perform(
      load(joined),
      [Move(Local(Right, ByToken)), del, Insert("\n")],
    ),
  );
};

/* Count extra work by the comment repair itself, over the ordinary
   edit of the same program. Do not include initial document loading. */
let cost = rows => {
  let syntax = CachedSyntax.init(Zipper.init());
  let at_point = (z, row, col) =>
    Move.to_point(
      ~measured=measure(z),
      ~goal=
        Point.{
          row,
          col,
        },
      z,
    )
    |> Option.value(~default=z);
  let count = (z, action) => {
    let (p, b) = (Reassociate.comment_pieces^, Reassociate.comment_bytes^);
    switch (
      Test_Editing.perform_one(
        ~syntax,
        ~statics=CachedStatics.empty,
        action,
        z,
      )
    ) {
    | Ok(_) => (
        Reassociate.comment_pieces^ - p,
        Reassociate.comment_bytes^ - b,
      )
    | Error(_) => fail("the measured key must succeed")
    };
  };
  let none = (label, z, key) =>
    check(pair(int, int), label, (0, 0), count(z, Insert(key)));
  let program = (line, n) =>
    String.concat(List.init(n, ~f=_ => line)) ++ "12";
  let z = load(program("1 + #memo#\n", rows - 1));
  none("number", at_point(z, rows - 1, 1), "3");
  let body = (label, z) =>
    List.iter([Insert("x"), back, del], ~f=key =>
      check(pair(int, int), label, (0, 0), count(z, key))
    );
  body("closed body", at_point(z, 0, 6));
  none("ordinary space", z, " ");
  none("opening pair before code", z, "#");
  let z = load("#memo\n" ++ program("1 +\n", rows - 2));
  body("open body", at_point(z, 0, 2));
  none("after unrelated code", at_point(z, rows - 1, 2), " ");
  none("closing the body at its end", at_point(z, 0, 5), "#");
  none("closing the body mid-line", at_point(z, 0, 2), "#");
  none("appending to the open body", at_point(z, 0, 5), "x");
  check(
    pair(int, int),
    "pasting a close",
    (0, 0),
    count(at_point(z, 0, 5), Paste("#")),
  );
  let (pieces, bytes) = count(at_point(z, 0, 5), del);
  check(
    bool,
    Printf.sprintf(
      "only the joined row (%d visits, %d bytes)",
      pieces,
      bytes,
    ),
    true,
    /* At most two visits per piece, and the test of the opener. */
    pieces <= 2 * 4 + 1,
  );
  check(int, "the bytes of the two parts", String.length("#memo1 +"), bytes);
  /* Neither the prefix nor the suffix belongs to the joined row. */
  let before = String.concat(List.init(rows - 3, ~f=_ => "1 +\n"));
  let late = load(before ++ "#memo\n1 +\n12");
  let within = at_point(late, rows - 3, 2);
  none("splitting the body into code", within, "\n");
  none("appending inside a late comment", within, "x");
  check(
    pair(int, int),
    "the same join below other code",
    (pieces, bytes),
    count(at_point(late, rows - 3, 5), del),
  );
};

let across = trigger => {
  let text = "# a #" ++ trigger ++ "#";
  let z =
    perform(parse(text), [Move(Start), Move(Local(Right, ByToken))]);
  let cut = perform(z, [back]);
  check(
    string,
    "the written invocation",
    "# a " ++ trigger ++ "#",
    source(cut),
  );
  let restored = perform(cut, [Paste("#")]);
  same(text, restored);
  check(
    int,
    "one attachment per original probe",
    List.length(z.refractors.manuals),
    List.length(restored.refractors.manuals),
  );
};

let open_keys = () => {
  List.iter(
    ["#", "#a", "1 + #a"],
    ~f=s => {
      let z = perform(load(s), [Move(End)]);
      List.iter(["x", "\"", "`", "^^probe(1)"], ~f=body =>
        same(s ++ body ++ "#", perform(z, type_keys(body ++ "#")))
      );
      same(s ++ "#", perform(z, [Insert("#")]));
    },
  );
  let z = at("#abc\n1", 0, 2);
  same("#a#bc\n1", perform(z, [Insert("#")]));
  same("#a(xbc\n1", perform(z, type_keys("(x")));
};

/* A probe printed into a comment no longer belongs to live code.
   Each release must attach just once, including in a nested term. */
let probe_cycles = () => {
  let toggle = z => perform(z, [ToggleLineComment]);
  let both = perform(load("1.^^probe(a+b)\ny"), [Select(All)]);
  same("#1.^^probe(a+b)#\n# y#", toggle(both));
  List.iter(
    ["1.^^probe(a+b)"]
    @ QuickAndSlow.in_full_run([
        "^^probe(1)",
        "^^probe(1) + ^^fold(2)",
        "(^^probe(1))",
        "1.^^probe(a+)",
        "^^probe(a+1)...2",
        "^^probe(1).x",
        "^^probe(1)x",
        "^^fold(1) + ^^probe(2)",
      ]),
    ~f=text => {
      let rec cycle = (n, z) => {
        same(text, z);
        let ids = Segment.IDs.all(Zipper.zip(z));
        check(int, "one live probe", 1, List.length(z.refractors.manuals));
        List.iter(z.refractors.manuals, ~f=((id, _)) =>
          check(
            bool,
            "attached to a live operand",
            true,
            List.mem(ids, id, ~equal=Id.equal),
          )
        );
        if (n > 0) {
          let covered = toggle(z);
          same("#" ++ text ++ "#", covered);
          check(
            int,
            "no covered probes",
            0,
            List.length(covered.refractors.manuals),
          );
          cycle(n - 1, toggle(covered));
        };
      };
      cycle(3, load(text));
      let selected = perform(load(text), [Select(All)]);
      List.iter(
        [Insert("#"), ToggleLineComment],
        ~f=action => {
          let covered = perform(selected, [action]);
          same("#" ++ text ++ "#", covered);
          check(
            int,
            "no probes left by wrapping",
            0,
            List.length(covered.refractors.manuals),
          );
          cycle(1, toggle(covered));
        },
      );
    },
  );
};

let later_close = () => {
  let before = "1 #first\n+ 2";
  let z = perform(load(before), [Move(End)]);
  /* An earlier unfinished comment owns the next hash even if
     the clipboard would have read it as part of a string. */
  List.iter(["\"# + 3 #\"", "`# + 3 #`", "# + 3 #", "# + 3"], ~f=text =>
    same(before ++ text, perform(z, [Paste(text)]))
  );
  List.iter(
    ["\"", "`"],
    ~f=q => {
      let before = "1 #first\n+ ";
      let z = at(before ++ q ++ q, 1, 3);
      same(before ++ q ++ "# + 3 #" ++ q, perform(z, [Paste("# + 3 #")]));
    },
  );
};

/* The caret belongs immediately before an expansion when the paste
   ended inside its now hidden name. Even a longer operand must start
   with an Outer caret. */
let trigger_caret = () =>
  List.iter(["^^probe", "^^fold", "^^statics"], ~f=name =>
    List.iter(["(1)", "(12345)"], ~f=arg =>
      List.iter(
        [1, Token.length(name)] @ QuickAndSlow.in_full_run([2, 4]),
        ~f=i => {
          let (first, rest) = Token.split_nth(name, i);
          let z = at("#" ++ rest ++ arg ++ "#", 0, 1);
          let z = perform(z, [Paste("#" ++ first)]);
          let text = "##" ++ name ++ arg ++ "#";
          same(text, z);
          check_probes("probes", probes(load(text)), z);
          check_point(0, 2, z);
        },
      )
    )
  );

/* The code without the invocations around its terms. A part of an
   invocation is no invocation, and stays. */
let without_probes = text => {
  let rec go = (closes, s) =>
    switch (String.chop_prefix(s, ~prefix="^^probe(")) {
    | Some(rest) => go([`Probe, ...closes], rest)
    | None when String.is_empty(s) => ""
    | None =>
      let rest = String.drop_prefix(s, 1);
      switch (s.[0], closes) {
      | ('(', _) => "(" ++ go([`Bracket, ...closes], rest)
      | (')', [`Probe, ...closes]) => go(closes, rest)
      | (')', [`Bracket, ...closes]) => ")" ++ go(closes, rest)
      | (c, _) => String.of_char(c) ++ go(closes, rest)
      };
    };
  go([], text);
};

/* The new hash closes the comment above, which takes in the probed code
   between. The caret stays after that hash. */
let caret_past_probes = () => {
  let check_caret = (left, hashes, right, action) => {
    let above = "#a\n";
    let steps = Token.length(without_probes(right));
    let z =
      perform(
        load(above ++ left ++ right),
        [Move(End)]
        @ List.init(steps, ~f=_ => Move(Local(Left, ByChar)))
        @ [action],
      );
    check(
      string,
      "caret after the hash",
      above ++ left ++ hashes ++ right,
      Printer.of_zipper(~holes="", ~concave_holes="", ~caret="|", z),
    );
  };
  List.iter(
    ["\"\"", "\"ab\"", "`ab`"],
    ~f=quoted => {
      let (start, rest) = Token.split_nth(quoted, 1);
      check_caret("^^probe(2) + " ++ start, "#|", rest, Paste("#"));
      check_caret(
        "\"\000\" ++ ^^probe(2) + " ++ start,
        "#|",
        rest,
        Paste("#"),
      );
      check_caret(
        "^^probe(2) + ^^fold(1) + " ++ start,
        "#|",
        rest,
        Paste("#"),
      );
    },
  );
  List.iter(
    [
      ("^^probe(1)", ""),
      ("2 + ^^probe(1) ", " + 3"),
      ("(^^probe(1) + ^^fold(2))", ""),
      ("^^probe(^^probe(é) * 2)", ""),
      ("", " ^^probe(1)"),
      ("^^probe(1) + ", "^^probe(2)"),
    ],
    ~f=((left, right)) =>
    check_caret(left, "#|#", right, Insert("#"))
  );
};

let after_delete = () => {
  let text = "1 #abc#";
  let z = perform(at(text, 0, 2), [del]);
  same("1 ##abc#", perform(z, [Insert("#")]));
  same(text, perform(z, [Paste("#")]));
  let text = "1 #hi\n+ 2";
  let z = perform(load(text), [Move(End), Insert("#")]);
  same(text ++ "##", z);
};

/* Generate the text on each side of the cut along with its expected
   reading, without asking the editor where the clipboard starts. */
let law = (~quick=4, name, cases) =>
  QuickAndSlow.law(
    ~quick,
    ~count=60,
    name,
    QCheck.make(~print=fst, cases),
    ((_, exercise)) => {
      exercise();
      true;
    },
  );

/* A newly exposed bracket can enclose an incomplete form. The inner
   form must not intercept the close that would be taken on loading. */
let released_forms = () =>
  List.iter(
    ["[let x]", "(if x) y", "{let x : T}", "[(let x)]", "(let x) (y)"],
    ~f=body => {
      let comment = "#" ++ body ++ "#";
      let text = "#a#\n" ++ comment;
      let expected = "#a\n" ++ comment;
      same(expected, perform(at(text, 0, 2), [del]));
      same(expected, perform(at(text, 0, 3), [back]));
      same(body ++ "#", perform(at(comment, 0, 0), [del]));
    },
  );

/* Unfinished forms may retain their old delimiters. The source,
   including invocations and all other pieces, must still agree. */
let saved_reading = (z, loaded) => {
  let read = Test_TypingOrder.reading;
  let (expected, actual) = (reading(loaded), reading(z));
  check(string, "saved text", source(z), source(loaded));
  if (!EditingPrelude.equal_segment(expected, actual)) {
    switch (Reading.reads_alike(read(expected), read(actual))) {
    | Hysteresis =>
      /* A different root can hold the same invocation in an unfinished form. */
      check(
        int,
        "live probes",
        List.length(probes(loaded)),
        List.length(probes(z)),
      )
    | Alike
    | Otherwise(_) =>
      check(EditingPrelude.segment, "saved pieces", expected, actual)
    };
  } else {
    check_probes("saved probes", probes(loaded), z);
  };
};

let check_saved = z => {
  let saved = PersistentZipper.persist(z);
  let shared = PersistentZipper.to_string(z);
  check(string, "share and backup", shared ++ "\n", saved.backup_text);
  if (!Test_ParserAgreement.quote_left_open(source(z))) {
    let loaded =
      PersistentZipper.from_backup_text(saved.backup_text, ~root=Exp);
    saved_reading(z, loaded);
  };
};

/* A later hash would take in the end of a fold's invocation. */
let no_open_fold = () => {
  List.iter(
    ["1#\n+2", "1+#", "1 + (2#a\n)"],
    ~f=text => {
      let z = perform(Zipper.init(), [Paste(text), Select(All)]);
      check(
        bool,
        text,
        true,
        Poly.equal(Test_Editing.perform_one(fold, z), Error(Cant_project)),
      );
    },
  );
  let text = "^^fold(1#\n+2)";
  let z = perform(load(text), [Move(End)]);
  check_saved(z);
  let z = perform(z, [Paste("#")]);
  same(text ++ "#", z);
  check_saved(z);
  same(text, perform(z, [back]));
  let folded = at(text, 0, String.length("^^fold(1#"));
  let folded = perform(folded, [Paste("#")]);
  same("^^fold(1##\n+2)", folded);
};

let copied_probe = () => {
  let z = perform(Zipper.init(), [Paste("1+#"), Select(All), probe]);
  check_saved(z);
  check(int, "probed", 1, List.length(z.refractors.manuals));
  let text = Test_Editing.copy_selection(perform(z, [Select(All)]));
  let pasted =
    perform(
      Zipper.init(),
      [Paste(Parser.prepare_clipboard(Zipper.init(), text))],
    );
  check(string, "copied", "^^probe(1+ )#", text);
  check_probes(text, probes(z), pasted);
};

let tabs = () => {
  let z = perform(load("#\t1#"), [Move(Start), del]);
  same(" 1#", z);
  check_saved(z);
  let z = perform(load("#\t\"\t\"#"), [Move(Start), del]);
  same(" \"\t\"#", z);
};

let hash_in_a_key = () => {
  let key = "#\239\184\143\226\131\163";
  let z = at("#\n\"\"", 1, 1);
  let typed = perform(z, [Insert(key)]);
  check(string, "text", "#\n\"" ++ key ++ "\"", source(typed));
  check(
    EditingPrelude.segment,
    "typed as pasted",
    reading(perform(z, [Paste(key)])),
    reading(typed),
  );
  check(
    bool,
    "the comment is closed",
    false,
    Segment.exists_deep(~f=Piece.is_unclosed_comment, Zipper.zip(typed)),
  );
};

/* The bracket and the mark after it are one character then. */
let bracket_before_a_mark = () =>
  List.iter(
    [(2, 4), (4, 2)],
    ~f=((i, j)) => {
      let mark = "\204\128";
      let z = perform(load("#\t" ++ mark ++ "ab\n1"), [Move(Start)]);
      let moves = (n, a) => List.init(n, ~f=_ => a);
      let (d, n): (Direction.t, int) =
        i < j ? (Right, j - i) : (Left, i - j);
      let z =
        perform(
          z,
          moves(i, Move(Local(Right, ByChar)))
          @ moves(n, Select(Resize(Local(d, ByChar)))),
        );
      check(string, "chosen", mark ++ "a", Test_Editing.copy_selection(z));
      let z = perform(z, [Insert("(")]);
      same("#\t(" ++ mark ++ "a)b\n1", z);
      check(
        string,
        "the bracket is chosen too",
        "(" ++ mark ++ "a",
        Test_Editing.copy_selection(z),
      );
    },
  );

/* A pair can be split between two comments with an implicit operand
   between them. Walk over the hole to delete the actual character. */
let rec past_hole = (d, z: Zipper.t) =>
  switch (z.caret, Siblings.neighbor(d, z.relatives.siblings)) {
  | (Outer, Some(p)) when Piece.is_gap(p) =>
    past_hole(d, Option.value_exn(Zipper.move(d, z)))
  | _ => z
  };

let hashes = z => String.count(source(z), ~f=Char.equal('#'));

let inverse_step = (z, action) => {
  let z =
    switch (action) {
    | Destruct(Local(d, ByChar))
    | Move(Local(d, ByChar)) => past_hole(d, z)
    | _ => z
    };
  let next = perform(z, [action]);
  check_saved(next);
  next;
};

/* Removing the inserted hashes, or restoring a deleted one, restores
   the original text, pieces and probe positions. */
let check_inverse = (z, after, backwards) => {
  let actions =
    switch (hashes(after) - hashes(z)) {
    | 1 => backwards ? [back] : [Move(Local(Left, ByChar)), del]
    | 2 => backwards ? [back, del] : [del, back]
    | (-1) => [Paste("#")]
    | _ => [] /* It stepped over a hash, or deleted code. */
    };
  QCheck.assume(!List.is_empty(actions));
  check_saved(after);
  let restored = List.fold(actions, ~init=after, ~f=inverse_step);
  check(string, "text", source(z), source(restored));
  check(EditingPrelude.segment, "pieces", reading(z), reading(restored));
  check_probes("probes", probes(z), restored);
};

let try_hash = (text, right, key, backwards, ()) => {
  let z =
    List.fold(
      List.init(right, ~f=Fn.id),
      ~init=perform(load(text), [Move(Start)]),
      ~f=(z, _) =>
      Option.value(Move.by_char(Right, z), ~default=z)
    );
  switch (Test_Editing.perform_one(key, z)) {
  | Error(Cant_destruct) when Poly.equal(key, del) => QCheck.assume(false)
  | Error(_) => fail("hash edit refused")
  | Ok(after) =>
    switch (key) {
    | Paste(_) =>
      check(int, "pasted one hash", hashes(z) + 1, hashes(after))
    | Insert(_) =>
      check(bool, "typed or stepped", true, hashes(after) >= hashes(z))
    | _ => ()
    };
    check_inverse(z, after, backwards);
  };
};

let hash_and_back = {
  open QCheck.Gen;
  let* head = oneof_list(["", "#\n", "#a\n", "1 #b\n+ ", "#x#\n"]);
  let* code =
    oneof_list([
      /* The parentheses of an invocation do not group. */
      "(^^probe(1+2))",
      "(^^probe(1 + 2)) * 3",
      "f(^^probe(1 + 2))",
      "(^^probe(^^probe(1) + 2))",
      "^^fold(1) + (^^probe(2 * 3))",
      "(^^probe(^^fold(1) + 2))",
      "^^probe(\"\")",
      "(^^probe(1 #y# + 2))",
      "(^^probe(let x = 1 in x))",
      "#^^probe(1)#",
      "#(1)#",
    ]);
  let* tail = oneof_list(["", " #z#", "\n+ 4"]);
  let* right = int_range(0, 16);
  let* key = oneof_list([Insert("#"), Paste("#"), del]);
  let+ backwards = bool;
  let text = head ++ code ++ tail;
  let show = Action.show(key);
  (
    Printf.sprintf("%S, %d to the right, %s %b", text, right, show, backwards),
    try_hash(text, right, key, backwards),
  );
};

/* A hash in a literal on a later line can first close a comment
   and then release the literal's opening quote. Check every state
   with paired quotes in the source. Checking the tiles instead would
   miss the very split we want to catch. Loading a genuinely unfinished
   string or label may still supply its last quote (#3226). */
let releases = {
  open QCheck.Gen;
  open Test_EditSequence;
  let* (head, code) =
    oneof_list([
      ("#a", ""),
      ("1 #a", "+ "),
      ("#a# #", ""),
      ("#a", "1 + "),
    ]);
  let* quote = oneof_list(["\"", "`"]);
  let* body = oneof_list(["x", "a b", "é", "x + y", ""]);
  let* pos = int_range(0, Token.length(body));
  let* hash = oneof_list([Edit(Insert("#")), Edit(Paste("#"))]);
  let+ remove =
    oneof_list([
      [backspace],
      [left, Edit(Destruct(Local(Right, ByChar)))],
    ]);
  let text = head ++ "\n" ++ code ++ quote ++ body ++ quote;
  let p = Point.mk(~row=1, ~col=Token.length(code) + 1 + pos);
  let keys = [Edit(Paste(text)), click(p), hash] @ remove @ [Undo, Redo];
  (
    show(keys),
    () =>
      run(
        ~attempt=_ => (),
        ~observe=(_, _, _, after) => check_saved(zipper(after)),
        keys,
      ),
  );
};

let at_open_comment = {
  open QCheck.Gen;
  let* left = oneof_list(["#", "# left ", "1 + #a", "let x = 1 in #note"]);
  let* body =
    oneof_list(["", "123 ", "a\n  b", "\t", "a\t", " ^^probe(1) ", "` \""]);
  let* code =
    oneof_list([
      "\"#\"",
      "`#`",
      "\" # + 2 # \" # + 3",
      "1 #x# + 2",
      "\" #\n+ 2 # \"",
    ]);
  let* tail = oneof_list(["", " + 4", "\n+ 5"]);
  let+ how = oneof_list([`Read, `Pasted, `Body_by_character]);
  let clip = body ++ "# " ++ code;
  let text = left ++ tail;
  (
    Printf.sprintf("%S into %S at %d", clip, text, String.length(left)),
    () => {
      let z =
        String.is_empty(tail)
          ? perform(load(text), [Move(End)])
          : at(text, 0, String.length(left));
      let paste = (z, text) =>
        perform(z, [Paste(Parser.prepare_clipboard(z, text))]);
      let after =
        switch (how) {
        | `Read =>
          Parser.to_zipper(~loading=true, ~root=Exp, ~zipper_init=z, clip)
          |> Option.value_exn
        | `Body_by_character when !String.contains(body, '\n') =>
          let z = List.fold(Token.to_list(body), ~init=z, ~f=paste);
          paste(z, "# " ++ code);
        | `Pasted
        | `Body_by_character => paste(z, clip)
        };
      same(left ++ clip ++ tail, after);
    },
  );
};

let after_open_comment = {
  open QCheck.Gen;
  let* head = oneof_list(["1 #first", "1 #", "1 #a# #b"]);
  let* quote = oneof_list(["\"", "`"]);
  let* code = oneof_list([" + 3 ", " + x ", " + (1, 2) "]);
  let+ inside = bool;
  let text = head ++ "\n+ ";
  let body = "#" ++ code ++ "#";
  let quoted = quote ++ body ++ quote;
  (
    text ++ quoted,
    () => {
      let z =
        inside
          ? at(text ++ quote ++ quote, 1, 3)
          : perform(load(text), [Move(End)]);
      same(text ++ quoted, perform(z, [Paste(inside ? body : quoted)]));
    },
  );
};

/* In a string or a quoted label a # is text, until the quote comes that
   closes it. Read all at once, the clipboard gives what its characters give one
   by one. */
let in_literal = {
  open QCheck.Gen;
  let* q = oneof_list(["\"", "`"]);
  let+ parts =
    list_size(
      int_range(1, 5),
      oneof_list(["#", q, "#" ++ q, q ++ "#", "x", " ", " + ", "#x#"]),
    );
  let text = q ++ "ac" ++ q;
  let clip = String.concat(parts);
  (
    Printf.sprintf("%S into %S", clip, text),
    () => {
      let z = at(text, 0, 2);
      let one_by_one =
        Test_TypingOrder.typed_zipper(
          ~keys_at=(z, text) => (z, Token.to_list(text)),
          ~zipper_init=z,
          clip,
          ~root=Exp,
        )
        |> Option.value_exn;
      let at_once =
        Parser.to_zipper(~zipper_init=z, clip, ~root=Exp) |> Option.value_exn;
      check(Alcotest.string, "text", source(one_by_one), source(at_once));
      check(
        EditingPrelude.segment,
        "pieces",
        reading(one_by_one),
        reading(at_once),
      );
    },
  );
};

/* A selection can start and end inside the tokens of a probed term. */
let parts_of_probed = {
  open QCheck.Gen;
  let* text =
    oneof_list([
      "^^probe(hello) + 12",
      "^^probe(hello + 12) * abc",
      "12 + ^^probe((hello + 3) * abc)",
      "let abc = ^^probe(hello) in abc",
      "f(^^probe(hello), ^^probe(123))",
      "^^probe(^^probe(hello) + 123)",
    ]);
  let code = without_probes(text);
  let length = String.length(code);
  let* i = int_range(0, length - 1);
  let* j = int_range(i + 1, length);
  let+ backwards = bool;
  let part = String.slice(code, i, j);
  (
    Printf.sprintf("%S of %S, backwards %b", part, text, backwards),
    () => {
      let (a, b) = backwards ? (j, i) : (i, j);
      let z = select(text, (0, a), (0, b));
      check(
        Alcotest.string,
        "copied",
        part,
        without_probes(Test_Editing.copy_selection(z)),
      );
      check(
        Alcotest.string,
        "made a comment",
        String.prefix(code, i)
        ++ "#"
        ++ part
        ++ "#"
        ++ String.drop_prefix(code, j),
        without_probes(source(perform(z, [Insert("#")]))),
      );
    },
  );
};

let pastes =
  QCheck.Gen.oneof_weighted([
    (4, at_open_comment),
    (1, after_open_comment),
  ]);

let wraps = {
  open QCheck.Gen;
  let* prefix = oneof_list(["#", "1 #", "xy #", "1 + 2 #"]);
  let* body = oneof_list(["a", "1 + 2", "^^probe(1)", "abc", "\"é\""]);
  let* (l, r) = oneof_list([("(", ")"), ("[", "]"), ("{", "}")]);
  let+ backwards = bool;
  let text = prefix ++ body;
  let end_ = Token.length(text);
  /* The new closing bracket belongs to the code. If the selected
     text ends inside a comment the wrap must close that comment. */
  let expected = l ++ text ++ "#" ++ r;
  (
    Printf.sprintf("%S backwards %b", expected, backwards),
    () => {
      let z = select(text, (0, 0), (0, end_));
      let z = backwards ? Zipper.toggle_focus(z) : z;
      same(expected, perform(z, [Insert(l)]));
    },
  );
};

let inside_open = {
  open QCheck.Gen;
  let* prefix = oneof_list(["#", "let x = #", "1 + #"]);
  let* part = oneof_list(["", "xy", " ( "]);
  let* body = oneof_list(["a", "1 + 2", "^^probe(1)", "abc", "\"é\""]);
  let* end_ = oneof_list(["", "a", " b c"]);
  let* (l, r) = oneof_list([("(", ")"), ("[", "]"), ("{", "}")]);
  let+ backwards = bool;
  let left = prefix ++ part;
  let right = end_ ++ "\n1";
  let a = Token.length(left);
  let b = a + Token.length(body);
  let expected = left ++ l ++ body ++ r ++ right;
  (
    Printf.sprintf("%S backwards %b", expected, backwards),
    () => {
      let z =
        select(
          left ++ body ++ right,
          (0, backwards ? b : a),
          (0, backwards ? a : b),
        );
      let z = perform(z, [Insert(l)]);
      same(expected, z);
      check(
        Alcotest.string,
        "selected body",
        body,
        Test_Editing.copy_selection(z),
      );
    },
  );
};

let toggles = {
  open QCheck.Gen;
  let* (head, open_) =
    oneof_list([
      ("1 #a", true),
      ("1 #", true),
      ("1 #a#", false),
      ("1", false),
    ]);
  let* lines =
    list_size(int_range(1, 4), oneof_list(["+ 2", "+ 3", " + (4)", "+ x"]));
  let* (head, open_, lines) =
    oneof_weighted([
      (4, pure((head, open_, lines))),
      (1, pure(("let x = #a", true, ["  1 +", "  2 in x"]))),
      (1, pure(("1 #a", true, ["+ ^^probe(1)", "+ ^^fold(2)"]))),
      (1, pure(("1 + #a#", false, ["^^probe(2) +", "^^fold(3)"]))),
      (1, pure(("1 #a#", false, ["+ ^^probe(2) +", "^^fold(3)"]))),
    ]);
  let* first = int_range(0, List.length(lines) - 1);
  let* last = int_range(first, List.length(lines) - 1);
  let+ dir = int_range(0, 2);
  let text = String.concat([head, ...lines], ~sep="\n");
  let lines' =
    List.mapi(lines, ~f=(i, line) =>
      i < first || i > last ? line : "#" ++ line ++ "#"
    );
  let expected = open_ ? text : String.concat([head, ...lines'], ~sep="\n");
  (
    Printf.sprintf("rows %d to %d of %S", first, last, text),
    () => {
      /* A probe's written invocation has no corresponding screen
         columns, and a fold has no width without a browser. Navigate
         by logical lines and check the selected text before toggling. */
      let rec down = (n, z) =>
        n == 0
          ? z
          : down(
              n - 1,
              z
              |> Move.to_linebreak_raw(Right)
              |> Option.value_exn
              |> Move.by_char(Right)
              |> Option.value_exn,
            );
      let rec choose = (n, z) => {
        let z = Select.to_linebreak(Right, z) |> Option.value_exn;
        n == 0
          ? z : choose(n - 1, Select.local(Right, z) |> Option.value_exn);
      };
      let z = down(first + 1, load(text));
      let z =
        if (first == last && dir == 0) {
          z;
        } else {
          let z = choose(last - first, z);
          let z = dir == 1 ? Zipper.toggle_focus(z) : z;
          check(
            Alcotest.string,
            "chosen rows",
            String.concat(
              List.sub(lines, ~pos=first, ~len=last - first + 1),
              ~sep="\n",
            ),
            Printer.copied(~shown=false, ~holes="", ~concave_holes="", z).
              text,
          );
          z;
        };
      let toggled = perform(z, [ToggleLineComment]);
      same(expected, toggled);
      let released = perform(toggled, [ToggleLineComment]);
      same(text, released);
      check(
        Alcotest.int,
        "manual count",
        List.length(z.refractors.manuals),
        List.length(released.refractors.manuals),
      );
    },
  );
};

/* The edited comment is alone on its line. The operands stay
   outside it both before and after removing either delimiter. */
let neighbours = {
  open QCheck.Gen;
  let* code =
    oneof_list([
      "^^probe(1) + ^^fold(2)",
      "^^fold(3) + ^^probe(4)",
      "^^probe(x) + ^^fold(1 + 2)",
    ]);
  let* body = oneof_list(["", "a", " xx ", "1 + 2", "x\ny"]);
  let* first = bool;
  let* opening = bool;
  let+ backwards = bool;
  let join = s => first ? s ++ "\n" ++ code : code ++ "\n" ++ s;
  let text = join("#" ++ body ++ "#");
  (
    Printf.sprintf("%S opening %b backspace %b", text, opening, backwards),
    () => {
      let start = load(text);
      let id =
        List.find_exn(Zipper.zip(start), ~f=p =>
          Option.exists(Piece.token_of(p), ~f=Token.is_comment)
        )
        |> Piece.id;
      let z =
        Move.jump_to_side_of_id(opening ? Left : Right, start, id)
        |> Option.value_exn;
      let actions =
        (opening, backwards)
        |> (
          fun
          | (true, true) => [Move(Local(Right, ByChar)), back]
          | (true, false) => [del]
          | (false, true) => [back]
          | (false, false) => [Move(Local(Left, ByChar)), del]
        );
      let cut = perform(z, actions);
      let check_survives = (text, after) => {
        check(Alcotest.string, "source", text, source(after));
        let ids = Segment.IDs.all(Zipper.zip(after));
        List.iter(Zipper.zip(start), ~f=p =>
          switch (p) {
          | Tile(_)
          | Projector(_) =>
            List.iter(Segment.IDs.all_piece(p), ~f=id =>
              check(
                Alcotest.bool,
                "piece id",
                true,
                List.mem(ids, id, ~equal=Id.equal),
              )
            )
          | Secondary(_)
          | Grout(_) => ()
          }
        );
        check(
          Alcotest.bool,
          "the original probe",
          true,
          !List.is_empty(start.refractors.manuals)
          && Poly.equal(start.refractors.manuals, after.refractors.manuals),
        );
      };
      check_survives(join(opening ? body ++ "#" : "#" ++ body), cut);
      let back = perform(cut, [Paste("#")]);
      check_survives(text, back);
      same(text, back);
    },
  );
};

/* The invocation separates the number from the first word of the
   argument, even though the probe is attached to the operator.
   A hash typed outside or inside that term leaves the probe live.
   A comment covering it has the invocation as ordinary text. */
let comment_at_probe = (number, gap, left, op, right, body) => {
  let prefix = number ++ "." ++ gap;
  let code = (before, after) =>
    prefix ++ "^^probe(" ++ left ++ before ++ op ++ after ++ right ++ ")";
  let text = code("", "");
  let z = perform(Zipper.init(), type_keys(text));
  let id = fst(List.hd_exn(z.refractors.manuals));
  let beside = (at, expected) => {
    let paired = perform(at, [Insert("#")]);
    same(expected("##"), paired);
    let after = perform(paired, type_keys(body ++ "#"));
    same(expected("#" ++ body ++ "#"), after);
    check(bool, "same live probe", true, Zipper.has_manual(after, id));
  };
  beside(perform(z, [Move(Start)]), mark => mark ++ text);
  let at_op = d => Option.value_exn(Move.jump_to_side_of_id(d, z, id));
  beside(at_op(Left), mark => code(mark, ""));
  /* Without a right operand this position is already at End. */
  if (!String.is_empty(right)) {
    beside(at_op(Right), mark => code("", mark));
  };
  beside(perform(z, [Move(End)]), mark => text ++ mark);
  let open_ = perform(z, [Move(Start), Paste("#")]);
  same("#" ++ text, open_);
  check(
    int,
    "probe inside the comment",
    0,
    List.length(open_.refractors.manuals),
  );
  let closed = perform(open_, [Move(End), Insert("#")]);
  same("#" ++ text ++ "#", closed);
  let released = perform(closed, [ToggleLineComment]);
  same(text, released);
  check(
    int,
    "one probe restored",
    1,
    List.length(released.refractors.manuals),
  );
  same(text ++ " ", perform(released, [Move(End), Insert(" ")]));
};

let by_probe = {
  open QCheck.Gen;
  let* n = int_range(0, 199);
  let* gap = oneof_list(["", "", " ", "  "]);
  let* left = oneof_list(["a", "abc", "x", "3"]);
  let* op = oneof_list(["+", "-", "*", "/"]);
  let* right = oneof_list(["b", "x", "1", ""]);
  let+ body = oneof_list(["", "c", " 123", "memo "]);
  let number = Int.to_string(n);
  (
    Printf.sprintf(
      "%s.%s^^probe(%s#%s#%s%s)",
      number,
      gap,
      left,
      body,
      op,
      right,
    ),
    () => comment_at_probe(number, gap, left, op, right, body),
  );
};

let edges = () => {
  let text = "#abc#";
  let key = perform(_, [Insert("#")]);
  List.iter(
    [0, 2, 4, 5],
    ~f=i => {
      let z = key(at(text, 0, i));
      check(string, "the existing comment", text, source(z));
      check_point(0, 5, z);
    },
  );
  List.iter([(0, 1), (1, 0), (4, 5), (5, 4)], ~f=((a, b)) =>
    List.iter(
      [back, del, Cut],
      ~f=d => {
        let z = perform(select(text, (0, a), (0, b)), [d]);
        check(
          string,
          "one selected hash",
          min(a, b) == 0 ? "abc#" : "#abc",
          source(z),
        );
        same(text, perform(z, [Paste("#")]));
      },
    )
  );
};

let tests = (
  "Comment Edits",
  [
    run("repeated Cmd+/ keeps one probe per live operand", probe_cycles),
    run(
      "typing pairs, continues a line and steps over the close",
      typed_pair,
    ),
    run("a string exposed again is the original literal", quoted),
    run("exposed brackets enclose unfinished forms", released_forms),
    run("paste starts in the unfinished comment", paste),
    run("Cmd+/ keeps the indentation inside each comment", indented_rows),
    run("Cmd+/ respects a preceding unfinished comment", toggle),
    run("wrap a selection ending in an unfinished comment", wrap),
    run("wrap just the selected part of an open comment", inside),
    run("a joined row retains its indent when split", indent),
    run("typing a comment keeps later probes and folds", outside),
    run("comment work in 100 lines", () => cost(100)),
    /* The same bounds as in 100 lines, in ten seconds */
    test_case("comment work in 1000 lines", `Slow, () => cost(1000)),
    run("expose a fold again", () =>
      List.iter(
        [
          "^^fold(1)",
          "^^fold(1 + 2)",
          "1 + ^^fold(2)",
          "(^^fold(1))",
          "^^fold(1) + ^^fold(2)",
          "^^fold(^^fold(1))",
          "^^fold([^^fold(1) + 2, ^^fold(3)])",
        ],
        ~f=across,
      )
    ),
    run("expose a probe again", () =>
      List.iter(
        [
          "^^probe(1)",
          "^^probe(1 + 2)",
          "1.^^probe(a+b)",
          "1.^^probe(f(x))",
          "1 + ^^probe(2)",
          "(^^probe(1))",
          "^^probe(1) + ^^fold(2)",
          "^^probe(^^fold(1))",
          "^^probe(^^probe(1) + 2)",
        ],
        ~f=across,
      )
    ),
    run("ordinary keys and closing a comment at End", open_keys),
    run("a hash pasted in a literal closes an earlier comment", later_close),
    run("a paste ending in a newly exposed trigger name", trigger_caret),
    run("typing a hash below an open comment", caret_past_probes),
    run("an unfinished comment is not folded", no_open_fold),
    run("a probe before an unfinished comment is copied", copied_probe),
    run("a hash through a probed term and back", () => {
      let term = "(^^probe(let x = 1 in x))";
      try_hash(term, 7, Paste("#"), false, ());
      try_hash(term, 2, Insert("#"), false, ());
      let inside = "(^^probe(1 #y# + 2))";
      try_hash(inside, 4, Paste("#"), false, ());
      try_hash(inside, 3, del, true, ());
    }),
    run("a comment can temporarily hide a closing parenthesis", () =>
      try_hash("(^^probe(let x = 1 in x)) #z#", 15, Paste("#"), false, ())
    ),
    run("a tab let out of a comment is a space", tabs),
    run("a key with a hash in it closes a comment", hash_in_a_key),
    run("a bracket before a combining mark", bracket_before_a_mark),
    run("pairing uses only the current text", after_delete),
    run("a comment at either side and a selected delimiter", edges),
    run("a hash before, inside and after a probed sum", () =>
      comment_at_probe("1", "", "a", "+", "b", "c")
    ),
    run("a pasted probe keeps the following dots separate", () => {
      let text = "^^probe(a+1)...2";
      let z = perform(Zipper.init(), [Paste(text)]);
      same(text, z);
      same(text ++ " ", perform(z, [Move(End), Insert(" ")]));
      same("#c#" ++ text, perform(z, [Move(Start), ...type_keys("#c#")]));
    }),
    test_case(
      "uncomment a long word following a probe",
      `Slow,
      () => {
        /* Also run with the default JS stack, as in the editor. */
        let text = "^^probe(1)" ++ String.make(4096, 'x');
        let z = perform(load("#" ++ text ++ "#"), [ToggleLineComment]);
        check(string, "both operands", text, source(z));
      },
    ),
    run("a comment covering a probe on an unfinished sum", () =>
      comment_at_probe("1", "", "a", "+", "", "c")
    ),
  ]
  @ law(~quick=1, "Editing a comment keeps the gap at a probe", by_probe)
  @ law("Loading and paste continue an open comment", pastes)
  @ law("A paste into a string is what its characters give", in_literal)
  @ law("A probe is copied or quoted whole or not at all", parts_of_probed)
  @ law("Cmd+/ chooses only these rows and reverses itself", toggles)
  @ law("Brackets close outside the selected comment", wraps)
  @ law(
      "Brackets wrap just the selected characters of an open comment",
      inside_open,
    )
  @ law(
      "Probes, folds and ids survive a neighbouring cut and its inverse",
      neighbours,
    )
  @ law(
      "After each edit saved and shared text reads as the same pieces",
      releases,
    )
  @ law(
      "A hash and its inverse leave probes, folds and their text",
      hash_and_back,
    ),
);
