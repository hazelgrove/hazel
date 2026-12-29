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
      same("##" ++ text, perform(z, [Insert("#")]));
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
  let toggle = z => perform(z, [ToggleLineComment]);
  let both = select(text, (1, 0), (2, 3));
  List.iter(
    [
      (at(text, 2, 1), "1 #a#\n+ 2\n#+ 3#"),
      (both, "1 #a#\n#+ 2#\n#+ 3#"),
      (Zipper.toggle_focus(both), "1 #a#\n#+ 2#\n#+ 3#"),
    ],
    ~f=((z, expected)) => {
      let commented = toggle(z);
      same(expected, commented);
      same(text, toggle(commented));
    },
  );
  let z = at("#123\n+ 2", 0, 2);
  same("#123\n+ 2", toggle(toggle(z)));
};

let wrap = () =>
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
  none("closed body", at_point(z, 0, 6), "x");
  none("ordinary space", z, " ");
  none("opening pair before code", z, "#");
  let z = load("#memo\n" ++ program("1 +\n", rows - 2));
  none("open body", at_point(z, 0, 2), "x");
  none("after unrelated code", at_point(z, rows - 1, 2), " ");
  let (pieces, bytes) = count(at_point(z, 0, 5), del);
  check(
    bool,
    Printf.sprintf(
      "only the joined row (%d visits, %d bytes)",
      pieces,
      bytes,
    ),
    true,
    pieces <= 7,
  );
  check(int, "the bytes of the two parts", String.length("#memo1 +"), bytes);
};

let tests = (
  "Comment Edits",
  [
    run("typing pairs, continues a line and steps over the close", typed_pair),
    run("a string exposed again is the original literal", quoted),
    run("paste starts in the unfinished comment", paste),
    run("Cmd+/ changes the chosen lines and inverts itself", toggle),
    run("wrap just the selected part of an open comment", wrap),
    run("a joined row retains its indent when split", indent),
    run("typing a comment keeps later probes and folds", outside),
    run("comment work in 100 lines", () => cost(100)),
    run("comment work in 1000 lines", () => cost(1000)),
  ],
);
