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

let tests = (
  "Comment Edits",
  [
    run("typing pairs, continues a line and steps over the close", typed_pair),
    run("paste starts in the unfinished comment", paste),
    run("wrap just the selected part of an open comment", wrap),
    run("a joined row retains its indent when split", indent),
    run("typing a comment keeps later probes and folds", outside),
  ],
);
