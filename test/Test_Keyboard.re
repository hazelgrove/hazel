open Haz3lcore;
open Util;
open Poly;

/* ¦ is the focus, § the anchor. Grout takes a column but has no text. */
let shown = z =>
  Printer.of_zipper(
    ~caret="¦",
    ~selection_anchor="§",
    ~holes="\001",
    ~concave_holes="\001",
    z,
  )
  |> String.filter(~f=c => c != '\001');

let key =
    (~shift=false, ~alt=false, ~ctrl=false, ~cmd=false, sys, name): Key.t => {
  let held = v => v ? Key.Down : Key.Up;
  {
    sys,
    key:
      D(shift && String.length(name) == 1 ? String.uppercase(name) : name),
    code: name,
    shift: held(shift),
    alt: held(alt),
    ctrl: held(ctrl),
    meta: held(cmd),
  };
};

/* Use the editor's update path so a second Up or Down has the target
   column from the first one. An unavailable move stays at the edge. */
let press = (m: Editor.Model.t, k: Key.t) => {
  let settings = Test_Editing.default_settings;
  let z = m.state.zipper;
  /* Exercise clipboard dispatch too. Supply the text the asynchronous
     browser read would return, without changing the system clipboard. */
  let action: option(Action.t) =
    switch (
      Web.CodeEditable.View.dispatch_key(Web.CodeWithStatics.Model.mk(m), k)
    ) {
    | Action(Perform(a)) => Some(a)
    | Cut => Some(Cut)
    | Paste => Some(Paste("xyz"))
    | Copy
    | NothingSelected
    | Ignore
    | Escape(_)
    | Action(_) => None
    };
  switch (action) {
  | None => m
  | Some(a) =>
    let statics = Test_Editing.statics_of(~settings, z);
    switch (
      Editor.Update.update(
        ~settings,
        a,
        statics,
        Language.Dynamics.Map.empty,
        m,
      )
    ) {
    | Error(_) => m
    | Ok(m) => {
        ...m,
        syntax: CachedSyntax.init(m.state.zipper),
      }
    };
  };
};

let after = (z, keys) =>
  List.fold(keys, ~init=Editor.Model.mk(z, ~root=Exp), ~f=press).state.
    zipper;

let example = (input, keys, expected) =>
  Alcotest.test_case(
    input ++ " to " ++ expected,
    `Quick,
    () => {
      let z = Test_Editing.parse_zipper(input);
      Alcotest.check(Alcotest.string, "before", input, shown(z));
      Alcotest.check(
        Alcotest.string,
        "after",
        expected,
        shown(after(z, keys)),
      );
    },
  );

let lines = [
  example("¦abc", [key(~cmd=true, Mac, "ArrowDown")], "abc¦"),
  example("abc¦", [key(~ctrl=true, PC, "Home")], "¦abc"),
  example("a¦bc", [key(~cmd=true, Mac, "ArrowUp")], "¦abc"),
  example("a¦bc", [key(~ctrl=true, PC, "End")], "abc¦"),
  example("¦ab§c", [key(~cmd=true, Mac, "a")], "§abc¦"),
  example("a§b¦c", [key(~ctrl=true, PC, "a")], "§abc¦"),
  example("a¦bc", [key(~cmd=true, Mac, "ArrowLeft")], "¦abc"),
  example("a¦bc", [key(PC, "Home")], "¦abc"),
  example("a¦bc  ", [key(PC, "End")], "abc  ¦"),
  example("a¦bc", [key(~shift=true, PC, "End")], "a§bc¦"),
  example("a¦bc", [key(~shift=true, ~cmd=true, Mac, "ArrowLeft")], "¦a§bc"),
  example(
    "x+\na¦bc",
    [key(~shift=true, ~cmd=true, Mac, "ArrowUp")],
    "¦x+\na§bc",
  ),
  example(
    "x+\na¦bc",
    [key(~shift=true, ~ctrl=true, PC, "End")],
    "x+\na§bc¦",
  ),
  example("foo + ba¦r", [key(~shift=true, PC, "Home")], "¦foo + ba§r"),
  example(
    "x #abc\nxy¦z# + y",
    [key(~shift=true, PC, "Home")],
    "x #abc\n¦xy§z# + y",
  ),
];

let erase_line = [
  example("a¦bc", [key(~ctrl=true, PC, "Delete")], "a¦"),
  example("a¦bc", [key(~cmd=true, Mac, "Backspace")], "¦bc"),
  example("x+a¦bc", [key(~cmd=true, Mac, "Backspace")], "¦bc"),
  example("abc+\na¦bc", [key(~cmd=true, Mac, "Backspace")], "abc+\n¦bc"),
  example("abc+\n¦def", [key(~cmd=true, Mac, "Backspace")], "abc+\n¦def"),
  example("a¦bc", [key(~shift=true, ~cmd=true, Mac, "Backspace")], "¦bc"),
  example("a¦bc", [key(~ctrl=true, Mac, "k")], "a¦"),
  example("a¦bc+\ndef", [key(~ctrl=true, Mac, "k")], "a¦\ndef"),
  example("abc+¦\ndef", [key(~ctrl=true, Mac, "k")], "abc+¦def"),
  example("abc+¦\n\ndef", [key(~ctrl=true, Mac, "k")], "abc+¦\ndef"),
  example("abc¦", [key(~ctrl=true, Mac, "k")], "abc¦"),
  example("a¦b§c", [key(~ctrl=true, Mac, "k")], "a¦c"),
  example(
    "x #abc\nde¦f\nghi#",
    [key(~ctrl=true, Mac, "k")],
    "x #abc\nde¦\nghi#",
  ),
  example("x #abc¦\ndef#", [key(~ctrl=true, Mac, "k")], "x #abc¦def#"),
];

let clipboard = [
  example("a¦bc", [key(~cmd=true, Mac, "x")], "a¦bc"),
  example("a¦bc", [key(~ctrl=true, PC, "x")], "a¦bc"),
  example("a¦b§c", [key(~cmd=true, Mac, "x")], "a¦c"),
  example("a§b¦c", [key(~ctrl=true, PC, "x")], "a¦c"),
  example("a¦b§c", [key(~cmd=true, Mac, "v")], "axyz¦c"),
  example("a§b¦c", [key(~ctrl=true, PC, "v")], "axyz¦c"),
  example("a¦b§c", [key(PC, "q")], "aq¦c"),
];

let mac = [
  example("1+ ¦23", [key(~ctrl=true, Mac, "t")], "1+2 ¦3"),
  example("1+¦()", [key(~ctrl=true, Mac, "t")], "1(+¦)"),
  example({|"🇦 ¦🇧x"|}, [key(~ctrl=true, Mac, "t")], {|"🇦🇧 ¦x"|}),
  example("ab+\nx¦yz", [key(Mac, "Home")], "ab+\n¦xyz"),
  example("ab+\nx¦yz", [key(Mac, "End")], "ab+\nxyz¦"),
  example("ab+\nx¦yz", [key(~shift=true, Mac, "Home")], "ab+\n¦x§yz"),
  example("a¦b+\nxyz", [key(~shift=true, Mac, "End")], "a§b+¦\nxyz"),
  example("ab+\nx¦yz", [key(~ctrl=true, Mac, "a")], "ab+\n¦xyz"),
  example(
    "ab+\nx¦yz",
    [key(~shift=true, ~ctrl=true, Mac, "e")],
    "ab+\nx§yz¦",
  ),
  example("a¦bc", [key(~ctrl=true, Mac, "b")], "¦abc"),
  example("a¦bc", [key(~ctrl=true, ~shift=true, Mac, "f")], "a§b¦c"),
  example("ab+\nx¦yz", [key(~ctrl=true, Mac, "p")], "a¦b+\nxyz"),
  example(
    "a¦b+\nxyz",
    [key(~ctrl=true, ~shift=true, Mac, "n")],
    "a§b+\nx¦yz",
  ),
  example("a¦bc", [key(~ctrl=true, Mac, "h")], "¦bc"),
  example("a¦bc", [key(~ctrl=true, Mac, "d")], "a¦c"),
  example("a¦bc", [key(~ctrl=true, Mac, "Backspace")], "¦bc"),
  example("a¦bc", [key(~alt=true, ~shift=true, Mac, "Backspace")], "¦bc"),
  example("a¦bc", [key(~alt=true, ~shift=true, Mac, "Delete")], "a¦"),
  example(
    "a¦bc",
    [key(~ctrl=true, ~shift=true, Mac, "ArrowRight")],
    "a§bc¦",
  ),
  example(
    "abcd¦ef+\nx+\nabcdef",
    [key(Mac, "ArrowDown"), key(Mac, "ArrowDown")],
    "abcdef+\nx+\nabcd¦ef",
  ),
  example(
    "abcdef+\nx+\nabcd¦ef",
    [key(~shift=true, Mac, "ArrowUp"), key(~shift=true, Mac, "ArrowUp")],
    "abcd¦ef+\nx+\nabcd§ef",
  ),
];

let tests = ("Editing.Keyboard", lines @ erase_line @ clipboard @ mac);
