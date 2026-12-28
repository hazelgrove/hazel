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
  switch (Web.Keyboard.handle_key_event(k)) {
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
  example("a¦bc", [key(~cmd=true, Mac, "Backspace")], "¦bc"),
  example("x+a¦bc", [key(~cmd=true, Mac, "Backspace")], "¦bc"),
  example("abc+\na¦bc", [key(~cmd=true, Mac, "Backspace")], "abc+\n¦bc"),
  example("abc+\n¦def", [key(~cmd=true, Mac, "Backspace")], "abc+\n¦def"),
  example("a¦bc", [key(~shift=true, ~cmd=true, Mac, "Backspace")], "¦bc"),
  example("a¦bc", [key(~ctrl=true, Mac, "k")], "a¦"),
  example("a¦bc+\ndef", [key(~ctrl=true, Mac, "k")], "a¦\ndef"),
  example("abc+¦\ndef", [key(~ctrl=true, Mac, "k")], "abc+¦def"),
  example("abc¦", [key(~ctrl=true, Mac, "k")], "abc¦"),
  example("a¦b§c", [key(~ctrl=true, Mac, "k")], "a¦c"),
  example(
    "x #abc\nde¦f\nghi#",
    [key(~ctrl=true, Mac, "k")],
    "x #abc\nde¦\nghi#",
  ),
  example("x #abc¦\ndef#", [key(~ctrl=true, Mac, "k")], "x #abc¦def#"),
];

let tests = ("Editing.Keyboard", lines @ erase_line);
