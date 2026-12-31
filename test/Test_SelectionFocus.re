open Alcotest;
open Haz3lcore;
open Test_Editing;
module Point = Util.Point;

let focus = d => Action.Select(SetFocus(d));

let delete_minus = () => {
  let z = perform(mk_zipper("¦-ab"), sel_r(2) @ [focus(Left)]);
  let start = perform(z, [Move(Local(Left, ByChar))]);
  let after = perform(start, [Destruct(Local(Right, ByChar))]);
  check(string, "selection", "-a", copied_text(z));
  check(string, "left", "¦-ab", printer(start));
  check(string, "delete", "¦ab", printer(after));
};

let replace_prefix = () => {
  let z = perform(mk_zipper("¦-abc"), sel_r(3) @ [focus(Left)]);
  let after = perform(z, [Insert("x")]);
  check(string, "selection", "-ab", copied_text(z));
  check(string, "type", "x¦c", printer(after));
};

let bare_caret = () => {
  let z = mk_zipper("a¦b");
  List.iter([focus(Left), focus(Right), Select(ToggleFocus)], ~f=a =>
    check(bool, Action.show(a), true, Zipper.equal(z, perform(z, [a])))
  );
};

let rounded_anchor = () => {
  let grow = Action.Select(Resize(Local(Right, BySmart)));
  let z = perform(mk_zipper("a¦b "), [grow, grow]);
  check(string, "rounded", "ab ", copied_text(z));
  let manual = perform(mk_zipper("ab ¦"), sel_l(3));
  List.iter(
    [focus(Left), Select(ToggleFocus)],
    ~f=a => {
      let after = perform(z, [a]);
      check(string, Action.show(a), printer(manual), printer(after));
      check(string, "still rounded", "ab ", copied_text(after));
    },
  );
};

let ranges = {
  open QCheck.Gen;
  let draws = {
    let* s = Test_EditSequence.source();
    let* a = Test_EditSequence.point(s);
    let* b = Test_EditSequence.point(s);
    let+ click = Test_EditSequence.point(s);
    (s, a, b, click);
  };
  QCheck.make(
    ~print=
      ((s, a, b, c)) =>
        Printf.sprintf(
          "%S %s %s click %s",
          s,
          Point.show(a),
          Point.show(b),
          Point.show(c),
        ),
    draws,
  );
};

let actions = click => {
  let moves: list(Action.move) = [
    Local(Left, BySmart),
    Local(Right, BySmart),
    ...Test_EditSequence.moves,
  ];
  let keys =
    List.concat_map(moves, ~f=m => [Action.Move(m), Select(Resize(m))]);
  Action.[
    Insert("x"),
    Move(Point(click, None)),
    Select(Resize(Point(click, Some(ByChar)))),
    Unselect,
    Destruct(Line(Right)),
    ...keys @ Test_SelectionEdits.selection_deletions,
  ];
};

/* Refocusing preserves the clipboard, including any selected holes. */
let keeps_text = (before, after) => {
  let copy = z =>
    Printer.copied(~holes="?", ~concave_holes="~", ~shown=false, z).text;
  String.equal(copy(before), copy(after))
  || QCheck.Test.fail_reportf(
       "keeps_text: %S became %S",
       copy(before),
       copy(after),
     );
};

/* Setting the same end twice leaves the entire zipper unchanged. */
let idempotent = (d, z) =>
  Zipper.equal(z, perform(z, [focus(d)]))
  || QCheck.Test.fail_report("idempotent");

/* Compare the editor state independently of fresh ids allocated by edits. */
let observe = (z: Zipper.t) => {
  Test_EditSequence.check_caret(z);
  (
    printer(z),
    copied_text(z),
    z.caret,
    z.selection.focus,
    z.selection.anchor_caret,
    z.selection.smart_rounded,
    z.selection.mode,
  );
};

/* Every next action succeeds or fails just as after a drag to this end. */
let same_actions = (click, manual, actual) => {
  let run = z => {
    let apply = perform_from(z);
    a => Result.map(apply(a), ~f=observe);
  };
  let expected = run(manual);
  let got = run(actual);
  List.for_all(actions(click), ~f=a =>
    Poly.equal(expected(a), got(a))
    || QCheck.Test.fail_reportf(
         "same_actions: %s from %s vs %s",
         Action.show(a),
         printer(manual),
         printer(actual),
       )
  );
};

/* The range itself must already match before the next action. */
let same_range = (manual, after) =>
  Poly.equal(observe(manual), observe(after))
  || QCheck.Test.fail_reportf(
       "same_range: %s vs %s",
       printer(manual),
       printer(after),
     );

let inner = QuickAndSlow.aim(~minimum=5, "both ends inside tokens");

/* Both orientations come from independent drags on the same text. */
let drags = (s, a, b) => {
  let z = Test_MultilineComments.parse(s);
  let measured = Test_MultilineComments.measure(z);
  /* A click beyond a short line snaps to its end. Drag from the
     resulting caret so both directions use the same boundaries. */
  let start = p => {
    let at = perform(z, [Move(Point(p, None))]);
    (Zipper.Caret.point(measured, at), at);
  };
  let drag = (from, goal) =>
    perform(from, [Select(Resize(Point(goal, Some(ByChar))))]);
  let (p, x) = start(a);
  let (q, y) = start(b);
  let xy = drag(x, q);
  let yx = drag(y, p);
  Point.compare(p, q) <= 0 ? (yx, xy) : (xy, yx);
};

/* Setting either end preserves the range and behaves like dragging to it. */
let refocus = ((s, a, b, click)) => {
  let (left, right) = drags(s, a, b);
  if (Option.is_some(Test_SelectionEdits.inner_caret(left))
      && Option.is_some(Test_SelectionEdits.inner_caret(right))
      && !Selection.is_empty(left.selection)) {
    QuickAndSlow.reach(inner);
  };
  let check = (d, before, manual) => {
    let after = perform(before, [focus(d)]);
    keeps_text(before, after)
    && idempotent(d, after)
    && same_range(manual, after)
    && same_actions(click, manual, after);
  };
  check(Left, right, left) && check(Right, left, right);
};

let tests = (
  "Selection.Focus",
  [
    test_case("Left then Delete removes the minus", `Quick, delete_minus),
    test_case("typing replaces the prefix", `Quick, replace_prefix),
    test_case("a bare caret has no other end", `Quick, bare_caret),
    test_case(
      "the visible smart anchor becomes the focus",
      `Quick,
      rounded_anchor,
    ),
    ...QuickAndSlow.law(
         ~quick=2,
         ~count=120,
         ~aims=[inner],
         "focus preserves text, is idempotent and acts like a drag",
         ranges,
         refocus,
       ),
  ],
);
