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

let resize = (style, point) =>
  Action.Select(Resize(Point(point, Some(style))));

let wide_return = () => {
  let at = Test_EditSequence.at;
  let z = Test_MultilineComments.parse("\"a😀b\" ");
  let start = perform(z, [Move(Point(at(4), None))]);
  let out = perform(start, [resize(BySmart, at(7))]);
  let back = perform(out, [resize(BySmart, at(3))]);
  check(string, "rounded", "\"a😀b\" ", copied_text(out));
  check(string, "back inside the emoji", "😀", copied_text(back));
  check(string, "endpoints", "\"a¦😀§b\" ", printer(back));
};

/* Popping the last piece can retain its direction. A bare caret has
   no focused end and the next drag chooses its own direction. */
let drag_result = (z: Zipper.t) =>
  Selection.is_empty(z.selection)
    ? observe({
        ...z,
        selection: {
          ...z.selection,
          focus: Selection.empty.focus,
        },
      })
    : observe(z);

/* One style throughout the drag. Intermediate mouse events cannot
   change which range the final point selects. */
let path_independent = (style, start, via, goal) => {
  let drag = points => perform(start, List.map(points, ~f=resize(style)));
  let direct = drag([goal]);
  let detour = drag(via @ [goal]);
  Poly.equal(drag_result(direct), drag_result(detour))
  || QCheck.Test.fail_reportf(
       "path_independent %s: direct %s, via %s",
       Action.show(resize(style, goal)),
       printer(direct),
       printer(detour),
     );
};

let drag_path = ((s, origin, via, goal)) => {
  let start =
    perform(Test_MultilineComments.parse(s), [Move(Point(origin, None))]);
  path_independent(ByChar, start, via, goal)
  && path_independent(BySmart, start, via, goal);
};

/* Cross the starting token, then aim inside a two-column grapheme.
   Vary both the approach and the distance from the stored anchor. */
let wide_paths = {
  open QCheck.Gen;
  let wide =
    List.concat_map(Test_Unicode.corpus, ~f=((_, s)) =>
      Test_Unicode.reference_graphemes(s)
    )
    |> List.filter(~f=c => Test_Unicode.reference_columns(c) == 2);
  let* c = oneof_list(wide);
  let* n = int_range(1, 6);
  let* m = int_range(1, 6);
  let* right = bool;
  let* offset = int_bound(right ? m : n);
  let prefix = "left + \"" ++ String.make(n, 'a');
  let s = prefix ++ c ++ String.make(m, 'b') ++ "\" + right";
  let at = Test_EditSequence.at;
  let middle = Test_Unicode.reference_columns(prefix) + 1;
  let origin = right ? middle + 1 + offset : middle - 1 - offset;
  let end_col = Test_Unicode.reference_columns(s);
  let+ via = list_size(int_bound(4), int_bound(end_col));
  (
    s,
    at(origin),
    List.map(via @ [right ? end_col : 0], ~f=at),
    at(middle),
  );
};

let paths = {
  open QCheck.Gen;
  let ordinary = {
    let* s = Test_EditSequence.source();
    let point = Test_EditSequence.point(s);
    let* origin = point;
    let* via = list_size(int_range(1, 5), point);
    let+ goal = point;
    (s, origin, via, goal);
  };
  QCheck.make(
    ~print=
      ((s, start, via, goal)) =>
        Printf.sprintf(
          "%S %s",
          s,
          String.concat(
            ~sep=" -> ",
            List.map([start, ...via @ [goal]], ~f=Point.show),
          ),
        ),
    oneof_weighted([(1, wide_paths), (1, ordinary)]),
  );
};

let smart_ranges = {
  open QCheck.Gen;
  let gen = {
    let* s = Test_EditSequence.source();
    let* p = Test_EditSequence.point(s);
    let+ q = Test_EditSequence.point(s);
    (s, p, q);
  };
  QCheck.make(
    ~print=QCheck.Print.(triple(string, Point.show, Point.show)),
    gen,
  );
};

let rounded = QuickAndSlow.aim(~minimum=5, "rounded smart anchors");

/* Changing ends exchanges the visible points even when the drag rounded a token. */
let exchanges_visible_ends = (measured, before: Zipper.t, action) => {
  let ends = z => (
    Zipper.Caret.point(measured, z),
    Zipper.selection_anchor_point(measured, z),
  );
  let expected =
    switch (ends(before)) {
    | (p, Some(q)) => (q, Some(p))
    | (p, None) => (p, None)
    };
  let after = perform(before, [action]);
  Test_EditSequence.check_caret(after);
  (
    Poly.equal(ends(after), expected)
    && !after.selection.smart_rounded
    || QCheck.Test.fail_reportf(
         "exchanges_visible_ends: %s",
         Action.show(action),
       )
  )
  && keeps_text(before, after);
};

let smart_focus =
  QuickAndSlow.law(
    ~quick=10,
    ~count=250,
    ~aims=[rounded],
    "refocusing a smart drag exchanges its visible endpoints",
    smart_ranges,
    ((s, p, q)) => {
      let z = Test_MultilineComments.parse(s);
      let measured = Test_MultilineComments.measure(z);
      let before = perform(z, [Move(Point(p, None)), resize(BySmart, q)]);
      if (before.selection.smart_rounded) {
        QuickAndSlow.reach(rounded);
      };
      let other = Util.Direction.toggle(before.selection.focus);
      idempotent(before.selection.focus, before)
      && List.for_all(
           [focus(other), Action.Select(ToggleFocus)],
           ~f=exchanges_visible_ends(measured, before),
         );
    },
  );

let tests = (
  "Selection.Focus",
  [
    test_case("drag back inside a wide character", `Quick, wide_return),
    test_case("Left then Delete removes the minus", `Quick, delete_minus),
    test_case("typing replaces the prefix", `Quick, replace_prefix),
    test_case("a bare caret has no other end", `Quick, bare_caret),
    test_case(
      "the visible smart anchor becomes the focus",
      `Quick,
      rounded_anchor,
    ),
    ...QuickAndSlow.law(
         ~quick=8,
         ~count=300,
         "character and smart drags depend only on their endpoints",
         paths,
         drag_path,
       )
       @ QuickAndSlow.law(
           ~quick=2,
           ~count=120,
           ~aims=[inner],
           "focus preserves text, is idempotent and acts like a drag",
           ranges,
           refocus,
         )
       @ smart_focus,
  ],
);
