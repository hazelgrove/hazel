open Alcotest;
open Haz3lcore;
module Point = Util.Point;

/* Give each implicit hole a character of its own. A projector's printed
   invocation has no such correspondence with its on-screen width. */
let convex = Test_Editing.convex_char;
let concave = Test_Editing.concave_char;
let printed = Printer.of_segment(~holes=convex, ~concave_holes=concave);
let text = z => printed(Zipper.zip(z));

let attempt = (a, z) =>
  Test_Editing.perform_one(
    ~settings=Language.CoreSettings.off,
    ~statics=CachedStatics.empty,
    a,
    z,
  );

let act = (a, z) =>
  switch (attempt(a, z)) {
  | Ok(z) => z
  | Error(e) =>
    QCheck.Test.fail_reportf(
      "%s refused: %s",
      Action.show(a),
      Action.Failure.show(e),
    )
  };

/* A bare caret is at the requested boundary in the unchanged program. */
let bare = (measured, source, expected, z: Zipper.t) =>
  Selection.is_empty(z.selection)
  && Test_SelectionEdits.caret_is_in_a_token(z)
  && String.equal(source, text(z))
  && Point.equals(expected, Zipper.Caret.point(measured, z))
  || QCheck.Test.fail_reportf(
       "bare caret at %s, got %s",
       Point.show(expected),
       Test_Editing.printer(z),
     );

let check_highlight = (anchor: Point.t, focus: Point.t, z) =>
  /* On one row the highlight spans the exact interval. Across rows
     its backing bridges blank rows and omits continuation indents. */
  if (anchor.row == focus.row) {
    Test_MultilineComments.check_extents(
      [
        (anchor.row, min(anchor.col, focus.col), max(anchor.col, focus.col)),
      ],
      z,
    );
  };

/* A range has the two requested endpoints and copies exactly their interval. */
let range = (measured, source, anchor, focus, expected, z: Zipper.t) =>
  if (Point.equals(anchor, focus)) {
    bare(measured, source, focus, z);
  } else {
    check_highlight(anchor, focus, z);
    let copy =
      Printer.copied(~holes=convex, ~concave_holes=concave, ~shown=false, z).
        text;
    Test_EditSequence.check_caret(z);
    String.equal(text(z), source)
    && Point.equals(focus, Zipper.Caret.point(measured, z))
    && Poly.equal(Some(anchor), Zipper.selection_anchor_point(measured, z))
    && String.equal(expected, copy)
    || QCheck.Test.fail_reportf(
         "range %s to %s should copy %S, got %s copying %S",
         Point.show(anchor),
         Point.show(focus),
         expected,
         Test_Editing.printer(z),
         copy,
       );
  };

let inside = QuickAndSlow.aim(~minimum=10, "starts inside tokens");
let wide = QuickAndSlow.aim(~minimum=5, "texts with wide graphemes");
let holes = QuickAndSlow.aim(~minimum=20, "texts with holes");

let empty = QuickAndSlow.aim(~minimum=5, "coincident endpoints");
let backwards = QuickAndSlow.aim(~minimum=30, "backward selections");
let walks = {
  open QCheck.Gen;
  let code = Test_EditSequence.source();
  let unicode =
    oneof_list(Test_Unicode.corpus) >|= (((_, s)) => "\"" ++ s ++ "\"");
  QCheck.triple(
    QCheck.make(
      ~print=Printf.sprintf("%S"),
      oneof_weighted([(3, code), (1, unicode)]),
    ),
    QCheck.int_bound(1000),
    QCheck.int_bound(1000),
  );
};

/* Count grapheme boundaries in the entire text, independently of tokens. */
let points = chars => {
  let next = (p: Point.t, c) =>
    String.equal(c, "\n")
      ? Point.mk(~row=p.row + 1, ~col=0)
      : Point.mk(
          ~row=p.row,
          ~col=p.col + Util.Unicode.Width.columns_of_cluster(c),
        );
  let start = Point.zero;
  [
    start,
    ...List.folding_map(
         chars,
         ~init=start,
         ~f=(p, c) => {
           let p = next(p, c);
           (p, p);
         },
       ),
  ]
  |> Array.of_list;
};

/* One arrow crosses one grapheme and its opposite takes us back. */
let there_and_back = (check, start, i, at) => {
  let step = (d, j) => {
    let key = Action.Move(Local(d, ByChar));
    if (j < 0 || j >= Array.length(at)) {
      switch (attempt(key, start)) {
      | Error(Cant_move) => true
      | _ =>
        QCheck.Test.fail_reportf(
          "%s should stop at the edge",
          Action.show(key),
        )
      };
    } else {
      let moved = act(key, start);
      check(at[j], moved)
      && check(
           at[i],
           act(Move(Local(Util.Direction.toggle(d), ByChar)), moved),
         );
    };
  };
  step(Left, i - 1) && step(Right, i + 1);
};

/* Every step towards the anchor removes one grapheme, down to a bare caret. */
let rec shrink = (check, i, k, z) => {
  check(i, k, z)
  && (
    k == i
    || {
      let d: Util.Direction.t = k < i ? Right : Left;
      shrink(
        check,
        i,
        k < i ? k + 1 : k - 1,
        act(Select(Resize(Local(d, ByChar))), z),
      );
    }
  );
};

/* Changing focus exchanges the endpoints without changing the interval. */
let reverse = (check, i, j, z) => check(j, i, act(Select(ToggleFocus), z));

/* A plain arrow collapses a nonempty range at the end it points to. */
let collapse = (check, at, i, j, z) =>
  check(at[min(i, j)], act(Move(Local(Left, ByChar)), z))
  && check(at[max(i, j)], act(Move(Local(Right, ByChar)), z));

/* The reference interval always comes from the text before the drag. */
let interval = (measured, source) => {
  let chars = Test_Unicode.reference_graphemes(source);
  let at = points(chars);
  let check = (a, b, z) => {
    let expected =
      List.sub(chars, ~pos=min(a, b), ~len=abs(a - b)) |> String.concat;
    range(measured, source, at[a], at[b], expected, z);
  };
  (chars, at, check);
};

let drag = (measured, source, start, check, at, i, j) => {
  let selected = act(Select(Resize(Point(at[j], Some(ByChar)))), start);
  shrink(check, i, j, selected)
  && reverse(check, i, j, selected)
  && (i == j || collapse(bare(measured, source), at, i, j, selected));
};

let count = (z, chars, start, i, j) => {
  if (j == i) {
    QuickAndSlow.reach(empty);
  };
  if (j < i) {
    QuickAndSlow.reach(backwards);
  };
  if (Option.is_some(Test_SelectionEdits.inner_caret(start))) {
    QuickAndSlow.reach(inside);
  };
  if (List.exists(chars, ~f=c => Util.Unicode.Width.columns_of_cluster(c) > 1)) {
    QuickAndSlow.reach(wide);
  };
  if (!List.is_empty(Segment.holes(Zipper.zip(z)))) {
    QuickAndSlow.reach(holes);
  };
};

/* A bare caret has no other endpoint for Toggle Focus to move it to. */
let toggle_bare = (check, a, start) =>
  check(a, act(Select(ToggleFocus), start));

/* From Select All, either end must step through the whole text. */
let shrink_all = (check, n, z) => {
  let selected = act(Select(All), z);
  shrink(check, 0, n, selected)
  && shrink(check, n, 0, act(Select(ToggleFocus), selected));
};

/* A click, an arrow round trip and a drag all use the same text positions. */
let walk = ((input, i, j)) => {
  let z = Test_MultilineComments.parse(input);
  let measured = Test_MultilineComments.measure(z);
  let source = text(z);
  let (chars, at, check_range) = interval(measured, source);
  let i = i % Array.length(at);
  let j = j % Array.length(at);
  let a = at[i];
  let start = act(Move(Point(a, None)), z);
  count(z, chars, start, i, j);
  let check = bare(measured, source);
  check(a, start)
  && toggle_bare(check, a, start)
  && there_and_back(check, start, i, at)
  && drag(measured, source, start, check_range, at, i, j)
  && shrink_all(check_range, List.length(chars), z);
};

let walk_law =
  QuickAndSlow.law(
    ~quick=6,
    ~count=300,
    ~aims=[inside, wide, holes, empty, backwards],
    "arrows step one grapheme and the selection matches the text at every step back",
    walks,
    walk,
  );

/* Extending past a word rounds its anchor. Stepping back by either
   unit must recover the exact range before the extension. */
let smart_return = (input, origin, edge, from_, to_) => {
  let z = Test_MultilineComments.parse(input);
  let at = Test_EditSequence.at;
  let measured = Test_MultilineComments.measure(z);
  let (_, points, check) = interval(measured, text(z));
  let start = act(Move(Point(at(origin), None)), z);
  let d: Util.Direction.t = edge > origin ? Right : Left;
  let back = Util.Direction.toggle(d);
  let step = (d, unit, z) => act(Select(Resize(Local(d, unit))), z);
  let partial = step(d, BySmart, start);
  let rounded = step(d, BySmart, partial);
  check(origin, edge, partial)
  && check(from_, to_, rounded)
  && check(origin, edge, step(back, BySmart, rounded))
  && shrink(check, origin, edge, step(back, ByChar, rounded))
  && reverse(check, from_, to_, rounded)
  && collapse(bare(measured, text(z)), points, from_, to_, rounded);
};

/* A range made of whole forms shrinks by the same graphemes as a drag. */
let whole_form = input => {
  let z = Test_MultilineComments.parse(input);
  let source = text(z);
  let (chars, _, check) =
    interval(Test_MultilineComments.measure(z), source);
  let n = List.length(chars);
  let start = act(Move(Start), z);
  shrink_all(check, n, z)
  && shrink(check, 0, n, act(Select(Resize(Line(Right))), start));
};

let tests = (
  "Move.Text",
  walk_law
  @ [
    test_case(
      "Set Focus left before moving and deleting",
      `Quick,
      () => {
        open Test_Editing;
        let z =
          perform(
            mk_zipper("¦-ab"),
            sel_r(2) @ [Select(SetFocus(Left))],
          );
        check(string, "after switching ends", "-a", copied_text(z));
        let start = perform(z, [Move(Local(Left, ByChar))]);
        check(string, "left", "¦-ab", printer(start));
        let after = perform(start, [Destruct(Local(Right, ByChar))]);
        check(string, "delete", "¦ab", printer(after));
        let z =
          perform(
            mk_zipper("¦-abc"),
            sel_r(3) @ [Select(SetFocus(Left))],
          );
        check(string, "type", "x¦c", printer(perform(z, [Insert("x")])));
      },
    ),
    test_case(
      "Toggle Focus at an inner caret",
      `Quick,
      () => {
        let z = Test_Editing.mk_zipper("a¦b");
        check(
          string,
          "caret",
          "a¦b",
          Test_Editing.printer(act(Select(ToggleFocus), z)),
        );
      },
    ),
    test_case(
      "Toggle Focus twice on a rounded range",
      `Quick,
      () => {
        open Test_Editing;
        let z = perform(mk_zipper("a¦b "), sel_smart_r(2));
        let (_, _, check_range) =
          interval(Test_MultilineComments.measure(z), text(z));
        check(bool, "rounded", true, check_range(0, 3, z));
        let reversed = act(Select(ToggleFocus), z);
        check(bool, "reverse", true, check_range(3, 0, reversed));
        check(bool, "return", true, reverse(check_range, 3, 0, reversed));
      },
    ),
    test_case("Shrink a forward rounded range", `Quick, () =>
      check(bool, "smart return", true, smart_return("ab ", 1, 2, 0, 3))
    ),
    test_case("Shrink a backward rounded range", `Quick, () =>
      check(bool, "smart return", true, smart_return(" ab", 2, 1, 3, 0))
    ),
    test_case("Shrink Select All and Shift+End from either end", `Quick, () =>
      List.iter(["test 1 end", "test end"], ~f=s =>
        check(bool, s, true, whole_form(s))
      )
    ),
  ],
);
