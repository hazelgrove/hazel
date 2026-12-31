open Alcotest;
open Haz3lcore;
module Point = Util.Point;

/* Give each implicit hole a character of its own. A projector's printed
   invocation has no such correspondence with its on-screen width. */
let convex = Test_Editing.convex_char;
let concave_holes = Test_Editing.concave_char;
let printed = Printer.of_segment(~holes=convex, ~concave_holes);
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

/* A range has the two requested endpoints and selects their interval. */
let range = (measured, source, anchor, focus, expected, z: Zipper.t) =>
  if (Point.equals(anchor, focus)) {
    bare(measured, source, focus, z);
  } else {
    /* On one row the highlight spans the exact interval. Across rows
       its backing bridges blank rows and omits continuation indents. */
    if (anchor.row == focus.row) {
      Test_MultilineComments.check_extents(
        [
          (
            anchor.row,
            min(anchor.col, focus.col),
            max(anchor.col, focus.col),
          ),
        ],
        z,
      );
    };
    /* Copying a multiline comment shifts its continuation lines with the
       opening hash. Compare that selection in the source's coordinates. */
    let selected =
      Util.Id.Map.is_empty(Indentation.comment_columns(z.selection.content))
        ? Printer.copied(~holes=convex, ~concave_holes, ~shown=false, z).text
        : Zipper.trim_selected_text(z, printed(z.selection.content));
    Test_EditSequence.check_caret(z);
    String.equal(text(z), source)
    && Point.equals(focus, Zipper.Caret.point(measured, z))
    && Poly.equal(Some(anchor), Zipper.selection_anchor_point(measured, z))
    && String.equal(expected, selected)
    || QCheck.Test.fail_reportf(
         "range %s to %s should select %S, got %s selecting %S",
         Point.show(anchor),
         Point.show(focus),
         expected,
         Test_Editing.printer(z),
         selected,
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
      /* Only Cant_move signals the edge. Success or any other refusal,
         including a future one, breaks the movement contract. */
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

/* Each shift back removes just one grapheme, ending at the bare anchor. */
let select_and_return = (measured, source, start, chars, at, i, j) => {
  let selected = act(Select(Resize(Point(at[j], Some(ByChar)))), start);
  let collapse = (d, k) =>
    bare(measured, source, at[k], act(Move(Local(d, ByChar)), selected));
  let interval = k =>
    List.sub(chars, ~pos=min(i, k), ~len=abs(i - k)) |> String.concat;
  let rec shrink = (k, z) => {
    range(measured, source, at[i], at[k], interval(k), z)
    && (
      k == i
      || {
        let d: Util.Direction.t = k < i ? Right : Left;
        shrink(
          k < i ? k + 1 : k - 1,
          act(Select(Resize(Local(d, ByChar))), z),
        );
      }
    );
  };
  /* A nonempty character range has the same text from either end. */
  let reversed = () =>
    range(
      measured,
      source,
      at[j],
      at[i],
      interval(j),
      act(Select(ToggleFocus), selected),
    );
  shrink(j, selected)
  && (
    i == j
    || reversed()
    && collapse(Left, min(i, j))
    && collapse(Right, max(i, j))
  );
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

/* A click, an arrow round trip and a drag all use the same text positions. */
let walk = ((input, i, j)) => {
  let z = Test_MultilineComments.parse(input);
  let measured = Test_MultilineComments.measure(z);
  let source = text(z);
  let chars = Test_Unicode.reference_graphemes(source);
  let at = points(chars);
  let i = i % Array.length(at);
  let j = j % Array.length(at);
  let a = at[i];
  let start = act(Move(Point(a, None)), z);
  count(z, chars, start, i, j);
  let check = bare(measured, source);
  check(a, start)
  && there_and_back(check, start, i, at)
  && select_and_return(measured, source, start, chars, at, i, j);
};

let walk_law =
  QuickAndSlow.law(
    ~quick=24,
    ~count=300,
    ~aims=[inside, wide, holes, empty, backwards],
    "arrows step one grapheme and the selection matches the text at every step back",
    walks,
    walk,
  );

/* These rows pin the observed fault. When one changes, check the intended
   range instead and include that action in the random walks. */
let known_faults = {
  open Test_Editing;
  let focus_left = Action.Select(SetFocus(Left));
  let toggle = Action.Select(ToggleFocus);
  let smart = Action.Select(Resize(Local(Right, BySmart)));
  let from_start = (input, n) =>
    perform(mk_zipper(input), sel_r(n) @ [focus_left]);
  let raises = (message, key, z) =>
    switch (perform_one(key, z)) {
    | exception (Invalid_argument(s)) =>
      check(string, "exception", message, s)
    | Ok(_)
    | Error(_) => fail("exception gone, check the result of the key")
    };
  [
    test_case(
      "Known fault: setting focus left puts the caret inside minus",
      `Quick,
      () => {
        /* The range should still be -a. Left should land before the minus. */
        let z = from_start("¦-ab", 2);
        check(string, "copied instead of -a", "ab", copied_text(z));
        let z = perform(z, [Move(Local(Left, ByChar))]);
        check(
          bool,
          "invalid inner caret",
          false,
          Test_SelectionEdits.caret_is_in_a_token(z),
        );
        raises("Grapheme.remove_nth", Destruct(Local(Right, ByChar)), z);
        raises("Grapheme.split_nth", Insert("x"), from_start("¦-abc", 3));
      },
    ),
    test_case("Known fault: toggling focus moves a bare caret", `Quick, () =>
      check(
        string,
        "should stay between a and b",
        "¦ab",
        printer(perform(mk_zipper("a¦b"), [toggle])),
      )
    ),
    test_case(
      "Known fault: toggling focus unrounds a smart selection",
      `Quick,
      () => {
        let z = perform(mk_zipper("a¦b "), [smart, smart]);
        check(string, "before", "ab ", copied_text(z));
        check(
          string,
          "should still copy ab and space",
          "b ",
          copied_text(perform(z, [toggle])),
        );
      },
    ),
    test_case(
      "Known fault: shrinking by character leaves the smart anchor rounded",
      `Quick,
      () => {
        let z = perform(mk_zipper("a¦b "), [smart, smart]);
        check(string, "before", "ab ", copied_text(z));
        let shrink = Action.Select(Resize(Local(Left, BySmart)));
        check(
          string,
          "smart restores the anchor",
          "b",
          copied_text(perform(z, [shrink])),
        );
        check(
          string,
          "should restore the anchor after a",
          "ab",
          copied_text(perform(z, sel_l(1))),
        );
      },
    ),
    test_case(
      "Known fault: Shift+Left after Select All drops all of end",
      `Quick,
      () => {
        let z =
          perform(
            Test_MultilineComments.parse("test 1 end"),
            [Select(All)],
          );
        check(string, "before", "test 1 end", copied_text(z));
        check(
          string,
          "should keep test 1 en",
          "test 1 ",
          copied_text(perform(z, sel_l(1))),
        );
      },
    ),
    test_case(
      "Known fault: select enclosing term skips a partly selected word",
      `Quick,
      () => {
        let z = perform(mk_zipper("¦ab"), sel_r(1));
        check(string, "before", "a", copied_text(z));
        switch (perform_one(Select(Term(Current)), z)) {
        | Error(Cant_select) => ()
        /* This pins exactly Cant_select. A success or any other failure,
           including a future one, means the observed fault has changed. */
        | _ => fail("check that the whole word ab is now selected")
        };
      },
    ),
  ];
};
let comment_range =
  test_case("A drag keeps the original comment indentation", `Quick, () =>
    check(bool, "comment range", true, walk(("x#a\n a#", 1, 7)))
  );

let tests = ("Move.Text", walk_law @ [comment_range, ...known_faults]);
