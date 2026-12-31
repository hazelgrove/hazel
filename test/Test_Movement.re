open Alcotest;
open Haz3lcore;
module Point = Util.Point;

/* Give each implicit hole a character of its own. A projector's printed
   invocation has no such correspondence with its on-screen width. */
let printed = Printer.of_segment(~holes="?", ~concave_holes="~");
let text = z => printed(Zipper.zip(z));

let perform = (~col_target=?, a, z) =>
  Test_Editing.perform_one(
    ~settings=Language.CoreSettings.off,
    ~statics=CachedStatics.empty,
    ~col_target?,
    a,
    z,
  );

let act = (~col_target=?, a, z) =>
  switch (perform(~col_target?, a, z)) {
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

/* A range has the two requested endpoints and copies exactly their interval. */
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
    let copy =
      Printer.copied(~holes="?", ~concave_holes="~", ~shown=false, z).text;
    String.equal(text(z), source)
    && Test_SelectionEdits.caret_is_in_a_token(z)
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

let inside = QuickAndSlow.aim(~minimum=10, "inner anchors");
let wide = QuickAndSlow.aim(~minimum=5, "texts with wide graphemes");
let holes = QuickAndSlow.aim(~minimum=20, "texts with holes");

let empty = QuickAndSlow.aim("coincident endpoints");
let backwards = QuickAndSlow.aim(~minimum=30, "backward selections");
let walks = {
  open QCheck.Gen;
  let code =
    Test_EditSequence.source()
    >|= (s => String.substr_replace_all(s, ~pattern="^^", ~with_=""));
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
      switch (perform(key, start)) {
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

/* Each shift back removes just one grapheme, ending at the bare anchor. */
let select_and_return = (measured, source, start, chars, at, i, j) => {
  let selected = act(Select(Resize(Point(at[j], Some(ByChar)))), start);
  let collapse = (d, k) =>
    bare(measured, source, at[k], act(Move(Local(d, ByChar)), selected));
  let rec shrink = (k, z) => {
    let interval =
      List.sub(chars, ~pos=min(i, k), ~len=abs(i - k)) |> String.concat;
    range(measured, source, at[i], at[k], interval, z)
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
  shrink(j, selected)
  && (i == j || collapse(Left, min(i, j)) && collapse(Right, max(i, j)));
};

let walk = ((input, i, j)) => {
  let z = Test_MultilineComments.parse(input);
  let measured = Test_MultilineComments.measure(z);
  let source = text(z);
  let chars = Test_Unicode.reference_graphemes(source);
  let at = points(chars);
  let i = i % Array.length(at);
  let j = j % Array.length(at);
  if (j == i) {
    QuickAndSlow.reach(empty);
  };
  if (j < i) {
    QuickAndSlow.reach(backwards);
  };
  let a = at[i];
  let start = act(Move(Point(a, None)), z);
  if (Option.is_some(Test_SelectionEdits.inner_caret(start))) {
    QuickAndSlow.reach(inside);
  };
  if (List.exists(chars, ~f=c => Util.Unicode.Width.columns_of_cluster(c) > 1)) {
    QuickAndSlow.reach(wide);
  };
  if (!List.is_empty(Segment.holes(Zipper.zip(z)))) {
    QuickAndSlow.reach(holes);
  };
  let check = bare(measured, source);
  check(a, start)
  && there_and_back(check, start, i, at)
  && select_and_return(measured, source, start, chars, at, i, j);
};

let walk_law =
  QuickAndSlow.law(
    ~quick=12,
    ~count=300,
    ~aims=[inside, wide, holes, empty, backwards],
    "arrows and character selections return to their starting grapheme",
    walks,
    walk,
  );

/* Mix blank rows, padding and words long enough to land inside. */
let jumps = {
  open QCheck.Gen;
  let spaces = int_bound(3) >|= (n => String.make(n, ' '));
  let word = string_size(~gen=char_range('a', 'z'), int_range(5, 16));
  let row = {
    let+ before = spaces
    and+ after = spaces
    and+ words =
      oneof([word, oneof_list(Array.to_list(Test_ArrowEscape.programs))]);
    before ++ words ++ after;
  };
  let cases = {
    let* first = row
    and* last = row
    and* blank = spaces;
    let* middle = oneof_list(["\n", "\n" ++ blank ++ "\n"]);
    let program = first ++ " +" ++ middle ++ last;
    let+ p = Test_EditSequence.point(program)
    and+ target = int_bound(15);
    (program, p, target);
  };
  QCheck.make(
    ~print=
      ((s, p, c)) =>
        Printf.sprintf("%S from %s toward column %d", s, Point.show(p), c),
    cases,
  );
};

let padded = QuickAndSlow.aim(~minimum=20, "rows with trailing spaces");
let blank = QuickAndSlow.aim(~minimum=5, "blank rows");
let sticky = QuickAndSlow.aim(~minimum=20, "vertical landings inside tokens");

/* The byte offset of a point in these single-column ASCII rows. */
let offset = (lines, p: Point.t) =>
  p.col
  + List.sum((module Int), List.take(lines, p.row), ~f=s =>
      String.length(s) + 1
    );

/* Without Shift a line jump trims padding except on a blank row.
   With Shift it includes the padding. Document jumps always go all the way. */
let edges = (jump, line, row, end_) => {
  let at = col => Point.mk(~row, ~col);
  let n = String.length(line);
  let blank = String.is_empty(String.strip(line));
  let left = blank ? 0 : n - String.length(String.lstrip(line));
  let right = blank ? n : String.length(String.rstrip(line));
  let first = Point.zero;
  jump(Action.Line(Left): Action.move, at(left), at(0))
  && jump(Action.Line(Right), at(right), at(n))
  && jump(Action.Start, first, first)
  && jump(Action.End, end_, end_);
};

/* With or without Shift, a vertical move retains the target column as
   far as the adjacent row permits. */
let vertical = (jump, lines, row, target) => {
  let to_row = (direction, index) => {
    let col = min(target, String.length(List.nth_exn(lines, index)));
    let goal = Point.mk(~row=index, ~col);
    jump(Action.Vertical(direction, ByChar), goal, goal);
  };
  (row == 0 || to_row(Up, row - 1))
  && (row + 1 == List.length(lines) || to_row(Down, row + 1));
};

let check_jump = (measured, source, lines, p, target, start, m, to_, focus) => {
  let go = a => act(~col_target=target, a, start);
  let moved = go(Move(m));
  let selected = go(Select(Resize(m)));
  switch (m, moved.caret) {
  | (Vertical(_), Inner(_)) => QuickAndSlow.reach(sticky)
  | _ => ()
  };
  let a = offset(lines, p);
  let b = offset(lines, focus);
  let expected = String.sub(source, ~pos=min(a, b), ~len=abs(a - b));
  bare(measured, source, to_, moved)
  && range(measured, source, p, focus, expected, selected);
};

let check_jumps = ((input, p: Point.t, target)) => {
  let z = Test_MultilineComments.parse(input);
  let measured = Test_MultilineComments.measure(z);
  let source = text(z);
  let lines = String.split(source, ~on='\n');
  let line = List.nth_exn(lines, p.row);
  if (String.is_suffix(line, ~suffix=" ")) {
    QuickAndSlow.reach(padded);
  };
  if (String.is_empty(String.strip(line))) {
    QuickAndSlow.reach(blank);
  };
  let start = act(Move(Point(p, None)), z);
  let jump = check_jump(measured, source, lines, p, target, start);
  let end_ =
    Point.mk(
      ~row=List.length(lines) - 1,
      ~col=String.length(List.last_exn(lines)),
    );
  bare(measured, source, p, start)
  && edges(jump, line, p.row, end_)
  && vertical(jump, lines, p.row, target);
};

let jump_law =
  QuickAndSlow.law(
    ~quick=8,
    ~count=250,
    ~aims=[padded, blank, sticky],
    "line, document and vertical jumps reach the requested text boundary with and without Shift",
    jumps,
    check_jumps,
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
        check(
          string,
          "should restore the anchor after a",
          "ab",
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
        | _ => fail("check that the whole word ab is now selected")
        };
      },
    ),
  ];
};
let tests = ("Move.Text", walk_law @ jump_law @ known_faults);
