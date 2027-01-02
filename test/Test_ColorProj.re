open Alcotest;
open Haz3lcore;

/* The color picker reads its literal through Parens and nested projectors,
   so it has to write back through them too: a picker that initialises but
   whose writes fall through leaves the syntax silently unchanged. */

module L = ColorProj.Literal;

let literal = testable(L.pp_literal, L.equal_literal);

let info_of_seg = (syntax: Segment.t): ProjectorBase.info => {
  id: Id.invalid,
  program_value: false,
  syntax,
  statics: None,
  dynamics: None,
  elaborated: None,
  utility: ProjectorInfo.utility_shown,
};

let info_of_text = (s: string): ProjectorBase.info =>
  switch (Parser.to_segment(s, ~root=Exp)) {
  | Some(seg) => info_of_seg(seg)
  | None => fail("failed to parse " ++ s)
  };

let term_of_seg = (seg: Segment.t): Language.Exp.t =>
  switch (ProjectorInfo.utility_shown.seg_to_term(seg)) {
  | Some(Exp(e)) => e
  | _ => fail("segment is not an expression")
  };

let read = (seg: Segment.t): option(L.literal) =>
  L.of_any(Exp(term_of_seg(seg)));

let writes_through = (text, ()) => {
  let info = info_of_text(text);
  check(
    option(literal),
    "reads " ++ text,
    Some(L.LRgb(1, 2, 3)),
    read(info.syntax),
  );
  check(
    option(literal),
    "write lands in " ++ text,
    Some(L.LRgb(10, 20, 30)),
    read(L.put(info, LRgb(10, 20, 30))),
  );
  check(
    option(literal),
    "kind change lands in " ++ text,
    Some(L.LOklch(50., 0.1, 120.)),
    read(L.put(info, LOklch(50., 0.1, 120.))),
  );
};

let slider_info = () =>
  Test_ProjectorEdits.parse("Rgb(^^slider(1),(2),((3)))")
  |> Zipper.unselect_and_zip
  |> info_of_seg;

let slider_component = () => {
  let info = slider_info();
  check(
    option(literal),
    "reads through the slider",
    Some(L.LRgb(1, 2, 3)),
    read(info.syntax),
  );
  let same_kind = L.put(info, LRgb(10, 20, 30));
  check(
    option(literal),
    "same-kind write lands",
    Some(L.LRgb(10, 20, 30)),
    read(same_kind),
  );
  check(
    string,
    "same-kind write keeps each wrapper in place",
    "Rgb(^^slider(10), (20), ((30)))",
    Printer.of_segment(same_kind),
  );
};

let convert_slider = () => {
  let info = slider_info();
  let other_kind = L.put(info, LOklch(50., 0.1, 120.));
  check(
    option(literal),
    "kind change lands",
    Some(L.LOklch(50., 0.1, 120.)),
    read(other_kind),
  );
  check(
    string,
    "conversion writes bare channels",
    "Oklch(50.0, 0.1, 120.0)",
    Printer.of_segment(other_kind),
  );
};

/* Generate nested wrappers at the application, tuple and channels. */
let wrapped_colors = {
  let wrap = (n, s) => String.make(n, '(') ++ s ++ String.make(n, ')');
  QCheck.make(
    ~print=Fun.id,
    QCheck.Gen.(
      map(
        (((rgb, slider), a, b, (c, d, e))) => {
          let (name, x, y, z) =
            rgb ? ("Rgb", "1", "2", "3") : ("Oklch", "40.0", "0.2", "60.0");
          let channel = (i, n, v) =>
            wrap(
              n,
              rgb && Int.equal(i, slider) ? "^^slider(" ++ v ++ ")" : v,
            );
          wrap(
            a,
            name
            ++ wrap(
                 b,
                 channel(1, c, x)
                 ++ ","
                 ++ channel(2, d, y)
                 ++ ","
                 ++ channel(3, e, z),
               ),
          );
        },
        quad(
          pair(bool, int_bound(3)),
          int_bound(3),
          int_range(1, 3),
          triple(int_bound(3), int_bound(3), int_bound(3)),
        ),
      )
    ),
  );
};

/* Reading a wrapped color after a pick returns exactly the chosen channels. */
let read_after_pick = text => {
  let info =
    Test_ProjectorEdits.parse(text) |> Zipper.unselect_and_zip |> info_of_seg;
  Option.is_some(read(info.syntax))
  && List.for_all(
       ~f=
         chosen =>
           Option.equal(
             L.equal_literal,
             Some(chosen),
             read(L.put(info, chosen)),
           ),
       [L.LRgb(11, 22, 33), L.LOklch(30., 0.25, 100.)],
     );
};

/* The picker is only offered on expressions, even when a pattern
   can be written with the same constructors. */
let rejects_other_sorts = (term: Language.Any.t) =>
  switch (term) {
  | Exp(_) => QCheck.assume_fail()
  | _ => Option.is_none(ColorProj.M.init(term))
  };

/* A stale picker cannot overwrite syntax that has stopped being a color. */
let reject_non_colors = () =>
  List.iter(
    [
      "1",
      "Rgb(1, 2)",
      "Other(1,#(keep)#2,3)",
      "Rgb(1, 2, 3.0)",
      "Rgb(1, 2, 999999999999999999999999999999)",
    ],
    ~f=text => {
      let info = info_of_text(text);
      check(option(literal), text, None, read(info.syntax));
      check(
        string,
        "unchanged " ++ text,
        Printer.of_segment(info.syntax),
        Printer.of_segment(L.put(info, LRgb(4, 5, 6))),
      );
    },
  );

let tests = [
  (
    "ColorProj.Literal",
    [
      test_case("bare literal", `Quick, writes_through("Rgb(1, 2, 3)")),
      test_case(
        "parenthesized literal",
        `Quick,
        writes_through("(Rgb(1, 2, 3))"),
      ),
      test_case(
        "parenthesized argument",
        `Quick,
        writes_through("Rgb((1, 2, 3))"),
      ),
      test_case(
        "parenthesized component",
        `Quick,
        writes_through("Rgb((1), 2, 3)"),
      ),
      test_case("reject non-colors", `Quick, reject_non_colors),
      test_case("slider on a component", `Quick, slider_component),
      test_case("conversion drops channel wrappers", `Quick, convert_slider),
    ]
    @ QuickAndSlow.law(
        ~quick=100,
        ~count=300,
        "the color picker rejects non-expression sorts",
        QCheck.make(
          ~print=x => Language.Any.show(x),
          QCheck_Util.Terms.any(0),
        ),
        rejects_other_sorts,
      )
    @ QuickAndSlow.law(
        ~quick=8,
        ~count=80,
        "read after pick",
        wrapped_colors,
        read_after_pick,
      ),
  ),
];
