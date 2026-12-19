open Alcotest;
open Web;

/* Deep links, without a browser: the query is passed in as a lookup. */

let request = testable(DeepLink.pp_request, Poly.equal);
let action =
  testable(
    (f, a) => Format.pp_print_string(f, Haz3lcore.Action.show(a)),
    Poly.equal,
  );

let query = (params: list((string, string)), name) =>
  List.Assoc.find(params, name, ~equal=String.equal);
let parse = params => DeepLink.parse(query(params));
let pt = (row, col): Util.Point.t => {
  row,
  col,
};
let on_slide = (~position=?, slide): DeepLink.request => {
  place:
    Some({
      target: Documentation(slide),
      position,
    }),
  panel: None,
};

let parsing = [
  test_case("no parameters: nothing to do", `Quick, () =>
    check(request, "none", DeepLink.none, parse([]))
  ),
  test_case("an empty parameter counts as missing", `Quick, () =>
    check(
      request,
      "none",
      DeepLink.none,
      parse([("slide", ""), ("panel", ""), ("caret", "")]),
    )
  ),
  test_case("a slide, by name", `Quick, () =>
    check(
      request,
      "slide",
      on_slide("livelits-builtins"),
      parse([("slide", "livelits-builtins")]),
    )
  ),
  test_case("a caret: line and column, 1-based", `Quick, () =>
    check(
      request,
      "caret",
      on_slide(~position=Caret(pt(11, 3)), "intro"),
      parse([("slide", "intro"), ("caret", "12,4")]),
    )
  ),
  test_case("a caret without a column: the head of the line", `Quick, () =>
    check(
      request,
      "caret",
      on_slide(~position=Caret(pt(11, 0)), "intro"),
      parse([("slide", "intro"), ("caret", "12")]),
    )
  ),
  test_case("a selection between two points", `Quick, () =>
    check(
      request,
      "select",
      on_slide(
        ~position=
          Select({
            from: pt(11, 0),
            to_: pt(13, 19),
          }),
        "intro",
      ),
      parse([("slide", "intro"), ("select", "12,1-14,20")]),
    )
  ),
  test_case(
    "a selection of whole lines runs to the last one's end", `Quick, () =>
    check(
      request,
      "select",
      on_slide(
        ~position=
          Select({
            from: pt(11, 0),
            to_: pt(13, DeepLink.line_end - 1),
          }),
        "intro",
      ),
      parse([("slide", "intro"), ("select", "12-14")]),
    )
  ),
  test_case("a selection wins over a caret", `Quick, () =>
    check(
      request,
      "select",
      on_slide(
        ~position=
          Select({
            from: pt(0, 0),
            to_: pt(1, 1),
          }),
        "intro",
      ),
      parse([("slide", "intro"), ("caret", "5,5"), ("select", "1,1-2,2")]),
    )
  ),
  test_case(
    "a selection that does not read falls back to the caret", `Quick, () =>
    check(
      request,
      "caret",
      on_slide(~position=Caret(pt(4, 4)), "intro"),
      parse([("slide", "intro"), ("caret", "5,5"), ("select", "junk")]),
    )
  ),
  test_case("a caret with no slide or share is ignored", `Quick, () =>
    check(request, "none", DeepLink.none, parse([("caret", "12,4")]))
  ),
  test_case("a caret that is not numbers is ignored", `Quick, () =>
    check(
      request,
      "no position",
      on_slide("intro"),
      parse([
        ("slide", "intro"),
        ("caret", "twelve"),
        ("select", "1-2-3"),
      ]),
    )
  ),
  test_case("a malformed share is ignored", `Quick, () => {
    /* ?share=%25&name=Broken after query decoding, then invalid UTF-8. */
    List.iter(["%", "%FF", "%E2%82"], ~f=share =>
      check(
        request,
        share,
        DeepLink.none,
        parse([("share", share), ("name", "Broken")]),
      )
    )
  }),
  test_case("an invalid share leaves a valid slide available", `Quick, () =>
    check(
      request,
      "slide",
      on_slide("intro"),
      parse([("share", "%"), ("slide", "intro")]),
    )
  ),
  test_case("a share: a new scratchpad with this text", `Quick, () =>
    check(
      request,
      "share",
      {
        place:
          Some({
            target:
              Scratchpad({
                name: "Demo",
                text: "let x = 1 in x",
              }),
            position: None,
          }),
        panel: None,
      },
      parse([
        ("name", "Demo"),
        ("share", Util.StringUtil.compress("let x = 1 in x")),
      ]),
    )
  ),
  test_case("a share wins over a slide, and needs no name", `Quick, () =>
    check(
      request,
      "share",
      {
        place:
          Some({
            target:
              Scratchpad({
                name: "Unknown Share",
                text: "1",
              }),
            position: None,
          }),
        panel: None,
      },
      parse([("slide", "intro"), ("share", "1")]),
    )
  ),
  test_case(
    "a panel, by its short name or loosely",
    `Quick,
    () => {
      let panel = name => parse([("panel", name)]).panel;
      check(
        bool,
        "probes",
        true,
        Poly.equal(panel("probes"), Some(Open(Probes))),
      );
      check(
        bool,
        "Probes",
        true,
        Poly.equal(panel("Probes"), Some(Open(Probes))),
      );
      check(
        bool,
        "docs",
        true,
        Poly.equal(panel("docs"), Some(Open(LanguageDocumentation))),
      );
      check(bool, "none", true, Poly.equal(panel("none"), Some(Closed)));
      check(
        bool,
        "closed",
        true,
        Poly.equal(panel("closed"), Some(Closed)),
      );
      check(bool, "junk", true, Poly.equal(panel("nonsense"), None));
    },
  ),
];

/* parse(to_params(r)) is r again, for requests whose slide is a slug (a
   slide's name goes into a link as its slug). */
let round_trips = {
  let back = (r: DeepLink.request) =>
    check(
      request,
      DeepLink.show_request(r),
      r,
      parse(DeepLink.to_params(r)),
    );
  [
    test_case(
      "every panel, and a closed sidebar",
      `Quick,
      () => {
        List.iter(
          ~f=
            p =>
              back({
                place: None,
                panel: Some(Open(p)),
              }),
          SidebarModel.Settings.all_of_panel,
        );
        back({
          place: None,
          panel: Some(Closed),
        });
      },
    ),
    test_case(
      "a slide with a caret, and with a selection",
      `Quick,
      () => {
        back(on_slide(~position=Caret(pt(3, 7)), "livelits-builtins"));
        back(
          on_slide(
            ~position=
              Select({
                from: pt(0, 0),
                to_: pt(9, 4),
              }),
            "intro",
          ),
        );
      },
    ),
    test_case("a share whose text needs escaping", `Quick, () =>
      back({
        place:
          Some({
            target:
              Scratchpad({
                name: "Two words & more",
                text: "let s = \"a b\" in\n  s ++ \"?=&#%\"",
              }),
            position: Some(Caret(pt(1, 2))),
          }),
        panel: Some(Open(Probes)),
      })
    ),
  ];
};

let applying = [
  test_case(
    "a slide's name matches loosely",
    `Quick,
    () => {
      let names = ["Introduction", "Livelits / Builtins"];
      let index = slide => DeepLink.slide_index(~slide, names);
      check(option(int), "slug", Some(1), index("livelits-builtins"));
      check(option(int), "squashed", Some(1), index("LivelitsBuiltins"));
      check(option(int), "title", Some(1), index("Livelits / Builtins"));
      check(option(int), "nothing", None, index("Livelits / Nothing"));
    },
  ),
  test_case(
    "a slide's slug",
    `Quick,
    () => {
      check(
        string,
        "title",
        "livelits-builtins",
        DeepLink.slug("Livelits / Builtins"),
      );
      check(string, "trailing", "what-next", DeepLink.slug("What next?"));
    },
  ),
  test_case(
    "the editor action for a position",
    `Quick,
    () => {
      check(
        option(action),
        "nothing",
        None,
        DeepLink.action(DeepLink.none),
      );
      check(
        option(action),
        "no position",
        None,
        DeepLink.action(on_slide("intro")),
      );
      check(
        option(action),
        "caret",
        Some(Move(Point(pt(1, 2), None))),
        DeepLink.action(on_slide(~position=Caret(pt(1, 2)), "intro")),
      );
      check(
        option(action),
        "select",
        Some(Select(PointToPoint((pt(1, 2), pt(3, 4))))),
        DeepLink.action(
          on_slide(
            ~position=
              Select({
                from: pt(1, 2),
                to_: pt(3, 4),
              }),
            "intro",
          ),
        ),
      );
    },
  ),
  test_case(
    "a caret where a selection's ends meet",
    `Quick,
    () => {
      check(
        bool,
        "caret",
        true,
        Poly.equal(
          DeepLink.position_of_span((pt(2, 2), pt(2, 2))),
          Caret(pt(2, 2)),
        ),
      );
      check(
        bool,
        "select",
        true,
        Poly.equal(
          DeepLink.position_of_span((pt(2, 2), pt(3, 0))),
          Select({
            from: pt(2, 2),
            to_: pt(3, 0),
          }),
        ),
      );
    },
  ),
  test_case(
    "the panel over the stored settings",
    `Quick,
    () => {
      let stored = Settings.Model.init;
      let sidebar = (panel: option(DeepLink.panel_request)) =>
        DeepLink.settings(
          {
            place: None,
            panel,
          },
          stored,
        ).
          sidebar;
      check(
        bool,
        "none: as stored",
        true,
        Poly.equal(sidebar(None), stored.sidebar),
      );
      check(bool, "closed", false, sidebar(Some(Closed)).show);
      check(bool, "open", true, sidebar(Some(Open(Probes))).show);
      check(
        bool,
        "open: that panel",
        true,
        Poly.equal(sidebar(Some(Open(Probes))).panel, Probes),
      );
    },
  ),
];

/* #2583's review, bug 1: a link to a slide that is not there opens the
   stored editor, and its caret must not move that editor */
let landing = [
  test_case(
    "the named slide opened: the place stands",
    `Quick,
    () => {
      let link = on_slide(~position=Caret(pt(1, 2)), "livelits-builtins");
      check(
        request,
        "kept",
        link,
        DeepLink.landed(~slide=Some("Livelits / Builtins"), link),
      );
    },
  ),
  test_case(
    "another slide opened: the place is dropped",
    `Quick,
    () => {
      let link: DeepLink.request = {
        ...on_slide(~position=Caret(pt(1, 2)), "nonexistent-slide"),
        panel: Some(Closed),
      };
      let landed = DeepLink.landed(~slide=Some("Holes"), link);
      check(
        request,
        "dropped, panel kept",
        {
          place: None,
          panel: Some(Closed),
        },
        landed,
      );
      check(
        bool,
        "no action",
        true,
        Option.is_none(DeepLink.action(landed)),
      );
    },
  ),
  test_case("no slide opened: the place is dropped", `Quick, () =>
    check(
      request,
      "dropped",
      DeepLink.none,
      DeepLink.landed(
        ~slide=None,
        on_slide(~position=Caret(pt(1, 2)), "intro"),
      ),
    )
  ),
  test_case(
    "a share lands in its own scratchpad: kept",
    `Quick,
    () => {
      let link: DeepLink.request = {
        place:
          Some({
            target:
              Scratchpad({
                name: "n",
                text: "1",
              }),
            position: Some(Caret(pt(0, 0))),
          }),
        panel: None,
      };
      check(request, "kept", link, DeepLink.landed(~slide=None, link));
    },
  ),
];

/* Copy URL's position, from a zipper. `sel(a, b)` drags from `a` to `b`
   as a link's own `?select=` does (`Select(PointToPoint)`), so each case is
   also the round trip: the span a link selects is the span copied back. */
let copying = {
  open Haz3lcore;
  let position = testable(DeepLink.pp_position, Poly.equal);
  let program = "let foo = 1 in\nfoo + 23";
  let with_zipper = (f: (Measured.t, Zipper.t) => unit, ()) =>
    switch (PersistentZipper.parse_text(~source="copy", ~root=Exp, program)) {
    | None => fail("copy: failed to parse")
    | Some(z) => f(CachedSyntax.init(z).measured, z)
    };
  let at = (measured, goal, z) =>
    switch (Move.to_point(~measured, ~goal, z)) {
    | None => fail("copy: could not move")
    | Some(z) => z
    };
  let sel = (measured, a, b, z) =>
    switch (Select.to_point(~measured, ~goal=b, at(measured, a, z))) {
    | None => fail("copy: could not select")
    | Some(z) => z
    };
  let span = (from, to_): DeepLink.position =>
    DeepLink.Select({
      from,
      to_,
    });
  [
    test_case(
      "no selection: the caret",
      `Quick,
      with_zipper((measured, z) => {
        check(
          position,
          "between tokens",
          DeepLink.Caret(pt(1, 4)),
          DeepLink.position_of_zipper(measured, at(measured, pt(1, 4), z)),
        );
        check(
          position,
          "inside a token",
          DeepLink.Caret(pt(0, 5)),
          DeepLink.position_of_zipper(measured, at(measured, pt(0, 5), z)),
        );
      }),
    ),
    test_case(
      "part of a token: its own ends, not the token's",
      `Quick,
      with_zipper((measured, z) => {
        /* `oo` in `foo`, which is columns 4 to 7 of the first line */
        let oo = sel(measured, pt(0, 5), pt(0, 7), z);
        check(
          bool,
          "the control: the selection is inside a token",
          true,
          Zipper.has_char_selection(oo),
        );
        check(
          position,
          "oo",
          span(pt(0, 5), pt(0, 7)),
          DeepLink.position_of_zipper(measured, oo),
        );
        check(
          position,
          "oo, dragged leftward: the ends in order",
          span(pt(0, 5), pt(0, 7)),
          DeepLink.position_of_zipper(
            measured,
            sel(measured, pt(0, 7), pt(0, 5), z),
          ),
        );
        check(
          position,
          "fo",
          span(pt(0, 4), pt(0, 6)),
          DeepLink.position_of_zipper(
            measured,
            sel(measured, pt(0, 4), pt(0, 6), z),
          ),
        );
      }),
    ),
    test_case(
      "from inside one token to inside another, across lines",
      `Quick,
      with_zipper((measured, z) => {
        /* from `oo = 1 in` to the `2` of `23` */
        check(
          position,
          "rightward",
          span(pt(0, 5), pt(1, 7)),
          DeepLink.position_of_zipper(
            measured,
            sel(measured, pt(0, 5), pt(1, 7), z),
          ),
        );
        check(
          position,
          "leftward",
          span(pt(0, 5), pt(1, 7)),
          DeepLink.position_of_zipper(
            measured,
            sel(measured, pt(1, 7), pt(0, 5), z),
          ),
        );
      }),
    ),
    test_case(
      "whole tokens: the tokens' ends",
      `Quick,
      with_zipper((measured, z) =>
        check(
          position,
          "foo",
          span(pt(0, 4), pt(0, 7)),
          DeepLink.position_of_zipper(
            measured,
            sel(measured, pt(0, 4), pt(0, 7), z),
          ),
        )
      ),
    ),
  ];
};

let importing = [
  test_case(
    "autosaving imports preserves existing scratchpads and roster",
    `Quick,
    () => {
      open ScratchMode;
      let prefix = "test-share";
      let import = (model, name) => {
        let model =
          integrate_share(
            ~settings=Settings.Model.init.core,
            ~name,
            ~text="123",
            model,
          );
        Persist.save_current(prefix, model);
        model;
      };
      let original: Model.t = {
        current: 0,
        scratchpads: [
          Scratchpad.blank_code("Work"),
          Scratchpad.dormant_code("Work (2)"),
        ],
      };
      Persist.save_current(prefix, original);
      let read = key => HazelDB.kv_get(key) |> Option.value_exn;
      let work = Persist.slide_key(prefix, "Work");
      let before = read(work);
      let imported = import(original, "Work");
      check(int, "opened import", 2, imported.current);
      check(string, "existing editor", before, read(work));
      let imported = import(imported, "_meta");
      let names = ["Work", "Work (2)", "Work (3)", "_meta (2)"];
      check(
        list(string),
        "local names",
        names,
        Model.scratchpad_names(imported),
      );
      let meta = Persist.load_meta(prefix) |> Option.value_exn;
      check(list(string), "saved roster", names, meta.names);
      check(
        string,
        "agent key",
        "Work:agent (2)",
        Persist.share_name(original, "Work:agent"),
      );
      check(
        string,
        "free name",
        "Demo",
        Persist.share_name(original, "Demo"),
      );
    },
  ),
];

let tests = (
  "DeepLink",
  parsing @ importing @ round_trips @ applying @ landing @ copying,
);
