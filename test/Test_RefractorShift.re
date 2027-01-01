open Alcotest;
open Haz3lcore;

/* `a` and `b` end on one line, and the parentheses span two. */
let program = "x +\na + b +\n(p +\nq) +\nc +\ne";

let parse = (text: string): Zipper.t =>
  Parser.to_zipper(~root=Exp, text) |> Option.value_exn;

/* The caret at the start of a row, counted without drawers. */
let caret_on = (row: int, z: Zipper.t): Zipper.t =>
  Move.to_point(
    ~measured=CachedSyntax.init(z).measured,
    ~goal={
      row,
      col: 0,
    },
    z,
  )
  |> Option.value_exn(~message=Printf.sprintf("could not reach row %d", row));

/* The code laid out with these drawers. */
let syntax_with =
    (z: Zipper.t, refractor_rows: Id.Map.t(int)): CachedSyntax.t => {
  let syntax = CachedSyntax.init(z);
  {
    ...syntax,
    refractor_rows,
    measured:
      Measured.of_program_segment(
        syntax.segment,
        syntax.shape_map,
        refractor_rows,
      ),
  };
};

/* Every tile, by its first token. */
let rec tiles = (seg: Segment.t): list((string, Id.t)) =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) => [
        (Tile.token(t, 0), t.id),
        ...List.concat_map(t.children, ~f=tiles),
      ]
    | Grout(_)
    | Secondary(_)
    | Projector(_) => []
    }
  );

/* The correction for a caret on this row of the program, when its drawers
   change from `prev` to `curr`, each named by its tile's first token. */
let delta = (~locus_row, ~deleted=false, prev, curr): int => {
  let z = parse(program) |> caret_on(locus_row);
  let ids = tiles(Zipper.unselect_and_zip(z));
  let rows = drawers =>
    drawers
    |> List.map(~f=((name, rows)) =>
         (List.Assoc.find_exn(ids, name, ~equal=String.equal), rows)
       )
    |> Id.Map.of_alist_exn;
  let prev_rows = rows(prev);
  let prev_rows =
    deleted ? Id.Map.set(prev_rows, ~key=Id.mk(), ~data=1) : prev_rows;
  Web.RefractorShift.above_locus_delta_rows(
    ~prev_rows,
    ~syntax=syntax_with(z, rows(curr)),
    z,
  );
};

/* Under each line, room for the tallest of the drawers whose terms end on
   it: summed over the lines above the caret, before and after. */
let correction_is_layout_change = {
  let z = parse(program);
  let bare = CachedSyntax.init(z);
  let ids = tiles(bare.segment) |> List.map(~f=snd);
  let last_row = id =>
    (Measured.find_by_id(id, bare.measured) |> Option.value_exn).last.row;
  let drawers =
    QCheck.(list_size(Gen.return(List.length(ids)), int_range(0, 6)));
  let rows_of = (heights: list(int)): Id.Map.t(int) =>
    List.zip_exn(ids, heights)
    |> List.filter(~f=((_, n)) => n > 0)
    |> Id.Map.of_alist_exn;
  let reserved_above = (row: int, drawers: Id.Map.t(int)): int =>
    List.init(row, ~f=line =>
      Id.Map.fold(drawers, ~init=0, ~f=(~key as id, ~data as rows, acc) =>
        last_row(id) == line ? max(rows, acc) : acc
      )
    )
    |> List.fold(~init=0, ~f=(+));
  QuickAndSlow.law(
    ~quick=40,
    ~count=200,
    "the correction is the change of the layout's height above the caret",
    QCheck.(
      triple(
        int_range(0, bare.measured |> Measured.total_rows |> pred),
        drawers,
        drawers,
      )
    ),
    ((row, prev, curr)) => {
      let z = caret_on(row, z);
      let (prev, curr) = (rows_of(prev), rows_of(curr));
      Web.RefractorShift.above_locus_delta_rows(
        ~prev_rows=prev,
        ~syntax=syntax_with(z, curr),
        z,
      )
      == reserved_above(row, curr)
      - reserved_above(row, prev);
    },
  );
};

/* A page with a probe, and the code that holds it, whose drawers change
   height during a render. The code's top is 700px down #main's content and
   the page is scrolled by 300. */
module Page = {
  open Js_of_ocaml;

  let make: Js.Unsafe.any =
    Js.Unsafe.eval_string(
      {|(() => {
        const page = {reads: 0, scroll: 300, cell: 700, probe: 100, connected: true};
        const at = (y, more) => ({
          getBoundingClientRect: () => {page.reads++; return {top: 50 + y(), height: 400};},
          get isConnected() { return page.connected; }, ...more});
        page.main = at(() => 0, {clientHeight: 400});
        Object.defineProperty(page.main, "scrollTop", {
          get: () => page.scroll, set: y => { page.scroll = Math.round(y); }});
        const code = at(() => page.cell - page.scroll);
        const projector = at(() => page.cell + page.probe - page.scroll);
        const live = {closest: s => s === ".projector" ? projector : null};
        page.focused = {closest: s => s.includes("data-probe-id") ? live : null};
        page.caret = {closest: s => s === ".code-container" ? code : null};
        return page;
      })|},
    );

  type t = {
    /* The locus: the focused probe, or else the caret. */
    probe: bool,
    /* Whether the drawer is in the locus's own cell, or in one above it. */
    own_cell: bool,
    /* The rows a drawer above the locus grows by, 25px each. */
    grown: int,
    /* What the browser scrolls by in answer, before anything measures. */
    anchored: float,
    /* Whether the locus is still on the page after the render. */
    connected: bool,
  };

  let row_height = 25.;

  /* How far the page has scrolled at the first paint after the render. */
  let scrolled_by =
      (
        ~short=false,
        ~intermediate=[],
        ~switch_editor=false,
        { probe, own_cell, grown, anchored, connected }: t,
      )
      : float => {
    let page = Js.Unsafe.fun_call(make, [||]);
    if (short) {
      Js.Unsafe.set(page, "scroll", Js.float(0.));
      Js.Unsafe.set(page, "cell", Js.float(16.));
      Js.Unsafe.set(Js.Unsafe.get(page, "main"), "clientHeight", 700);
    };
    let start = short ? 0. : 300.;
    let get = name => Js.Unsafe.get(page, name);
    let set = (name, v) => Js.Unsafe.set(page, name, Js.float(v));
    /* a fresh editor, so that nothing carries over from another case */
    let editor_key = Id.to_string(Id.mk());
    /* a drawer on the row above the caret's */
    let zipper = parse("x+\ny") |> caret_on(1);
    let drawer = rows =>
      Id.Map.singleton(
        tiles(Zipper.unselect_and_zip(zipper)) |> List.hd_exn |> snd,
        rows,
      );
    let no_drawer = Id.Map.empty;
    let render = (key, change) => {
      let rows = drawer(10 + change);
      let own = own_cell ? rows : no_drawer;
      let cells = own_cell ? [own] : [rows, own];
      Web.RefractorShift.before_render(~editor_key=key, ~own, ~cells);
      let px = float_of_int(change) *. row_height;
      own_cell ? set("probe", 100. +. px) : set("cell", 700. +. px);
      Web.RefractorShift.update(
        ~editor_key=key,
        ~font_metrics={
          row_height,
          col_width: 10.,
        },
        ~syntax=syntax_with(zipper, own),
        ~cells,
        zipper,
      );
    };
    FakePage.with_props(
      FakePage.document(),
      [
        (
          "activeElement",
          probe ? get("focused") : Js.Unsafe.inject(Js.null),
        ),
        (
          "getElementById",
          Js.Unsafe.inject(
            Js.wrap_callback(id =>
              switch (Js.to_string(id)) {
              | "main" => get("main")
              | "caret" when !probe => get("caret")
              | _ => Js.Unsafe.inject(Js.null)
              }
            ),
          ),
        ),
      ],
      () => {
        render(editor_key, 0);
        FakePage.layout();
        List.iter(intermediate, ~f=render(editor_key));
        render(switch_editor ? Id.to_string(Id.mk()) : editor_key, grown);
        Js.Unsafe.set(page, "connected", Js.bool(connected));
        let before = Js.to_float(get("scroll"));
        let reads = get("reads");
        /* The browser can anchor the page during layout. Apply only the
           remaining correction, even when it anchored by whole pixels. */
        set("scroll", start +. anchored);
        FakePage.layout();
        check(float(0.), "no correction before layout", start, before);
        /* One read each of the anchor and #main, never an intermediate layout. */
        check(int, "one baseline", 2, reads);
        Js.to_float(get("scroll")) -. start;
      },
    );
  };
};

/* Two renders before the next layout must keep the caret at its last painted position. */
let twice_before_layout = () =>
  check(
    float(0.),
    "compensate for both rows",
    2. *. Page.row_height,
    Page.scrolled_by(
      ~intermediate=[1],
      {
        probe: false,
        own_cell: true,
        grown: 2,
        anchored: 0.,
        connected: true,
      },
    ),
  );

/* The first painted position and the last render decide the net scroll. */
let net_scroll = ((probe, own_cell, intermediate, grown)) => {
  let scrolled =
    Page.scrolled_by(
      ~intermediate,
      {
        probe,
        own_cell,
        grown,
        anchored: 7.,
        connected: true,
      },
    );
  Float.equal(scrolled, float_of_int(grown) *. Page.row_height);
};

let changes_before_layout =
  QuickAndSlow.law(
    ~quick=3,
    ~count=100,
    "scroll by the net growth before layout",
    QCheck.(
      quad(
        bool,
        bool,
        list_size(Gen.(1 -- 4), int_range(-8, 8)),
        int_range(-8, 8),
      )
    ),
    net_scroll,
  );

/* A measurement queued for the old editor must never scroll the new one. */
let switch_before_layout = () =>
  check(
    float(0.),
    "no scroll after changing cells",
    0.,
    Page.scrolled_by(
      ~intermediate=[1],
      ~switch_editor=true,
      {
        probe: false,
        own_cell: true,
        grown: 2,
        anchored: 0.,
        connected: true,
      },
    ),
  );

let tests = (
  "RefractorShift",
  correction_is_layout_change
  @ [
    test_case(
      "a short program keeps its first line when a proof opens", `Quick, () =>
      List.iter([0., 25.], ~f=anchored =>
        check(
          float(0.01),
          "no scroll",
          0.,
          Page.scrolled_by(
            ~short=true,
            {
              probe: false,
              own_cell: true,
              grown: 1,
              anchored,
              connected: true,
            },
          ),
        )
      )
    ),
    test_case("two renders before one layout", `Quick, twice_before_layout),
    test_case("a drawer opening above the locus counts its rows", `Quick, () =>
      check(int, "delta", 3, delta(~locus_row=3, [], [("a", 3)]))
    ),
    test_case("a drawer closing above the locus counts negatively", `Quick, () =>
      check(int, "delta", -2, delta(~locus_row=3, [("a", 2)], []))
    ),
    test_case(
      "a drawer growing or shrinking counts the difference", `Quick, () =>
      check(
        int,
        "delta",
        1,
        delta(~locus_row=4, [("a", 2), ("(", 4)], [("a", 5), ("(", 2)]),
      )
    ),
    test_case(
      "drawers under one line share the rows of the tallest",
      `Quick,
      () => {
        let both = [("a", 6), ("b", 2)];
        check(
          int,
          "the shorter closes",
          0,
          delta(~locus_row=4, both, [("a", 6)]),
        );
        check(
          int,
          "the taller closes",
          -4,
          delta(~locus_row=4, both, [("b", 2)]),
        );
        check(int, "both close", -6, delta(~locus_row=4, both, []));
      },
    ),
    test_case("drawers at or below the locus row are ignored", `Quick, () =>
      check(
        int,
        "delta",
        0,
        delta(~locus_row=1, [("a", 1)], [("a", 4), ("c", 7)]),
      )
    ),
    test_case(
      "unchanged drawers and those of deleted terms contribute nothing",
      `Quick,
      () =>
      check(
        int,
        "delta",
        0,
        delta(~locus_row=5, ~deleted=true, [("a", 2)], [("a", 2)]),
      )
    ),
    test_case(
      "the term's last row decides, not its first",
      `Quick,
      () => {
        check(
          int,
          "ends on the locus row",
          0,
          delta(~locus_row=3, [], [("(", 4)]),
        );
        check(
          int,
          "ends just above",
          4,
          delta(~locus_row=4, [], [("(", 4)]),
        );
      },
    ),
    test_case(
      "a focused probe is brought back by however far it moved",
      `Quick,
      () => {
        let check_probe = (msg, expected, moved) =>
          check(
            float(0.001),
            msg,
            expected,
            Web.RefractorShift.shift(
              ~anchor=Probe,
              ~moved,
              ~delta_rows=() => 4,
              ~row_height=25.,
            ),
          );
        check_probe("no scroll anchoring", 100., 100.);
        check_probe("the browser scrolled by all of it", 0., 0.);
        check_probe("the browser scrolled by whole pixels", 0.69, 0.69);
        check_probe("the browser scrolled too far", -20., -20.);
      },
    ),
    test_case(
      "a caret goes down its code by what the drawers grew",
      `Quick,
      () => {
        let check_code = (msg, expected, moved) =>
          check(
            float(0.001),
            msg,
            expected,
            Web.RefractorShift.shift(
              ~anchor=Code,
              ~moved,
              ~delta_rows=() => 4,
              ~row_height=25.,
            ),
          );
        check_code("no scroll anchoring", 100., 0.);
        check_code("the browser scrolled by all of it", 0., -100.);
      },
    ),
    test_case(
      "the page scrolls by what a drawer grew, anchored or not", `Quick, () =>
      List.iter(
        [
          ("focused probe", true, true),
          ("caret", false, true),
          ("focused probe in a cell below", true, false),
          ("caret in a cell below", false, false),
        ],
        ~f=((locus, probe, own_cell)) => {
          let scrolls = (msg, ~grown, ~anchored, expected) =>
            check(
              float(0.),
              locus ++ ", " ++ msg,
              expected,
              Page.scrolled_by({
                probe,
                own_cell,
                grown,
                anchored,
                connected: true,
              }),
            );
          scrolls(
            "Safari: no scroll anchoring",
            ~grown=4,
            ~anchored=0.,
            100.,
          );
          scrolls("Chromium: anchored", ~grown=4, ~anchored=100., 100.);
          scrolls("anchored in part", ~grown=4, ~anchored=60., 100.);
          scrolls("the drawer shrank", ~grown=-3, ~anchored=-75., -75.);
        },
      )
    ),
    test_case(
      "a probe that left the page leaves the browser's scroll alone",
      `Quick,
      () =>
      check(
        float(0.),
        "scroll",
        60.,
        Page.scrolled_by({
          probe: true,
          own_cell: true,
          grown: 4,
          anchored: 60.,
          connected: false,
        }),
      )
    ),
    test_case("switch editor before layout", `Quick, switch_before_layout),
  ]
  @ changes_before_layout,
);
