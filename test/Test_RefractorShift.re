open Alcotest;
open Haz3lcore;

/* `above_locus_delta_rows` totals the row growth of probe drawers whose
   term ends above the locus row (a drawer follows its term's last row).
   refractor_rows holds nonzero entries only, so a drawer opening or closing
   is a key appearing or disappearing. */

let id_a = Id.mk_str("a");
let id_b = Id.mk_str("b");
let id_c = Id.mk_str("c");
let id_d = Id.mk_str("d");
let id_e = Id.mk_str("e");

/* Terms on rows 1, 2 and 5, and two spanning rows 2-5 and 2-4, as
   secondary pieces. */
let measured: Measured.t = {
  let span = (first, last): Measured.measurement => {
    origin: {
      row: first,
      col: 0,
    },
    last: {
      row: last,
      col: 1,
    },
  };
  let at = row => span(row, row);
  {
    ...Measured.empty,
    secondary:
      Id.Map.of_alist_exn([
        (id_a, at(1)),
        (id_b, at(2)),
        (id_c, at(5)),
        (id_d, span(2, 5)),
        (id_e, span(2, 4)),
      ]),
  };
};

let delta = (~locus_row, prev, curr) =>
  Web.RefractorShift.above_locus_delta_rows(
    ~prev=Id.Map.of_alist_exn(prev),
    ~curr=Id.Map.of_alist_exn(curr),
    ~measured,
    ~locus_row,
  );

/* A page with a probe, and the code that holds it, whose drawers change
   height during a render. The code's top is 700px down #main's content and
   the page is scrolled by 300. */
module Page = {
  open Js_of_ocaml;

  let make: Js.Unsafe.any =
    Js.Unsafe.eval_string(
      {|(() => {
        const page = {scroll: 300, probe: 100, connected: true};
        const at = (y, more) => ({
          getBoundingClientRect: () => ({top: 50 + y()}),
          get isConnected() { return page.connected; }, ...more});
        page.main = at(() => 0);
        Object.defineProperty(page.main, "scrollTop", {
          get: () => page.scroll, set: y => { page.scroll = Math.round(y); }});
        const code = at(() => 700 - page.scroll);
        const projector = at(() => 700 + page.probe - page.scroll);
        const live = {closest: s => s === ".projector" ? projector : null};
        page.focused = {closest: s => s.includes("data-probe-id") ? live : null};
        page.caret = {closest: s => s === ".code-container" ? code : null};
        return page;
      })|},
    );

  type t = {
    /* The locus: the focused probe, or else the caret. */
    probe: bool,
    /* The rows a drawer above the locus grows by, 25px each. */
    grown: int,
    /* What the browser scrolls by in answer, before anything measures. */
    anchored: float,
    /* Whether the locus is still on the page after the render. */
    connected: bool,
  };

  let row_height = 25.;

  /* How far the page has scrolled once the render is over. */
  let scrolled_by = ({ probe, grown, anchored, connected }: t): float => {
    let page = Js.Unsafe.fun_call(make, [||]);
    let get = name => Js.Unsafe.get(page, name);
    let set = (name, v) => Js.Unsafe.set(page, name, v);
    /* a fresh editor, so that nothing carries over from another case */
    let editor_key = Id.to_string(Id.mk());
    let zipper = Zipper.init();
    /* a drawer on the row above the caret's, which is row 0 */
    let measured = {
      ...
        Measured.of_segment(
          Zipper.zip(zipper),
          ProjectorCore.Shape.Map.empty,
          Id.Map.empty,
        ),
      secondary: {
        let above: Util.Point.t = {
          row: (-1),
          col: 0,
        };
        Id.Map.singleton(
          id_a,
          {
            origin: above,
            last: above,
          }: Measured.measurement,
        );
      },
    };
    let render = refractor_rows => {
      Web.RefractorShift.before_render(~editor_key, ~refractor_rows);
      () =>
        Web.RefractorShift.update(
          ~editor_key,
          ~font_metrics={
            row_height,
            col_width: 10.,
          },
          ~refractor_rows,
          ~measured,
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
        render(Id.Map.of_alist_exn([(id_a, 10)]), ());
        let after_render =
          render(Id.Map.of_alist_exn([(id_a, 10 + grown)]));
        set("probe", 100. +. float_of_int(grown) *. row_height);
        set("scroll", 300. +. anchored);
        set("connected", Js.bool(connected));
        after_render();
        get("scroll") -. 300.;
      },
    );
  };
};

let tests = (
  "RefractorShift",
  [
    test_case("a drawer opening above the locus counts its rows", `Quick, () =>
      check(int, "delta", 3, delta(~locus_row=3, [], [(id_a, 3)]))
    ),
    test_case("a drawer closing above the locus counts negatively", `Quick, () =>
      check(int, "delta", -2, delta(~locus_row=3, [(id_a, 2)], []))
    ),
    test_case(
      "a drawer growing or shrinking counts the difference", `Quick, () =>
      check(
        int,
        "delta",
        1,
        delta(
          ~locus_row=3,
          [(id_a, 2), (id_b, 4)],
          [(id_a, 5), (id_b, 2)],
        ),
      )
    ),
    test_case("drawers at or below the locus row are ignored", `Quick, () =>
      check(
        int,
        "delta",
        0,
        delta(~locus_row=2, [(id_b, 1)], [(id_b, 4), (id_c, 7)]),
      )
    ),
    test_case(
      "unchanged drawers and unmeasured ids contribute nothing", `Quick, () =>
      check(
        int,
        "delta",
        0,
        delta(
          ~locus_row=9,
          [(id_a, 2), (Id.mk_str("gone"), 1)],
          [(id_a, 2)],
        ),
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
          delta(~locus_row=5, [], [(id_d, 4)]),
        );
        check(
          int,
          "ends just above",
          4,
          delta(~locus_row=5, [], [(id_e, 4)]),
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
        [("focused probe", true), ("caret", false)],
        ~f=((locus, probe)) => {
          let scrolls = (msg, ~grown, ~anchored, expected) =>
            check(
              float(0.),
              locus ++ ", " ++ msg,
              expected,
              Page.scrolled_by({
                probe,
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
          grown: 4,
          anchored: 60.,
          connected: false,
        }),
      )
    ),
  ],
);
