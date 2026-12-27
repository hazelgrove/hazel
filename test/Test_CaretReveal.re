open Alcotest;
open Util;

/* Endpoints are given in viewport coordinates. */
let height = 500.;
let rh = 20.;
let delta = (~editor_top=0., ~scroll_top, row) => {
  let top = editor_top +. float_of_int(row) *. rh -. scroll_top;
  JsUtil.reveal_delta(~viewport=(0., height), ~element=(top, top +. rh));
};
let close = (name, want, got) => check(float(0.001), name, want, got);

let band = () => {
  /* rows 3 to 21 sit clear of both 50px margins at scroll 0 */
  close("inside the band", 0., delta(~scroll_top=0., 10));
  close("just inside at the bottom", 0., delta(~scroll_top=0., 21));
  /* row 30 spans 600 to 620: bring its bottom to 450 */
  close("below scrolls down", 170., delta(~scroll_top=0., 30));
  close("then sits at the margin", 0., delta(~scroll_top=170., 30));
  /* row 12 spans 240 to 260: at scroll 300 its top is at -60, so up to 50 */
  close("above scrolls up", -110., delta(~scroll_top=300., 12));
  close("then sits at the margin", 0., delta(~scroll_top=190., 12));
  close(
    "the editor's offset counts",
    0.,
    delta(~editor_top=200., ~scroll_top=200., 10),
  );
};

/* typing new lines at the bottom: each line scrolls by one row, and the
   caret's row keeps its place at the bottom margin */
let burst = () => {
  let scroll = ref(delta(~scroll_top=0., 22));
  for (row in 23 to 60) {
    let d = delta(~scroll_top=scroll^, row);
    close("one row per line", rh, d);
    scroll := scroll^ +. d;
  };
  let bottom = 60. *. rh +. rh -. scroll^;
  close("still at the margin", 450., bottom);
};

module Js = Js_of_ocaml.Js;

/* A code box that can start scrolling vertically within a pane. Only
   the animation itself should need the caret's transformed rect. */
let page: Js.Unsafe.any =
  Js.Unsafe.eval_string(
    {|(glide => {
      const view = (parentNode, name, height, overflowY) => Object.assign(
        new HTMLElement(), {parentNode, scrollHeight: 2000, clientHeight: height,
          classList: {contains: c => c === name}, overflowY,
          scrollTop: 0, scrollLeft: 0});
      const main = view(null, 'main', 500, 'auto');
      const box = view(main, 'code-scroll', 120, 'hidden');
      const code = view(box, 'code-container', 2000, 'visible');
      const caret = view(code, 'caret', 20, 'visible');
      caret.style = {top:'400px',height:'20px',left:'480px',width:'10px'};
      main.reads = 0;
      main.getBoundingClientRect = () => {
        ++main.reads;
        return {top:10, bottom:10+main.clientHeight};
      };
      box.getBoundingClientRect = () => ({left:0, right:560,
        top:10-main.scrollTop, bottom:10-main.scrollTop+box.clientHeight});
      box.querySelector = () => ({getBoundingClientRect: () => ({right:60})});
      code.getBoundingClientRect = () => ({left:60-box.scrollLeft,
        top:10-main.scrollTop-box.scrollTop});
      if (glide) {
        caret.getBoundingClientRect = () => ({
          top:code.getBoundingClientRect().top+parseFloat(caret.style.top),
          left:code.getBoundingClientRect().left+parseFloat(caret.style.left),
          height:20, width:10});
        caret.from = '';
        caret.plays = 0;
        caret.animate = frames => {
          caret.from = frames[0].transform;
          ++caret.plays;
        };
      }
      return {main, box, caret};
    })|},
  );

let on_page = (~glide=false, f) => {
  let p = Js.Unsafe.fun_call(page, [|Js.Unsafe.inject(Js.bool(glide))|]);
  let caret = Js.Unsafe.get(p, "caret");
  FakePage.with_props(
    FakePage.document(),
    [
      ("getElementById", Js.Unsafe.inject(Js.wrap_callback(_ => caret))),
      ("querySelector", Js.Unsafe.inject(Js.wrap_callback(_ => caret))),
    ],
    () =>
    FakePage.with_props(
      FakePage.window,
      [
        ("getComputedStyle", Js.Unsafe.eval_string("(el => el)")),
        ("innerHeight", Js.Unsafe.inject(800)),
      ],
      () =>
      f(Js.Unsafe.get(p, "main"), Js.Unsafe.get(p, "box"), caret)
    )
  );
};

let frame = () =>
  on_page((main, box, caret) => {
    CaretReveal.reveal();
    CaretReveal.reveal();
    check(int, "no read at render", 0, Js.Unsafe.get(main, "reads"));
    FakePage.layout();
    check(int, "one read before paint", 1, Js.Unsafe.get(main, "reads"));
    close("initially visible", 0., Js.Unsafe.get(main, "scrollTop"));
    close(
      "sticky numbers reduce the viewport",
      40.,
      Js.Unsafe.get(box, "scrollLeft"),
    );
    /* The origin stays fixed. A side panel shortens the viewport in a burst. */
    Js.Unsafe.set(main, "clientHeight", 300);
    let menu_top = ref(0.);
    AfterLayout.schedule(() => {
      menu_top := Js.Unsafe.get(main, "scrollTop");
      () => ();
    });
    CaretReveal.reveal();
    close("no synchronous scroll", 0., Js.Unsafe.get(main, "scrollTop"));
    FakePage.layout();
    close("shorter viewport", 150., Js.Unsafe.get(main, "scrollTop"));
    close("a menu scheduled earlier sees the scroll", 150., menu_top^);
    Js.Unsafe.set(box, "overflowY", Js.string("auto"));
    CaretReveal.reveal();
    FakePage.layout();
    close("nearer scroller", 312., Js.Unsafe.get(box, "scrollTop"));
    close("outer one stands still", 150., Js.Unsafe.get(main, "scrollTop"));
    Js.Unsafe.set(box, "overflowY", Js.string("hidden"));
    Js.Unsafe.set(main, "scrollHeight", 300);
    Js.Unsafe.set(Js.Unsafe.get(caret, "style"), "left", Js.string("60px"));
    /* A second editor draws a caret earlier in document order. */
    let other = Js.Unsafe.get(Js.Unsafe.fun_call(page, [||]), "caret");
    FakePage.with_props(
      FakePage.document(),
      [("getElementById", Js.Unsafe.inject(Js.wrap_callback(_ => other)))],
      () => {
        CaretReveal.reveal();
        FakePage.layout();
      },
    );
    close("horizontal only", 10., Js.Unsafe.get(box, "scrollLeft"));
    close("no vertical scroller", 150., Js.Unsafe.get(main, "scrollTop"));
  });

let glide = () => {
  /* A hidden page can request an entrance before the caret exists and
     a move when it does, with no layout in between. */
  Web.Animation.request([Web.Animation.Actions.move("caret")]);
  Web.Animation.go();
  on_page(
    ~glide=true,
    (_, _, caret) => {
      let from = () => Js.to_string(Js.Unsafe.get(caret, "from"));
      Web.Animation.request([Web.Animation.Actions.move("caret")]);
      Js.Unsafe.set(
        Js.Unsafe.get(caret, "style"),
        "top",
        Js.string("500px"),
      );
      CaretReveal.reveal();
      Web.Animation.go();
      let during_reads = ref(None);
      AfterLayout.schedule(() => {
        during_reads := Some(from());
        () => ();
      });
      FakePage.layout();
      /* The destination moved down 100px in the code. The viewport
         scrolled down 70px and right 40px before the glide began. */
      let (_, start) =
        Web.Animation.Keyframes.transform_translate(-30., 40.);
      check(string, "start at the old screen position", start, from());
      check(int, "one glide this frame", 1, Js.Unsafe.get(caret, "plays"));
      check(option(string), "play after reads", Some(""), during_reads^);
    },
  );
};

/* The scroll nearest the old one that fits the row inside both margins
   is its projection onto the interval of acceptable scroll positions.
   Change the destination and available height after requesting a reveal. */
let law =
  QuickAndSlow.law(
    ~quick=20,
    ~count=400,
    "use the last row and height of every frame",
    QCheck.(
      list_size(Gen.int_range(2, 12), pair(int_bound(65), int_bound(30)))
    ),
    frames =>
    on_page((main, _, caret) =>
      List.for_all(
        frames,
        ~f=((row, size)) => {
          let before: float = Js.Unsafe.get(main, "scrollTop");
          let top = 100. +. float_of_int(row) *. rh;
          let h = 120. +. 10. *. float_of_int(size);
          let first = top +. rh -. 0.9 *. h;
          let last = top -. 0.1 *. h;
          let expected = Float.max(first, Float.min(last, before));
          CaretReveal.reveal();
          Js.Unsafe.set(
            Js.Unsafe.get(caret, "style"),
            "top",
            Js.string(sprintf("%fpx", top)),
          );
          Js.Unsafe.set(main, "clientHeight", h);
          CaretReveal.reveal();
          let queued: float = Js.Unsafe.get(main, "scrollTop");
          FakePage.layout();
          let after: float = Js.Unsafe.get(main, "scrollTop");
          Float.(queued == before && abs(after - expected) < 0.001)
          || QCheck.Test.fail_reportf(
               "top %.0f, height %.0f, scroll %.2f to %.2f to %.2f, expected %.2f",
               top,
               h,
               before,
               queued,
               after,
               expected,
             );
        },
      )
    )
  );

let tests = (
  "CaretReveal",
  [
    test_case("the margin band", `Quick, band),
    test_case("a burst of new lines", `Quick, burst),
    test_case("a reveal before paint, after layout", `Quick, frame),
    test_case("glide to the revealed position", `Quick, glide),
  ]
  @ law,
);
