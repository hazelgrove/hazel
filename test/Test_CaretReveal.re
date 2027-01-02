open Alcotest;
open Util;

/* Endpoints are given in viewport coordinates. */
let height = 500.;
let rh = 20.;
let delta = (~mode=JsUtil.WithMargin, ~editor_top=0., ~scroll_top, row) => {
  let top = editor_top +. float_of_int(row) *. rh -. scroll_top;
  JsUtil.reveal_delta(
    mode,
    ~viewport=(0., height),
    ~element=(top, top +. rh),
  );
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
   caret's row keeps its place at the bottom edge */
let burst = () => {
  let delta = delta(~mode=JsUtil.Minimal);
  let scroll = ref(delta(~scroll_top=0., 24));
  for (row in 25 to 60) {
    let d = delta(~scroll_top=scroll^, row);
    close("one row per line", rh, d);
    scroll := scroll^ +. d;
  };
  let bottom = 60. *. rh +. rh -. scroll^;
  close("still at the edge", height, bottom);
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
      main.addEventListener=()=>{};
      const box = view(main, 'code-scroll', 120, 'hidden');
      const code = view(box, 'code-container', 2000, 'visible');
      const caret = view(code, 'caret', 20, 'visible');
      caret.style = {top:'400px',height:'20px',left:'480px',width:'10px'};
      const sample = view(box, 'sample', 20, 'visible');
      let left = 0;
      Object.defineProperty(box, "scrollLeft", {get:()=>left, set:x=>left=Math.max(0,x)});
      box.sampleX=800;
      sample.getBoundingClientRect = () => ({left:box.sampleX-left,right:box.sampleX-left+30});
      box.focused=false;
      const probe = {focus(){box.focused = true}};
      const query = s => {
        if (s.includes("indicated-sample"))
          return !s.includes(":focus") || box.focused ? sample : null;
        if (s.includes("cull-scope")) return code;
        if (s.includes("caret")) return caret;
        return box.probeId && s === ".code-editor.selected [id='" + box.probeId + "']"
          ? probe : null;
      };
      main.reads = 0;
      main.getBoundingClientRect = () => {
        ++main.reads;
        return {top:10, bottom:10+main.clientHeight, height:main.clientHeight};
      };
      box.getBoundingClientRect = () => ({left:0, right:560,
        top:10-main.scrollTop, bottom:10-main.scrollTop+box.clientHeight});
      box.querySelector = () => ({getBoundingClientRect: () => ({right:60})});
      code.getBoundingClientRect = () => ({left:60-box.scrollLeft,
        top:10+(main.inset||0)-main.scrollTop-box.scrollTop});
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
      return {main, box, caret, query};
    })|},
  );

let with_elements = (~glide, f) => {
  let p = Js.Unsafe.fun_call(page, [|Js.Unsafe.inject(Js.bool(glide))|]);
  let caret = Js.Unsafe.get(p, "caret");
  FakePage.with_props(
    FakePage.document(),
    [
      (
        "getElementById",
        Js.Unsafe.inject(
          Js.wrap_callback(id =>
            switch (Js.to_string(id)) {
            | "main" => Js.Unsafe.get(p, "main")
            | "caret" => caret
            | _ => Js.Unsafe.inject(Js.null)
            }
          ),
        ),
      ),
      ("querySelector", Js.Unsafe.get(p, "query")),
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

/* Pending focus belongs to a particular page, even when an earlier test
   ended before the next render. */
let on_page = (~glide=false, f) => {
  let clear = () => Haz3lcore.FocusEffect.scheduled := None;
  clear();
  Exn.protect(~f=() => with_elements(~glide, f), ~finally=clear);
};

/* Give the real display hook one small editor. The page, independently,
   decides the size, scroll offset and position of what it draws. */
let editor =
  lazy(
    Haz3lcore.Editor.Model.mk(
      ~root=Exp,
      Haz3lcore.Parser.to_zipper(~root=Exp, "1") |> Option.value_exn,
    )
  );

let render =
    (
      ~row_height=rh,
      ~reveal=?,
      ~restore=?,
      ~animate=false,
      ~follow_rows=((), ()) => (),
      key,
    ) =>
  Web.EditorLayout.after_display(
    ~editor_key=key,
    ~font_metrics=
      Web.FontMetrics.{
        row_height,
        col_width: 10.,
      },
    ~cells=[],
    ~editor=Lazy.force(editor),
    ~reveal,
    ~restore=
      Option.map(restore, ~f=(top, ()) => JsUtil.set_main_scroll_top(top)),
    ~animate,
    ~follow_rows,
  );

/* A request is for the cell which issued it, even if two cells share ids. */
let switch_cells = request =>
  on_page((main, box, _) => {
    Js.Unsafe.set(main, "scrollTop", 97.);
    Js.Unsafe.set(box, "scrollLeft", 14.);
    request("first");
    render("second");
    FakePage.layout();
    close(
      "vertical position of second cell",
      97.,
      Js.Unsafe.get(main, "scrollTop"),
    );
    close(
      "horizontal position of second cell",
      14.,
      Js.Unsafe.get(box, "scrollLeft"),
    );
  });

let issue_sample = key => {
  SampleAnchor.capture();
  render(key);
};

/* A second render may supersede a request or just update the same page. */
let requests_in_one_cell = () =>
  on_page((main, _, _) => {
    render(~restore=78., "here");
    render(~restore=97., "here");
    render("here");
    FakePage.layout();
    close(
      "last restore survives a redraw",
      97.,
      Js.Unsafe.get(main, "scrollTop"),
    );
    render(~restore=300., "here");
    render(~reveal=Minimal, "here");
    FakePage.layout();
    close(
      "typing supersedes restore",
      97.,
      Js.Unsafe.get(main, "scrollTop"),
    );
  });

/* A focused probe can move from the far right to the start of its
   drawer. Reveal it only when clipped, at the position it has at layout. */
let focus_in_drawer = () =>
  on_page((main, box, _) => {
    let scroll = (): float => Js.Unsafe.get(box, "scrollLeft");
    Js.Unsafe.set(main, "scrollTop", 97.);
    Js.Unsafe.set(box, "scrollLeft", 100.);
    let focus = x => {
      let id = Haz3lcore.Id.mk();
      Js.Unsafe.set(box, "probeId", Js.string(Haz3lcore.Id.cls(id)));
      Haz3lcore.FocusEffect.schedule(id);
      render("drawer");
      Js.Unsafe.set(box, "sampleX", x);
      FakePage.layout();
      close("leave page still", 97., Js.Unsafe.get(main, "scrollTop"));
    };
    focus(170.);
    close("already visible beside line numbers", 100., scroll());
    focus(76.);
    close("visible in the drawer", 0., scroll());
    focus(800.);
    close("back on the line", 320., scroll());
    Js.Unsafe.set(box, "scrollLeft", 100.);
    render("drawer");
    FakePage.layout();
    close("only when focus moved", 100., scroll());
  });

/* Undo and redo can move the sample without giving focus to a new node. */
let undo_drawer = () => {
  open Test_Undo;
  let inline = with_probe();
  let drawer = apply(inline, probe_local(inline, ToggleDrawerMode));
  on_page((_, box, _) => {
    Js.Unsafe.set(box, "focused", Js._true);
    Js.Unsafe.set(box, "scrollLeft", 100.);
    let scroll = (): float => Js.Unsafe.get(box, "scrollLeft");
    let follow = (state, action, x, expected) => {
      let m = apply(state, action);
      let before = scroll();
      render("drawer");
      Js.Unsafe.set(box, "sampleX", x);
      close("wait for layout", before, scroll());
      FakePage.layout();
      close("restored sample visible", expected, scroll());
      m;
    };
    let undone = follow(drawer, undo, 800., 320.);
    check(string, "inline", probe_model(inline), probe_model(undone));
    let redone = follow(undone, redo, 76., 0.);
    check(string, "drawer", probe_model(drawer), probe_model(redone));
    Js.Unsafe.set(box, "scrollLeft", 100.);
    render("drawer");
    FakePage.layout();
    close("leave a later manual scroll alone", 100., scroll());
  });
};

let switch_glide = () =>
  on_page(
    ~glide=true,
    (_, _, caret) => {
      Web.Animation.request([Web.Animation.Actions.move("caret")]);
      render(~animate=true, "first");
      render(~animate=true, "second");
      FakePage.layout();
      check(
        int,
        "a new editor owns no previous glide",
        0,
        Js.Unsafe.get(caret, "plays"),
      );
    },
  );

let disable_glide = () =>
  on_page(
    ~glide=true,
    (main, _, caret) => {
      let plays = (): int => Js.Unsafe.get(caret, "plays");
      Web.Animation.request([Web.Animation.Actions.move("caret")]);
      render(~restore=97., ~animate=true, "here");
      render(~animate=false, "here");
      FakePage.layout();
      check(
        int,
        "disabling animation drops a queued glide for the same editor",
        0,
        plays(),
      );
      close(
        "disabling animation keeps a pending scroll for the same editor",
        97.,
        Js.Unsafe.get(main, "scrollTop"),
      );
      /* Re-enabling animation in the same frame must not revive a dropped glide. */
      Web.Animation.request([Web.Animation.Actions.move("caret")]);
      render(~animate=true, "here");
      render(~animate=false, "here");
      render(~animate=true, "here");
      FakePage.layout();
      check(
        int,
        "re-enabling animation does not replay a dropped glide",
        0,
        plays(),
      );
      /* Switching editors with animation off still drops the previous editor's glide. */
      Web.Animation.request([Web.Animation.Actions.move("caret")]);
      render(~animate=true, "first");
      render(~animate=false, "second");
      FakePage.layout();
      check(
        int,
        "switching editors with animation off drops the old glide",
        0,
        plays(),
      );
      /* A redraw of the same editor with animation still on preserves the glide. */
      Web.Animation.request([Web.Animation.Actions.move("caret")]);
      render(~animate=true, "here");
      render(~animate=true, "here");
      FakePage.layout();
      check(
        int,
        "redrawing the same editor with animation on keeps its glide",
        1,
        plays(),
      );
    },
  );

/* The viewport reader and another client see the same laid-out pane. */
let viewport = () =>
  on_page((main, _, _) => {
    let geometry = ref(None);
    let bottom = ref(0.);
    let updates = ref([]);
    let follow_rows = name => {
      let g = JsUtil.code_viewport_geometry();
      () => {
        updates := [name, ...updates^];
        geometry := g;
      };
    };
    render(~follow_rows=() => follow_rows("old cell"), "first");
    render(~follow_rows=() => follow_rows("before zoom"), "second");
    render(~follow_rows=() => follow_rows("shown"), "second");
    AfterLayout.schedule(() => {
      let pane = AfterLayout.bounds(Js.Unsafe.coerce(main));
      let y: float = Js.Unsafe.get(pane, "bottom");
      () => bottom := y;
    });
    check(int, "no early pane read", 0, Js.Unsafe.get(main, "reads"));
    /* Row zero starts below the pane top. Clamping the displayed scroll
       must not discard this offset for the first scroll event. */
    Js.Unsafe.set(main, "inset", 150.);
    Js.Unsafe.set(main, "scrollTop", 120.);
    Js.Unsafe.set(main, "clientHeight", 300);
    FakePage.layout();
    check(
      option(pair(float(0.), float(0.))),
      "viewport relative to the code",
      Some((0., 300.)),
      geometry^,
    );
    check(
      list(string),
      "only the rows of the displayed page",
      ["shown"],
      updates^,
    );
    close("other client sees new bottom", 310., bottom^);
    check(
      int,
      "one rectangle for both clients",
      1,
      Js.Unsafe.get(main, "reads"),
    );
    let scroll = () =>
      JsUtil.code_viewport_geometry(~scrolled=Js.Unsafe.coerce(main), ());
    Js.Unsafe.set(main, "scrollTop", 215.);
    check(
      option(pair(float(0.), float(0.))),
      "scroll uses the previous origin",
      Some((65., 300.)),
      scroll(),
    );
    Js.Unsafe.set(main, "clientHeight", 800);
    check(
      option(pair(float(0.), float(0.))),
      "scroll into a taller pane before the next layout pass",
      Some((65., 800.)),
      scroll(),
    );
    check(int, "scroll reads no rectangle", 1, Js.Unsafe.get(main, "reads"));
    Js.Unsafe.set(main, "inset", 40.);
    Js.Unsafe.set(main, "clientHeight", 240);
    check(
      option(pair(float(0.), float(0.))),
      "a changed pane is remeasured",
      Some((175., 240.)),
      JsUtil.code_viewport_geometry(),
    );
    check(int, "one fresh rectangle", 2, Js.Unsafe.get(main, "reads"));
    Js.Unsafe.set(main, "scrollTop", 300.);
    check(
      option(pair(float(0.), float(0.))),
      "new origin on the next scroll",
      Some((260., 240.)),
      scroll(),
    );
  });

/* A width resize or growth above the code without a model update must not
   leave the next scroll computing visible rows from a stale origin. */
let viewport_resize = () =>
  on_page((main, _, _) => {
    let reads = (): int => Js.Unsafe.get(main, "reads");
    let scroll = () =>
      JsUtil.code_viewport_geometry(~scrolled=Js.Unsafe.coerce(main), ());
    Js.Unsafe.set(main, "clientWidth", 800);
    Js.Unsafe.set(main, "clientHeight", 300);
    Js.Unsafe.set(main, "scrollHeight", 2000);
    Js.Unsafe.set(main, "inset", 150.);
    Js.Unsafe.set(main, "scrollTop", 120.);
    render(
      ~follow_rows=
        () => {
          ignore(JsUtil.code_viewport_geometry());
          () => ();
        },
      "here",
    );
    FakePage.layout();
    check(int, "initial layout reads once", 1, reads());
    Js.Unsafe.set(main, "scrollTop", 215.);
    check(
      option(pair(float(0.), float(0.))),
      "ordinary scroll reuses the cached origin",
      Some((65., 300.)),
      scroll(),
    );
    check(int, "ordinary scroll reads no rectangle", 1, reads());
    /* Narrowing the pane wraps content above the code without a model update;
       the next scroll remeasures the origin and subsequent scrolls reuse it. */
    Js.Unsafe.set(main, "clientWidth", 500);
    Js.Unsafe.set(main, "scrollHeight", 2100);
    Js.Unsafe.set(main, "inset", 250.);
    Js.Unsafe.set(main, "scrollTop", 300.);
    check(
      option(pair(float(0.), float(0.))),
      "scroll after a narrowing resize sees the new origin",
      Some((50., 300.)),
      scroll(),
    );
    check(int, "narrowing resize remeasures once", 2, reads());
    Js.Unsafe.set(main, "scrollTop", 340.);
    check(
      option(pair(float(0.), float(0.))),
      "ordinary scroll at the new width reuses the origin",
      Some((90., 300.)),
      scroll(),
    );
    check(
      int,
      "ordinary scroll at the new width reads no rectangle",
      2,
      reads(),
    );
    /* Width change alone (even if scrollHeight stays the same) remeasures. */
    Js.Unsafe.set(main, "clientWidth", 600);
    Js.Unsafe.set(main, "inset", 220.);
    Js.Unsafe.set(main, "scrollTop", 300.);
    check(
      option(pair(float(0.), float(0.))),
      "width change alone refreshes the origin on scroll",
      Some((80., 300.)),
      scroll(),
    );
    check(int, "width change remeasures once", 3, reads());
    /* Content above the code growing without a pane resize changes
       scrollHeight and remeasures on the next scroll. */
    Js.Unsafe.set(main, "scrollHeight", 2200);
    Js.Unsafe.set(main, "inset", 350.);
    Js.Unsafe.set(main, "scrollTop", 400.);
    check(
      option(pair(float(0.), float(0.))),
      "scroll after content above grows sees the new origin",
      Some((50., 300.)),
      scroll(),
    );
    check(int, "growth above remeasures once", 4, reads());
    Js.Unsafe.set(main, "scrollTop", 440.);
    check(
      option(pair(float(0.), float(0.))),
      "ordinary scroll after growth reuses the new origin",
      Some((90., 300.)),
      scroll(),
    );
    check(int, "ordinary scroll after growth reads no rectangle", 4, reads());
  });

let visible_above_shadow = () =>
  on_page((main, _, caret) => {
    let style = Js.Unsafe.get(caret, "style");
    Js.Unsafe.set(style, "top", Js.string("465px"));
    Js.Unsafe.set(style, "height", Js.string("36.4px"));
    render(~row_height=35., ~reveal=Minimal, "here");
    FakePage.layout();
    close(
      "the shadow alone cannot scroll",
      0.,
      Js.Unsafe.get(main, "scrollTop"),
    );
  });

let frame = () =>
  on_page((main, box, caret) => {
    render(~reveal=WithMargin, "here");
    render(~reveal=Minimal, "here");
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
    render(~reveal=WithMargin, "here");
    close("no synchronous scroll", 0., Js.Unsafe.get(main, "scrollTop"));
    FakePage.layout();
    close("shorter viewport", 150., Js.Unsafe.get(main, "scrollTop"));
    close("a menu scheduled earlier sees the scroll", 150., menu_top^);
    Js.Unsafe.set(box, "overflowY", Js.string("auto"));
    render(~reveal=WithMargin, "here");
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
      [
        (
          "getElementById",
          Js.Unsafe.inject(
            Js.wrap_callback(id =>
              String.equal(Js.to_string(id), "caret")
                ? other : Js.Unsafe.inject(Js.null)
            ),
          ),
        ),
      ],
      () => {
        render(~reveal=WithMargin, "here");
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
  render(~animate=true, "here");
  on_page(
    ~glide=true,
    (_, _, caret) => {
      let from = () => Js.to_string(Js.Unsafe.get(caret, "from"));
      Web.Animation.request([Web.Animation.Actions.move("caret")]);
      /* Two requests for the same caret in a single update batch. */
      Web.Animation.request([Web.Animation.Actions.move("caret")]);
      Js.Unsafe.set(
        Js.Unsafe.get(caret, "style"),
        "top",
        Js.string("500px"),
      );
      render(~reveal=WithMargin, ~animate=true, "here");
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

/* A key can be followed by more renders before paint. The browser decides
   the pane and font sizes after the requests have already been made. */
let histories =
  QCheck.(
    list_size(
      Gen.int_range(2, 12),
      quad(
        int_bound(65),
        oneof_weighted([
          (3, int_range(120, 420)),
          (1, int_range(10, 34)),
        ]),
        int_range(48, 108),
        pair(bool, bool),
      ),
    )
    |> set_shrink(Shrink.list)
  );

type frame_scroll = {
  top: float,
  height: float,
  pane: float,
  before: float,
  after: float,
};

/* Typing on a fully visible row does not scroll. */
let stays_put = ({ before, after, top, height, pane }: frame_scroll) =>
  Float.(
    top < before || top + height > before + pane || equal(before, after)
  );

/* The whole row is visible after the reveal. */
let visible = ({ after, top, height, pane, _ }: frame_scroll) =>
  Float.(after <= top && top + height <= after + pane);

/* Any smaller motion would cut off the edge we just brought into view. */
let minimal = ({ before, after, top, height, pane }: frame_scroll) =>
  Float.(
    equal(before, after)
    || after < before
    && equal(top, after)
    || after > before
    && equal(top + height, after + pane)
  );

/* A jump leaves a tenth of the pane at each end, or shares the spare space. */
let jump_room = ({ before, after, top, height, pane }: frame_scroll) => {
  let above = top -. after;
  let below = after +. pane -. top -. height;
  let margin = pane /. 10.;
  Float.(
    pane - height < 2. * margin
      ? abs(above - below) < 0.001
      : min(above, below)
        + 0.001 >= margin
        && (
          equal(before, after)
          || abs((after < before ? above : below) - margin) < 0.001
        )
  );
};

/* Neither render may read the old size. Measure exactly once at layout. */
let draw = (main, caret, ~pane, ~top, ~height, ~again, ~jump) => {
  let reads = (): int => Js.Unsafe.get(main, "reads");
  let scroll = (): float => Js.Unsafe.get(main, "scrollTop");
  let n = reads();
  let before = scroll();
  let reveal = jump ? JsUtil.WithMargin : Minimal;
  render(~row_height=height, ~reveal=again ? Minimal : reveal, "here");
  render(~row_height=height, ~reveal=?again ? Some(reveal) : None, "here");
  let untouched = reads() == n && Float.equal(scroll(), before);
  let px = v => Js.string(sprintf("%fpx", v));
  let style = Js.Unsafe.get(caret, "style");
  Js.Unsafe.set(style, "top", px(top));
  Js.Unsafe.set(style, "height", px(height));
  Js.Unsafe.set(main, "clientHeight", pane);
  FakePage.layout();
  if (!untouched || reads() != n + 1) {
    QCheck.Test.fail_reportf(
      "one read after layout, observed %d reads, early change %b",
      reads() - n,
      !untouched,
    );
  };
  (before, scroll());
};

/* Every frame reveals its final row, at the new font and pane size. */
let follows_row = (main, caret, (row, h, quarters, (again, jump))) => {
  let pane = float_of_int(h);
  let height = float_of_int(quarters) /. 4.;
  let top = 100. +. float_of_int(row) *. height;
  let (before, after) =
    draw(main, caret, ~pane, ~top, ~height, ~again, ~jump);
  let delta =
    JsUtil.reveal_delta(
      jump ? WithMargin : Minimal,
      ~viewport=(before, before +. pane),
      ~element=(top, top +. height),
    );
  let scroll = {
    top,
    height,
    pane,
    before,
    after: before +. delta,
  };
  let require = (name, holds) =>
    holds
    || QCheck.Test.fail_reportf(
         "%s: row %d at %.2fpx, pane %.0f, scroll %.2f to %.2f",
         name,
         row,
         height,
         pane,
         before,
         after,
       );
  let landed = Float.(abs(after - scroll.after) < 0.001);
  let edge = !jump && Float.(height <= pane && abs(delta) <= 1.);
  require(
    "frame follows request",
    edge ? Float.equal(before, after) : landed,
  )
  && (
    if (Float.(height > pane)) {
      require("tall row starts at the top", Float.equal(scroll.after, top));
    } else if (jump) {
      require("jump room", jump_room(scroll));
    } else {
      require("stays put", stays_put(scroll))
      && require("visible", visible(scroll))
      && require("minimal", minimal(scroll));
    }
  );
};

let one_pixel = () =>
  on_page((main, _, caret) => {
    Js.Unsafe.set(main, "scrollTop", 101.);
    let scroll = (~top, ~jump) =>
      draw(main, caret, ~pane=100., ~top, ~height=20., ~again=false, ~jump)
      |> snd;
    close("one pixel above", 101., scroll(~top=100., ~jump=false));
    close("one pixel below", 101., scroll(~top=182., ~jump=false));
    close(
      "full correction beyond tolerance",
      103.,
      scroll(~top=183., ~jump=false),
    );
    close("one pixel of jump margin", 102., scroll(~top=112., ~jump=true));
  });

let law =
  QuickAndSlow.law(
    ~quick=20,
    ~count=400,
    "one measurement reveals the last row of each frame",
    histories,
    frames =>
    on_page((main, _, caret) =>
      List.for_all(frames, ~f=follows_row(main, caret))
    )
  );

module Glide_law = {
  let steps =
    QCheck.(list_size(Gen.int_range(1, 10), triple(bool, bool, bool)));

  /* Whether the last rendered editor still owns an enabled glide request. */
  let expected_plays = steps => {
    let rec last_owner = (owner, pending) =>
      fun
      | [] => pending ? 1 : 0
      | [(is_second, request_move, animate), ...rest] => {
          let switched =
            Option.exists(owner, ~f=prev => !Bool.equal(prev, is_second));
          let pending =
            if (!animate) {
              false;
            } else if (request_move) {
              true;
            } else if (switched) {
              false;
            } else {
              pending;
            };
          last_owner(Some(is_second), pending, rest);
        };
    last_owner(None, false, steps);
  };

  /* A glide plays on layout iff a move was queued with animation on and
     neither an editor switch nor turning animation off cancelled it. */
  let glide_matches_final_editor = steps =>
    on_page(
      ~glide=true,
      (_, _, caret) => {
        List.iter(
          steps,
          ~f=((is_second, request_move, animate)) => {
            if (request_move) {
              Web.Animation.request([Web.Animation.Actions.move("caret")]);
            };
            render(~animate, is_second ? "second" : "first");
          },
        );
        FakePage.layout();
        let got: int = Js.Unsafe.get(caret, "plays");
        let want = expected_plays(steps);
        got == want
        || QCheck.Test.fail_reportf(
             "glide_matches_final_editor: expected %d plays, got %d",
             want,
             got,
           );
      },
    );

  let law =
    QuickAndSlow.law(
      ~quick=20,
      ~count=200,
      "glide plays iff queued and still allowed for the final editor",
      steps,
      glide_matches_final_editor,
    );
};

module Viewport_law = {
  type step =
    | Scroll(int)
    | Resize_width(int, int, int, int)
    | Grow_above(int, int)
    | Taller_before_layout(int)
    | Render(int, int);

  let step_gen =
    QCheck.Gen.(
      oneof([
        map(s => Scroll(s), int_range(0, 900)),
        map(
          ((w, h, inset, sh)) => Resize_width(w, h, inset, sh),
          quad(
            int_range(300, 1000),
            int_range(200, 700),
            int_range(0, 400),
            int_range(1600, 2600),
          ),
        ),
        map(
          ((inset, sh)) => Grow_above(inset, sh),
          pair(int_range(0, 400), int_range(1600, 2600)),
        ),
        map(h => Taller_before_layout(h), int_range(200, 800)),
        map(
          ((inset, h)) => Render(inset, h),
          pair(int_range(0, 400), int_range(200, 700)),
        ),
      ])
    );

  let show_step =
    fun
    | Scroll(s) => sprintf("Scroll(%d)", s)
    | Resize_width(w, h, inset, sh) =>
      sprintf("Resize_width(w=%d, h=%d, inset=%d, sh=%d)", w, h, inset, sh)
    | Grow_above(inset, sh) =>
      sprintf("Grow_above(inset=%d, sh=%d)", inset, sh)
    | Taller_before_layout(h) => sprintf("Taller_before_layout(h=%d)", h)
    | Render(inset, h) => sprintf("Render(inset=%d, h=%d)", inset, h);

  let steps =
    QCheck.(
      make(
        ~print=Print.list(show_step),
        ~shrink=Shrink.list(~shrink=Shrink.nil),
        Gen.list_size(Gen.int_range(2, 12), step_gen),
      )
    );

  /* A scroll reports the pane's live height and its top relative to the code. */
  let viewport_matches_page = (~scroll_top, ~inset, ~height, got) => {
    let want_top = Float.max(0., scroll_top -. inset);
    let want_height = float_of_int(height);
    switch (got) {
    | Some((t1, h1))
        when
          Float.(abs(t1 - want_top) < 0.001 && abs(h1 - want_height) < 0.001) =>
      true
    | Some((t, h)) =>
      QCheck.Test.fail_reportf(
        "viewport_matches_page: scrollTop=%.0f inset=%.0f height=%d, expected (%.1f, %.1f), got Some(%.1f, %.1f)",
        scroll_top,
        inset,
        height,
        want_top,
        want_height,
        t,
        h,
      )
    | None =>
      QCheck.Test.fail_reportf(
        "viewport_matches_page: scrollTop=%.0f inset=%.0f height=%d, got None",
        scroll_top,
        inset,
        height,
      )
    };
  };

  /* An ordinary scroll reads no bounding rectangle. */
  let ordinary_scroll_reads_no_bounds = (~before, ~after) =>
    before == after
    || QCheck.Test.fail_reportf(
         "ordinary_scroll_reads_no_bounds: reads rose from %d to %d",
         before,
         after,
       );

  let run = steps =>
    on_page((main, _, _) => {
      let reads = (): int => Js.Unsafe.get(main, "reads");
      let scroll = () =>
        JsUtil.code_viewport_geometry(~scrolled=Js.Unsafe.coerce(main), ());
      let width = ref(800);
      let height = ref(300);
      let inset = ref(150.);
      let scroll_height = ref(2000);
      let scroll_top = ref(120.);
      let sync = () => {
        Js.Unsafe.set(main, "clientWidth", width^);
        Js.Unsafe.set(main, "clientHeight", height^);
        Js.Unsafe.set(main, "scrollHeight", scroll_height^);
        Js.Unsafe.set(main, "inset", inset^);
        Js.Unsafe.set(main, "scrollTop", scroll_top^);
      };
      sync();
      render(
        ~follow_rows=
          () => {
            ignore(JsUtil.code_viewport_geometry());
            () => ();
          },
        "here",
      );
      FakePage.layout();
      List.for_all(steps, ~f=step =>
        switch (step) {
        | Scroll(s) =>
          scroll_top := float_of_int(s);
          sync();
          let before = reads();
          let got = scroll();
          ordinary_scroll_reads_no_bounds(~before, ~after=reads())
          && viewport_matches_page(
               ~scroll_top=scroll_top^,
               ~inset=inset^,
               ~height=height^,
               got,
             );
        | Resize_width(w, h, i, sh) =>
          let w = w == width^ ? w + 1 : w;
          width := w;
          height := h;
          inset := float_of_int(i);
          scroll_height := sh;
          sync();
          let got = scroll();
          viewport_matches_page(
            ~scroll_top=scroll_top^,
            ~inset=inset^,
            ~height=height^,
            got,
          );
        | Grow_above(i, sh) =>
          let sh = sh == scroll_height^ ? sh + 1 : sh;
          inset := float_of_int(i);
          scroll_height := sh;
          sync();
          let got = scroll();
          viewport_matches_page(
            ~scroll_top=scroll_top^,
            ~inset=inset^,
            ~height=height^,
            got,
          );
        | Taller_before_layout(h) =>
          height := h;
          sync();
          let before = reads();
          let got = scroll();
          ordinary_scroll_reads_no_bounds(~before, ~after=reads())
          && viewport_matches_page(
               ~scroll_top=scroll_top^,
               ~inset=inset^,
               ~height=height^,
               got,
             );
        | Render(i, h) =>
          inset := float_of_int(i);
          height := h;
          sync();
          render(
            ~follow_rows=
              () => {
                ignore(JsUtil.code_viewport_geometry());
                () => ();
              },
            "here",
          );
          FakePage.layout();
          let before = reads();
          let got = scroll();
          ordinary_scroll_reads_no_bounds(~before, ~after=reads())
          && viewport_matches_page(
               ~scroll_top=scroll_top^,
               ~inset=inset^,
               ~height=height^,
               got,
             );
        }
      );
    });

  let law =
    QuickAndSlow.law(
      ~quick=20,
      ~count=200,
      "scrolled viewport matches live geometry without extra bounds reads",
      steps,
      run,
    );
};

module Breadcrumbs = {
  let show = (page: Web.Page.Model.t, ~index=(-1), call_stack) => {
    let r = Haz3lcore.Refractors.init;
    Web.SampleFocusBar.view(
      ~globals={
        ...page.globals,
        inject_global: _ => Ui_effect.Ignore,
      },
      ~refractors={
        ...r,
        sample_focus: {
          ...r.sample_focus,
          call_stack,
          index,
        },
      },
      ~info_map=Haz3lcore.Id.Map.empty,
      ~indicated_id=None,
    );
  };

  let with_bar = (test, ()) => {
    let page = Test_Undo.mk_model().current;
    let bar =
      Js.Unsafe.eval_string(
        {|({getBoundingClientRect(){return {width:this.width,height:32}}})|},
      );
    let resize = width => {
      Js.Unsafe.set(bar, "width", width);
      FakePage.layout(~resized=[bar], ());
    };
    Exn.protect(
      ~f=
        () =>
          FakePage.with_props(
            FakePage.document(),
            [
              (
                "getElementById",
                Js.Unsafe.inject(Js.wrap_callback(_ => bar)),
              ),
            ],
            () => {
              JsUtil.setup_focus_bar_scroll_compensation();
              test(page, resize);
            },
          ),
      ~finally=
        () => {
          show(page, []) |> ignore;
          JsUtil.setup_focus_bar_scroll_compensation();
        },
    );
  };

  /* A changed width alone requests one redraw, even with unchanged rows. */
  let resize_once =
    with_bar((page, resize) => {
      resize(900);
      show(page, Test_Undo.call_stack) |> ignore;
      resize(540);
      switch (Web.Page.View.follow_rows(page)) {
      | Some(Globals(Redraw)) => ()
      | _ => fail("a changed width must redraw the call path")
      };
      show(page, Test_Undo.call_stack) |> ignore;
      resize(540);
      check(
        bool,
        "no further action",
        true,
        Option.is_none(Web.Page.View.follow_rows(page)),
      );
    });

  /* Narrowing a stack preserves exactly the selected call. */
  let keeps_focus = (page, width, n, index) => {
    let frame = List.hd_exn(Test_Undo.call_stack);
    let name = i => "function" ++ Int.to_string(i);
    let stack =
      List.init(n, ~f=i =>
        {
          ...frame,
          name: Some(name(n - i - 1)),
        }
      );
    open Virtual_dom_test_helpers.Node_helpers;
    let node = unsafe_convert_exn(show(page, ~index, stack));
    let entries = selector =>
      node |> select(~selector) |> List.map(~f=inner_text);
    check(
      list(string),
      "focused call at " ++ Int.to_string(width),
      [name(index)],
      entries(".breadcrumb-entry.focused"),
    );
    if (width <= 200) {
      check(
        list(string),
        "sole call in a narrow bar",
        [name(index)],
        entries(".breadcrumb-entry"),
      );
    };
  };

  let windows =
    with_bar((page, resize) =>
      List.iter(
        [85, 200, 400, 540, 900],
        ~f=width => {
          resize(width);
          for (n in 1 to 5) {
            for (index in 0 to n - 1) {
              keeps_focus(page, width, n, index);
            };
          };
          keeps_focus(page, width, 1000, 501);
        },
      )
    );
};

let action_scroll = () => {
  open Web;
  open Haz3lcore;
  let request = (input, action) => {
    let z = Test_TabDispatch.padding_zipper(input);
    let settings = Settings.Model.init;
    let statics = Test_Editing.statics_of(~settings=settings.core, z);
    let model =
      CodeWithStatics.Model.mk(~statics, Editor.Model.mk(~root=Exp, z));
    CodeEditable.Update.update(~settings, action, model).scroll;
  };
  let expect = (label, want, got) =>
    check(
      string,
      label,
      Updated.show_scroll(want),
      Updated.show_scroll(got),
    );
  expect("Tab to a problem", Jump, request("¦1 + missing", TAB));
  expect("Tab to complete", Always, request("(¦", TAB));
  expect(
    "extend to the end",
    Jump,
    request("¦12", Perform(Select(Resize(End)))),
  );
  expect(
    "extend locally",
    Always,
    request("¦12", Perform(Select(Resize(Local(Right, ByChar))))),
  );
  let frame = List.hd_exn(Test_Undo.call_stack);
  expect(
    "step into a probe",
    Jump,
    request("¦1", Perform(Probe(StepInto(Test_Undo.call_stack, frame)))),
  );
  List.iter(
    [Updated.Never, IfCaretVisible, Always, Jump],
    ~f=r => {
      expect("first jump", Jump, Updated.merge_scroll(Jump, r));
      expect("second jump", Jump, Updated.merge_scroll(r, Jump));
    },
  );
};

let tests = (
  "CaretReveal",
  [
    test_case(
      "refit the call path when the bar narrows",
      `Quick,
      Breadcrumbs.resize_once,
    ),
    test_case(
      "keep the chosen call in each window",
      `Quick,
      Breadcrumbs.windows,
    ),
    test_case(
      "a row taller than the pane",
      `Quick,
      () => {
        let reveal = element =>
          JsUtil.reveal_delta(Minimal, ~viewport=(10., 20.), ~element);
        close("align its top", 30., reveal((40., 60.)));
        close("then stay put", 0., reveal((10., 30.)));
      },
    ),
    test_case(
      "a large-font shadow at the bottom edge",
      `Quick,
      visible_above_shadow,
    ),
    test_case("one pixel at either edge", `Quick, one_pixel),
    test_case("scroll requests from editor commands", `Quick, action_scroll),
    test_case("the jump margin", `Quick, band),
    test_case("a burst of new lines", `Quick, burst),
    test_case("one reading of the visible pane", `Quick, viewport),
    test_case(
      "resized pane refreshes the viewport origin",
      `Quick,
      viewport_resize,
    ),
    test_case("a reveal before paint, after layout", `Quick, frame),
    test_case("only the requesting cell follows the caret", `Quick, () =>
      switch_cells(key => render(~reveal=WithMargin, key))
    ),
    test_case("only the requesting slide restores its scroll", `Quick, () =>
      switch_cells(key => render(~restore=300., key))
    ),
    test_case("only the requesting cell follows a sample", `Quick, () =>
      switch_cells(issue_sample)
    ),
    test_case(
      "one cell keeps only its last request",
      `Quick,
      requests_in_one_cell,
    ),
    test_case(
      "focus follows 1 into and out of its drawer",
      `Quick,
      focus_in_drawer,
    ),
    test_case(
      "follow a focused sample through undo and redo",
      `Quick,
      undo_drawer,
    ),
    test_case("a glide belongs to one cell", `Quick, switch_glide),
    test_case(
      "disabling animation drops a queued glide",
      `Quick,
      disable_glide,
    ),
    test_case("glide to the revealed position", `Quick, glide),
    test_case(
      "a previous editor's missing textarea cannot focus a probe", `Quick, () =>
      on_page((_, box, _) => {
        Haz3lcore.FocusEffect.schedule_textarea(Haz3lcore.Id.mk(), 0);
        render("new editor");
        FakePage.layout();
        check(
          bool,
          "no probe focused",
          false,
          Js.to_bool(Js.Unsafe.get(box, "focused")),
        );
      })
    ),
  ]
  @ law
  @ Glide_law.law
  @ Viewport_law.law,
);
