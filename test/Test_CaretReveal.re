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
      const step = {scrollIntoView(){++box.shown}};
      box.shown=0;
      const drawer = {querySelectorAll:s => s === ".step-display"
        ? {length:2, item:i => i === 1 ? step : null} : {length:0}};
      box.ruler = {isConnected:true, closest:s => s.includes(".steps-drawer") ? drawer : null};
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
      const all = s => s.includes(".steps-drawer") && s.includes(".drawer-height") ? {length:1, item:()=>box.ruler} : {length:0};
      return {main, box, caret, query, all};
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
      ("querySelectorAll", Js.Unsafe.get(p, "all")),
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
      ~reveal=false,
      ~step=?,
      ~restore=?,
      ~animate=false,
      ~follow_rows=((), ()) => (),
      key,
    ) =>
  Web.EditorLayout.after_display(
    ~editor_key=key,
    ~font_metrics=
      Web.FontMetrics.{
        row_height: rh,
        col_width: 10.,
      },
    ~cells=[],
    ~editor=Lazy.force(editor),
    ~reveal=
      reveal
        ? Some(JsUtil.scroll_cursor_into_view_if_needed)
        : Option.map(step, ~f=Web.Drawer.follow_last_step),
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
    render(~reveal=true, "here");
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

let frame = () =>
  on_page((main, box, caret) => {
    render(~reveal=true, "here");
    render(~reveal=true, "here");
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
    render(~reveal=true, "here");
    close("no synchronous scroll", 0., Js.Unsafe.get(main, "scrollTop"));
    FakePage.layout();
    close("shorter viewport", 150., Js.Unsafe.get(main, "scrollTop"));
    close("a menu scheduled earlier sees the scroll", 150., menu_top^);
    Js.Unsafe.set(box, "overflowY", Js.string("auto"));
    render(~reveal=true, "here");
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
        render(~reveal=true, "here");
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
      render(~reveal=true, ~animate=true, "here");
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
        bool,
      ),
    )
  );

/* Of the scroll positions which fit the whole row between the two
   margins, take the nearest. With less room, center a row that fits
   and show as much as possible starting at the top otherwise. */
let nearest = (~before, ~top, ~height, ~pane) => {
  let first = top +. height -. 0.9 *. pane;
  let last = top -. 0.1 *. pane;
  if (Float.(first > last)) {
    top -. Float.max(0., (pane -. height) /. 2.);
  } else {
    Float.max(first, Float.min(last, before));
  };
};

/* Neither render may read the old size. Measure exactly once at layout. */
let draw = (main, caret, ~pane, ~top, ~height, ~again) => {
  let reads = (): int => Js.Unsafe.get(main, "reads");
  let scroll = (): float => Js.Unsafe.get(main, "scrollTop");
  let n = reads();
  let before = scroll();
  render(~reveal=true, "here");
  render(~reveal=again, "here");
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
let follows_row = (main, caret, (row, h, quarters, again)) => {
  let pane = float_of_int(h);
  let height = float_of_int(quarters) /. 4.;
  let top = 100. +. float_of_int(row) *. height;
  let (before, after) = draw(main, caret, ~pane, ~top, ~height, ~again);
  let expected = nearest(~before, ~top, ~height, ~pane);
  Float.(abs(after - expected) < 0.001)
  || QCheck.Test.fail_reportf(
       "row %d at %.2fpx, pane %.0f, scroll %.2f to %.2f, expected %.2f",
       row,
       height,
       pane,
       before,
       after,
       expected,
     );
};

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

/* Take the same first step as the drawer. Its own cell supplies the
   scroll destination, even when several editors are visible. */
let step_request = () => {
  let z = Test_ProbeSteps.parsed();
  module D = Test_LiveDrawers.Drawn;
  let ce = D.show(Test_ProbeSteps.span(z), D.start(z));
  let step =
    Web.CellEditor.Update.update(
      ~settings=D.settings,
      ResultAction(ProbeStepperAction(StepForward(0))),
      ce,
    );
  switch (step.scroll, ce.editor.editor.syntax.drawers.steps) {
  | (NewStep(owner), Some(d)) =>
    check(
      bool,
      "the opening that took the step",
      true,
      Haz3lcore.CachedSyntax.equal_owner(owner, d.owner),
    );
    owner;
  | _ => fail("no scroll request for an open stepper")
  };
};

/* The same box can switch calls while a step is waiting for layout.
   The old step must never scroll the new call into view. */
let step_scroll = () => {
  let first = step_request();
  let second = step_request();
  on_page((_, box, _) => {
    let el = Js.Unsafe.get(box, "ruler");
    let show = owner =>
      Web.Drawer.watch(
        ~owner,
        ~height=rh,
        ~report=(_, _) => Ui_effect.Ignore,
        el,
      );
    let count = () => Js.Unsafe.get(box, "shown");
    Exn.protect(
      ~finally=() => Web.Drawer.unwatch(el),
      ~f=
        () => {
          show(first);
          render(~step=first, "first");
          check(int, "wait for layout", 0, count());
          show(second);
          FakePage.layout();
          check(int, "a different call in the same box", 0, count());
          render(~step=second, "first");
          render("other");
          FakePage.layout();
          check(int, "a different cell", 0, count());
          render(~step=second, "other");
          render(~step=second, "other");
          FakePage.layout();
          check(int, "only the current step, once", 1, count());
        },
    );
  });
};

module Breadcrumbs = {
  let call_stack: Language.CallStack.t = [
    {
      id: Haz3lcore.Id.mk(),
      name: Some("f"),
      fn_def_id: None,
    },
  ];
  let show = (page: Web.Page.Model.t, ~index=(-1), call_stack) => {
    Web.SampleFocusBar.view(
      ~globals={
        ...page.globals,
        inject_global: _ => Ui_effect.Ignore,
      },
      ~shown={
        ...Language.(Shown.of_run(Sample.Focus.init, Haz3lcore.Id.Map.empty)),
        bar: call_stack,
        here:
          Language.CallStack.ids_of_stack(call_stack)
          |> (ids => List.drop(ids, List.length(ids) - index - 1)),
      },
      ~info_map=Haz3lcore.Id.Map.empty,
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
      show(page, call_stack) |> ignore;
      resize(540);
      switch (Web.Page.View.follow_rows(page)) {
      | Some(Globals(Redraw)) => ()
      | _ => fail("a changed width must redraw the call path")
      };
      show(page, call_stack) |> ignore;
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
    let frame = List.hd_exn(call_stack);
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

  /* Keyboard navigation clamps to [bar_from, max_index] and Enter jumps to the
     focused call site; clicking an entry below bar_from jumps without moving
     focus while clicking at or above bar_from both moves focus and jumps. */
  let nav_and_click_gating =
    with_bar((page, resize) => {
      open Virtual_dom_test_helpers.Node_helpers;
      resize(900);
      let z =
        Test_TailProbe.zipper(
          "let h(z) = z in let g(y) = h(y) in let f(x) = g(x) in f(1)",
        );
      let st =
        Haz3lcore.CachedStatics.init(
          ~settings=Language.CoreSettings.on,
          ~stitch=x => x,
          ~root=Exp,
          ~is_dynamic_term=false,
          z,
        );
      /* Collect the three application ids in source order (h(y), g(x), f(1)). */
      let app_ids =
        Haz3lcore.Id.Map.to_alist(st.info_map)
        |> List.filter_map(~f=((id, info: Language.Info.t)) =>
             switch (info) {
             | InfoExp({
                 user_term: { term: Ap(_, { term: Var(name), _ }, _), _ },
                 _,
               }) =>
               Some((name, id))
             | _ => None
             }
           );
      let id_of = name =>
        List.Assoc.find_exn(app_ids, name, ~equal=String.equal);
      let id_f = id_of("f");
      let id_g = id_of("g");
      let id_h = id_of("h");
      /* Innermost-first call stack: h inside g inside f. */
      let stack: Language.CallStack.t = [
        {
          id: id_h,
          name: Some("h"),
          fn_def_id: None,
        },
        {
          id: id_g,
          name: Some("g"),
          fn_def_id: None,
        },
        {
          id: id_f,
          name: Some("f"),
          fn_def_id: None,
        },
      ];
      let render_with = (~index, ~bar_from) => {
        let dispatched = ref([]);
        let globals = {
          ...page.globals,
          inject_global: a => {
            dispatched := dispatched^ @ [a];
            Ui_effect.Ignore;
          },
        };
        let ids_inner = Language.CallStack.ids_of_stack(stack);
        let here = List.drop(ids_inner, List.length(ids_inner) - index - 1);
        let shown: Language.Shown.t = {
          ...
            Language.(
              Shown.of_run(Sample.Focus.init, Haz3lcore.Id.Map.empty)
            ),
          bar: stack,
          here,
          bar_from,
        };
        let node =
          Web.SampleFocusBar.view(~globals, ~shown, ~info_map=st.info_map)
          |> unsafe_convert_exn;
        (node, dispatched);
      };
      let nothing = Js.Unsafe.inject(Js.wrap_callback(() => ()));
      let held = b => Js.Unsafe.inject(Js.bool(b));
      let press = (node, key) =>
        trigger(
          node,
          ~event_name="onkeydown",
          ~extra_fields=[
            ("key", Js.Unsafe.inject(Js.string(key))),
            ("code", Js.Unsafe.inject(Js.string(key))),
            ("ctrlKey", held(false)),
            ("metaKey", held(false)),
            ("altKey", held(false)),
            ("shiftKey", held(false)),
            ("preventDefault", nothing),
            ("stopPropagation", nothing),
          ],
        );
      let pointerdown = el =>
        trigger(
          el,
          ~event_name="onpointerdown",
          ~extra_fields=[
            ("preventDefault", nothing),
            ("stopPropagation", nothing),
          ],
        );
      let has_move = actions =>
        List.exists(
          actions,
          ~f=
            fun
            | Web.Globals.Action.ActiveEditor(Project(SampleFocus(_))) =>
              true
            | _ => false,
        );
      let jumped_to = actions =>
        List.find_map(
          actions,
          ~f=
            fun
            | Web.Globals.Action.ActiveEditor(Move(Goal(TileId(id)))) =>
              Some(id)
            | _ => None,
        );
      /* At index = bar_from = 1 (g): ArrowLeft clamps (no move), ArrowRight moves to 2 (h),
         Enter jumps to g's call site. */
      let (bar_at_1, d1) = render_with(~index=1, ~bar_from=1);
      press(bar_at_1, "ArrowLeft");
      check(bool, "ArrowLeft clamped at bar_from", false, has_move(d1^));
      press(bar_at_1, "ArrowRight");
      check(bool, "ArrowRight moves deeper", true, has_move(d1^));
      d1 := [];
      press(bar_at_1, "Enter");
      check(
        bool,
        "Enter jumps to focused call site",
        true,
        Option.equal(Haz3lcore.Id.equal, jumped_to(d1^), Some(id_g)),
      );
      /* At index = max_index = 2 (h): ArrowRight clamps (no move), ArrowLeft moves to 1. */
      let (bar_at_2, d2) = render_with(~index=2, ~bar_from=1);
      press(bar_at_2, "ArrowRight");
      check(bool, "ArrowRight clamped at max_index", false, has_move(d2^));
      press(bar_at_2, "ArrowLeft");
      check(bool, "ArrowLeft moves shallower", true, has_move(d2^));
      /* Click gating: entry 0 (f, below bar_from=1) jumps without moving focus;
         entry 1 (g, at bar_from=1) both moves focus and jumps. */
      let (bar_click, dc) = render_with(~index=2, ~bar_from=1);
      let entries = select(bar_click, ~selector=".breadcrumb-entry");
      check(int, "three breadcrumb entries", 3, List.length(entries));
      pointerdown(List.nth_exn(entries, 0));
      check(
        bool,
        "click below bar_from does not move focus",
        false,
        has_move(dc^),
      );
      check(
        bool,
        "click below bar_from still jumps to f",
        true,
        Option.equal(Haz3lcore.Id.equal, jumped_to(dc^), Some(id_f)),
      );
      dc := [];
      pointerdown(List.nth_exn(entries, 1));
      check(bool, "click at bar_from moves focus", true, has_move(dc^));
      check(
        bool,
        "click at bar_from jumps to g",
        true,
        Option.equal(Haz3lcore.Id.equal, jumped_to(dc^), Some(id_g)),
      );
    });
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
      "focus bar keyboard navigation and click gating",
      `Quick,
      Breadcrumbs.nav_and_click_gating,
    ),
    test_case("the margin band", `Quick, band),
    test_case(
      "switch calls or cells before revealing the latest step",
      `Quick,
      step_scroll,
    ),
    test_case("a burst of new lines", `Quick, burst),
    test_case("one reading of the visible pane", `Quick, viewport),
    test_case("a reveal before paint, after layout", `Quick, frame),
    test_case("only the requesting cell follows the caret", `Quick, () =>
      switch_cells(key => render(~reveal=true, key))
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
  @ law,
);
