open Util;

/* The last request wins. A render without a new request preserves the
   pending one only while it still belongs to the same editor. */
let in_editor = (once, idle) => {
  let pending = ref(None);
  let run =
    once(() => {
      let request = pending^;
      pending := None;
      Option.value_map(request, ~default=idle, ~f=((_, f)) => f());
    });
  (editor_key, request) =>
    switch (request, pending^) {
    | (Some(f), _) =>
      pending := Some((editor_key, f));
      run();
    | (None, Some((owner, _))) when !String.equal(owner, editor_key) =>
      pending := None
    | (None, _) => ()
    };
};

let scroll = in_editor(AfterLayout.scroll, ());
let sample = in_editor(AfterLayout.scroll, ());
let glide = in_editor(AfterLayout.once, () => ());
let rows = in_editor(AfterLayout.once, () => ());

/* All clients register for this paint together. AfterLayout puts the
   display in place before the sample follows, and follows before menus
   and the caret glide read their destinations. */
let after_display =
    (
      ~font_metrics,
      ~editor_key,
      ~cells,
      ~editor: Haz3lcore.Editor.t,
      ~reveal,
      ~restore,
      ~animate,
      ~follow_rows,
    ) => {
  ScrollWidth.watch_pane_height();
  ProbeStagger.update(~font_metrics);
  RefractorShift.update(
    ~editor_key,
    ~font_metrics,
    ~syntax=editor.syntax,
    ~cells,
    editor.state.zipper,
  );
  scroll(
    editor_key,
    switch (restore) {
    | Some(_) => restore
    | None =>
      Option.map(
        reveal,
        ~f=
          JsUtil.scroll_cursor_into_view_if_needed(
            ~row_height=font_metrics.row_height,
          ),
      )
    },
  );
  /* Step-into can request focus. Moving a focused node during a
     reorder can also drop focus, even when it is still selected. */
  let focused = Haz3lcore.FocusEffect.execute();
  Haz3lcore.FocusEffect.keep_focus();
  JsUtil.setup_focus_bar_scroll_compensation();
  sample(editor_key, SampleAnchor.take(~focused));
  OpenMenu.close_undrawn();
  FloatingElement.setup_scroll_listener();
  FloatingElement.update_all();
  let animation = Animation.take();
  glide(editor_key, animate ? animation : None);
  /* Only the displayed model may publish the visible rows. */
  rows(editor_key, Some(follow_rows));
};

/* The resize event sees the new layout. The last intersection report
   still describes the caret before that resize, including any manual
   scroll away from it. Track just the displayed editor's caret. */
let follow_caret_on_resize = (~restoring) => {
  open Js_of_ocaml;
  let owner = ref(None);
  let visible = ref(false);
  let observe = (entries, _) =>
    Js.to_array(entries)
    |> Array.iter(
         ~f=(entry: Js.t(IntersectionObserver.intersectionObserverEntry)) =>
         Option.iter(owner^, ~f=((_, caret)) =>
           if (phys_equal(entry##.target, Js.Unsafe.coerce(caret))) {
             visible := Js.to_bool(entry##.isIntersecting);
           }
         )
       );
  let observer =
    [%js new IntersectionObserver.intersectionObserver](
      Js.wrap_callback(observe),
      IntersectionObserver.empty_intersection_observer_options(),
    );
  let height = ref(Dom_html.window##.innerHeight);
  let line = ref(0.);
  let resize = _ => {
    let now = Dom_html.window##.innerHeight;
    if (now < height^ && visible^ && !restoring()) {
      let before = owner^;
      AfterLayout.scroll(
        () =>
          if (phys_equal(before, owner^)) {
            JsUtil.scroll_cursor_into_view_if_needed(
              ~row_height=line^,
              Minimal,
              (),
            );
          },
        (),
      );
    };
    height := now;
    Js._true;
  };
  ignore(
    Dom_html.addEventListener(
      Dom_html.window,
      Dom_html.Event.make("resize"),
      Dom_html.handler(resize),
      Js._false,
    ),
  );
  (~row_height, editor_key) => {
    line := row_height;
    let current =
      Option.map(JsUtil.get_elem_by_id_opt("caret"), ~f=caret =>
        (editor_key, caret)
      );
    if (!
          Option.equal(
            Tuple2.equal(~eq1=String.equal, ~eq2=phys_equal),
            current,
            owner^,
          )) {
      observer##disconnect;
      visible := false;
      owner := current;
      Option.iter(current, ~f=((_, caret)) => observer##observe(caret));
    };
  };
};
