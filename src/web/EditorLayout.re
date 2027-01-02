open Util;

/* Per-slide scroll memory for tutorial mode. Each slide remembers where the
   user last left it. While a slide change is waiting for layout—whether to
   restore a saved offset or to reveal a Navigate destination's caret—#main
   still holds the outgoing slide's scroll position, so another switch before
   layout must not save that offset under the skipped slide. */
module SlideScroll = {
  type pending =
    | Restore(float)
    /* None before the first after_display schedules the reveal; Some(key)
       once queued in [scroll] under that editor_key. */
    | Reveal(option(string));

  type t = {
    mutable saved: list((int, float)),
    mutable pending: option(pending),
  };

  let create = (): t => {
    saved: [],
    pending: None,
  };

  let on_slide_change =
      (
        t: t,
        ~read_scroll: unit => float,
        ~navigate: bool,
        prev: option(int),
        next: option(int),
      )
      : bool =>
    switch (prev, next) {
    | (Some(prev), Some(next)) when prev != next =>
      /* Until the queued restore or Navigate reveal runs, the pane belongs
         to the first slide we left. An intermediate slide never owned that
         scroll position. */
      if (Option.is_none(t.pending)) {
        t.saved = [
          (prev, read_scroll()),
          ...List.Assoc.remove(t.saved, ~equal=Int.equal, prev),
        ];
      };
      if (navigate) {
        t.pending = Some(Reveal(None));
        false;
      } else {
        let top =
          List.Assoc.find(t.saved, ~equal=Int.equal, next)
          |> Option.value(~default=0.);
        t.pending = Some(Restore(top));
        true;
      };
    | (Some(_), None) =>
      t.pending = None;
      false;
    | (Some(_), Some(_))
    | (None, Some(_))
    | (None, None) => false
    };

  let scroll_action =
      (
        t: t,
        ~editor_key: string,
        ~set_scroll: float => unit,
        ~reveal_caret: JsUtil.reveal => unit,
        reveal: option(JsUtil.reveal),
      )
      : option(unit => unit) =>
    switch (t.pending, reveal) {
    | (Some(Restore(top)), _) =>
      Some(
        () => {
          t.pending = None;
          set_scroll(top);
        },
      )
    | (Some(Reveal(_)), Some(mode)) =>
      t.pending = Some(Reveal(Some(editor_key)));
      Some(
        () => {
          t.pending = None;
          reveal_caret(mode);
        },
      );
    | (Some(Reveal(Some(owner))), None)
        when String.equal(owner, editor_key) =>
      None
    | (Some(Reveal(Some(_))), None) =>
      /* Another cell on the same slide took focus before layout, so
         [in_editor] drops the queued reveal; clear pending so it cannot
         stick. */
      t.pending = None;
      None;
    | (Some(Reveal(None)), None) => Some(() => t.pending = None)
    | (None, Some(mode)) => Some(() => reveal_caret(mode))
    | (None, None) => None
    };
};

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
