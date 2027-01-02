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

/* In tutorials and exercises the selection can be in another cell than
   Page.Update.get_editor's fixed one. Include that cell in the key. */
let selected_cursor = (page: Page.Model.t) => {
  let key = Editors.Model.editor_key(page.editors);
  let cursor =
    Editors.Selection.get_cursor_info(
      ~inject=_ => Ui_effect.Ignore,
      ~selection=page.selection,
      page.editors,
    );
  let key =
    switch (cursor.editor) {
    | Some(_) => key ++ "/" ++ Editors.Selection.show(page.selection)
    | None => key
    };
  (key, cursor);
};

let moved = (before: Haz3lcore.Editor.t, after: Haz3lcore.Editor.t) => {
  open Haz3lcore;
  let a = before.state.zipper;
  let b = after.state.zipper;
  let unchanged =
    phys_equal(a.relatives, b.relatives)
    && phys_equal(a.selection, b.selection)
    && Zipper.equal_caret(a.caret, b.caret);
  /* Reassociation can leave both endpoints in place. Collapsing a
     selection can reveal an implied hole without moving the caret. */
  let same_position = () =>
    Point.equals(
      Zipper.Caret.point(before.syntax.measured, a),
      Zipper.Caret.point(after.syntax.measured, b),
    )
    && Option.equal(
         Point.equals,
         Zipper.selection_anchor_point(before.syntax.measured, a),
         Zipper.selection_anchor_point(after.syntax.measured, b),
       );
  !(unchanged || same_position());
};

/* An edit sets a new baseline, even if it moved the caret. During a
   deferred statics pass the inspector still describes the old program.
   Leave the baseline in place for a move until the refresh arrives. */
let track_cursor = () => {
  let schedule = in_editor(AfterLayout.once, () => ());
  let (announce, clear_status) = CursorInspector.announcer();
  /* An arrow may follow typing before the next display. Only a later
     edit can replace the starting position for that arrow. */
  let last_edit = ref(None);
  let on_edit = page => last_edit := Some(page);
  let previous = ref(None);
  let announced = ref(false);
  let clear = () => {
    announced := false;
    clear_status;
  };
  let display = (page, ~editor_key, cursor: Cursor.cursor(_)) => {
    let edited = Option.is_some(last_edit^);
    let old =
      switch (last_edit^) {
      | None => previous^
      | Some(at_edit) when phys_equal(at_edit, page) =>
        Some((editor_key, cursor.editor))
      | Some(at_edit) =>
        let (key, before) = selected_cursor(at_edit);
        Some((key, before.editor));
      };
    last_edit := None;
    let waiting =
      CodeWithStatics.StaticsDebounce.pending()
      && Option.is_some(old)
      && Option.is_some(cursor.editor);
    previous := waiting ? old : Some((editor_key, cursor.editor));
    let navigated =
      switch (old, cursor.editor) {
      | (Some((key, before)), Some(editor)) =>
        !waiting
        && (
          !String.equal(key, editor_key)
          || Option.value_map(before, ~default=true, ~f=prev =>
               moved(prev, editor)
             )
        )
      | (None, Some(_))
      | (None | Some(_), None) => false
      };
    let request =
      if (navigated) {
        announced := true;
        Some(announce(~editor_key, cursor));
      } else if (announced^ && (edited || Option.is_none(cursor.editor))) {
        Some(clear);
      } else {
        None;
      };
    schedule(editor_key, request);
  };
  (on_edit, display);
};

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
