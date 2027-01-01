/* Deferred DOM focus for editor and projector elements: the new DOM lands after action
 * processing, so focus is stashed in a ref (not model state, which would
 * loop) and applied from Main.after_display once the DOM is in place. */
open Util;
open Js_of_ocaml;

/* UI history metadata, separate from the program and projector provenance. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type snapshot =
  | EditorFocus
  | TextAreaFocus(string, int, int, string);

/* Keep the native value only until input. It may be newer than the
   rendered text when several edits share a frame. */
let input_start: ref(option((snapshot, Js.t(Js.js_string)))) = ref(None);
let input_focus: ref(option(snapshot)) = ref(None);

let textarea_snapshot = (area: WebUtil.TextArea.t): snapshot =>
  TextAreaFocus(
    Js.to_string(area##.id),
    area##.selectionStart,
    area##.selectionEnd,
    Js.to_string(Js.Unsafe.get(area, "selectionDirection")),
  );

let before_textarea_input = (id: Id.t): unit => {
  let area = WebUtil.TextArea.get(Id.cls(id));
  input_start := Some((textarea_snapshot(area), area##.value));
};

let after_textarea_input = (): unit => {
  input_focus := Option.map(input_start^, ~f=fst);
  input_start := None;
};

let set_selection = (area: WebUtil.TextArea.t, start, finish, direction) => {
  area##.selectionStart := min(start, area##.value##.length);
  area##.selectionEnd := min(finish, area##.value##.length);
  Js.Unsafe.set(area, "selectionDirection", Js.string(direction));
};

let capture_dom = (): option(snapshot) =>
  /* Core/history tests run without a browser document. */
  try(
    switch (Js.Opt.to_option(Dom_html.document##.activeElement)) {
    | Some(el)
        when
          Js.to_bool(
            el##.classList##contains(Js.string("text-projector-input")),
          ) =>
      let area = WebUtil.TextArea.get(Js.to_string(el##.id));
      Some(textarea_snapshot(area));
    | Some(el)
        when Js.to_bool(el##.classList##contains(Js.string("code-editor"))) =>
      Some(EditorFocus)
    | _ => None
    }
  ) {
  | _ => None
  };

let capture = (): option(snapshot) => {
  let before_input = input_focus^;
  input_focus := None;
  switch (before_input) {
  | Some(_) => before_input
  | None => capture_dom()
  };
};

type target =
  | Editor
  | Cell
  | Probe(Id.t)
  | StayProbe(Id.t)
  | TextArea(string, int, int, string)
  | TextAreaEdge(string, Direction.t)
  | EditorIfMissing(Id.t)
  | Stay(Js.t(Dom_html.element));

let scheduled: ref(option(target)) = ref(None);

let schedule = (probe_id: Id.t): unit => {
  scheduled := Some(Probe(probe_id));
};

let schedule_editor = (): unit => {
  scheduled := Some(Editor);
};

/* a sidebar jump moves the model selection but not DOM focus; this restores it */
let schedule_cell = (): unit => {
  scheduled := Some(Cell);
};

let schedule_textarea = (id: Id.t, offset: int): unit => {
  scheduled := Some(TextArea(Id.cls(id), offset, offset, "none"));
};

let schedule_textarea_edge = (id: Id.t, d: Direction.t): unit => {
  scheduled := Some(TextAreaEdge(Id.cls(id), d));
};

let is_on = (id: Id.t, el: Js.t(Dom_html.element)): bool =>
  Js.Opt.to_option(Dom_html.document##.activeElement)
  |> Option.exists(~f=active =>
       String.equal(Js.to_string(active##.id), Id.cls(id))
       || Js.Opt.to_option(el##closest(Js.string(".projector")))
       |> Option.exists(~f=projector =>
            Js.to_bool(
              Js.Unsafe.meth_call(
                projector,
                "contains",
                [|Js.Unsafe.inject(active)|],
              ),
            )
          )
     );

let schedule_stay = (~probe=?, ()): unit =>
  scheduled :=
    (
      switch (probe) {
      | Some(id) => Some(StayProbe(id))
      | None =>
        Js.Opt.to_option(Dom_html.document##.activeElement)
        |> Option.map(~f=el => Stay(el))
      }
    );

let restore = (snapshot: option(snapshot)): unit =>
  switch (snapshot) {
  | Some(EditorFocus) => schedule_editor()
  | Some(TextAreaFocus(id, start, finish, direction)) =>
    scheduled := Some(TextArea(id, start, finish, direction))
  | None => ()
  };

/* Undo can remove a focused projector; return keyboard control to its editor. */
let schedule_editor_if_missing = (id: Id.t): unit => {
  scheduled := Some(EditorIfMissing(id));
};

let focus_no_scroll = (elem: Js.t(Dom_html.element)): unit =>
  Js.Unsafe.meth_call(
    elem,
    "focus",
    [|
      Js.Unsafe.inject(
        Js.Unsafe.obj([|("preventScroll", Js.Unsafe.inject(Js._true))|]),
      ),
    |],
  );

let fell_to_nothing = (active: option(Js.t(Dom_html.element))): bool =>
  Option.for_all(active, ~f=el =>
    String.equal(Js.to_string(el##.tagName), "BODY")
    || String.equal(Js.to_string(el##.id), "page")
  );

let execute = (): bool =>
  switch (scheduled^) {
  | Some(Editor) =>
    scheduled := None;
    /* focus the editor itself: the caret CSS is gated on
       `.code-editor:focus` */
    JsUtil.focus_active_editor();
    true;
  | Some(Cell) =>
    scheduled := None;
    JsUtil.focus_active_cell();
  /* A chevron restores dropped focus. Explicit focus requests still win. */
  | Some(StayProbe(_) | Stay(_))
      when
        !fell_to_nothing(Js.Opt.to_option(Dom_html.document##.activeElement)) =>
    scheduled := None;
    false;
  | Some(Probe(probe_id) | StayProbe(probe_id)) =>
    scheduled := None;
    let elem_id = Id.cls(probe_id);
    switch (JsUtil.get_elem_in_selected_cell(elem_id)) {
    | Some(elem) =>
      elem##focus;
      true;
    | None => false
    };
  | Some(EditorIfMissing(id)) =>
    scheduled := None;
    if (Option.is_none(JsUtil.get_elem_in_selected_cell(Id.cls(id)))) {
      JsUtil.focus_active_editor();
      true;
    } else {
      false;
    };
  | Some(TextArea(id, start, finish, direction)) =>
    scheduled := None;
    switch (JsUtil.get_elem_in_selected_cell(id)) {
    | Some(elem) =>
      switch (Js.Opt.to_option(Dom_html.CoerceTo.textarea(elem))) {
      | Some(textarea) =>
        textarea##focus;
        set_selection(textarea, start, finish, direction);
        true;
      | None => false
      }
    | None => false
    };
  | Some(TextAreaEdge(id, d)) =>
    scheduled := None;
    switch (JsUtil.get_elem_in_selected_cell(id)) {
    | Some(elem) =>
      switch (Js.Opt.to_option(Dom_html.CoerceTo.textarea(elem))) {
      | Some(textarea) =>
        switch (d) {
        | Left => WebUtil.TextArea.set_caret_to_start(textarea)
        | Right => WebUtil.TextArea.set_caret_to_end(textarea)
        };
        true;
      | None => false
      }
    | None => false
    };
  | Some(Stay(el)) =>
    scheduled := None;
    if (JsUtil.connected(el)) {
      focus_no_scroll(el);
      true;
    } else {
      false;
    };
  | None => false
  };

/* Focus keeper: vdom's keyed reorder drops DOM focus from a moved element
 * under culling churn, so a focused probe goes dark on scroll. Each frame,
 * if focus has fallen to nothing but the remembered .live-offside still
 * exists, re-focus it. Deliberate blurs call `expect_blur` so this doesn't
 * fight them. */

let kept: ref(option(string)) = ref(None);
let blur_expected: ref(bool) = ref(false);
/* A press outside the kept probe since the last frame. */
let pressed_elsewhere: ref(bool) = ref(false);

/* Text projector views can also be moved by a later evaluation render. Keep
 * the native selection as well as focus when that DOM move drops them. */
let kept_textarea: ref(option(snapshot)) = ref(None);
/* A press outside the kept textarea since the last frame. */
let textarea_pressed_elsewhere: ref(bool) = ref(false);

let expect_blur = (): unit => blur_expected := true;

let pressed_outside = (id: string, target): bool =>
  switch (JsUtil.get_elem_in_selected_cell(id)) {
  | Some(el) =>
    !
      Js.to_bool(
        Js.Unsafe.meth_call(el, "contains", [|Js.Unsafe.inject(target)|]),
      )
  | None => true
  };

/* A press that selected a table heading (a drag, a double-click) also takes
   the keyboard from the editor around the table, or its Ctrl/Cmd+C would copy
   its own selection in place of the heading. */
let release_for_heading_copy = (target: Js.t(Dom_html.element)): unit => {
  let selection = Js.Unsafe.meth_call(Dom_html.window, "getSelection", [||]);
  if (Js.Opt.test(target##closest(Js.string(".table th")))
      && !Js.to_bool(Js.Unsafe.get(selection, "isCollapsed"))) {
    expect_blur();
    Js.Opt.iter(Dom_html.document##.activeElement, el => el##blur);
  };
};

/* Both a vdom drop and a press on plain text leave focus on #page; only the
   press is deliberate (it may be starting a text selection). Capture phase,
   since projectors stop pointerdown propagation. */
let install_press_tracking = (): unit => {
  let _: Dom_html.event_listener_id =
    Dom_html.addEventListenerWithOptions(
      Dom_html.document,
      Dom_html.Event.make("pointerdown"),
      ~capture=Js._true,
      Dom_html.handler((evt: Js.t(Dom_html.event)) => {
        switch (Js.Opt.to_option(evt##.target)) {
        | Some(target) =>
          switch (kept^) {
          | Some(id) => pressed_elsewhere := pressed_outside(id, target)
          | None => ()
          };
          switch (kept_textarea^) {
          | Some(TextAreaFocus(id, _, _, _)) =>
            textarea_pressed_elsewhere := pressed_outside(id, target)
          | Some(EditorFocus)
          | None => ()
          };
        | None => ()
        };
        Js._true;
      }),
    );
  let _: Dom_html.event_listener_id =
    Dom_html.addEventListenerWithOptions(
      Dom_html.document,
      Dom_html.Event.make("pointerup"),
      ~capture=Js._true,
      Dom_html.handler((evt: Js.t(Dom_html.event)) => {
        Js.Opt.iter(evt##.target, release_for_heading_copy);
        Js._true;
      }),
    );
  ();
};

let remember_textarea = (id: Id.t): unit => {
  let area = WebUtil.TextArea.get(Id.cls(id));
  kept_textarea := Some(textarea_snapshot(area));
};

/* A refused input sends no editor action, hence no patch or undo step.
   Put the native value and pre-input selection back immediately. */
let reject_textarea_input = (id, rendered) => {
  let before = input_start^;
  input_start := None;
  let area = WebUtil.TextArea.get(Id.cls(id));
  switch (before) {
  | Some((TextAreaFocus(key, start, finish, direction), value))
      when String.equal(key, Id.cls(id)) =>
    area##.value := value;
    set_selection(area, start, finish, direction);
  | Some((TextAreaFocus(_), _))
  | Some((EditorFocus, _))
  | None => area##.value := Js.string(rendered)
  };
  kept_textarea := Some(textarea_snapshot(area));
};

let keep_textarea_focus = (): unit => {
  let active = Js.Opt.to_option(Dom_html.document##.activeElement);
  switch (active) {
  | Some(el)
      when
        Js.to_bool(
          el##.classList##contains(Js.string("text-projector-input")),
        ) =>
    switch (Js.Opt.to_option(Dom_html.CoerceTo.textarea(el))) {
    | Some(area) => kept_textarea := Some(textarea_snapshot(area))
    | None => ()
    }
  | _ =>
    switch (kept_textarea^) {
    | Some(TextAreaFocus(id, start, finish, direction))
        /* A press elsewhere (e.g. on the blank editor area) is a deliberate
           blur, not a vdom drop: let focus go. */
        when
          fell_to_nothing(active)
          && ! blur_expected^
          && ! textarea_pressed_elsewhere^ =>
      switch (
        JsUtil.get_elem_in_selected_cell(id)
        |> Option.bind(~f=el =>
             Js.Opt.to_option(Dom_html.CoerceTo.textarea(el))
           )
      ) {
      | Some(area) =>
        area##focus;
        set_selection(area, start, finish, direction);
      | None => kept_textarea := None
      }
    | Some(TextAreaFocus(_))
    | Some(EditorFocus)
    | None => kept_textarea := None
    }
  };
};

let keep_focus = (): unit => {
  keep_textarea_focus();
  let active = Js.Opt.to_option(Dom_html.document##.activeElement);
  let is_live_offside = (el: Js.t(Dom_html.element)): bool =>
    Js.to_bool(el##.classList##contains(Js.string("live-offside")));
  switch (active) {
  | Some(el) when is_live_offside(el) =>
    let id = Js.to_string(el##.id);
    kept := String.equal(id, "") ? None : Some(id);
    blur_expected := false;
  | _ =>
    if (blur_expected^) {
      kept := None;
      blur_expected := false;
    } else {
      switch (kept^) {
      | None => ()
      | Some(id) =>
        let dropped = fell_to_nothing(active);
        if (dropped && pressed_elsewhere^) {
          kept := None;
        } else if (dropped) {
          switch (JsUtil.get_elem_in_selected_cell(id)) {
          | Some(elem) => focus_no_scroll(elem)
          | None => kept := None /* probe gone: culled out or deleted */
          };
        } else {
          kept := None; /* something else took focus on purpose */
        };
      };
    }
  };
  pressed_elsewhere := false;
  textarea_pressed_elsewhere := false;
};
