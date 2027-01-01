/* Deferred DOM focus for editor and projector elements: the new DOM lands after action
 * processing, so focus is stashed in a ref (not model state, which would
 * loop) and applied from Main.after_display once the DOM is in place. */
open Util;
open Js_of_ocaml;

/* UI history metadata, separate from the program and projector provenance. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type snapshot =
  | EditorFocus
  /* DOM ids of the focused row and its selected peers survive remounts. */
  | PageFocus(string, list(string))
  | TextAreaFocus(string, int, int, string)
  /* the DOM id of a probe, or of the probe around the focused fold */
  | ProbeFocus(string);

let input_start: ref(option(snapshot)) = ref(None);
let input_focus: ref(option(snapshot)) = ref(None);

let textarea_snapshot = (area: WebUtil.TextArea.t): snapshot =>
  TextAreaFocus(
    Js.to_string(area##.id),
    area##.selectionStart,
    area##.selectionEnd,
    Js.to_string(Js.Unsafe.get(area, "selectionDirection")),
  );

let before_textarea_input = (id: Id.t): unit =>
  input_start := Some(textarea_snapshot(WebUtil.TextArea.get(Id.cls(id))));

let after_textarea_input = (): unit => {
  input_focus := input_start^;
  input_start := None;
};

let has_class = (el: Js.t(Dom_html.element), c: string): bool =>
  Js.to_bool(el##.classList##contains(Js.string(c)));

/* The probe whose keys [el] has: itself, or the one around a drawer fold. */
let probe_of = (el: Js.t(Dom_html.element)): option(Js.t(Dom_html.element)) =>
  if (has_class(el, "live-offside")) {
    Some(el);
  } else if (has_class(el, "fold-head")) {
    JsUtil.closest(el, ".live-offside");
  } else {
    None;
  };

let focused_probe = (): option(Js.t(Dom_html.element)) =>
  Js.Opt.to_option(Dom_html.document##.activeElement)
  |> Option.bind(~f=probe_of);

/* Keep the selected peers of a history-focus element by DOM id. A
   move can remount all of them, even when focus itself did not move. */
let page_selection = () => JsUtil.query_all(".history-focus[aria-selected]");
let select_page = ids => {
  let key = Js.string("aria-selected");
  List.iter(page_selection(), ~f=r => r##removeAttribute(key));
  List.iter(ids, ~f=id =>
    Option.iter(JsUtil.get_elem_by_id_opt(id), ~f=r =>
      r##setAttribute(key, Js.string("true"))
    )
  );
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
    | Some(el) when has_class(el, "history-focus") =>
      Some(
        PageFocus(
          Js.to_string(el##.id),
          List.map(page_selection(), ~f=r => Js.to_string(r##.id)),
        ),
      )
    | _ =>
      focused_probe()
      |> Option.map(~f=probe => ProbeFocus(Js.to_string(probe##.id)))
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
  | TextArea(string, int, int, string)
  | EditorIfMissing(Id.t)
  | Found(unit => option(Js.t(Dom_html.element)))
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

/* Undo can remove a focused projector; return keyboard control to its editor. */
let schedule_editor_if_missing = (id: Id.t): unit => {
  scheduled := Some(EditorIfMissing(id));
};

/* For an element without an id of its own: [find] runs on the new DOM. */
let schedule_found = (find: unit => option(Js.t(Dom_html.element))): unit => {
  scheduled := Some(Found(find));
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

let schedule_stay = (): unit =>
  scheduled :=
    Js.Opt.to_option(Dom_html.document##.activeElement)
    |> Option.map(~f=el => Stay(el));

let restore = (snapshot: option(snapshot)): unit =>
  switch (snapshot) {
  | Some(EditorFocus) => schedule_editor()
  | Some(PageFocus(id, selected)) =>
    schedule_found(() =>
      Option.map(
        JsUtil.get_elem_by_id_opt(id),
        ~f=row => {
          select_page(selected);
          row;
        },
      )
    )
  | Some(TextAreaFocus(id, start, finish, direction)) =>
    scheduled := Some(TextArea(id, start, finish, direction))
  | Some(ProbeFocus(id)) =>
    /* a fold of the same probe keeps the focus */
    schedule_found(() =>
      switch (focused_probe()) {
      | Some(probe) when String.equal(Js.to_string(probe##.id), id) => None
      | Some(_)
      | None => JsUtil.get_elem_in_selected_cell(id)
      }
    )
  | None => ()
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
  | Some(Probe(probe_id)) =>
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
  | Some(Found(find)) =>
    scheduled := None;
    switch (find()) {
    | Some(elem) =>
      elem##focus;
      true;
    | None => false
    };
  | Some(TextArea(id, start, finish, direction)) =>
    scheduled := None;
    switch (JsUtil.get_elem_in_selected_cell(id)) {
    | Some(elem) =>
      switch (Js.Opt.to_option(Dom_html.CoerceTo.textarea(elem))) {
      | Some(textarea) =>
        textarea##focus;
        textarea##.selectionStart := min(start, textarea##.value##.length);
        textarea##.selectionEnd := min(finish, textarea##.value##.length);
        Js.Unsafe.set(textarea, "selectionDirection", Js.string(direction));
        true;
      | None => false
      }
    | None => false
    };
  | Some(Stay(el)) =>
    scheduled := None;
    let active = Js.Opt.to_option(Dom_html.document##.activeElement);
    if (Js.to_bool(Js.Unsafe.get(el, "isConnected"))
        && !Option.exists(active, ~f=phys_equal(el))) {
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
 * fight them. A drawer fold holding focus counts as its probe: when it goes
 * (its sample was stepped past, say), the probe takes the keys back. */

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
          | Some(EditorFocus | PageFocus(_) | ProbeFocus(_))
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
    let fell_to_nothing =
      switch (active) {
      | None => true
      | Some(el) =>
        let id = Js.to_string(el##.id);
        String.equal(Js.to_string(el##.tagName), "BODY")
        || String.equal(id, "page")
        || String.equal(id, "clipboard-shim");
      };
    switch (kept_textarea^) {
    | Some(TextAreaFocus(id, start, finish, direction))
        /* A press elsewhere (e.g. on the blank editor area) is a deliberate
           blur, not a vdom drop: let focus go. */
        when
          fell_to_nothing && ! blur_expected^ && ! textarea_pressed_elsewhere^ =>
      switch (
        JsUtil.get_elem_in_selected_cell(id)
        |> Option.bind(~f=el =>
             Js.Opt.to_option(Dom_html.CoerceTo.textarea(el))
           )
      ) {
      | Some(area) =>
        area##focus;
        area##.selectionStart := start;
        area##.selectionEnd := finish;
        Js.Unsafe.set(area, "selectionDirection", Js.string(direction));
      | None => kept_textarea := None
      }
    | Some(TextAreaFocus(_) | EditorFocus | PageFocus(_) | ProbeFocus(_))
    | None => kept_textarea := None
    };
  };
};

let keep_focus = (): unit => {
  keep_textarea_focus();
  let active = Js.Opt.to_option(Dom_html.document##.activeElement);
  switch (focused_probe()) {
  | Some(el) =>
    let id = Js.to_string(el##.id);
    kept := String.equal(id, "") ? None : Some(id);
    blur_expected := false;
  | None =>
    if (blur_expected^) {
      kept := None;
      blur_expected := false;
    } else {
      switch (kept^) {
      | None => ()
      | Some(id) =>
        let fell_to_nothing =
          Option.for_all(active, ~f=el =>
            String.equal(Js.to_string(el##.tagName), "BODY")
            || String.equal(Js.to_string(el##.id), "page")
          );
        if (fell_to_nothing && pressed_elsewhere^) {
          kept := None;
        } else if (fell_to_nothing) {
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
