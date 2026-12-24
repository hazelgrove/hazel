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
  | TextArea(string, int, int, string)
  | EditorIfMissing(Id.t);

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
    switch (JsUtil.get_elem_by_id_opt(elem_id)) {
    | Some(elem) =>
      elem##focus;
      true;
    | None => false
    };
  | Some(EditorIfMissing(id)) =>
    scheduled := None;
    if (Option.is_none(JsUtil.get_elem_by_id_opt(Id.cls(id)))) {
      JsUtil.focus_active_editor();
      true;
    } else {
      false;
    };
  | Some(TextArea(id, start, finish, direction)) =>
    scheduled := None;
    switch (JsUtil.get_elem_by_id_opt(id)) {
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
/* A press outside the kept splice since the last frame (as for a probe:
   text beside a focused splice can be selected). */
let pressed_outside_splice: ref(bool) = ref(false);
let kept_splice: ref(option(string)) = ref(None);

/* Text projector views can also be moved by a later evaluation render. Keep
 * the native selection as well as focus when that DOM move drops them. */
let kept_textarea: ref(option(snapshot)) = ref(None);
/* A press outside the kept textarea since the last frame. */
let textarea_pressed_elsewhere: ref(bool) = ref(false);

let expect_blur = (): unit => blur_expected := true;

let pressed_outside = (id: string, target): bool =>
  switch (JsUtil.get_elem_by_id_opt(id)) {
  | Some(el) =>
    !
      Js.to_bool(
        Js.Unsafe.meth_call(el, "contains", [|Js.Unsafe.inject(target)|]),
      )
  | None => true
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
        switch (kept_splice^, Js.Opt.to_option(evt##.target)) {
        | (Some(id), Some(target)) =>
          pressed_outside_splice :=
            !(
              switch (JsUtil.get_elem_by_id_opt(id)) {
              | Some(el) =>
                Js.to_bool(
                  Js.Unsafe.meth_call(
                    el,
                    "contains",
                    [|Js.Unsafe.inject(target)|],
                  ),
                )
              | None => false
              }
            )
        | _ => ()
        };
        Js._true;
      }),
    );
  ();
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
        JsUtil.get_elem_by_id_opt(id)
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
    | Some(TextAreaFocus(_))
    | Some(EditorFocus)
    | None => kept_textarea := None
    };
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
        let fell_to_nothing =
          Option.for_all(active, ~f=el =>
            String.equal(Js.to_string(el##.tagName), "BODY")
            || String.equal(Js.to_string(el##.id), "page")
          );
        if (fell_to_nothing && pressed_elsewhere^) {
          kept := None;
        } else if (fell_to_nothing) {
          switch (JsUtil.get_elem_by_id_opt(id)) {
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

/* --- Splice focus -----------------------------------------------------
 *
 * Same problem as keep_focus above, different trigger. Typing inside a
 * splice edits the program, so the code view re-renders and the LINE
 * holding the projector is rebuilt -- which detaches the splice's
 * sub-editor and drops DOM focus to BODY. Measured: focus survived 1 of
 * 16 edits, and the one survivor was a keystroke that changed nothing.
 *
 * A vdom key on the splice does not help: keys only match siblings under
 * a surviving parent, and here an ancestor is replaced.
 *
 * Restoring focus to the main editor does NOT work either (verified, when it
 * still went through a clipboard shim: keystrokes then reach the editor but
 * never the splice). Focus has to go back to the splice's own sub-editor
 * element, which is what this does. */

/* The `.splice-editor` wrapper an element sits in, if any. */
let enclosing_splice = (el: Js.t(Dom_html.element)): option(string) => {
  let found =
    Js.Unsafe.meth_call(
      el,
      "closest",
      [|Js.Unsafe.inject(Js.string(".splice-editor"))|],
    );
  switch (Js.Opt.to_option(found)) {
  | None => None
  | Some(w) =>
    let id = Js.to_string(Js.Unsafe.get(w, "id"));
    String.is_empty(id) ? None : Some(id);
  };
};

/* Focus the sub-editor inside a splice wrapper. The wrapper itself is not
   the focus target -- the inner `.sub-editor` is, which is what a click
   lands on. */
let focus_inside_splice = (wrapper: Js.t(Dom_html.element)): bool => {
  let inner =
    Js.Unsafe.meth_call(
      wrapper,
      "querySelector",
      [|Js.Unsafe.inject(Js.string(".sub-editor"))|],
    );
  let target =
    switch (Js.Opt.to_option(inner)) {
    | Some(el) => el
    | None => wrapper
    };
  focus_no_scroll(target);
  true;
};

/* Called from after_display, beside keep_focus. */
let keep_splice_focus = (): unit => {
  let active = Js.Opt.to_option(Dom_html.document##.activeElement);
  switch (active) {
  | Some(el) when Option.is_some(enclosing_splice(el)) =>
    /* still in a splice: remember which, in case the next render drops it */
    kept_splice := enclosing_splice(el)
  | _ =>
    switch (kept_splice^) {
    | None => ()
    | Some(id) =>
      let fell_to_nothing =
        switch (active) {
        | None => true
        | Some(el) =>
          let tag = Js.to_string(el##.tagName);
          let eid = Js.to_string(el##.id);
          String.equal(tag, "BODY") || String.equal(eid, "page");
        };
      if (fell_to_nothing && pressed_outside_splice^) {
        kept_splice := None; /* a press elsewhere, deliberate */
      } else if (fell_to_nothing) {
        switch (JsUtil.get_elem_by_id_opt(id)) {
        | Some(w) => ignore(focus_inside_splice(w))
        | None => kept_splice := None /* splice gone: deleted or culled */
        };
      } else {
        kept_splice := None; /* something else took focus on purpose */
      };
    }
  };
  pressed_outside_splice := false;
};
