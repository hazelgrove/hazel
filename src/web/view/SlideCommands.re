open Haz3lcore;
open Js_of_ocaml;

let requires = (action: CodeEditable.Update.t, z) =>
  switch (action) {
  | TAB
  | ContextMenu(Open | Toggle) => true
  | Perform(a) => CodeEditable.Update.reads_term_info(a, z)
  | RenameField(Open(_) | Submit(_)) => true
  | RenameField(Cancel)
  | CopySelection(_)
  | ContextMenu(_)
  | DebugConsole(_) => false
  };
let show_notice = message => {
  let d = Dom_html.document;
  let node = Dom_html.createDiv(d);
  node##.className := Js.string("command-notice");
  node##setAttribute(Js.string("role"), Js.string("status"));
  node##.textContent := Js.some(Js.string(message));
  Dom.appendChild(d##.body, node);
  () => Dom.removeChild(d##.body, node);
};
let notice = ref(show_notice);
/* Step into can name a dynamically chosen function far from the caret.
   The other gestures may need the row candidates for a new multi. */
let probe_sites = (key: CodeEditable.Update.t) =>
  switch (key) {
  | Perform(Probe(Pin(call))) => Some(call)
  | Perform(Probe(StepInto(_, frame))) =>
    Some([frame.id, ...Option.to_list(frame.fn_def_id)])
  | Perform(Probe(ToggleManual | ToggleAuto | ToggleStatics)) => Some([])
  | TAB
  | RenameField(_)
  | CopySelection(_)
  | ContextMenu(_)
  | DebugConsole(_)
  | Perform(
      Probe(RemoveAll | ShowSteps(_) | HideSteps) | Reparse | Buffer(_) |
      Paste(_) |
      Copy |
      Cut |
      Project(_) |
      Move(_) |
      Select(_) |
      Unselect |
      Destruct(_) |
      Insert(_) |
      Put_down |
      ApplyCompletion(_) |
      Introduce |
      Format(_) |
      AdjustIndent(_) |
      ToggleLineComment |
      Rename(_) |
      EditEntries(_) |
      Structural(_),
    ) =>
    None
  };
let needs_probe_sites = (key, statics: CachedStatics.t) =>
  switch (probe_sites(key), statics.relations) {
  | (Some(ids), Some(r)) =>
    !
      Option.exists(r.probe_sites, ~f=sites =>
        List.is_empty(ids) || Poly.equal(sites, ids)
      )
  | _ => false
  };
let needs = (key, model: CodeEditable.Model.t) =>
  (
    CachedStatics.outdated(model.statics)
    || needs_probe_sites(key, model.statics)
  )
  && Option.is_none(model.statics.catch_up)
  && requires(key, model.editor.state.zipper);
let still_here =
    (
      command: CodeEditable.Update.t,
      cursor: Zipper.t,
      model: CodeEditable.Model.t,
    ) => {
  let z = Zipper.clear_unparsed_buffer(model.editor.state.zipper);
  let same =
    Poly.equal(cursor.caret, z.caret)
    && Poly.equal(cursor.selection, z.selection)
    && Poly.compare(cursor.relatives, z.relatives) == 0
    /* An outstanding sample can arrive while Tab waits. Only
       gestures on a particular sample depend on that focus. */
    && (
      switch (command) {
      | Perform(Probe(Pin(_) | StepInto(_))) =>
        Poly.equal(cursor.refractors.sample_focus, z.refractors.sample_focus)
      | TAB
      | RenameField(_)
      | CopySelection(_)
      | ContextMenu(_)
      | DebugConsole(_)
      | Perform(
          Probe(
            ToggleManual | ToggleAuto | ToggleStatics | RemoveAll |
            ShowSteps(_) |
            HideSteps,
          ) |
          Reparse |
          Buffer(_) |
          Paste(_) |
          Copy |
          Cut |
          Project(_) |
          Move(_) |
          Select(_) |
          Unselect |
          Destruct(_) |
          Insert(_) |
          Put_down |
          ApplyCompletion(_) |
          Introduce |
          Format(_) |
          AdjustIndent(_) |
          ToggleLineComment |
          Rename(_) |
          EditEntries(_) |
          Structural(_),
        ) =>
        true
      }
    );
  same;
};
