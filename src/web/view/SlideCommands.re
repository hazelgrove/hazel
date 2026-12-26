open Haz3lcore;
open Js_of_ocaml;

/* Only commands can start a wait. Subsequent keys belong behind the
   command, including another command which might start its own wait. */
type wait = {
  mutable request_id: int,
  view_id: int,
  cursor: Zipper.t,
  command: CodeEditable.Update.t,
  following: Queue.t(unit => unit),
};
let pending: ref(option(wait)) = ref(None);
let requires = (action: CodeEditable.Update.t, z) =>
  switch (action) {
  | TAB
  | ContextMenu(Open | Toggle) => true
  | Perform(a) => CodeEditable.Update.reads_term_info(a, z)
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
let dismiss = ref(() => ());
let clear = () => {
  pending := None;
  dismiss^();
  dismiss := (() => ());
};

/* Step into can name a dynamically chosen function far from the caret.
   The other gestures may need the row candidates for a new multi. */
let probe_sites = (key: CodeEditable.Update.t) =>
  switch (key) {
  | Perform(Probe(Pin(call))) => Some(call)
  | Perform(Probe(StepInto(_, frame))) =>
    Some([frame.id, ...Option.to_list(frame.fn_def_id)])
  | Perform(Probe(ToggleManual | ToggleAuto | ToggleStatics)) => Some([])
  | TAB
  | ContextMenu(_)
  | DebugConsole(_)
  | Perform(
      Probe(RemoveAll) | Reparse | Buffer(_) | Paste(_) | Copy | Cut |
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
/* History receives Undo and Redo before they reach a cell. Save their
   ordinary dispatch alongside the editor actions so Undo after a fast
   completion undoes the right edit. */
let behind_command = dispatch =>
  switch (pending^) {
  | Some(w) when !WorkerClient.is_abandoned(w.request_id) =>
    Queue.enqueue(w.following, dispatch);
    true;
  | _ => false
  };
let hold = (~dispatch, ~arm, action, model: CodeEditable.Model.t) => {
  let z = model.editor.state.zipper;
  let request_id = model.statics.requested;
  switch (pending^) {
  | Some(w)
      when
        w.view_id == model.view_id
        && w.request_id == request_id
        && !WorkerClient.is_abandoned(request_id) =>
    Queue.enqueue(w.following, () => dispatch(action));
    true;
  | _ =>
    clear();
    if (WorkerClient.slides^
        && (
          CachedStatics.outdated(model.statics)
          || needs_probe_sites(action, model.statics)
        )
        && Option.is_none(model.statics.catch_up)
        && requires(action, z)) {
      let wait = {
        request_id,
        view_id: model.view_id,
        cursor: Zipper.clear_unparsed_buffer(z),
        command: action,
        following: Queue.create(),
      };
      pending := Some(wait);
      arm(~dispatch, wait);
      true;
    } else {
      false;
    };
  };
};
let flush = (~dispatch, ~drop, w) => {
  clear();
  if (drop) {
    let close = notice^("Still checking types. Skipped one command.");
    ignore(
      Dom_html.window##setTimeout(Js.wrap_callback(close), Js.float(3000.)),
    );
  } else {
    dispatch(w.command);
  };
  Queue.iter(w.following, ~f=send => send());
};
let arm = (~dispatch, w) => {
  let later = (ms, f) =>
    ignore(
      Dom_html.window##setTimeout(
        Js.wrap_callback(() =>
          if (Option.exists(pending^, ~f=phys_equal(w))) {
            if (WorkerClient.is_abandoned(w.request_id)) {
              clear();
            } else {
              f();
            };
          }
        ),
        Js.float(ms),
      ),
    );
  later(300., () =>
    dismiss := notice^("Checking types. Your keys are queued.")
  );
  later(2000., () => flush(~dispatch, ~drop=true, w));
};

let resume = (~dispatch, model: CodeEditable.Model.t) =>
  switch (pending^) {
  | None => ()
  | Some(w) =>
    if (WorkerClient.is_abandoned(w.request_id) || model.view_id != w.view_id) {
      clear();
    } else if (model.statics.requested != w.request_id) {
      flush(~dispatch, ~drop=true, w);
    } else if (!CachedStatics.outdated(model.statics)) {
      let z = Zipper.clear_unparsed_buffer(model.editor.state.zipper);
      let same =
        Poly.equal(w.cursor.caret, z.caret)
        && Poly.equal(w.cursor.selection, z.selection)
        && Poly.compare(w.cursor.relatives, z.relatives) == 0
        /* An outstanding sample can arrive while Tab waits. Only
           gestures on a particular sample depend on that focus. */
        && (
          switch (w.command) {
          | Perform(Probe(Pin(_) | StepInto(_))) =>
            Poly.equal(
              w.cursor.refractors.sample_focus,
              z.refractors.sample_focus,
            )
          | TAB
          | ContextMenu(_)
          | DebugConsole(_)
          | Perform(
              Probe(ToggleManual | ToggleAuto | ToggleStatics | RemoveAll) |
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
              Structural(_),
            ) =>
            true
          }
        );
      flush(~dispatch, ~drop=!same, w);
    }
  };
