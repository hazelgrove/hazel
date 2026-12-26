open Haz3lcore;
open Js_of_ocaml;

/* Only commands can start a wait. Subsequent keys belong behind the
   command, including another command which might start its own wait. */
type wait = {
  request_id: int,
  view_id: int,
  cursor: Zipper.t,
  command: CodeEditable.Update.t,
  following: Queue.t(CodeEditable.Update.t),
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
let notice = message => {
  let d = Dom_html.document;
  let node = Dom_html.createDiv(d);
  node##.className := Js.string("command-notice");
  node##setAttribute(Js.string("role"), Js.string("status"));
  node##.textContent := Js.some(Js.string(message));
  Dom.appendChild(d##.body, node);
  () => Dom.removeChild(d##.body, node);
};
let dismiss = ref(() => ());
let clear = () => {
  pending := None;
  dismiss^();
  dismiss := (() => ());
};

let hold = (~arm, action, model: CodeEditable.Model.t) => {
  let z = model.editor.state.zipper;
  let request_id = model.statics.requested;
  switch (pending^) {
  | Some(w)
      when
        w.view_id == model.view_id
        && w.request_id == request_id
        && !WorkerClient.is_abandoned(request_id) =>
    Queue.enqueue(w.following, action);
    true;
  | _ =>
    clear();
    if (WorkerClient.slides^
        && CachedStatics.outdated(model.statics)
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
      arm(wait);
      true;
    } else {
      false;
    };
  };
};
let flush = (~dispatch, ~drop, w) => {
  clear();
  if (drop) {
    let close = notice("Still checking types. Skipped one command.");
    ignore(
      Dom_html.window##setTimeout(Js.wrap_callback(close), Js.float(3000.)),
    );
  } else {
    dispatch(w.command);
  };
  Queue.iter(w.following, ~f=dispatch);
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
    dismiss := notice("Checking types. Your keys are queued.")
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
        && Poly.equal(
             w.cursor.refractors.sample_focus,
             z.refractors.sample_focus,
           );
      flush(~dispatch, ~drop=!same, w);
    }
  };
