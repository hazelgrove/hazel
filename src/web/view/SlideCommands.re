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
let notice = () => {
  let d = Dom_html.document;
  let node = Dom_html.createDiv(d);
  node##.className := Js.string("command-notice");
  node##setAttribute(Js.string("role"), Js.string("status"));
  node##.textContent :=
    Js.some(Js.string("Still checking types. Skipped one command."));
  Dom.appendChild(d##.body, node);
  ignore(
    Dom_html.window##setTimeout(
      Js.wrap_callback(() => Dom.removeChild(d##.body, node)),
      Js.float(3000.),
    ),
  );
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
    pending := None;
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
  pending := None;
  if (drop) {
    notice();
  } else {
    dispatch(w.command);
  };
  Queue.iter(w.following, ~f=dispatch);
};
let arm = (~dispatch, w) =>
  ignore(
    Dom_html.window##setTimeout(
      Js.wrap_callback(() =>
        if (Option.exists(pending^, ~f=phys_equal(w))
            && !WorkerClient.is_abandoned(w.request_id)) {
          flush(~dispatch, ~drop=true, w);
        }
      ),
      Js.float(2000.),
    ),
  );

let resume = (~dispatch, model: CodeEditable.Model.t) =>
  switch (pending^) {
  | None => ()
  | Some(w) =>
    if (WorkerClient.is_abandoned(w.request_id) || model.view_id != w.view_id) {
      pending := None;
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
