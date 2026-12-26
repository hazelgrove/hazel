open Haz3lcore;

/* A tab has one active slide. History keeps immutable editors, never
   callbacks or requests. WorkerClient.cancel retires the number even
   when undo restores an editor with exactly this source and cursor. */
type flight = {
  request_id: int,
  view_id: int,
  input: WorkerProgram.input(Segment.t),
  mutable reply: option(PageReply.t),
};
let current: ref(option(flight)) = ref(None);

let deliver = (~refresh, request_id, reply) =>
  switch (current^) {
  | Some(f)
      when
        f.request_id == request_id
        && !WorkerClient.is_abandoned(request_id)
        && Option.is_none(f.reply) =>
    f.reply = Some(reply);
    refresh();
  | _ => ()
  };

let policy = () =>
  switch (Util.JsUtil.QueryParams.get_param("pending-marks")) {
  | Some("hide") => PageReply.Hide
  | Some("keep") => Keep
  | _ => Unchanged
  };

let prepare = (~settings, ~requests, cell: CellEditor.Model.t) => {
  let result = cell.result;
  let { editor, statics, view_id, _ }: CodeEditable.Model.t = cell.editor;
  let z = editor.state.zipper;
  let root = editor.root;
  let source = MakeTerm.semantic_source(z);
  let input: WorkerProgram.input(Segment.t) = {
    question: Some(PageReply.question(editor)),
    program: Pieces(source, root),
    settings,
    ana: None,
    probe_ids: CachedStatics.probe_ids_of_zipper(z),
    pinned: z.refractors.sample_focus.pinned,
  };
  let statics =
    switch (current^) {
    | Some(f)
        when
          f.request_id == statics.requested
          && f.view_id == view_id
          && !WorkerClient.is_abandoned(f.request_id)
          && Poly.compare(input, f.input) == 0 =>
      Option.value_map(f.reply, ~default=statics, ~f=reply =>
        PageReply.receive(~request_id=f.request_id, reply, statics)
      )
    | _ =>
      let request_id =
        EvalRequest.queue(
          requests,
          "",
          {
            previous: None,
            input,
            prev: EvalResult.Model.latest_incr_eval(result),
          },
        );
      current :=
        Some({
          request_id,
          view_id,
          input,
          reply: None,
        });
      PageReply.waiting(
        ~policy=policy(),
        ~request_id,
        ~root,
        ~source,
        statics,
      );
    };
  {
    ...cell,
    editor: {
      ...cell.editor,
      statics,
    },
  };
};
