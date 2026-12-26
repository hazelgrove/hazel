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

let policy =
  lazy(
    switch (Util.JsUtil.QueryParams.get_param("pending-marks")) {
    | Some("hide") => PageReply.Hide
    | Some("keep") => Keep
    | _ => Unchanged
    }
  );

let prepare =
    (~settings, ~requests, cell: CellEditor.Model.t): CellEditor.Model.t => {
  let result = cell.result;
  let { editor, statics, view_id, _ }: CodeEditable.Model.t = cell.editor;
  let z = editor.state.zipper;
  let root = editor.root;
  let source = CompletionQuery.engine_seg(~syntax=editor.syntax, z);
  let question = PageReply.question(editor);
  let input: WorkerProgram.input(Segment.t) = {
    question: Some(question),
    program: Pieces(source, root),
    settings,
    ana: None,
    probe_ids: CachedStatics.probe_ids_of_zipper(z),
    pinned: z.refractors.sample_focus.pinned,
  };
  let same =
    Option.filter(current^, ~f=f =>
      f.request_id == statics.requested
      && f.view_id == view_id
      && !WorkerClient.is_abandoned(f.request_id)
      && WorkerProgram.same_input(input, f.input)
    );
  let (statics, result) =
    switch (same) {
    | Some(f) when Poly.equal(input.question, f.input.question) => (
        Option.value_map(f.reply, ~default=statics, ~f=reply =>
          PageReply.receive(~request_id=f.request_id, reply, statics)
        ),
        result,
      )
    | _ =>
      let check_only =
        Option.is_some(same) && !EvalResult.Model.eval_is_pending(result);
      let request_id =
        EvalRequest.queue(
          requests,
          "",
          {
            previous: None,
            input: {
              ...input,
              question:
                Some({
                  ...question,
                  check_only,
                }),
            },
            prev:
              Util.Calc.get_saved(Language.IncrEval.empty, result.incr_eval),
          },
        );
      current :=
        Some({
          request_id,
          view_id,
          input,
          reply: None,
        });
      let waiting =
        PageReply.waiting(
          ~policy=Lazy.force(policy),
          ~request_id,
          ~root,
          ~source,
          statics,
        );
      let targets =
        Id.Map.map(input.probe_ids, ~f=() =>
          Language.Sample.empty_capture_spec
        );
      (
        {
          ...waiting,
          targets,
          probe_ids: input.probe_ids,
        },
        check_only
          ? {
            ...result,
            asked: Some(request_id),
          }
          : result,
      );
    };
  {
    result,
    editor: {
      ...cell.editor,
      statics,
    },
  };
};
