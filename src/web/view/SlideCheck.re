open Haz3lcore;

/* A tab has one active slide. History keeps immutable editors, never
   callbacks or requests. WorkerClient.cancel retires the number even
   when undo restores an editor with exactly this source and cursor. */
type flight = {
  request_id: int,
  view_id: int,
  input: WorkerProgram.input(Segment.t),
  mutable base: option((int, PageReply.t)),
  mutable reply: option(PageReply.t),
  mutable needs_refresh: bool,
  expects_value: bool,
  overtook: bool,
  grace: option(ref(bool)),
};
let current: ref(option(flight)) = ref(None);

/* Let a key paint before worker notifications cause another render.
   If a value, stream update or user action picks up the answer in the
   meantime, it already schedules that render. Outside a browser the
   caller drives its own message loop. */
let after_frame: ref((unit => unit) => unit) = ref(f => f());
let after_ms: ref((int, unit => unit) => unit) = ref((_, f) => f());
let live = f =>
  Option.exists(current^, ~f=phys_equal(f))
  && !WorkerClient.is_abandoned(f.request_id);
/* Do not even serialize a question overtaken before paint. This also
   covers an animation frame suspended while the tab is hidden. */
let post = (request_id, send) =>
  after_frame^(() =>
    switch (current^) {
    | Some(f) when f.request_id == request_id && live(f) =>
      /* A new edit arrived before the last answer could be displayed.
         Allow a short burst to collapse into the latest question. Never
         postpone an expiring mark, a command, or the first question. */
      if (f.overtook && Option.is_none(SlideCommands.pending^)) {
        after_ms^(80, () =>
          if (live(f)) {
            send();
          }
        );
      } else {
        send();
      }

    | _ => ()
    }
  );
let result = (request_id, dispatch) =>
  switch (current^) {
  | Some(f) when f.request_id == request_id =>
    f.needs_refresh = false;
    after_frame^(() =>
      if (live(f)) {
        dispatch();
      }
    );
  | _ => ()
  };

let deliver = (~refresh, request_id, reply) =>
  switch (current^) {
  | Some(f)
      when
        f.request_id == request_id
        && !WorkerClient.is_abandoned(request_id)
        && Option.is_none(f.reply) =>
    Option.iter(
      PageReply.expand(f.base, reply),
      ~f=full => {
        f.base = None;
        f.reply = Some(full);
        f.needs_refresh = true;
        let show = () =>
          if (live(f) && f.needs_refresh) {
            f.needs_refresh = false;
            refresh();
          };
        /* Give an ordinary evaluation a chance to carry the check into
           the very same render. Commands and check-only questions have
           no reason to wait, and slow runs must not hold back marks. */
        if (f.expects_value && Option.is_none(SlideCommands.pending^)) {
          /* The timer can fire between the two messages just before
             a frame. Check again in that frame so a value already
             delivered by then carries both updates. */
          after_ms^(80, () =>
            after_frame^(show)
          );
        } else {
          after_frame^(show);
        };
      },
    )
  | _ => ()
  };

/* Receiving a result can reveal a call on the bar. A check can place
   an automatic probe, even with evaluation off. Neither has to wait for
   the next keystroke to name the new sites. */
let needs_refresh = (before: Editor.t, after: CodeEditable.Model.t) => {
  let e = after.editor;
  !CachedStatics.outdated(after.statics)
  && (
    CachedStatics.probes_differ(e.state.zipper, after.statics)
    || !
         Poly.equal(
           before.state.zipper.refractors.sample_focus.pinned,
           e.state.zipper.refractors.sample_focus.pinned,
         )
    || !Poly.equal(before.syntax.projector_list, e.syntax.projector_list)
    || !
         Language.CallStack.equal(
           Editor.Model.shown(before).bar,
           Editor.Model.shown(e).bar,
         )
  );
};

let prepare =
    (
      ~refresh,
      ~is_edited,
      ~autoprobe_mode,
      ~settings,
      ~show_incremental_deco,
      ~requests,
      cell: CellEditor.Model.t,
    )
    : CellEditor.Model.t => {
  let result = cell.result;
  let { editor, statics, view_id, _ }: CodeEditable.Model.t = cell.editor;
  let z = editor.state.zipper;
  let root = editor.root;
  let source = CompletionQuery.engine_seg(~syntax=editor.syntax, z);
  let question = {
    ...PageReply.question(editor),
    show_incremental_deco,
  };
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
  let command =
    Option.filter(SlideCommands.pending^, ~f=w =>
      w.view_id == view_id && w.request_id == statics.requested
    );
  let probe_sites =
    switch (
      Option.bind(command, ~f=w => SlideCommands.probe_sites(w.command))
    ) {
    | Some(_) as sites => sites
    | None when !AutoProbe.equal(autoprobe_mode, Off) => Some([])
    | None => question.probe_sites
    };
  let question = {
    ...question,
    probe_sites,
  };
  let input = {
    ...input,
    question: Some(question),
  };
  let (statics, result) =
    switch (same) {
    | Some(f) when Poly.equal(input.question, f.input.question) => (
        Option.value_map(
          f.reply,
          ~default=
            statics.mark_grace && !Option.exists(f.grace, ~f=r => r^)
              ? {
                ...statics,
                mark_grace: false,
              }
              : statics,
          ~f=reply => {
            f.needs_refresh = false;
            PageReply.receive(~request_id=f.request_id, reply, statics);
          },
        ),
        result,
      )
    | _ =>
      let check_only =
        Option.exists(same, ~f=f =>
          Option.exists(f.input.question, ~f=q =>
            Bool.equal(q.show_incremental_deco, show_incremental_deco)
          )
        )
        && !EvalResult.Model.eval_is_pending(result);
      let base =
        switch (current^) {
        | Some(f)
            when
              f.view_id == view_id && !WorkerClient.is_abandoned(f.request_id) =>
          switch (f.reply) {
          | Some(reply) => Some((f.request_id, reply))
          | None => f.base
          }
        | _ => None
        };
      let outgoing = {
        ...input,
        question:
          Some({
            ...question,
            check_only,
            previous: Option.map(base, ~f=fst),
          }),
      };
      let request_id =
        EvalRequest.queue(
          requests,
          "",
          {
            previous: None,
            input: outgoing,
            prev:
              Util.Calc.get_saved(Language.IncrEval.empty, result.incr_eval),
          },
        );
      /* A command may enlarge the current question, and a setting may
         change while it waits. It then waits for the new answer. Its
         original deadline still applies, and SlideCommands.resume
         performs it only if program and cursor are as they were. */
      Option.iter(command, ~f=w => w.request_id = request_id);
      let previous =
        switch (current^) {
        | Some(f)
            when f.view_id == view_id && f.request_id == statics.requested =>
          switch (f.input.program) {
          | Pieces(before, previous_root)
              when
                Language.Sort.equal(root, previous_root)
                && Language.CoreSettings.equal(settings, f.input.settings) =>
            Some(before)
          | Pieces(_)
          | Stitched(_) => None
          }
        /* Undo, redo or another slide brought back an editor with the marks
           and touched pieces of this very program. Show them meanwhile. */
        | Some(_)
        | None => Some(source)
        };
      let waiting =
        PageReply.waiting(~previous?, ~request_id, ~root, ~source, statics);
      /* One deadline per displayed answer. A second edit while
         waiting must not extend it. Leave 50 ms of the old 225 ms
         pause for the page to apply the expiry. */
      let grace =
        switch (current^, previous, waiting.touched) {
        | (Some(f), Some(_), Some(_))
            when CachedStatics.outdated(statics) && Option.is_some(f.grace) =>
          f.grace
        | (_, _, Some(ids))
            when
              !Id.Map.is_empty(ids)
              && (
                List.exists(waiting.error_ids, ~f=Id.Map.mem(ids))
                || List.exists(waiting.warning_ids, ~f=Id.Map.mem(ids))
              ) =>
          let active = ref(true);
          after_ms^(
            175,
            () => {
              active := false;
              switch (current^) {
              | Some(f)
                  when
                    live(f)
                    && Option.exists(f.grace, ~f=phys_equal(active))
                    && (f.needs_refresh || Option.is_none(f.reply)) =>
                refresh()
              | _ => ()
              };
            },
          );
          Some(active);
        | _ => None
        };
      current :=
        Some({
          grace,
          request_id,
          view_id,
          input,
          base,
          reply: None,
          needs_refresh: false,
          expects_value: !WorkerProgram.checks_only(outgoing),
          overtook:
            is_edited
            && Option.is_some(previous)
            && Option.is_some(statics.relations)
            && CachedStatics.outdated(statics)
            && Option.is_none(grace),
        });
      let targets =
        Id.Map.map(input.probe_ids, ~f=() =>
          Language.Sample.empty_capture_spec
        );
      (
        {
          ...waiting,
          mark_grace: Option.exists(grace, ~f=r => r^),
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
