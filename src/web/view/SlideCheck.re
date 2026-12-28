open Haz3lcore;

/* A tab has one active slide. History keeps immutable editors, never
   callbacks or requests. WorkerClient.cancel retires the number even
   when undo restores an editor with exactly this source and cursor. */
type answer =
  | Asked(option((int, PageReply.t)))
  | Answered(PageReply.t)
  | Retry
  | Failed;
type flight = {
  request_id: int,
  view_id: int,
  input: WorkerProgram.input(Segment.t),
  mutable answer,
  mutable problems:
    option((ProblemCollection.problem_collection, option(Language.Info.t))),
  mutable postponed: option(unit => unit),
  mutable needs_refresh: bool,
  expects_value: bool,
  overtook: bool,
  grace: option(ref(bool)),
};
type wait = {
  command: CodeEditable.Update.t,
  cursor: Zipper.t,
  view_id: int,
  replay: unit => unit,
  mutable dismiss: unit => unit,
};
type slide = {
  mutable flight: option(flight),
  mutable waiting: option(wait),
  mutable draining: bool,
  following: Queue.t(unit => unit),
};
let slide = {
  flight: None,
  waiting: None,
  draining: false,
  following: Queue.create(),
};
/* The model kept in history records what was displayed, never the live
   deadline or authority to resume a command. Only this slide owns them. */
let mark_ms = Float.to_int(CodeWithStatics.StaticsDebounce.debounce_ms) - 50;
let combine_ms = 80; /* Let a prompt value carry the marks to the frame. */
let burst_ms = 80; /* Collapse edits that overtake an unanswered request. */
let notice_ms = 300; /* Ordinary completions should not flash a notice. */
let command_ms = 2000; /* Bound how long typing can be blocked. */
let skipped_ms = 3000; /* Leave the explanation readable after typing resumes. */

/* Let a key paint before worker notifications cause another render.
   If a value, stream update or user action picks up the answer in the
   meantime, it already schedules that render. Outside a browser the
   caller drives its own message loop. */
let after_frame: ref((unit => unit) => unit) = ref(f => f());
let after_ms: ref((int, unit => unit) => unit) = ref((_, f) => f());
let live = f =>
  Option.exists(slide.flight, ~f=phys_equal(f))
  && !WorkerClient.is_abandoned(f.request_id);
let send_now = (f: flight) => {
  let send = f.postponed;
  f.postponed = None;
  if (live(f)) {
    Option.iter(send, ~f=send => send());
  };
};
/* One released action at a time. It can itself begin another wait. */
let advance = () =>
  if (Option.is_none(slide.waiting)) {
    let next = Queue.dequeue(slide.following);
    slide.draining = Option.is_some(next);
    Option.iter(next, ~f=replay => replay());
  };
let later = (ms, f) => {
  Js_of_ocaml.(
    ignore(
      Dom_html.window##setTimeout(
        Js.wrap_callback(f),
        Js.float(float_of_int(ms)),
      ),
    )
  );
};
let skipped = text => later(skipped_ms, SlideCommands.notice^(text));
type ending =
  | Release
  | Drop(string)
  | Reset;
let finish = ending => {
  let waiting = slide.waiting;
  slide.waiting = None;
  Option.iter(waiting, ~f=w => w.dismiss());
  switch (ending, waiting) {
  | (Reset, _) =>
    slide.flight = None;
    slide.draining = false;
    Queue.clear(slide.following);
  | (Release, Some(w)) =>
    slide.draining = true;
    w.replay();
  | (Drop(text), Some(_)) =>
    skipped(text);
    advance();
  | (Release | Drop(_), None) => ()
  };
};
let reset = () => finish(Reset);
let behind = replay =>
  if (slide.draining || Option.is_some(slide.waiting)) {
    Queue.enqueue(slide.following, replay);
    true;
  } else {
    false;
  };
let hold = (~replay, command, model: CodeEditable.Model.t) =>
  switch (slide.flight) {
  | Some(f)
      when
        live(f)
        && f.view_id == model.view_id
        && SlideCommands.needs(command, model) =>
    if (model.statics.check_failed) {
      skipped("Could not check this program. Skipped one command.");
      true;
    } else {
      let w = {
        command,
        cursor: Zipper.clear_unparsed_buffer(model.editor.state.zipper),
        view_id: model.view_id,
        replay,
        dismiss: () => (),
      };
      slide.waiting = Some(w);
      let if_waiting = (ms, go) =>
        later(ms, () =>
          if (Option.exists(slide.waiting, ~f=phys_equal(w))) {
            go();
          }
        );
      if_waiting(notice_ms, () =>
        w.dismiss =
          SlideCommands.notice^("Checking types. Your keys are queued.")
      );
      if_waiting(command_ms, () =>
        finish(Drop("Still checking types. Skipped one command."))
      );
      send_now(f);
      true;
    }
  | Some(_)
  | None => false
  };
let active = (request_id, view_id) =>
  Option.filter(slide.flight, ~f=f =>
    f.request_id == request_id && f.view_id == view_id && live(f)
  );
/* The expanded row follows the inspected term. Keep it with the rows
   actually shown, even when a key changes the identity of that term. */
let problems = (~make, ~inspected, model: CodeEditable.Model.t) => {
  let current = () => (make(), inspected);
  switch (active(model.statics.requested, model.view_id)) {
  | None => current()
  | Some(f) =>
    let display =
      PageStatics.problem_display(
        PageStatics.of_cache(model.statics),
        ~previous=f.problems,
        ~current,
      );
    f.problems = Some(display);
    display;
  };
};
let resume = (model: CodeEditable.Model.t) =>
  Option.iter(slide.waiting, ~f=w =>
    if (model.statics.check_failed) {
      finish(Drop("Could not check this program. Skipped one command."));
    } else if (w.view_id != model.view_id) {
      finish(Drop("The editor changed. Skipped one command."));
    } else if (!CachedStatics.outdated(model.statics)) {
      finish(
        SlideCommands.still_here(w.command, w.cursor, model)
          ? Release : Drop("The selection changed. Skipped one command."),
      );
    }
  );
/* Do not even serialize a question overtaken before paint. This also
   covers an animation frame suspended while the tab is hidden. */
let post = (request_id, send) =>
  after_frame^(() =>
    switch (slide.flight) {
    | Some(f) when f.request_id == request_id && live(f) =>
      /* A new edit arrived before the last answer could be displayed.
         Allow a short burst to collapse into the latest question. Never
         postpone an expiring mark, a command, or the first question. */
      if (f.overtook && Option.is_none(slide.waiting)) {
        f.postponed = Some(send);
        after_ms^(burst_ms, () => send_now(f));
      } else {
        send();
      }

    | _ => ()
    }
  );
/* Checking again when the scheduled action runs covers an intervening edit. */
let accepts = (request_id, view_id) =>
  Option.is_some(active(request_id, view_id));
let result = (request_id, dispatch) =>
  switch (slide.flight) {
  | Some(f) when f.request_id == request_id && live(f) =>
    /* Posting already waited for the edit's frame. Bonsai drains this
       queue in its next frame. Another animation callback here would
       delay the value by a frame. ScratchMode rechecks on application. */
    f.needs_refresh = false;
    dispatch();
  | _ => ()
  };

let deliver = (~refresh, request_id, reply) =>
  switch (slide.flight) {
  | Some({ answer: Asked(base), _ } as f)
      when f.request_id == request_id && live(f) =>
    switch (Option.bind(reply, ~f=PageReply.expand(base))) {
    | None =>
      /* A patch cannot answer without its exact base. Retire this
         question and ask once with no base. A failed check is terminal. */
      f.answer =
        Option.is_some(reply) && Option.is_some(base) ? Retry : Failed;
      refresh();
    | Some(full) =>
      f.answer = Answered(full);
      f.needs_refresh = true;
      let show = () =>
        if (live(f) && f.needs_refresh) {
          f.needs_refresh = false;
          refresh();
        };
      /* Give an ordinary evaluation a chance to carry the check into
         the very same render. Commands and check-only questions have
         no reason to wait, and slow runs must not hold back marks. */
      if (f.expects_value && Option.is_none(slide.waiting)) {
        /* The timer can fire between the two messages just before
           a frame. Check again in that frame so a value already
           delivered by then carries both updates. */
        after_ms^(combine_ms, () =>
          after_frame^(show)
        );
      } else {
        after_frame^(show);
      };
    }
  | None
  | Some({ answer: Asked(_) | Answered(_) | Retry | Failed, _ }) => ()
  };

/* Receiving a result can reveal a call on the bar. A check can place
   an automatic probe, even with evaluation off. Neither has to wait for
   the next keystroke to name the new sites. */
let focus = (z: Zipper.t) =>
  WorkerProgram.focus(
    ~step_id=?Option.map(z.refractors.stepping, ~f=s => s.probe_id),
    z.refractors.sample_focus.pinned,
  );
let needs_refresh = (before: Editor.t, after: CodeEditable.Model.t) => {
  let e = after.editor;
  !CachedStatics.outdated(after.statics)
  && (
    CachedStatics.probes_differ(e.state.zipper, after.statics)
    || !Poly.equal(focus(before.state.zipper), focus(e.state.zipper))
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
    : (CellEditor.Model.t, CellEditor.Model.t => CellEditor.Model.t) => {
  let result = cell.result;
  let { editor, statics, view_id, _ }: CodeEditable.Model.t = cell.editor;
  let z = editor.state.zipper;
  let root = editor.root;
  let source = CompletionQuery.engine_seg(~syntax=editor.syntax, z);
  let command = Option.filter(slide.waiting, ~f=w => w.view_id == view_id);
  let question_for = (editor: Editor.t) => {
    let question = PageReply.question(editor);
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
      show_incremental_deco,
      probe_sites,
    };
    question;
  };
  let input_for = (z, question): WorkerProgram.input(Segment.t) => {
    question,
    program: Pieces(source, root),
    settings,
    ana: None,
    probe_ids: CachedStatics.probe_ids_of_zipper(z),
    focus: focus(z),
  };
  let input = input_for(z, None);
  let same =
    Option.filter(slide.flight, ~f=f =>
      f.request_id == statics.requested
      && (
        switch (f.answer) {
        | Retry => false
        | Asked(_)
        | Answered(_)
        | Failed => true
        }
      )
      && f.view_id == view_id
      && !WorkerClient.is_abandoned(f.request_id)
      && WorkerProgram.same_input(input, f.input)
    );
  let (statics, result, queue) =
    switch (same) {
    | Some(f) when Poly.equal(Some(question_for(editor)), f.input.question) => (
        switch (f.answer) {
        | Failed => {
            ...statics,
            check_failed: true,
            mark_grace: false,
            touched: None,
          }
        | Answered(reply) =>
          f.needs_refresh = false;
          PageReply.receive(~request_id=f.request_id, reply, statics);
        | Asked(_)
        | Retry =>
          statics.mark_grace && !Option.exists(f.grace, ~f=r => r^)
            ? {
              ...statics,
              mark_grace: false,
            }
            : statics
        },
        result,
        Fn.id,
      )
    | None
    | Some(_) =>
      let check_only =
        Option.exists(same, ~f=f =>
          Option.exists(f.input.question, ~f=q =>
            Bool.equal(q.show_incremental_deco, show_incremental_deco)
          )
        )
        && !EvalResult.Model.eval_is_pending(result);
      let (base, problems) =
        switch (slide.flight) {
        | Some(f) when f.view_id == view_id => (
            /* Undo abandons delivery but keeps this view's program in
               the worker. A reply already on both sides can still be
               the base of a difference. It grants no current answer. */
            switch (f.answer) {
            | Answered(reply) => Some((f.request_id, reply))
            | Asked(base) => base
            | Retry
            | Failed => None
            },
            WorkerClient.is_abandoned(f.request_id) ? None : f.problems,
          )
        | None
        | Some(_) => (None, None)
        };
      let request_id = EvalRequest.reserve(requests);
      /* A command may enlarge the current question, and a setting may
         change while it waits. It then waits for the new answer. Its
         original deadline still applies, and resume
         performs it only if program and cursor are as they were. */

      let previous =
        switch (slide.flight) {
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
        switch (slide.flight, previous, waiting.touched) {
        | (Some(f), Some(_), Some(_))
            when CachedStatics.outdated(statics) && Option.is_some(f.grace) =>
          f.grace
        | (_, _, Some(ids))
            when
              List.exists(
                waiting.error_ids,
                ~f=CachedStatics.Touched.mem(ids),
              )
              || List.exists(
                   waiting.warning_ids,
                   ~f=CachedStatics.Touched.mem(ids),
                 ) =>
          let active = ref(true);
          after_ms^(
            mark_ms,
            () => {
              active := false;
              switch (slide.flight) {
              | Some(f)
                  when
                    live(f)
                    && Option.exists(f.grace, ~f=phys_equal(active))
                    && (
                      f.needs_refresh
                      || (
                        switch (f.answer) {
                        | Asked(_) => true
                        | Answered(_)
                        | Retry
                        | Failed => false
                        }
                      )
                    ) =>
                refresh()
              | _ => ()
              };
            },
          );
          Some(active);
        | _ => None
        };
      /* Syntax places the result drawer on the last expression. Name its
         probe in this same request, even on the very first frame. */
      let queue = (calculated: CellEditor.Model.t) => {
        let editor = calculated.editor.editor;
        let question = question_for(editor);
        let input = input_for(editor.state.zipper, Some(question));
        let outgoing = {
          ...input,
          question:
            Some({
              ...question,
              check_only,
              previous: Option.map(base, ~f=fst),
            }),
        };
        ignore(
          EvalRequest.queue(
            requests,
            "",
            {
              previous: None,
              input: outgoing,
              prev:
                Util.Calc.get_saved(
                  Language.IncrEval.empty,
                  result.incr_eval,
                ),
            },
          ),
        );
        slide.flight =
          Some({
            grace,
            request_id,
            view_id,
            input,
            answer: Asked(base),
            problems,
            postponed: None,
            needs_refresh: false,
            expects_value: !WorkerProgram.checks_only(outgoing),
            overtook:
              is_edited
              && Option.is_some(previous)
              && Option.is_some(statics.relations)
              && CachedStatics.outdated(statics)
              && Option.is_none(grace),
          });
        {
          ...calculated,
          editor: {
            ...calculated.editor,
            statics: {
              ...calculated.editor.statics,
              probe_ids: input.probe_ids,
            },
          },
        };
      };
      (
        {
          ...waiting,
          check_failed: false,
          mark_grace: Option.exists(grace, ~f=r => r^),
        },
        /* Only a new run invalidates the value. The slide's live request
           gates delivery, so EvalResult needs no second request number. */
        check_only
          ? result
          : {
            ...result,
            elab: Util.Calc.Pending,
            asked: None,
          },
        queue,
      );
    };
  (
    {
      result,
      editor: {
        ...cell.editor,
        statics,
      },
    },
    queue,
  );
};
