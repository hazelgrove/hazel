open Util;
open Calc.Syntax;
open Language;
open Poly;

/* The result box at the bottom of a cell. This is either the TestResutls
   kind where only a summary of test results is shown, or the EvalResults kind
   where users can choose whether they want to use a single-stepper or see the
   result of full evaluation. */

/* This file follows conventions in [docs/ui-architecture.md] */

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type display =
    | Evaluation(Calc.saved(option((Exp.t, CodeSelectable.Model.t))))
    | Stepper(StepperView.Model.t);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type settled = {
    outcome: Util.Result.t(Exp.t, ProgramResult.error),
    targets: Sample.targets,
    probes: Sample.Map.t,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    cached_settings: Calc.saved(CoreSettings.t),
    elab: Calc.saved(Exp.t),
    cached_targets: Calc.saved(Sample.targets), /* Input targets for cache invalidation */
    cached_pinned: option(list(Id.t)), /* The call that the last run was to look for */
    result: Calc.t(ProgramResult.t(ProgramResult.inner)),
    dynamics: Calc.saved(option(Dynamics.t)),
    /* The cache that the last finished evaluation left. */
    incr_eval: Calc.saved(EvaluatorState.incr_eval),
    streaming_outbox: Calc.saved(option(IncrEval.outbox(EvaluatorState.t))),
    streaming_state: Calc.saved(option(EvaluatorState.t)),
    value_answer: option(Haz3lcore.PageReply.t),
    pending_eval_ids: EvalWorklist.t,
    /* the number of the last request for this result (EvalRequest), if it was
       to be evaluated */
    asked: option(int),
    settled: option(settled),
    kept_tail: option((Id.t, Sample.Map.t)),
    display,
    theorems: Theorems.Model.t,
    probe_steps: option(ProbeSteps.t),
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    stepper: option(StepperView.Model.persistent),
    theorems: Theorems.Model.persistent,
  };

  let init = {
    cached_settings: Calc.Pending,
    elab: Calc.Pending,
    cached_targets: Calc.Pending,
    cached_pinned: None,
    result: Calc.NewValue(ProgramResult.awaiting_worker_ack),
    dynamics: Calc.Pending,
    incr_eval: Calc.Pending,
    streaming_outbox: Calc.Pending,
    streaming_state: Calc.Pending,
    value_answer: None,
    pending_eval_ids: Id.Map.empty,
    asked: None,
    settled: None,
    kept_tail: None,
    display: Evaluation(Calc.Pending),
    theorems: Theorems.Model.init,
    probe_steps: None,
  };

  /* a finished run replaces the last one; a pending one keeps it */
  let settle =
      (
        settled: option(settled),
        r: ProgramResult.t(Exp.t),
        ~targets: Sample.targets,
        probes: Sample.Map.t,
      )
      : option(settled) =>
    switch (r) {
    | ResultOk(value) =>
      Some({
        outcome: Ok(value),
        targets,
        probes,
      })
    | ResultFail(err) =>
      Some({
        outcome: Error(err),
        targets,
        probes,
      })
    | ResultPending(_) => settled
    };

  let persist = (model: t): persistent => {
    stepper:
      switch (model.display) {
      | Stepper(stepper) => Some(StepperView.Model.persist(stepper))
      | _ => None
      },
    theorems: Theorems.Model.persist(model.theorems),
  };

  let unpersist = (p: persistent): t => {
    let theorems = Theorems.Model.unpersist(p.theorems);
    switch (p.stepper) {
    | Some(stepper) => {
        ...init,
        display: Stepper(StepperView.Model.unpersist(stepper)),
        theorems,
      }
    | None => {
        ...init,
        theorems,
      }
    };
  };

  let probe_results = (model: t): option(Sample.Map.t) =>
    model.dynamics
    |> Calc.get_saved(None)
    |> Option.map(~f=(d: Dynamics.t) => d.probe_map);

  let test_results = (model: t): option(TestResults.t) =>
    model.dynamics
    |> Calc.get_saved(None)
    |> Option.map(~f=(d: Dynamics.t) => d.test_results);

  let has_samples = (id: Id.t, probes: Sample.Map.t): bool =>
    switch (Dynamics.Map.lookup(id, Dynamics.Map.mk(probes))) {
    | Some([_, ..._]) => true
    | _ => false
    };

  /* During streaming only the last expression keeps its old samples.
     Reuse that map on unchanged passes, independently in each cell. */
  let keep_tail = (~tail, ~settled, ~probes, model: t) =>
    switch (tail, settled) {
    | (Some(id), Some({ probes: last, _ }))
        when !has_samples(id, probes) && has_samples(id, last) =>
      switch (model.kept_tail) {
      | Some((old, _))
          when
            Id.equal(id, old)
            && phys_equal(settled, model.settled)
            && Option.exists(probe_results(model), ~f=phys_equal(probes)) =>
        model.kept_tail
      | _ =>
        Some((
          id,
          Id.Map.set(probes, ~key=id, ~data=Id.Map.find_exn(last, id)),
        ))
      }
    | _ => None
    };

  let dynamics = (~tail: option(Id.t)=None, model: t): Dynamics.Map.t =>
    switch (tail, model.kept_tail) {
    | (Some(id), Some((old, kept))) when Id.equal(id, old) => kept
    | _ => probe_results(model) |> Option.value(~default=Sample.Map.empty)
    };

  /* a finished run that never reached the program's last line: the ⇓
     probe ([tail]) got no value, so its drawer shows how far the program
     got instead (a stuck expression, or the error) */
  type stop =
    | Stuck(Exp.t)
    | Failed(ProgramResult.error);

  /* as of the last finished run, until this one gets a value there. That run
     looked for no value at a last line that is new since, or whose drawer
     was off. */
  let stopped = (~tail: option(Id.t), model: t): option(stop) =>
    switch (tail, model.settled) {
    | (Some(id), Some(s))
        when
          Id.Map.mem(s.targets, id)
          && !has_samples(id, s.probes)
          && !
               has_samples(
                 id,
                 probe_results(model)
                 |> Option.value(~default=Sample.Map.empty),
               ) =>
      switch (s.outcome) {
      | Error(err) => Some(Failed(err))
      | Ok(exp) => Some(Stuck(exp))
      }
    | _ => None
    };

  /* What a cell shows of its result. The view draws this and the cursor
     inspector asks it, so the inspector says nothing of what is not on screen. */
  type shown =
    | Nothing /* evaluation is off: nor a stepper or theorems */
    | Message(ProgramResult.error) /* in place of the result editor */
    | Editor(option(ProgramResult.pending_phase)); /* [Some] while running */

  let shown =
      (~dynamics: bool, result: ProgramResult.t(ProgramResult.inner)): shown =>
    switch (result) {
    | _ when !dynamics => Nothing
    | ResultFail(err) => Message(err)
    | ResultPending(phase) => Editor(Some(phase))
    | ResultOk(_) => Editor(None)
    };

  let eval_is_pending = (model: t): bool =>
    switch (Calc.get_value(model.result)) {
    | ProgramResult.ResultPending(_) => true
    | ProgramResult.ResultOk(_)
    | ProgramResult.ResultFail(_) => false
    };

  /* The entries of the current evaluation so far, or of the last one if it
     has finished, with what it reused, for the frozen debug tint. */
  let latest_incr_eval = (model: t): EvaluatorState.incr_eval =>
    eval_is_pending(model)
      ? model.streaming_outbox
        |> Calc.get_saved(None)
        |> Option.value_map(~default=IncrEval.empty, ~f=outbox =>
             outbox.IncrEval.completed
           )
      : model.incr_eval |> Calc.get_saved(IncrEval.empty);

  /* The run that `dynamics` come from. A result that has just arrived is not
     in them until `calculate` makes it old. */
  let run = (model: t): Dynamics.run =>
    switch (model.result) {
    | NewValue(_)
    | OldValue(ProgramResult.ResultPending(_)) => Unsettled
    | OldValue(ProgramResult.ResultFail(_)) => Stopped
    | OldValue(ProgramResult.ResultOk(_)) =>
      Finished(Calc.get_saved(Sample.no_targets, model.cached_targets))
    };

  let pending_eval_ids = (~statics, model: t): EvalWorklist.t =>
    eval_is_pending(model) && !Haz3lcore.PageStatics.pending(statics)
      ? model.pending_eval_ids : Id.Map.empty;

  /* An answer can come to a state that did not ask for it: the page has gone
     back to an earlier state meanwhile (undo), or on to a later one. */
  let takes_answer = (request_id: int, model: t): bool =>
    Option.equal(Int.equal, Some(request_id), model.asked);

  /* It waits for a request that will not be answered, as a state that undo
     restores can. */
  let must_ask_again = (model: t): bool =>
    eval_is_pending(model)
    && Option.exists(model.asked, ~f=WorkerClient.is_abandoned);

  let get_elaboration = (model: t): option(Exp.t) =>
    model.elab |> Calc.get_saved_opt;

  /* The evaluated value, however the model came to hold it. `UpdateResult`
     announces a FRESH evaluation, which is the right signal for work that
     should happen once per evaluation; anything that has to track the value
     itself must read it here instead, because a model restored by undo
     carries a result no `UpdateResult` will ever be sent for. */
  let get_value = (model: t): option(Exp.t) =>
    switch (Calc.get_value(model.result)) {
    | ProgramResult.ResultOk({ result, _ }) => Some(result)
    | ProgramResult.ResultFail(_)
    | ProgramResult.ResultPending(_) => None
    };
};

module Update = {
  open Updated;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | ToggleStepper
    | StepperAction(StepperView.Update.t)
    | ProbeStepperAction(StepperView.Update.t)
    | EvalEditorAction(CodeSelectable.Update.t)
    | SlideValue(ProgramResult.inner, Haz3lcore.PageReply.t)
    | UpdateResult(ProgramResult.t(ProgramResult.inner))
    /* The worker has taken the request. It has sent nothing yet, so the
       dynamics of the last run stay. */
    | StartStreamingEval
    | MergeStreamingEval(IncrEval.outbox(EvaluatorState.t))
    | Answer(int, t)
    | TheoremsAction(Theorems.Update.t);

  /* Whether a cell the user can't edit still takes this action: evaluation
     results arrive as these whether or not the cell is editable. Exhaustive on
     purpose, so a new action has to be classified here. */
  let rec applies_to_read_only = (action: t): bool =>
    switch (action) {
    | SlideValue(_)
    | UpdateResult(_)
    | StartStreamingEval
    | MergeStreamingEval(_) => true
    | Answer(_, action) => applies_to_read_only(action)
    | ToggleStepper
    | StepperAction(_)
    | ProbeStepperAction(_)
    | EvalEditorAction(_)
    | TheoremsAction(_) => false
    };

  // Update is meant to make minimal changes to the model, and calculate will do the rest.
  let rec update = (~settings, action, model: Model.t): Updated.t(Model.t) => {
    switch (action, model) {
    | (ToggleStepper, { display: Stepper(_), _ }) =>
      {
        ...model,
        display: Evaluation(Calc.Pending),
      }
      |> Updated.return
    | (ToggleStepper, { display: Evaluation(_), _ }) =>
      {
        ...model,
        display: Stepper(StepperView.Model.init),
      }
      |> Updated.return
    | (StepperAction(a), { display: Stepper(stepper), _ }) =>
      let* stepper = StepperView.Update.update(~settings, a, stepper);
      {
        ...model,
        display: Stepper(stepper),
      };
    | (StepperAction(_), _) => model |> Updated.raise_invalid_action
    | (ProbeStepperAction(a), { probe_steps: Some(ps), _ }) =>
      let* ps = ProbeSteps.update(~settings, a, ps);
      {
        ...model,
        probe_steps: Some(ps),
      };
    | (ProbeStepperAction(_), _) => model |> Updated.raise_invalid_action
    | (
        EvalEditorAction(a),
        { display: Evaluation(Calculated(Some((exp, editor)))), _ },
      ) =>
      /* Only an explicit interaction inspects arbitrary sites inside this
         independent, already evaluated term. Keep the walk for later moves. */
      let editor =
        if (Option.is_some(editor.statics.relations)) {
          {
            ...editor,
            statics:
              Haz3lcore.CachedStatics.init_from_term(
                ~settings={
                  ...settings.core,
                  assist: false,
                },
                ~is_dynamic_term=true,
                exp,
              ),
          };
        } else {
          editor;
        };
      let* editor = CodeSelectable.Update.update(~settings, a, editor);
      {
        ...model,
        display: Evaluation(Calculated(Some((exp, editor)))),
      };
    | (EvalEditorAction(_), _) => model |> Updated.raise_invalid_action
    | (TheoremsAction(action), _) =>
      let* theorems =
        Theorems.Update.update(~settings, action, model.theorems);
      {
        ...model,
        theorems,
      };
    | (Answer(request_id, action), _) =>
      Model.takes_answer(request_id, model)
        ? update(~settings, action, model) : Updated.return_quiet(model)
    | (SlideValue(value, reply), _) =>
      update(
        ~settings,
        UpdateResult(ResultOk(value)),
        {
          ...model,
          value_answer: Some(reply),
        },
      )
    | (UpdateResult(result), _) =>
      {
        ...model,
        result: Calc.NewValue(result),
        pending_eval_ids:
          switch (result) {
          | ProgramResult.ResultPending(_) => model.pending_eval_ids
          | ProgramResult.ResultOk(_)
          | ProgramResult.ResultFail(_) => Id.Map.empty
          },
      }
      |> Updated.return_quiet
    | (StartStreamingEval, _) =>
      {
        ...model,
        result: Calc.NewValue(ProgramResult.evaluating),
      }
      |> Updated.return_quiet
    | (MergeStreamingEval(stream), _) =>
      let current =
        model.streaming_outbox
        |> Calc.get_saved(None)
        |> Option.value(~default=IncrEval.empty_outbox);
      {
        ...model,
        streaming_outbox:
          Calc.Calculated(Some(IncrEval.merge_outbox(stream, current))),
        streaming_state: Calc.Pending,
        pending_eval_ids:
          EvalWorklist.remove_streamed_ids(
            ~finished=current,
            stream,
            model.pending_eval_ids,
          ),
      }
      |> Updated.return_quiet;
    };
  };

  let calculate =
      (
        ~settings: CoreSettings.t,
        ~ana=?,
        ~remote=false,
        ~queue_worker: option(WorkerServer.Request.value => int),
        ~pinned: option(list(Id.t)),
        ~result_row=true,
        ~tail: option(Language.Id.t)=None,
        ~stepping: option(Language.Sample.span_ref)=None,
        statics: Haz3lcore.CachedStatics.t,
        {
          cached_settings,
          elab,
          cached_targets,
          cached_pinned,
          result,
          dynamics,
          incr_eval,
          streaming_outbox,
          streaming_state,
          pending_eval_ids,
          value_answer,
          asked,
          settled,
          kept_tail: _,
          probe_steps,
          display,
          theorems,
        } as model: Model.t,
      ) => {
    // Check whether settings / elab / targets have changed
    let settings =
      cached_settings
      |> Calc.set(settings, ~eq=CoreSettings.eq_ignoring_stepper_modals);
    let elab =
      Calc.set(~eq=Exp.fast_equal_with_annotations, statics.elaborated, elab)
      |> (Model.must_ask_again(model) ? Calc.make_new : Fn.id);
    let step_id = Option.map(stepping, ~f=s => s.probe_id);
    /* For a worker check only the ids are needed here: ProbeFocus
       asks which probes the finished run knew. SlideCheck has already
       invalidated the run if its targets or focus changed. Learning the
       final targets of that request must not discard its result. */
    let targets =
      remote
        ? Calc.OldValue(
            Id.Map.map(statics.probe_ids, ~f=() => Sample.empty_capture_spec),
          )
        : Calc.set(
            ~eq=Id.Map.equal(Sample.equal_capture_spec),
            WorkerProgram.targets(step_id, statics.targets),
            cached_targets,
          );
    /* Every run looks for the call pinned as it starts. A pin starts none,
     * unless a run that did not look has finished without a sample of its call:
     * one that was under way when it was pinned. */
    let is_unknown = (pinned: option(list(Id.t))) =>
      switch (Calc.get_value(result)) {
      | ProgramResult.ResultOk({ state, _ }) =>
        !
          Shown.of_run(
            {
              ...Sample.Focus.init,
              pinned,
            },
            EvaluatorState.get_probes(state),
          ).
            has_pinned_call
      | ProgramResult.ResultFail(_)
      | ProgramResult.ResultPending(_) => false
      };
    let pinned =
      remote
        ? Calc.OldValue(pinned)
        : Option.equal(List.equal(Id.equal), pinned, cached_pinned)
          || !(
               Calc.is_new(settings)
               || Calc.is_new(elab)
               || Calc.is_new(targets)
             )
          && !is_unknown(pinned)
            ? Calc.OldValue(cached_pinned) : NewValue(pinned);

    /* Previous incremental map, if the last evaluation produced one. Pull
     * from the saved field so it survives intermediate pending states
     * (during which `result` itself is ResultPending). What an evaluation
     * that an edit cut short has sent is not added: entries hold for each
     * other only when one evaluation made or reused them all. */
    let prev_incr = incr_eval |> Calc.get_saved(IncrEval.empty);
    let asked = ref(asked);
    let result =
      result
      |> {
        let.calc_t _ = elab
        // TODO[Matt]: We could make this more fine-grained, we only care about one setting
        and.calc settings = settings
        and.calc _ = targets
        and.calc _ = pinned;
        switch (queue_worker) {
        | _ when remote =>
          asked := None;
          ProgramResult.awaiting_worker_ack;
        // Dynamics is off:
        | _ when !settings.dynamics =>
          asked := None;
          ProgramResult.awaiting_worker_ack;
        // Using the webworker:
        | Some(queue_worker) =>
          asked :=
            Some(
              queue_worker({
                previous: None,
                input:
                  WorkerProgram.input(
                    ~step_id?,
                    ~settings,
                    ~ana,
                    ~pinned=Calc.get_value(pinned),
                    statics,
                  ),
                prev: prev_incr,
              }),
            );
          ProgramResult.awaiting_worker_ack;
        // Using the main thread:
        | None =>
          switch (
            WorkerServer.evaluate_sync(
              WorkerProgram.of_statics(
                ~targets=Calc.get_value(targets),
                ~pinned=Calc.get_value(pinned),
                ~prev=prev_incr,
                statics,
              ),
            )
          ) {
          | Ok((exp, state)) =>
            ProgramResult.ResultOk(
              ProgramResult.{
                result: exp,
                state,
              },
            )
          | Error(e) => ProgramResult.ResultFail(e)
          }
        };
      };

    /* On a slide the check already schedules a frame. Advance the
       pending indicator with that frame instead of redrawing on Ack. */
    let result =
      switch (result) {
      | OldValue(ProgramResult.ResultPending(AwaitingWorkerAck))
          when
            remote
            && !Haz3lcore.CachedStatics.outdated(statics)
            && Calc.get_value(settings).dynamics =>
        Calc.NewValue(ProgramResult.evaluating)
      | OldValue(
          ResultPending(AwaitingWorkerAck | Evaluating) | ResultOk(_) |
          ResultFail(_),
        )
      | NewValue(_) => result
      };
    let streaming_outbox =
      streaming_outbox
      |> {
        let.calc result = result;
        switch (result) {
        | ProgramResult.ResultPending(Evaluating) =>
          streaming_outbox |> Calc.get_saved(None)
        | ProgramResult.ResultPending(AwaitingWorkerAck)
        | ProgramResult.ResultFail(_)
        | ProgramResult.ResultOk(_) => None
        };
      };

    let pending_eval_ids =
      switch (result) {
      | NewValue(ProgramResult.ResultPending(Evaluating | AwaitingWorkerAck))
          when remote =>
        let ids =
          Haz3lcore.PageStatics.pending_eval_ids(
            Haz3lcore.PageStatics.of_cache(statics),
          );
        Option.value_map(
          Calc.get_value(streaming_outbox), ~default=ids, ~f=stream =>
          EvalWorklist.remove_streamed_ids(
            ~finished=IncrEval.empty_outbox,
            stream,
            ids,
          )
        );
      | NewValue(ProgramResult.ResultPending(AwaitingWorkerAck)) =>
        if (Calc.get_value(settings).dynamics) {
          switch (queue_worker) {
          | Some(_) =>
            Haz3lcore.PageStatics.pending_eval_ids(
              Haz3lcore.PageStatics.of_cache(statics),
            )
          | None => Id.Map.empty
          };
        } else {
          Id.Map.empty;
        }
      | NewValue(ProgramResult.ResultOk(_))
      | NewValue(ProgramResult.ResultFail(_)) => Id.Map.empty
      | NewValue(ProgramResult.ResultPending(Evaluating))
      | OldValue(ProgramResult.ResultPending(_)) => pending_eval_ids
      | OldValue(ProgramResult.ResultOk(_))
      | OldValue(ProgramResult.ResultFail(_)) => Id.Map.empty
      };

    let streaming_state =
      streaming_state
      |> {
        let.calc elab = elab
        and.calc streaming_outbox = streaming_outbox;
        Option.map(streaming_outbox, ~f=streaming_outbox =>
          StreamCollector.collect_stream_state(streaming_outbox, elab)
        );
      };

    // Turn state into dynamics map
    let dynamics_of_state = (state: EvaluatorState.t) =>
      Dynamics.{
        probe_map: state |> EvaluatorState.get_probes |> Sample.Map.finalize,
        test_results:
          state |> EvaluatorState.get_tests |> TestResults.mk_results,
        theorems: state |> EvaluatorState.get_theorems,
      };
    let dynamics =
      dynamics
      |> {
        let.calc result = result
        and.calc streaming_state = streaming_state
        and.calc settings = settings;
        switch (result, streaming_state) {
        /* With evaluation off there is no next run to replace a saved
           sample. Showing it would depend on how fast the last run was. */
        | _ when !settings.dynamics => None
        | (ProgramResult.ResultPending(_), Some(state)) =>
          Some(dynamics_of_state(state))
        | (ProgramResult.ResultPending(_), None) =>
          dynamics |> Calc.get_saved(None)
        | (ProgramResult.ResultFail(_), _) =>
          /* Keep dynamics only when the worker had sent some of this run; if
             it failed before (e.g. ACK timeout or sync error), saved dynamics
             still belong to the previous version of the program. */
          Option.is_some(Calc.get_saved(None, model.streaming_outbox))
            ? dynamics |> Calc.get_saved(None) : None
        | (ProgramResult.ResultOk({ state, _ }), _) =>
          Some(dynamics_of_state(state))
        };
      };

    let incr_eval =
      incr_eval
      |> {
        let.calc result = result;
        switch (result) {
        | ProgramResult.ResultPending(_) =>
          incr_eval |> Calc.get_saved(IncrEval.empty)
        | ProgramResult.ResultFail(_) => IncrEval.empty
        | ProgramResult.ResultOk({ state, _ }) => state.incr_eval
        };
      };

    // Calculate the display
    let display =
      switch (display) {
      /* A slide needs neither a second editor for its value nor a
         whole-program stepper restored from an earlier session. */
      | _ when !result_row => Model.Evaluation(Calc.Calculated(None))
      | Evaluation(ev_display) =>
        let ev_calc =
          ev_display
          |> {
            let.calc settings = settings
            and.calc result = result;
            switch (result) {
            | ResultOk({ result: exp, _ }) =>
              /* Evaluation always produces an Exp-sorted value (Drv-sorted
                 subterms only appear wrapped in DrvQuote, which is itself Exp),
                 so the result editor is rooted at Exp. */
              Some((
                exp,
                {
                  let editor =
                    CodeSelectable.Model.mk_from_exp(
                      ~settings,
                      ~root=Exp,
                      exp,
                    );
                  switch (
                    value_answer,
                    remote ? Some(statics.requested) : asked^,
                  ) {
                  | (Some(reply), Some(request_id)) =>
                    let pending = {
                      ...Haz3lcore.CachedStatics.empty,
                      requested: request_id,
                    };
                    {
                      ...editor,
                      statics:
                        Haz3lcore.PageReply.receive(
                          ~request_id,
                          reply,
                          pending,
                        ),
                    };
                  | _ => editor
                  };
                },
              ))
            | ResultFail(_)
            | ResultPending(_) =>
              ev_display |> Calc.get_saved_opt |> Option.join
            };
          };
        /* A source edit does not edit the read-only result. While waiting
           for the worker we retain its editor, even on a new pending or
           failed reply. Still follow selection and settings changes. */
        let is_edited =
          Calc.is_new(settings)
          || Calc.is_new(ev_calc)
          && (
            switch (Calc.get_value(result)) {
            | ResultOk(_) => true
            | ResultFail(_)
            | ResultPending(_) => false
            }
          );
        ev_calc
        |> Calc.save
        |> Calc.map_saved(
             Option.map(~f=((exp, editor)) =>
               (
                 exp,
                 CodeSelectable.Update.calculate(
                   ~statics_mode=remote ? Remote : Normal,
                   ~settings=settings |> Calc.get_value,
                   ~is_dynamic_term=true,
                   ~stitch=_ => exp,
                   ~dynamics=Dynamics.Map.empty,
                   ~run=Unsettled,
                   ~is_edited,
                   editor,
                 ),
               )
             ),
           )
        |> (x => Model.Evaluation(x));
      | Stepper(stepper) =>
        Model.Stepper(
          StepperView.Update.calculate(
            ~settings,
            ~ctx=OldValue(ProbeSteps.ctx),
            elab,
            stepper,
          ),
        )
      };

    // HACK[Matt]: say that statics is updated iff dynamics is updated
    let statics: Calc.t('a) =
      switch (dynamics) {
      | NewValue(_) => NewValue(statics)
      | OldValue(_) => OldValue(statics)
      };

    let theorems =
      Calc.get_value(settings).dynamics
        ? theorems
          |> Theorems.Update.calculate(~settings, ~statics, ~dynamics)
        : theorems;

    let probes =
      Calc.get_value(dynamics)
      |> Option.value_map(~default=Sample.Map.empty, ~f=(d: Dynamics.t) =>
           d.probe_map
         );
    /* only a new result of the program settles (not of the stand-in
       elaboration a load can briefly run) */
    let settled' =
      switch (result) {
      | NewValue(r)
          when !Haz3lcore.CachedStatics.is_placeholder(Calc.get_value(elab)) =>
        Model.settle(
          settled,
          switch (r) {
          | ResultOk({ result, _ }) => ResultOk(result)
          | ResultFail(err) => ResultFail(err)
          | ResultPending(phase) => ResultPending(phase)
          },
          ~targets=Calc.get_value(targets),
          probes,
        )
      | NewValue(_)
      | OldValue(_) => settled
      };
    (
      {
        cached_settings: settings |> Calc.save,
        elab: elab |> Calc.save,
        cached_targets: targets |> Calc.save,
        cached_pinned: pinned |> Calc.get_value,
        result: result |> Calc.make_old,
        dynamics: dynamics |> Calc.save,
        incr_eval: incr_eval |> Calc.save,
        streaming_outbox: streaming_outbox |> Calc.save,
        streaming_state: streaming_state |> Calc.save,
        pending_eval_ids,
        value_answer: None,
        asked: asked^,
        settled: settled',
        kept_tail: Model.keep_tail(~tail, ~settled=settled', ~probes, model),
        probe_steps:
          ProbeSteps.calculate(
            ~settings,
            ~info_map=Calc.get_value(statics).info_map,
            ~dynamics=probes,
            ~stepping,
            probe_steps,
          ),
        display,
        theorems,
      }: Model.t
    );
  };
};

module Selection = {
  open Cursor;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Evaluation(CodeSelectable.Selection.t)
    | Stepper(StepperView.Focus.t)
    | ProbeSteps(Language.Sample.span_ref, StepperView.Focus.t)
    | Theorems(Theorems.Focus.t);

  let get_cursor_info =
      (~inject, ~selection: t, mr: Model.t): cursor(Update.t) => {
    let of_selection = () =>
      switch (selection, mr.display) {
      | (Evaluation(selection), Evaluation(Calculated(Some((_, editor))))) =>
        let+ ci =
          CodeSelectable.Selection.get_cursor_info(
            ~inject=x => inject(Update.EvalEditorAction(x)),
            ~selection,
            editor,
          );
        Update.EvalEditorAction(ci);
      | (Stepper(focus), Stepper(s)) =>
        let+ ci =
          StepperView.Focus.get_cursor_info(
            ~inject=x => inject(Update.StepperAction(x)),
            ~focus,
            s,
          );
        Update.StepperAction(ci);
      | (Evaluation(_), _) => Cursor.empty
      | (Stepper(_), _) => Cursor.empty
      | (ProbeSteps(span, focus), _) =>
        switch (mr.probe_steps) {
        | Some(ps) when Sample.equal_span_ref(span, ps.span) =>
          let+ ci =
            StepperView.Focus.get_cursor_info(
              ~inject=x => inject(Update.ProbeStepperAction(x)),
              ~focus,
              ps.stepper,
            );
          Update.ProbeStepperAction(ci);
        | _ => Cursor.empty
        }
      | (Theorems(focus), _) =>
        let+ ci =
          Theorems.Focus.get_cursor_info(
            ~inject=x => inject(Update.TheoremsAction(x)),
            ~focus,
            mr.theorems,
          );
        Update.TheoremsAction(ci);
      };
    let dynamics =
      switch (Calc.get_saved_opt(mr.cached_settings)) {
      | Some(settings) => settings.dynamics
      | None => true
      };
    switch (
      Model.shown(~dynamics, Calc.get_value(mr.result)),
      selection,
      mr.display,
    ) {
    | (Nothing, _, _)
    | (Message(_), Evaluation(_), Evaluation(_)) => Cursor.empty
    | (Message(_) | Editor(_), _, _) => of_selection()
    };
  };
};

module View = {
  open Virtual_dom.Vdom;
  open WebUtil.Node;

  type event =
    | MakeActive(Selection.t)
    | JumpTo(Id.t);

  let error_msg = (err: ProgramResult.error) =>
    switch (err) {
    | EvaulatorError(err) => EvaluatorError.show(err)
    | UnknownException(str) => str
    | Timeout =>
      Printf.sprintf(
        "Evaluation timed out after %d s",
        WorkerClient.eval_timeout_ms / 1000,
      )
    };

  let status_classes_of = (r: ProgramResult.t('a)) =>
    switch (r) {
    | ResultPending(AwaitingWorkerAck) => ["pending", "pending-ack"]
    | ResultPending(Evaluating) => ["pending", "pending-evaluating"]
    | ResultOk(_) => ["ok"]
    | ResultFail(_) => ["fail"]
    };

  /* A failed evaluation has no result to show: just its message, with
     neither the status block (spinner and ≡) nor the result editor. The
     result editor is only built (via [code_view]) when there is a result. */
  let result_bar =
      (
        ~code_view: unit => option(Node.t),
        result: ProgramResult.t(ProgramResult.inner),
      )
      : list(Node.t) => {
    let status_and_result = status => [
      div(
        ~attrs=[Attr.classes(["status", ...status_classes_of(result)])],
        [
          div(~attrs=[Attr.classes(["spinner"])], []),
          div(~attrs=[Attr.classes(["eq"])], [text("≡")]),
        ],
      ),
      div(
        ~attrs=[Attr.classes(["result", status])],
        Option.to_list(code_view()),
      ),
    ];
    /* [footer] has already ruled out evaluation being off. */
    switch (Model.shown(~dynamics=true, result)) {
    | Nothing => []
    | Message(err) => [
        div(
          ~attrs=[Attr.classes(["error-msg"])],
          [text(error_msg(err))],
        ),
      ]
    | Editor(Some(_)) => status_and_result("pending")
    | Editor(None) => status_and_result("ok")
    };
  };

  let live_eval =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~inject: Update.t => Ui_effect.t(unit),
        ~selected,
        ~locked,
        result: ProgramResult.t(ProgramResult.inner),
        editor: option(('a, CodeSelectable.Model.t)),
      ) => {
    let editor = Option.map(~f=snd, editor);
    let code_view = () =>
      Option.map(
        ~f=
          (editor: CodeSelectable.Model.t) =>
            CodeSelectable.View.view(
              ~signal=
                fun
                | MakeActive => signal(MakeActive(Evaluation())),
              ~edit_mode=
                EditMode.Editable({
                  inject: a => inject(EvalEditorAction(a)),
                  escape: _ => Ui_effect.Ignore,
                  take_focus: _ => Ui_effect.Ignore,
                  focus: selected ? Some() : None,
                }),
              ~globals,
              /* a result, not a program cell */
              ~lines=false,
              ~dynamics=editor.dynamics,
              editor,
            ),
        editor,
      );
    Node.(
      div(
        ~attrs=[Attr.classes(["cell-item", "cell-result"])],
        result_bar(~code_view, result)
        @ (
          locked
            ? []
            : [
              Widgets.toggle(~tooltip="Show Stepper", "s", false, _ =>
                inject(ToggleStepper)
              ),
            ]
        ),
      )
    );
  };

  /* the ⇓ drawer when the program stopped before its last line: how far
     it got, marked as such */
  let stopped_view = (~globals: Globals.t, stop: Model.stop): Node.t =>
    div(
      ~attrs=[Attr.classes(["value-stopped", "program-value"])],
      [
        span(
          ~attrs=[
            Attr.classes(["value-stopped-label"]),
            Attr.title(
              "The program stopped before its last line: this is how far it got",
            ),
          ],
          [text("Stopped")],
        ),
        switch (stop) {
        | Stuck(exp) =>
          div(
            ~attrs=[Attr.classes(["value-stopped-code"])],
            [
              CodeViewable.view_any(
                ~globals,
                ~settings=
                  Haz3lcore.ExpToSegment.Settings.of_core(
                    ~inline=false,
                    ~fold_fn_bodies=`Text,
                    globals.settings.core,
                  ),
                Exp(exp),
              ),
            ],
          )
        | Failed(err) =>
          div(
            ~attrs=[Attr.classes(["value-stopped-error"])],
            [text(error_msg(err))],
          )
        },
      ],
    );

  /* the program's dynamics, at the cursor inspector's right end: the ⇓
     toggle (the value in a drawer below the last line), whether it ran,
     the error if not and, after a finished run, the proofs. A run under
     way keeps the last finished one, dimmed */
  let dynamics =
      /* the ⇓ toggle: the last expression's value in a drawer below it */
      (~tail=false, ~toggle_tail=Effect.Ignore, model: Model.t): Node.t => {
    let result = Calc.get_value(model.result);
    let (mark, msg, outcome) =
      switch (model.settled) {
      | None => ("", {js|Running…|js}, "pending")
      /* A residual binding still has its continuation. The run never
         reached it, regardless of whether it was sampled. */
      | Some({ outcome: Ok(e), _ }) when Option.is_some(Exp.item_rest(e)) => (
          "!",
          "Stopped early",
          "stuck",
        )
      | Some({ outcome: Ok(_), _ }) => ({js|✓|js}, "Ran", "ok")
      | Some({ outcome: Error(err), _ }) => (
          {js|✗|js},
          error_msg(err),
          "fail",
        )
      };
    let running =
      switch (result) {
      | ResultPending(_) => ["running"]
      | ResultOk(_)
      | ResultFail(_) => []
      };
    let proofs =
      switch (outcome, Theorems.Model.get_score(model.theorems)) {
      | ("fail", _)
      | (_, None)
      | (_, Some((_, 0.0))) => []
      | (_, Some((proven, all))) => [
          div(
            ~attrs=[
              Attr.classes(["dyn-chip"]),
              Attr.title("Theorems proven, of all the program's theorems"),
            ],
            [text(Printf.sprintf("Proofs %.0f of %.0f", proven, all))],
          ),
        ]
      };
    div(
      ~attrs=[Attr.id("dynamics"), Attr.classes([outcome] @ running)],
      [
        div(
          ~attrs=[
            Attr.classes(["dyn-glyph"] @ (tail ? ["on"] : [])),
            Attr.title(
              tail
                ? "Hide the program's value"
                : "Show the program's value below its last line",
            ),
            Attr.on_mousedown(e => {
              e##preventDefault;
              Effect.Ignore;
            }),
            Attr.on_click_js_of_ocaml(_ => toggle_tail),
          ],
          [text({js|⇓|js})],
        ),
        div(
          ~attrs=[Attr.classes(["status"] @ status_classes_of(result))],
          [
            div(~attrs=[Attr.classes(["spinner"])], []),
            div(~attrs=[Attr.classes(["eq"])], [text(mark)]),
          ],
        ),
        div(
          ~attrs=[Attr.classes(["dyn-msg"]), Attr.title(msg)],
          [text(msg)],
        ),
      ]
      @ proofs,
    );
  };

  let footer =
      (
        ~globals: Globals.t,
        ~signal,
        ~inject,
        ~selected: option(Selection.t),
        ~locked,
        model: Model.t,
      ) =>
    switch (model.display) {
    | _
        when
          Model.shown(
            ~dynamics=globals.settings.core.dynamics,
            Calc.get_value(model.result),
          )
          == Nothing =>
      []
    | Evaluation(editor) => [
        live_eval(
          ~globals,
          ~signal,
          ~inject,
          ~selected=selected == Some(Evaluation()),
          ~locked,
          model.result |> Calc.get_value,
          editor |> Calc.get_saved_exc(~print="result editor missing"),
        ),
      ]
    | Stepper(s) =>
      StepperView.View.view(
        ~globals,
        ~selected=
          switch (selected) {
          | Some(Stepper(s)) => Some(s)
          | _ => None
          },
        ~signal=
          fun
          | HideStepper => inject(ToggleStepper)
          | MakeActive(s) => signal(MakeActive(Stepper(s))),
        ~inject=x => inject(StepperAction(x)),
        s,
      )
    };

  let test_status_icon_view =
      (~font_metrics, insts, ms: Haz3lcore.Measured.Shards.t): option(Node.t) =>
    switch (ms) {
    | [(_, { origin: _, last }), ..._] =>
      let status = insts |> TestMap.joint_status |> TestStatus.to_string;
      let pos = DecUtil.abs_position(~font_metrics, last);
      Some(
        Node.div(~attrs=[Attr.classes(["test-result", status]), pos], []),
      );
    | _ => None
    };

  let test_result_layer =
      (
        ~font_metrics,
        ~measured: Haz3lcore.Measured.t,
        test_results: TestResults.t,
      )
      : WebUtil.Node.t =>
    WebUtil.div_c(
      "test-decos",
      List.filter_map(
        ~f=
          ((id, insts)) =>
            Haz3lcore.Measured.find_shards_by_id(id, measured)
            |> Option.bind(~f=ms =>
                 test_status_icon_view(~font_metrics, insts, ms)
               ),
        test_results.test_map,
      ),
    );

  let view =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~inject: Update.t => Ui_effect.t(unit),
        ~selected: option(Selection.t),
        ~result_kind: [
           | `NoResults
           | `TestSigilsOnly
           | `TestResults
           | `EvalResults
           /* Slide results live in the inspector and drawers. */
           | `StatusLine
           | `NoTheorems
           | `JustTheorems
           | `Custom(Node.t)
         ]=`EvalResults,
        ~locked: bool,
        model: Model.t,
      ) =>
    switch (result_kind) {
    // Normal case:
    | `EvalResults
    | `StatusLine
    | `NoTheorems
    | `JustTheorems when globals.settings.core.dynamics =>
      let result =
        result_kind == `JustTheorems || result_kind == `StatusLine
          ? [] : footer(~globals, ~signal, ~inject, ~selected, ~locked, model);
      let test_overlay = (editor: Haz3lcore.Editor.t) =>
        switch (Model.test_results(model)) {
        | Some(result) => [
            test_result_layer(
              ~font_metrics=globals.live.font_metrics,
              ~measured=editor.syntax.measured,
              result,
            ),
          ]
        | None => []
        };
      let theorems =
        result_kind == `NoTheorems || result_kind == `StatusLine
          ? []
          : Theorems.View.view(
              ~globals,
              ~take_focus=f => signal(MakeActive(Theorems(f))),
              ~inject=a => inject(TheoremsAction(a)),
              ~selected=
                switch (selected) {
                | Some(Theorems(f)) => Some(f)
                | _ => None
                },
              model.theorems,
            );
      let theorems =
        List.is_empty(theorems)
          ? [] : [WebUtil.div_c("theorems", theorems)];
      (result @ theorems, test_overlay);

    // Just showing elaboration because evaluation is off:
    | `EvalResults
    | `StatusLine
    | `NoTheorems when globals.settings.core.elaborate =>
      let result = [
        text("Evaluation disabled, showing elaboration:"),
        switch (Model.get_elaboration(model)) {
        | Some(elab) =>
          elab
          |> Haz3lcore.ExpToSegment.(
               exp_to_segment(
                 ~ctx=in_scope_everywhere,
                 ~settings=
                   Settings.of_core(~inline=false, globals.settings.core),
               )
             )
          |> Haz3lcore.PrettySegment.prettify(~root=Exp)
          |> CodeViewable.view_segment(~globals)
        | None => text("No elaboration found")
        },
      ];
      (result, (_ => []));

    // test forms keep pass/fail sigils but no result footer (tutorial mode)
    | `TestSigilsOnly when globals.settings.core.dynamics =>
      let test_overlay = (editor: Haz3lcore.Editor.t) =>
        switch (Model.test_results(model)) {
        | Some(result) => [
            test_result_layer(
              ~font_metrics=globals.live.font_metrics,
              ~measured=editor.syntax.measured,
              result,
            ),
          ]
        | None => []
        };
      ([], test_overlay);

    // Not showing any results:
    | `EvalResults
    | `StatusLine
    | `NoTheorems
    | `JustTheorems
    | `TestSigilsOnly
    | `NoResults => ([], (_ => []))

    | `Custom(node) => (
        [node],
        (
          (editor: Haz3lcore.Editor.t) =>
            switch (Model.test_results(model)) {
            | Some(result) => [
                test_result_layer(
                  ~font_metrics=globals.live.font_metrics,
                  ~measured=editor.syntax.measured,
                  result,
                ),
              ]
            | None => []
            }
        ),
      )

    // Just showing test results (school mode)
    | `TestResults =>
      let test_results = Model.test_results(model);
      let test_overlay = (editor: Haz3lcore.Editor.t) =>
        switch (Model.test_results(model)) {
        | Some(result) => [
            test_result_layer(
              ~font_metrics=globals.live.font_metrics,
              ~measured=editor.syntax.measured,
              result,
            ),
          ]
        | None => []
        };
      (
        [
          CellCommon.report_footer_view([
            TestView.test_summary(
              ~inject_jump=tile => signal(JumpTo(tile)),
              ~test_results,
            ),
          ]),
        ],
        test_overlay,
      );
    };
};
