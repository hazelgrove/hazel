open Language;

let update = (z: Zipper.t, f: Sample.Focus.t => Sample.Focus.t) =>
  Zipper.update_refractors(z, refractors =>
    {
      ...refractors,
      sample_focus: f(refractors.sample_focus),
    }
  );

let update_pinned_call =
    (z: Zipper.t, f: option(CallStack.t) => option(CallStack.t)) =>
  update(z, sample_focus =>
    {
      ...sample_focus,
      pinned_stack: f(sample_focus.pinned_stack),
    }
  );

let clear_pending_probe_cursor = (z: Zipper.t): Zipper.t =>
  Zipper.update_refractors(z, r =>
    {
      ...r,
      pending_probe_cursor: None,
    }
  );

/* Nothing moves the focus by itself under a pin: see set_pending_probe, which
 * all requests go through. */
let auto_focus = (z: Zipper.t): bool =>
  Option.is_none(z.refractors.sample_focus.pinned_stack);

/* Those that take samples: a type (Statics) in the margin does not. */
let probes = (z: Zipper.t): list(Id.t) =>
  List.filter_map(z.refractors.manuals, ~f=((id, entry: Refractors.entry)) =>
    ProjectorCore.Kind.equal(entry.kind, Probe) ? Some(id) : None
  )
  @ Id.Map.keys(z.refractors.multis.ephemerals);

let has_probe = (id: Id.t, z: Zipper.t): bool =>
  List.mem(probes(z), id, ~equal=Id.equal);

/* See THE LIFE OF A REQUEST in ProbeFocus.re. An automatic request (Fill_gap)
 * never replaces a pending explicit one, which would make that request
 * conditional; it joins a pending automatic one. */
let set_pending_probe =
    (
      ~kind: Refractors.request_kind=Explicit,
      ~replace: bool=false,
      ids: list(Id.t),
      z: Zipper.t,
    )
    : Zipper.t => {
  let set = ids =>
    Zipper.update_refractors(z, r =>
      {
        ...r,
        pending_probe_cursor:
          Some({
            ids,
            kind,
          }),
      }
    );
  switch (kind, z.refractors.pending_probe_cursor) {
  | (Explicit, _) => set(ids)
  | (Fill_gap, _) when !auto_focus(z) => z
  | (Fill_gap, Some({ kind: Explicit, _ })) => z
  | (Fill_gap, Some({ kind: Fill_gap, ids: waiting })) when !replace =>
    /* Also those with no probe now: Auto Probe may be at another definition
       for a while, and one that has none when the run finishes is passed
       over. */
    let is_new = id => !List.mem(waiting, id, ~equal=Id.equal);
    set(waiting @ List.filter(~f=is_new, ids));
  | (Fill_gap, Some({ kind: Fill_gap | If_lost, _ }) | None)
  | (If_lost, _) => set(ids)
  };
};

/* Every move of the focus by hand goes through this (and a pin does the same):
 * it ends a request that still waits, which would later move the focus away
 * from where the user has just put it. */
let move_by_hand = (z: Zipper.t, f): Zipper.t =>
  update(z, f) |> clear_pending_probe_cursor;

/* Sightline write side: updates the sightline on click/navigation.
 *
 * Suffix preservation: when the new sample's stack is a suffix of the
 * current sightline, keep the full sightline and lower the index.
 * This retains below-focus frames for alignment recovery.
 *
 * Perspective extension: when clicking an app probe (id = Some(ap_id)),
 * prepend the application as a frame below the focus. This extends
 * the sightline downward (peeking into a call without entering it).
 *
 * See Sample.Focus module comment and plans/sample-focus-sightline.md. */
let capture = (z: Zipper.t, data: Sample.Capture.t, id): Zipper.t => {
  move_by_hand(z, sample_focus =>
    {
      ...sample_focus,
      time: Some(data.time),
      seq: data.seq,
      /* The clicked sample's identity, stored directly (the
       * coordinate fields below are its projections). */
      anchor:
        Some({
          probe_id: data.probe_id,
          stack: data.call_stack,
          opened: Some(data.step_start),
        }),
      indicated_call:
        Option.is_some(id) ? id : z.refractors.sample_focus.indicated_call,
      call_stack:
        switch (id) {
        | Some(ap_id) =>
          /* Perspective extension: see CallStack.extend. Index stays at
             the original depth, so this frame appears "below" (ghosted).
             When the extended view is a suffix of the current sightline
             (we're stepping up an existing chain), preserve the full
             sightline so below-focus frames aren't lost — symmetric
             with the None branch below. */
          let extended =
            CallStack.extend(~callee=data.frame, ap_id, data.call_stack);
          /* The full sightline is kept even when it runs on into a deeper
             call of the clicked call's function (recursion): the clicked
             call's lines still show that call, since alignment counts the
             anchored call as where you are (Selection.alignment_path).
             The overlap is refreshed, as below, so the clicked call's
             frame names its function. */
          if (List.is_suffix(
                sample_focus.call_stack,
                ~suffix=extended,
                ~equal=CallStack.equal_frame,
              )) {
            List.take(
              sample_focus.call_stack,
              List.length(sample_focus.call_stack) - List.length(extended),
            )
            @ extended;
          } else {
            extended;
          };
        | None =>
          /* When data.call_stack is a suffix of the current sightline,
             preserve below-focus frames from the old call_stack but
             refresh the overlapping suffix with data's frames. Samples
             always carry real fn_def_ids (from RecordStackFrame via
             the closure), whereas the Some(ap_id) branch above can
             seed synthetic frames with fn_def_id=None. This refresh
             ensures consumers reading fn_def_id off sample_focus.call_stack
             see accurate values the moment the user walks into a sample
             that would overlap a previously-seeded synthetic frame. */
          if (List.is_suffix(
                sample_focus.call_stack,
                ~suffix=data.call_stack,
                ~equal=CallStack.equal_frame,
              )) {
            let prefix_len =
              List.length(sample_focus.call_stack)
              - List.length(data.call_stack);
            List.take(sample_focus.call_stack, prefix_len) @ data.call_stack;
          } else {
            data.call_stack;
          }
        },
      index: List.length(data.call_stack) - 1,
      step_range: Some((data.step_start, data.step_end)),
    }
  );
};

/* The pinned call is where you are, with nothing remembered: after stepping
 * into it, pinning it from elsewhere, or losing the call focused inside it. */
let focus_on_pinned = (pinned: CallStack.t, focus: Sample.Focus.t) => {
  ...Sample.Focus.init,
  time: focus.time,
  seq: focus.seq,
  pending_focus: focus.pending_focus,
  call_stack: pinned,
  index: List.length(pinned) - 1,
  pinned_stack: Some(pinned),
};

let toggle_pin_call = (z: Zipper.t, call_stack): Zipper.t =>
  switch (z.refractors.sample_focus.pinned_stack) {
  | Some(existing) when CallStack.equal(call_stack, existing) =>
    /* The focus may be on a call that a run since has not sampled, and no
       other run need follow. */
    update_pinned_call(z, _ => None)
    /* for the caret's line, which the next pass can tell */
    |> set_pending_probe(~kind=If_lost, [])
  | Some(_)
  | None =>
    move_by_hand(z, focus =>
      List.is_suffix(
        focus.call_stack,
        ~suffix=call_stack,
        ~equal=CallStack.equal_frame,
      )
        ? {
          ...focus,
          pinned_stack: Some(call_stack),
        }
        : focus_on_pinned(call_stack, focus)
    )
  };

let reset = (z: Zipper.t): Zipper.t =>
  move_by_hand(z, _ => Language.Sample.Focus.init);

/* Resolve pending focus after step-into by finding and focusing
   the sample that matches the target stack. Called from Probes
   after it looks up the samples from dynamics. */
let resolve_pending_focus =
    (z: Zipper.t, samples: list(Sample.t), target_stack: CallStack.t)
    : Zipper.t => {
  let matching_sample =
    List.find(
      ~f=(s: Sample.t) => CallStack.equal(s.call_stack, target_stack),
      samples,
    );
  switch (matching_sample) {
  | Some(sample) =>
    update(z, sample_focus =>
      {
        ...sample_focus,
        time: Some(sample.time),
        seq: sample.seq,
        anchor: Some(Sample.ref_of_sample(sample)),
        indicated_call: None,
        call_stack: sample.call_stack,
        index: List.length(sample.call_stack) - 1,
        step_range: Some((sample.step_start, sample.step_end)),
        pending_focus: None,
      }
    )
  | None => z
  };
};

let set_index = (z: Zipper.t, i: int): Zipper.t =>
  move_by_hand(
    z,
    sample_focus => {
      let max_index = List.length(sample_focus.call_stack) - 1;
      /* Allow -1 for top-level (outside all calls) */
      let clamped_index = max(-1, min(i, max_index));
      {
        ...sample_focus,
        index: clamped_index,
      };
    },
  );

let go = (z: Zipper.t, a: Action.sample_focus): Zipper.t =>
  switch (a) {
  | Capture(sample, id) => capture(z, sample, id)
  | TogglePin(call_stack) => toggle_pin_call(z, call_stack)
  | SetIndex(i) => set_index(z, i)
  | Reset => reset(z)
  };
