open Util;
open Language;

let update = (z: Zipper.t, f: Sample.Focus.t => Sample.Focus.t) =>
  Zipper.update_refractors(z, refractors =>
    {
      ...refractors,
      sample_focus: f(refractors.sample_focus),
    }
  );

/* pinned_span is the pinned sample's identity, so it goes with the pin:
 * when f drops the pin, the span is cleared too. f must either keep the stack
 * unchanged or drop it (return None); a different stack would leave the span
 * stale. */
let update_pinned_call =
    (z: Zipper.t, f: option(CallStack.t) => option(CallStack.t)) =>
  update(z, sample_focus =>
    switch (f(sample_focus.pinned_stack)) {
    | None => {
        ...sample_focus,
        pinned_stack: None,
        pinned_span: None,
      }
    | Some(_) as pinned_stack => {
        ...sample_focus,
        pinned_stack,
      }
    }
  );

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
  update(z, sample_focus =>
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
          let extended = CallStack.extend(ap_id, data.call_stack);
          ListUtil.is_suffix_of(
            ~eq=CallStack.equal_frame,
            extended,
            sample_focus.call_stack,
          )
            ? sample_focus.call_stack : extended;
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
          if (ListUtil.is_suffix_of(
                ~eq=CallStack.equal_frame,
                data.call_stack,
                sample_focus.call_stack,
              )) {
            let prefix_len =
              List.length(sample_focus.call_stack)
              - List.length(data.call_stack);
            ListUtil.take(prefix_len, sample_focus.call_stack)
            @ data.call_stack;
          } else {
            data.call_stack;
          }
        },
      index: List.length(data.call_stack) - 1,
      step_range: Some((data.step_start, data.step_end)),
    }
  );
};

let toggle_pin_call =
    (z: Zipper.t, call_stack, capture: option(Sample.Capture.t)): Zipper.t =>
  update(z, sample_focus => {
    switch (sample_focus.pinned_stack) {
    | Some(existing) when CallStack.equal(call_stack, existing) => {
        ...sample_focus,
        pinned_stack: None,
        pinned_span: None,
      }
    | _ =>
      /* Prefer the pinned sample's own identity (carried on the action
       * by sites that have it in hand); fall back to decomposing the
       * pin stack [probed_ap_frame, ...sample_stack] — identity without
       * `opened`, ambiguous across iterations of the same site. */
      let pinned_span: option(Sample.span_ref) =
        switch (capture) {
        | Some(c) =>
          Some({
            probe_id: c.probe_id,
            stack: c.call_stack,
            opened: Some(c.step_start),
          })
        | None =>
          switch (call_stack) {
          | [head, ...sample_stack] =>
            Some({
              probe_id: head.id,
              stack: sample_stack,
              opened: None,
            })
          | [] => None
          }
        };
      {
        ...sample_focus,
        pinned_stack: Some(call_stack),
        pinned_span,
      };
    }
  });

let reset = (z: Zipper.t): Zipper.t =>
  update(z, _ => Language.Sample.Focus.init);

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
  update(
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
  | TogglePin(call_stack, capture) => toggle_pin_call(z, call_stack, capture)
  | SetIndex(i) => set_index(z, i)
  | Reset => reset(z)
  };
