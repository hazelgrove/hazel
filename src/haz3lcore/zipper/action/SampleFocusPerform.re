open Language;

let update = (z: Zipper.t, f: Sample.Focus.t => Sample.Focus.t) =>
  Zipper.update_refractors(z, refractors =>
    {
      ...refractors,
      sample_focus: f(refractors.sample_focus),
    }
  );

let update_pinned_call =
    (z: Zipper.t, f: option(list(Id.t)) => option(list(Id.t))) =>
  update(z, sample_focus =>
    {
      ...sample_focus,
      pinned: f(sample_focus.pinned),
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
  Option.is_none(z.refractors.sample_focus.pinned);

/* Those that take samples: a type (Statics) in the margin does not. */
let probes = (z: Zipper.t): list(Id.t) =>
  List.filter_map(z.refractors.manuals, ~f=((id, entry: Refractors.entry)) =>
    ProjectorCore.Kind.equal(entry.kind, Probe) ? Some(id) : None
  )
  @ Id.Map.keys(z.refractors.multis.ephemerals);

let has_probe = (id: Id.t, z: Zipper.t): bool =>
  Id.Map.mem(z.refractors.multis.ephemerals, id)
  || List.Assoc.find(z.refractors.manuals, id, ~equal=Id.equal)
  |> Option.exists(~f=(entry: Refractors.entry) =>
       ProjectorCore.Kind.equal(entry.kind, Probe)
     );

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

/* Probes have moved to other terms, and the focus and a request with them. */
let move_probes = (~f: Id.t => Id.t, z: Zipper.t): Zipper.t => {
  let { sample_focus, pending_probe_cursor, _ }: Refractors.t = z.refractors;
  let moves = id => !Id.equal(id, f(id));
  let request_moves =
    Option.exists(
      pending_probe_cursor, ~f=({ ids, _ }: Refractors.pending_probe_cursor) =>
      List.exists(ids, ~f=moves)
    );
  Option.exists(sample_focus.probe, ~f=moves) || request_moves
    ? Zipper.update_refractors(z, r =>
        {
          ...r,
          sample_focus: {
            ...sample_focus,
            probe: Option.map(sample_focus.probe, ~f),
          },
          pending_probe_cursor:
            Option.map(
              pending_probe_cursor,
              ~f=(request: Refractors.pending_probe_cursor) =>
              {
                ...request,
                ids: List.map(request.ids, ~f),
              }
            ),
        }
      )
    : z;
};

let runs_through = (calls: list(Id.t), call: list(Id.t)): bool =>
  List.is_suffix(calls, ~suffix=call, ~equal=Id.equal);

/* The user is in the call where the sample was taken; a call clicked where it is
 * called is the next one on the path. What the path has beyond that is kept, for
 * coming back to. */
let capture =
    (z: Zipper.t, { probe_id, stack, is_call }: Sample.Capture.t): Zipper.t =>
  move_by_hand(
    z,
    focus => {
      let path = is_call ? [probe_id, ...stack] : stack;
      {
        ...focus,
        calls: runs_through(focus.calls, path) ? focus.calls : path,
        index: List.length(stack) - 1,
        probe: Some(probe_id),
      };
    },
  );

/* The pinned call is where you are, with nothing remembered: after stepping
 * into it, pinning it from elsewhere, or losing the call focused inside it. */
let focus_on_pinned = (pinned: list(Id.t)): Sample.Focus.t => {
  calls: pinned,
  index: List.length(pinned) - 1,
  probe: None,
  pinned: Some(pinned),
};

/* The pinned call becomes the focus, if there is one; or else there is none. */
let lose_focus = (z: Zipper.t): Zipper.t =>
  update(z, focus =>
    Option.value_map(
      focus.pinned,
      ~default=Sample.Focus.init,
      ~f=focus_on_pinned,
    )
  );

let forget_line = (z: Zipper.t): Zipper.t => {
  let forgotten =
    update(z, focus =>
      {
        ...focus,
        probe: None,
      }
    );
  if (Sample.Focus.is_set(forgotten.refractors.sample_focus)) {
    forgotten;
  } else {
    let lost = lose_focus(forgotten);
    Option.is_none(z.refractors.pending_probe_cursor) && auto_focus(lost)
      ? set_pending_probe(~kind=If_lost, [], lost) : lost;
  };
};

let toggle_pin_call = (z: Zipper.t, call: list(Id.t)): Zipper.t =>
  switch (z.refractors.sample_focus.pinned) {
  | Some(existing) when List.equal(Id.equal, call, existing) =>
    /* The focus may be on a call that a run since has not sampled, and no
       other run need follow. */
    update_pinned_call(z, _ => None)
    /* for the caret's line, which the next pass can tell */
    |> set_pending_probe(~kind=If_lost, [])
  | Some(_)
  | None =>
    move_by_hand(z, focus =>
      runs_through(focus.calls, call)
        ? {
          ...focus,
          pinned: Some(call),
        }
        : focus_on_pinned(call)
    )
  };

let reset = (z: Zipper.t): Zipper.t =>
  move_by_hand(z, _ => Sample.Focus.init);

let move_to = (z: Zipper.t, call: list(Id.t)): Zipper.t =>
  move_by_hand(z, focus =>
    {
      ...focus,
      calls: runs_through(focus.calls, call) ? focus.calls : call,
      index: List.length(call) - 1,
    }
  );

let go = (z: Zipper.t, a: Action.sample_focus): Zipper.t =>
  switch (a) {
  | Capture(sample) => capture(z, sample)
  | TogglePin(call) => toggle_pin_call(z, call)
  | MoveTo(call) => move_to(z, call)
  | Reset => reset(z)
  };
