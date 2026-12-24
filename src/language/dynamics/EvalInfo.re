open Util;

/* Witness for incremental-eval cache invalidation when probing changes.
 * `ProbeAll` means every probeable subexpression is targeted (settings.probe_all). */
[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_targets =
  /* with the pinned call, if it is made within the subexpression */
  | ProbeAll(option(list(Id.t)))
  | ProbeTargets(SubexpProbeTargets.t, option(list(Id.t)));

let equal_probe_targets = (a: probe_targets, b: probe_targets): bool =>
  switch (a, b) {
  | (ProbeAll(pin_a), ProbeAll(pin_b)) =>
    Option.equal(List.equal(Id.equal), pin_a, pin_b)
  | (ProbeTargets(a, pin_a), ProbeTargets(b, pin_b)) =>
    SubexpProbeTargets.equal(a, b)
    && Option.equal(List.equal(Id.equal), pin_a, pin_b)
  | (ProbeAll(_), ProbeTargets(_))
  | (ProbeTargets(_), ProbeAll(_)) => false
  };

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  elab_term: Exp.t,
  co_ctx: CoCtx.t,
  probe_targets,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  statics: Id.Map.t(entry),
  targets: Sample.targets, /* IDs of expressions/patterns to sample */
  pinned: option(list(Id.t)) /* A call to look for (Sample.Focus.pinned) */
};

let empty: t = {
  statics: Id.Map.empty,
  targets: Sample.no_targets,
  pinned: None,
};

let find_opt = (id: Id.t, map: t): option(entry) =>
  Id.Map.find(map.statics, id);

/* Observation and stream publication key only on PROPER program
 * structure — ids of the elaborated program the user wrote. Stepped
 * intermediates (administrative structure: Id.invalid temps, fresh ids
 * minted mid-evaluation) are never program nodes. */
let is_program_node = (id: Id.t, map: t): bool =>
  Id.Map.mem(map.statics, id);

/* Statics presence (not targets) is what enables incr-entry snapshots
 * and reuse_check hits. */
let has_statics = (map: t): bool => !Id.Map.is_empty(map.statics);

/* For callers (CLI, tests) that evaluate without statics. */
let of_targets = (targets: Sample.targets): t => {
  ...empty,
  targets,
};

let is_pinned = (app_id: Id.t, stack: CallStack.t, map: t): bool => {
  /* no further than the pin goes: a recursion's stack can be long */
  let rec is_stack = (callers: list(Id.t), stack: CallStack.t) =>
    switch (callers, stack) {
    | ([], []) => true
    | ([id, ...callers], [frame, ...stack]) =>
      Id.equal(id, frame.id) && is_stack(callers, stack)
    | ([], [_, ..._])
    | ([_, ..._], []) => false
    };
  switch (map.pinned) {
  | Some([id, ...callers]) =>
    Id.equal(id, app_id) && is_stack(callers, stack)
  | Some([])
  | None => false
  };
};

/* The application that the top level makes to come to the pinned call, and what
 * it is in. */
let around_pinned =
    (pinned: option(list(Id.t)), info_map: StaticsBase.Map.t)
    : Id.Map.t(unit) =>
  Option.bind(pinned, ~f=List.last)
  |> Option.bind(~f=id =>
       Id.Map.find(info_map, id)
       |> Option.map(~f=info => [id, ...Info.ancestors_of(info)])
     )
  |> Option.value(~default=[])
  |> List.fold_left(~init=Id.Map.empty, ~f=(ids, id) =>
       Id.Map.set(ids, ~key=id, ~data=())
     );

let of_info_map =
    (
      ~probe_all: bool,
      ~targets: Sample.targets,
      ~pinned: option(list(Id.t))=?,
      info_map: StaticsBase.Map.t,
    )
    : t => {
  let around_pinned = around_pinned(pinned, info_map);
  {
    statics:
      Id.Map.filter_mapi(info_map, ~f=(~key as id, ~data as info) =>
        switch (info) {
        | Info.InfoExp({ elab_term, co_ctx, probe_targets, _ }) =>
          let pinned_here = Id.Map.mem(around_pinned, id) ? pinned : None;
          Some({
            elab_term,
            co_ctx,
            probe_targets:
              probe_all
                ? ProbeAll(pinned_here)
                : ProbeTargets(probe_targets, pinned_here),
          });
        | InfoDrv(_)
        | InfoPat(_)
        | InfoTyp(_)
        | InfoTPat(_)
        | InfoMod(_)
        | InfoSig(_)
        | InfoMPat(_)
        | InfoLabel(_)
        | Secondary(_) => None
        }
      ),
    targets,
    pinned,
  };
};
