open Util;

/* With the pinned call and its distinct ids present in the program, so
 * replacing an inner call site with a fresh id invalidates both its enclosing
 * definition and any outer cached call (e.g. an inline lambda in `map`). */
[@deriving (show({ with_path: false }), sexp, yojson)]
type pin_witness = {
  pinned: list(Id.t),
  present: list(Id.t),
};

let equal_pin_witness = (a: pin_witness, b: pin_witness): bool =>
  List.equal(Id.equal, a.pinned, b.pinned)
  && List.equal(Id.equal, a.present, b.present);

/* Witness for incremental-eval cache invalidation when probing changes.
 * `ProbeAll` means every probeable subexpression is targeted (settings.probe_all). */
[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_targets =
  | ProbeAll(SubexpProbeTargets.t, option(pin_witness))
  | ProbeTargets(SubexpProbeTargets.t, option(pin_witness));

let equal_probe_targets = (a: probe_targets, b: probe_targets): bool =>
  switch (a, b) {
  | (ProbeAll(a, pin_a), ProbeAll(b, pin_b))
  | (ProbeTargets(a, pin_a), ProbeTargets(b, pin_b)) =>
    SubexpProbeTargets.equal(a, b)
    && Option.equal(equal_pin_witness, pin_a, pin_b)
  | (ProbeAll(_), ProbeTargets(_))
  | (ProbeTargets(_), ProbeAll(_)) => false
  };

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  program_term: Exp.t,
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

/* Observation and stream publication key only on PROPER program
 * structure — ids of the elaborated program the user wrote. Stepped
 * intermediates (administrative structure: Id.invalid temps, fresh ids
 * minted mid-evaluation) have no entry. */
let find_opt = (id: Id.t, map: t): option(entry) =>
  Id.Map.find(map.statics, id);

/* Statics presence (not targets) is what enables incr-entry snapshots
 * and reuse_check hits. */
let has_statics = (map: t): bool => !Id.Map.is_empty(map.statics);

/* For callers (CLI, tests) that evaluate without statics. */
let of_targets = (targets: Sample.targets): t => {
  ...empty,
  targets,
};

/* The applications that make up the pinned call, and what they are in:
 * outermost for the cached call itself, and any inner ones so that replacing
 * an inner call with a fresh id invalidates its enclosing definition too. */
let around_pinned =
    (pinned: option(list(Id.t)), info_map: StaticsBase.Map.t)
    : (Id.Map.t(unit), option(pin_witness)) =>
  switch (pinned) {
  | None => (Id.Map.empty, None)
  | Some(call) =>
    let (around, present_rev) =
      List.fold_left(
        call, ~init=(Id.Map.empty, []), ~f=((ids, present), id) =>
        if (List.mem(present, id, ~equal=Id.equal)) {
          (ids, present);
        } else {
          switch (Id.Map.find(info_map, id)) {
          | None => (ids, present)
          | Some(info) =>
            let ids =
              List.fold_left(
                [id, ...Info.ancestors_of(info)], ~init=ids, ~f=(ids, id) =>
                Id.Map.set(ids, ~key=id, ~data=())
              );
            (ids, [id, ...present]);
          };
        }
      );
    (
      around,
      Some({
        pinned: call,
        present: List.rev(present_rev),
      }),
    );
  };

/* Copies what statics says of the program (Info.program). */
let of_info_map =
    (
      ~probe_all: bool,
      ~targets: Sample.targets,
      ~pinned: option(list(Id.t)),
      info_map: StaticsBase.Map.t,
    )
    : t => {
  let (around_pinned, witness) = around_pinned(pinned, info_map);
  let entry_of =
      (pinned_here, { co_ctx, probe_targets, _ }: Info.program, program_term) => {
    program_term,
    co_ctx,
    probe_targets:
      probe_all
        ? ProbeAll(probe_targets, pinned_here)
        : ProbeTargets(probe_targets, pinned_here),
  };
  let with_inserted = ref([]);
  let statics =
    Id.Map.filter_mapi(info_map, ~f=(~key as id, ~data as info) =>
      switch (info) {
      | Info.InfoExp({ program, _ }) =>
        let pinned_here = Id.Map.mem(around_pinned, id) ? witness : None;
        if (!List.is_empty(program.inserted)) {
          with_inserted := [(pinned_here, program), ...with_inserted^];
        };
        Some(entry_of(pinned_here, program, program.program_term));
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
    );
  let statics =
    List.fold(
      with_inserted^, ~init=statics, ~f=(statics, (pinned_here, program)) =>
      List.fold(program.inserted, ~init=statics, ~f=(statics, e) =>
        Id.Map.set(
          statics,
          ~key=Exp.rep_id(e),
          ~data=entry_of(pinned_here, program, e),
        )
      )
    );
  {
    /* All temporary terms share Id.invalid, so with an entry there the cache
       would answer for any of them. A `case` without rules does not have that
       id (MakeTerm.re). */
    statics: Id.Map.remove(statics, Id.invalid),
    targets,
    pinned,
  };
};
