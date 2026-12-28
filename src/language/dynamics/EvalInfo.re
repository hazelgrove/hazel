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

/* What is observed in an expression: its result can be kept only while this is
 * the same. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type probing = {
  /* every probeable subexpression is a target (settings.probe_all) */
  all: bool,
  own: SubexpProbeTargets.t,
  /* if the expression is around the pinned call */
  pin: option(pin_witness),
  full: option(Id.t),
};

let equal_probing = (a: probing, b: probing): bool =>
  Bool.equal(a.all, b.all)
  && Option.equal(Id.equal, a.full, b.full)
  && SubexpProbeTargets.equal(a.own, b.own)
  && Option.equal(equal_pin_witness, a.pin, b.pin);

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  program_term: Exp.t,
  co_ctx: CoCtx.t,
  probing,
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
let around_sites =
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
            /* An implicit typfun has no tile, but the evaluator caches it
               with the same dependencies as a written one. */
            let ids =
              List.fold_left(
                [id, ...Info.all_ancestors_of(info)],
                ~init=ids,
                ~f=(ids, id) =>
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
  let (around_pinned, witness) = around_sites(pinned, info_map);
  /* At most one stepping site per editor. Just as with a pin, retake
     the observations of that site and its ancestors (including casts). */
  let full =
    Id.Map.fold(
      targets,
      ~init=[],
      ~f=(~key as id, ~data as spec: Sample.capture_spec, ids) =>
      spec.full ? [id, ...ids] : ids
    );
  let (around_full, _) =
    around_sites(List.is_empty(full) ? None : Some(full), info_map);
  let entry_of =
      (id, { co_ctx, probe_targets, _ }: Info.program, program_term) => {
    program_term,
    co_ctx,
    probing: {
      all: probe_all,
      own: probe_targets,
      full: Id.Map.mem(around_full, id) ? List.hd(full) : None,
      pin: Id.Map.mem(around_pinned, id) ? witness : None,
    },
  };
  let with_inserted = ref([]);
  let statics =
    Id.Map.filter_mapi(info_map, ~f=(~key as id, ~data as info) =>
      switch (info) {
      | Info.InfoExp({ program, _ }) =>
        /* Statics stores this program at every syntax id of the expression.
           Only its representative id occurs in the pinned call's ancestors.
           Recording an inserted cast again from another id can erase its pin. */
        if (!List.is_empty(program.inserted)
            && Id.equal(id, Info.id_of(info))) {
          with_inserted := [(id, program), ...with_inserted^];
        };
        Some(entry_of(id, program, program.program_term));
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
    List.fold(with_inserted^, ~init=statics, ~f=(statics, (id, program)) =>
      List.fold(program.inserted, ~init=statics, ~f=(statics, e) =>
        Id.Map.set(
          statics,
          ~key=Exp.rep_id(e),
          ~data=entry_of(id, program, e),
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
