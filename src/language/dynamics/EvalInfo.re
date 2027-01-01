open Util;

/* With the pinned call and its distinct ids present in the program, so
 * replacing an inner call site with a fresh id invalidates both its enclosing
 * definition and any outer cached call (e.g. an inline lambda in `map`). */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type pin_witness = {
  pinned: list(Id.t),
  present: list(Id.t),
};

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type probe_targets = {
  all: bool,
  own: SubexpProbeTargets.t,
  full: list(Util.Id.t),
  pin: option(pin_witness),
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
  targets: Sample.targets,
  pinned: option(list(Util.Id.t)),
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
/* Both a pin and a step drawer affect reuse at the sampled site
   and in every enclosing program, even under an implicit type function. */
let enclosing = (id, info) => [id, ...Info.all_ancestors_of(info)];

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
              List.fold_left(enclosing(id, info), ~init=ids, ~f=(ids, id) =>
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
      ~pinned: option(list(Util.Id.t)),
      ~targets: Sample.targets,
      info_map: StaticsBase.Map.t,
    )
    : t => {
  let (around, witness) = around_pinned(pinned, info_map);
  /* Retake only the stepped site and enclosing expressions, including
     implicit type abstractions and casts. */
  let full =
    Id.Map.fold(
      targets,
      ~init=Id.Map.empty,
      ~f=(~key as id, ~data as spec: Sample.capture_spec, acc) =>
      switch (spec.full, Id.Map.find(info_map, id)) {
      | (true, Some(info)) =>
        List.fold(enclosing(id, info), ~init=acc, ~f=(acc, key) =>
          Id.Map.add_multi(acc, ~key, ~data=id)
        )
      | _ => acc
      }
    );
  /* A cast or fixpoint wrapped around the expression has a fresh id.
     Its cache entry depends on exactly the sites of the wrapped program. */
  let entry_of = (program: Info.program, program_term) => {
    program_term,
    co_ctx: program.co_ctx,
    /* Use the representative id even for a module separator, suffix or
       inserted cast. All share the dependencies of the original term. */
    probe_targets: {
      let id = Exp.rep_id(program.program_term);
      {
        all: probe_all,
        own: program.probe_targets,
        full: Option.value(Id.Map.find(full, id), ~default=[]),
        pin:
          switch (witness) {
          | Some(_) when Id.Map.mem(around, id) => witness
          | None
          | Some(_) => None
          },
      };
    },
  };
  let with_inserted = ref([]);
  /* A ModuleStep runs just the remaining items. Share each suffix
     with the checked module, and its projected names with the preceding
     suffix. The caller adds back earlier exports, so only names read by
     the suffix matter. Keep the enclosing module's probes as a bound. */
  let suffixes = ref([]);
  let record_suffixes = (program, items) => {
    let names = CoCtx.program_names(CoCtx.empty);
    let rec go = items =>
      switch (items) {
      | [] => ()
      | [item, ...rest] =>
        switch (StaticsBase.Map.lookup(Mod.rep_id(item), info_map)) {
        | Some(InfoMod({ co_ctx, _ })) =>
          let entry = entry_of(program, Mod.suffix(items));
          suffixes :=
            [
              {
                ...entry,
                co_ctx: names(co_ctx),
              },
              ...suffixes^,
            ];
        /* A bare expression item has only the expression's info. */
        | _ => ()
        };
        go(rest);
      };
    go(items);
  };
  let statics =
    Id.Map.filter_mapi(info_map, ~f=(~key as id, ~data as info) =>
      switch (info) {
      | Info.InfoExp({ program, _ }) =>
        /* The module has an entry at each separator too. Keep them all,
           but the remaining items belong to the same module at each id. */
        switch (program.program_term.term) {
        | Module([_, ...rest]) when Id.equal(id, Info.id_of(info)) =>
          record_suffixes(program, rest)
        | _ => ()
        };
        if (!List.is_empty(program.inserted)) {
          with_inserted := [program, ...with_inserted^];
        };
        Some(entry_of(program, program.program_term));
      | InfoDrv(_)
      | InfoPat(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoMPat(_)
      | InfoLabel(_)
      | InfoHyp(_)
      | Secondary(_) => None
      }
    );
  let statics =
    List.fold(suffixes^, ~init=statics, ~f=(statics, entry) =>
      Id.Map.set(statics, ~key=Exp.rep_id(entry.program_term), ~data=entry)
    );
  let statics =
    List.fold(with_inserted^, ~init=statics, ~f=(statics, program) =>
      List.fold(program.inserted, ~init=statics, ~f=(statics, e) =>
        Id.Map.set(statics, ~key=Exp.rep_id(e), ~data=entry_of(program, e))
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
