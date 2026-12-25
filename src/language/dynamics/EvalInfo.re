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
  | ProbeAll(option(pin_witness))
  | ProbeTargets(SubexpProbeTargets.t, option(pin_witness));

let equal_probe_targets = (a: probe_targets, b: probe_targets): bool =>
  switch (a, b) {
  | (ProbeAll(pin_a), ProbeAll(pin_b)) =>
    Option.equal(equal_pin_witness, pin_a, pin_b)
  | (ProbeTargets(a, pin_a), ProbeTargets(b, pin_b)) =>
    SubexpProbeTargets.equal(a, b)
    && Option.equal(equal_pin_witness, pin_a, pin_b)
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

/* Whether `d` is the term with this id, but for casts around it */
let rec is_cast_of = (id: Id.t, d: Exp.t): bool =>
  Id.equal(Exp.rep_id(d), id)
  || (
    switch (d.term) {
    | Asc(d, _) => is_cast_of(id, d)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Constructor(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Closure(_)
    | Parens(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Module(_)
    | ModuleExp(_) => false
    }
  );

/* A term's entry is found by the id of its elaboration too, which is what the
   program runs there. That is an id of its own where statics puts a cast
   around the term, as it does around a partial application. Else what is bound
   to it would count as new in each run.

   Only the term that the cast is around has its entry there: the elaboration of
   `type T = Int in e` is that of `e`, whose entry is another. */
let with_elab_ids = (statics: Id.Map.t(entry)): Id.Map.t(entry) =>
  Id.Map.fold(
    statics,
    ~init=statics,
    ~f=(~key, ~data as entry, statics) => {
      let id = Exp.rep_id(entry.elab_term);
      Id.Map.mem(statics, id) || !is_cast_of(key, entry.elab_term)
        ? statics : Id.Map.set(statics, ~key=id, ~data=entry);
    },
  );

let of_info_map =
    (
      ~probe_all: bool,
      ~targets: Sample.targets,
      ~pinned: option(list(Id.t))=?,
      info_map: StaticsBase.Map.t,
    )
    : t => {
  let (around_pinned, witness) = around_pinned(pinned, info_map);
  {
    statics:
      Id.Map.filter_mapi(info_map, ~f=(~key as id, ~data as info) =>
        switch (info) {
        | Info.InfoExp({ elab_term, co_ctx, probe_targets, _ }) =>
          let pinned_here = Id.Map.mem(around_pinned, id) ? witness : None;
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
      )
      |> with_elab_ids,
    targets,
    pinned,
  };
};
