open Util;
open Language;

/* Relations that cannot be recovered from individual inspector records. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type query =
  | Detail
  | Binding
  | Body
  | Definition
  | Projection
  | Sort;
[@deriving (show({ with_path: false }), sexp, yojson)]
type relations = {
  /* Positive answers already name their sites. Keep the explicit negatives
     too, so silence is never evidence that a requested detail is absent. */
  absent: list((query, Util.Id.t)),
  pending_eval: list(Util.Id.t),
  probe_sites: option(list(Util.Id.t)),
  targets_of: Util.Id.Map.t(list(Util.Id.t)),
  toplevel: Util.Id.Map.t(Util.Id.t),
  params: Util.Id.Map.t(list(Util.Id.t)),
  functions: Util.Id.Map.t(unit),
  unprobeable: Util.Id.Map.t(unit),
  implied: option(((Util.Direction.t, Util.Id.t), Util.Id.t)),
  definition_bodies: Util.Id.Map.t(Util.Id.t),
  sites: Util.Id.Map.t(list(Util.Id.t)),
  bindings: Util.Id.Map.t(Util.Id.t),
  definitions_of: Util.Id.Map.t(Util.Id.t),
  projections: Util.Id.Map.t(Language.Exp.t),
  sorts: Util.Id.Map.t(Language.Sort.t),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  relations: option(relations),
  /* The previous walk belongs to this editor only. */
  definitions:
    option([@opaque] [@sexp.opaque] [@yojson.opaque] Statics.cache),
  term: Exp.t,
  elaborated: Exp.t,
  info_map: Statics.Map.t,
  error_ids: list(Id.t),
  warning_ids: list(Id.t),
  completion: option(MakeTerm.completion_snapshot),
  stitched: bool, /* term includes other editors */
  targets: Sample.targets, /* Maps expr/pat IDs to capture specs for sampling */
  /* The probes placed in the text that `targets` was computed from. Under
     probe_all the targets are everything, so they do not tell. */
  probe_ids: Id.Map.t(unit),
  /* Whether `targets` was computed under probe_all */
  probe_all: bool,
  /* Set while the program has been edited since these were computed (statics
     waits for a pause in typing): computes them for the text as it is now.
     Only the editor's owner can, which knows what surrounds its program. */
  [@opaque] [@sexp.opaque] [@yojson.opaque]
  catch_up: option((t, Zipper.t) => t),
  revision: int,
  requested: int,
  touched: option(Util.Id.Map.t(unit)),
  mark_grace: bool,
  check_failed: bool,
};

let fresh_revision = {
  let serial = ref(0);
  () => {
    incr(serial);
    serial^;
  };
};
let outdated = (s: t) => !Int.equal(s.requested, s.revision);
let empty: t = {
  relations: None,
  definitions: None,
  term: {
    term: Tuple([]),
    annotation: IdTagged.IdTag.temp(),
  },
  elaborated: {
    term: Tuple([]),
    annotation: IdTagged.IdTag.temp(),
  },
  info_map: Id.Map.empty,
  error_ids: [],
  warning_ids: [],
  completion: None,
  stitched: false,
  targets: Sample.no_targets,
  probe_ids: Id.Map.empty,
  probe_all: false,
  catch_up: None,
  touched: None,
  mark_grace: false,
  check_failed: false,
  revision: 0,
  requested: 0,
};

/* Both paths out of the debounce (the timer and an action that cannot
   wait for it) check the requested program synchronously. Never use this
   to attach the current revision to a reply from another request. */
let finish = (pending: t, check) => {
  let checked: t = check();
  {
    ...checked,
    revision: pending.requested,
    requested: pending.requested,
  };
};

/* Statics for the text of [z]: [s] itself unless an edit has outrun it */
let up_to_date = (z: Zipper.t, s: t): t =>
  switch (s.catch_up) {
  | Some(catch_up) => finish(s, () => catch_up(s, z))
  | None => s
  };

let dh_err = (error: string): DHExp.t => Var(error) |> DHExp.fresh;

/* Predicate for whether a term should be probed when ProbeAll is on.
 * Currently const true - probes all expressions / patterns */
let should_probe = (info: Info.t): bool =>
  switch (info) {
  | InfoExp(_)
  | InfoPat(_) => true
  | _ => false
  };

/* The ids in `term` whose info passes should_probe. info_map also has ids that
 * statics made, as for what a module stands for. They are other ones each
 * time and nothing shows their samples, but as targets they would keep the
 * incremental evaluator from reusing what is around them. */
let all_probeable_ids =
    (term: Exp.t, info_map: Statics.Map.t): Id.Map.t(unit) => {
  let found = ref(Id.Map.empty);
  Exp.each_tag(
    tag =>
      List.iter(tag.ids, ~f=id =>
        if (Option.exists(Id.Map.find(info_map, id), ~f=should_probe)) {
          found := Id.Map.set(found^, ~key=id, ~data=());
        }
      ),
    term,
  );
  found^;
};

/* Compute targets from probe_ids. For each ID, determine whether it's
 * an expression or pattern target, then look up the appropriate refs to capture.
 * When probe_all is enabled, we target everything in `term` that passes
 * should_probe, ignoring the passed probe_ids (which are a subset anyway). */
let compute_targets =
    (
      ~settings: CoreSettings.t,
      ~term: Exp.t,
      ~info_map: Statics.Map.t,
      ~probe_ids: Id.Map.t(unit),
    )
    : Sample.targets => {
  let effective_probe_ids =
    settings.probe_all ? all_probeable_ids(term, info_map) : probe_ids;
  /* AMBIENT sites (probe_all, not an explicit probe) capture no
     environment: only the probe context menu displays it, and a
     sample's env copy of the enclosing bindings was ~80% of the
     retained memory (each of a site's samples ships its own copy of
     every bound list and view). Explicit probes keep their env. */
  let ambient = id => settings.probe_all && !Id.Map.mem(probe_ids, id);
  Id.Map.fold(
    effective_probe_ids,
    ~init=Id.Map.empty,
    ~f=(~key as id, ~data as (), acc) => {
      let refs =
        switch (Statics.Map.lookup_exp(id, info_map)) {
        | Some(_) when ambient(id) => []
        | Some(_) => Statics.Map.refs_in(info_map, id)
        | None =>
          switch (Statics.Map.lookup_pat(id, info_map)) {
          | Some(_) when ambient(id) => []
          | Some(_) => Statics.Map.bound_in(info_map, id)
          | None => []
          }
        };
      let spec: Sample.capture_spec = { refs: refs };
      Id.Map.set(acc, ~key=id, ~data=spec);
    },
  );
};

/* Extract probe IDs directly from zipper's refractors (manuals + ephemerals).
 * Map values to unit since we only need the IDs as keys. */
let probe_ids_of_zipper = (z: Zipper.t): Id.Map.t(unit) =>
  Id.Map.merge_skewed(
    Id.Map.map(Id.Map.of_list(z.refractors.manuals), ~f=_ => ()),
    Id.Map.map(z.refractors.multis.ephemerals, ~f=_ => ()),
    ~combine=(~key as _, _, _) =>
    ()
  );

let probes_differ = (z, statics: t) =>
  !
    Language.Id.Map.equal(
      Unit.equal,
      probe_ids_of_zipper(z),
      statics.probe_ids,
    );

let init_from_term =
    (
      ~settings,
      ~previous=?,
      ~is_dynamic_term,
      ~ctx=?,
      ~ana=?,
      ~probe_ids=Id.Map.empty,
      term,
    )
    : t => {
  let ctx_init =
    Option.value(
      ~default=Builtins.ctx_init(is_dynamic_term ? None : Some(Int)),
      ctx,
    );
  let (info_map, elaborated, definitions) =
    switch (previous) {
    | Some(prev: t)
        when
          settings.CoreSettings.statics
          && !is_dynamic_term
          && Option.is_none(ctx)
          && Option.is_none(ana) =>
      let (m, e, cache) =
        Statics.incremental(
          ~previous=prev.definitions,
          ~probe_ids,
          ctx_init,
          term,
        );
      (m, e, Some(cache));
    | _ =>
      let (m, e) = Statics.mk(~ana?, ~probe_ids, settings, ctx_init, term);
      (m, e, None);
    };
  let error_ids = Statics.Map.error_ids(info_map);
  let warning_ids = Statics.Map.warning_ids(info_map);
  let elaborated =
    switch () {
    | _ when !settings.statics => dh_err("Statics disabled")
    | _ when !settings.dynamics && !settings.elaborate =>
      dh_err("Dynamics & Elaboration disabled")
    | _ => elaborated
    };
  /* A result or a step is shown, not evaluated, so nothing samples it: with
     every probe on, this would walk it at every key. */
  let targets =
    is_dynamic_term
      ? Sample.no_targets
      : compute_targets(~settings, ~term, ~info_map, ~probe_ids);
  let revision = fresh_revision();
  {
    relations: None,
    definitions,
    term,
    elaborated,
    info_map,
    error_ids,
    warning_ids,
    completion: None,
    stitched: false,
    targets,
    probe_ids,
    probe_all: settings.probe_all,
    catch_up: None,
    touched: None,
    mark_grace: false,
    check_failed: false,
    revision,
    requested: revision,
  };
};

/* Recompute only `targets` from the zipper's current refractors, reusing the
 * existing info_map. Used at the end of Editor.Update.calculate to pick up
 * refractor changes made by probe effects (collision cleanup, auto-probe
 * regen), without redoing statics. Most keys change neither the probes nor
 * probe_all, and keep the targets: under probe_all, computing them walks the
 * whole info_map. */
let with_targets = (~settings: CoreSettings.t, z: Zipper.t, s: t): t => {
  let probe_ids = probe_ids_of_zipper(z);
  if (Bool.equal(settings.probe_all, s.probe_all)
      && Id.Map.equal(Unit.equal, probe_ids, s.probe_ids)) {
    s;
  } else {
    {
      ...s,
      targets:
        compute_targets(
          ~settings,
          ~term=s.term,
          ~info_map=s.info_map,
          ~probe_ids,
        ),
      probe_ids,
      probe_all: settings.probe_all,
    };
  };
};

/* Small handoff cache for top-level agent edits. Compare the actual syntax,
   settings and probe IDs: IDs alone do not establish freshness. Full syntax
   deliberately includes whitespace, which can affect incomplete terms. */
type cache_entry = {
  settings: CoreSettings.t,
  source: Segment.t,
  probes: Id.Map.t(unit),
  statics: t,
};
/* Validating a caller's own map must not retain the last six
   documents. The entry can die with the map the caller has. */
let last_inits: PhysMemo.t(Statics.Map.t, cache_entry) = PhysMemo.create();
let offered: ref(list(cache_entry)) = ref([]);
let entry = (~settings, z: Zipper.t, statics: t): cache_entry => {
  settings,
  source: Zipper.unselect_and_zip(~erase_buffer=true, z),
  probes: probe_ids_of_zipper(z),
  statics,
};
let matches = (~settings, z: Zipper.t, e: cache_entry): bool =>
  Poly.equal(settings, e.settings)
  && Id.Map.equal(Unit.equal, probe_ids_of_zipper(z), e.probes)
  && Poly.compare(Zipper.unselect_and_zip(~erase_buffer=true, z), e.source)
  == 0;
let remember = e => PhysMemo.set(last_inits, e.statics.info_map, e);
let offer = (~settings, z: Zipper.t, st: t): unit => {
  let e =
    entry(
      ~settings,
      z,
      {
        ...st,
        definitions: None,
      },
    );
  offered := [e, ...List.filteri(offered^, ~f=(i, _) => i < 3)];
  remember(e);
};
let offered_for = (~settings, z: Zipper.t): option(t) =>
  List.find(offered^, ~f=matches(~settings, z))
  |> Option.map(~f=e => e.statics);
let for_zipper = (~settings, z: Zipper.t, st: t): option(t) =>
  PhysMemo.find(last_inits, st.info_map)
  |> Option.filter(~f=matches(~settings, z))
  |> Option.map(~f=_ => st);

let init =
    (
      ~settings: CoreSettings.t,
      ~previous=?,
      ~is_dynamic_term,
      ~stitch,
      ~ctx=?,
      ~root,
      ~ana=?,
      z: Zipper.t,
    )
    : t => {
  let (make_term_result, completion) =
    MakeTerm.from_zip_for_sem_with_completion(
      ~previous=?
        Option.bind(previous, ~f=(st: t) =>
          Option.map(st.completion, ~f=c => c.completed)
        ),
      z,
      ~root,
    );
  let term = make_term_result.term |> stitch;
  let probe_ids = probe_ids_of_zipper(z);

  let st = {
    ...
      init_from_term(
        ~previous?,
        ~settings,
        ~ctx?,
        ~is_dynamic_term,
        ~ana?,
        ~probe_ids,
        term,
      ),
    completion: Some(completion),
    stitched: !phys_equal(term, make_term_result.term),
  };
  /* The agent's handoff is only valid for the ordinary, unstitched Exp
     editor. Contextual/analysis editors compute their own statics. */
  if (!is_dynamic_term
      && Sort.equal(root, Sort.Exp)
      && Option.is_none(ctx)
      && Option.is_none(ana)
      && phys_equal(term, make_term_result.term)) {
    remember(
      entry(
        ~settings,
        z,
        {
          ...st,
          definitions: None,
        },
      ),
    );
  };
  st;
};

let init =
    (
      ~settings: CoreSettings.t,
      ~previous=?,
      ~is_dynamic_term,
      ~stitch,
      ~root,
      ~ctx=?,
      ~ana=?,
      z: Zipper.t,
    ) =>
  settings.statics
    ? init(
        ~previous?,
        ~settings,
        ~stitch,
        ~ctx?,
        ~is_dynamic_term,
        ~root,
        ~ana?,
        z,
      )
    : empty;
