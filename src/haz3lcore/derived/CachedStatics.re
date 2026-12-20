open Util;
open Language;

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  term: Exp.t,
  elaborated: Exp.t,
  info_map: Statics.Map.t,
  error_ids: list(Id.t),
  warning_ids: list(Id.t),
  completion: option(MakeTerm.completion_snapshot),
  targets: Sample.targets, /* Maps expr/pat IDs to capture specs for sampling */
  /* The PLACED probe ids (manuals + ephemerals) these targets were built from.
     `targets` also holds ids derived from the program -- probe_all's, and live
     typing's unknown-typed ids -- so it cannot be compared against the
     zipper's probes to detect a probe-set change. This can. */
  probe_ids: Id.Map.t(unit),
  live_typing_info_map: Statics.Map.t,
  live_typing_error_ids: list(Id.t),
};

let empty: t = {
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
  targets: Sample.no_targets,
  probe_ids: Id.Map.empty,
  live_typing_info_map: Id.Map.empty,
  live_typing_error_ids: [],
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

/* Collect all expression and pattern IDs from info_map that pass the should_probe predicate. */
let all_probeable_ids = (info_map: Statics.Map.t): Id.Map.t(unit) =>
  Id.Map.fold(
    info_map, ~init=Id.Map.empty, ~f=(~key as id, ~data as info, acc) =>
    should_probe(info) ? Id.Map.set(acc, ~key=id, ~data=()) : acc
  );

/* Collect IDs of expressions/patterns with partially unknown types.
 * Used for live_typing to automatically probe terms that need dynamic type feedback.
 * Note: We check elab_syn_ty (synthesized) rather than the fixed ty, because
 * an expression like `1 : ?` analyzed against String would have ty=String
 * but elab_syn_ty=Unknown - we need dynamic feedback for the Unknown part. */
let ids_with_unknown_types = (info_map: Statics.Map.t): Id.Map.t(unit) =>
  Id.Map.fold(
    info_map, ~init=Id.Map.empty, ~f=(~key as id, ~data as info, acc) =>
    switch (info) {
    | Info.InfoExp({elab_syn_ty: ty, _}) when Typ.contains_unknown(ty) =>
      Id.Map.set(acc, ~key=id, ~data=())
    | Info.InfoPat({elab_syn_ty: ty, _}) when Typ.contains_unknown(ty) =>
      Id.Map.set(acc, ~key=id, ~data=())
    | _ => acc
    }
  );

/* Compute targets from probe_ids. For each ID, determine whether it's
 * an expression or pattern target, then look up the appropriate refs to capture.
 * When probe_all is enabled, we target everything in info_map that passes
 * should_probe, ignoring the passed probe_ids (which are a subset anyway).
 * When live_typing is enabled, we also include expressions with unknown types. */
let compute_targets =
    (
      ~settings: CoreSettings.t,
      ~info_map: Statics.Map.t,
      ~probe_ids: Id.Map.t(unit),
    )
    : Sample.targets => {
  /* Start with explicit probe IDs */
  let base_ids = probe_ids;
  /* If probe_all is enabled, include all probeable expressions */
  let base_ids =
    settings.probe_all
      ? Id.Map.merge_skewed(
          base_ids, all_probeable_ids(info_map), ~combine=(~key as _, (), ()) =>
          ()
        )
      : base_ids;
  /* If live_typing is enabled, include expressions with unknown types */
  let effective_probe_ids =
    settings.live_typing
      ? Id.Map.merge_skewed(
          base_ids,
          ids_with_unknown_types(info_map),
          ~combine=(~key as _, (), ()) =>
          ()
        )
      : base_ids;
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
      let spec: Sample.capture_spec = {refs: refs};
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

/* The context statics runs under when the editor supplies none. */
let ctx_or_default = (~is_dynamic_term, ctx: option(Ctx.t)): Ctx.t =>
  Option.value(
    ~default=Builtins.ctx_init(is_dynamic_term ? None : Some(Int)),
    ctx,
  );

let init_from_term =
    (
      ~settings,
      ~is_dynamic_term,
      ~ctx=?,
      ~ana=?,
      ~probe_ids=Id.Map.empty,
      term,
    )
    : t => {
  let (info_map, elaborated) =
    Statics.mk(
      ~ana?,
      ~probe_ids,
      settings,
      ctx_or_default(~is_dynamic_term, ctx),
      term,
    );
  let error_ids = Statics.Map.error_ids(info_map);
  let warning_ids = Statics.Map.warning_ids(info_map);
  let elaborated =
    switch () {
    | _ when !settings.statics => dh_err("Statics disabled")
    | _ when !settings.dynamics && !settings.elaborate =>
      dh_err("Dynamics & Elaboration disabled")
    | _ => elaborated
    };
  let targets = compute_targets(~settings, ~info_map, ~probe_ids);
  {
    term,
    elaborated,
    info_map,
    error_ids,
    warning_ids,
    completion: None,
    targets,
    probe_ids,
    live_typing_info_map: Statics.Map.empty,
    live_typing_error_ids: [],
  };
};

/* The live typing pass: statics over the same term, ctx, ana and probes
 * as the static pass that built [s], with [dynamics]' samples narrowed to
 * [sample_focus]. Its errors are the live-reportable marks that pass finds
 * and the static one did not. [ctx], [ana] and [is_dynamic_term] must be
 * the ones [s] was built with. */
let with_live_typing =
    (
      ~settings: CoreSettings.t,
      ~is_dynamic_term,
      ~ctx=?,
      ~ana=?,
      ~sample_focus: Sample.Focus.t,
      ~dynamics: Dynamics.t,
      s: t,
    )
    : t => {
  let (live_typing_info_map, _) =
    Statics.mk(
      ~dynamics=
        Dynamics.filter_by_focus(sample_focus, dynamics)
        |> Dynamics.to_live_typing_map,
      ~ana?,
      ~probe_ids=s.probe_ids,
      settings,
      ctx_or_default(~is_dynamic_term, ctx),
      s.term,
    );
  {
    ...s,
    live_typing_info_map,
    live_typing_error_ids:
      Statics.Map.live_typing_error_ids(
        ~static_error_ids=s.error_ids,
        live_typing_info_map,
      ),
  };
};

/* [s] carrying [from]'s live typing results. */
let with_live_typing_of = (~from: t, s: t): t => {
  ...s,
  live_typing_info_map: from.live_typing_info_map,
  live_typing_error_ids: from.live_typing_error_ids,
};

/* Recompute only `targets` from the zipper's current refractors, reusing the
 * existing info_map. Cheap: O(|probe_ids|) fold. Used at the end of
 * Editor.Update.calculate to pick up refractor changes made by probe
 * effects (collision cleanup, auto-probe regen), without redoing statics. */
let with_targets = (~settings: CoreSettings.t, z: Zipper.t, s: t): t => {
  let probe_ids = probe_ids_of_zipper(z);
  let targets = compute_targets(~settings, ~info_map=s.info_map, ~probe_ids);
  {
    ...s,
    targets,
    probe_ids,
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
let last_inits: ref(list(cache_entry)) = ref([]);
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
let remember = e =>
  last_inits := [e, ...List.filteri(last_inits^, ~f=(i, _) => i < 5)];
let offer = (~settings, z: Zipper.t, st: t): unit => {
  let e = entry(~settings, z, st);
  offered := [e, ...List.filteri(offered^, ~f=(i, _) => i < 3)];
  remember(e);
};
let offered_for = (~settings, z: Zipper.t): option(t) =>
  List.find(offered^, ~f=matches(~settings, z))
  |> Option.map(~f=e => e.statics);
let for_zipper = (~settings, z: Zipper.t, st: t): option(t) =>
  List.find(last_inits^, ~f=e =>
    phys_equal(e.statics.info_map, st.info_map) && matches(~settings, z, e)
  )
  |> Option.map(~f=_ => st);

let init =
    (
      ~settings: CoreSettings.t,
      ~is_dynamic_term,
      ~stitch,
      ~ctx=?,
      ~root,
      ~ana=?,
      z: Zipper.t,
    )
    : t => {
  let (make_term_result, completion) =
    MakeTerm.from_zip_for_sem_with_completion(z, ~root);
  let term = make_term_result.term |> stitch;
  let probe_ids = probe_ids_of_zipper(z);

  let st = {
    ...
      init_from_term(
        ~settings,
        ~ctx?,
        ~is_dynamic_term,
        ~ana?,
        ~probe_ids,
        term,
      ),
    completion: Some(completion),
  };
  /* The agent's handoff is only valid for the ordinary, unstitched Exp
     editor. Contextual/analysis editors compute their own statics. */
  if (!is_dynamic_term
      && Sort.equal(root, Sort.Exp)
      && Option.is_none(ctx)
      && Option.is_none(ana)
      && phys_equal(term, make_term_result.term)) {
    remember(entry(~settings, z, st));
  };
  st;
};

let init =
    (
      ~settings: CoreSettings.t,
      ~is_dynamic_term,
      ~stitch,
      ~root,
      ~ctx=?,
      ~ana=?,
      z: Zipper.t,
    ) =>
  settings.statics
    ? init(~settings, ~stitch, ~ctx?, ~is_dynamic_term, ~root, ~ana?, z)
    : empty;
