open Util;
open Language;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  term: Exp.t,
  elaborated: Exp.t,
  info_map: Statics.Map.t,
  error_ids: list(Id.t),
  warning_ids: list(Id.t),
  completion: option(MakeTerm.completion_snapshot),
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
  catch_up: option(Zipper.t => t),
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
  probe_all: false,
  catch_up: None,
};

/* Statics for the text of [z]: [s] itself unless an edit has outrun it */
let up_to_date = (z: Zipper.t, s: t): t =>
  switch (s.catch_up) {
  | Some(catch_up) => catch_up(z)
  | None => s
  };

let dh_err = (error: string): DHExp.t => Var(error) |> DHExp.fresh;

let too_deep: t = {
  ...empty,
  elaborated: dh_err("Nested too deeply"),
};
let is_too_deep = (statics: t): bool =>
  phys_equal(statics.elaborated, too_deep.elaborated);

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
  let (later, finish) = Exp.pending_lines();
  let found = ref(Id.Map.empty);
  let visit = (continue, t: IdTagged.t(_)) => {
    List.iter(IdTagged.ids(t), ~f=id =>
      if (Option.exists(Id.Map.find(info_map, id), ~f=should_probe)) {
        found := Id.Map.set(found^, ~key=id, ~data=());
      }
    );
    continue(t);
  };
  ignore(
    Exp.map_term(
      ~f_exp=(continue, e) => visit(later(continue), e),
      ~f_pat=visit,
      ~f_mod=visit,
      ~f_mpat=visit,
      term,
    ),
  );
  finish();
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
    ~f=(~key as raw_id, ~data as (), acc) => {
      let id = FunctionSugar.sample_id(raw_id, info_map);
      let refs =
        switch (Statics.Map.lookup_exp(id, info_map)) {
        | Some(_) when ambient(raw_id) => []
        | Some(_) => Statics.Map.refs_in(info_map, id)
        | None =>
          switch (Statics.Map.lookup_pat(id, info_map)) {
          | Some(_) when ambient(raw_id) => []
          | Some(_) => Statics.Map.bound_in(info_map, id)
          | None => []
          }
        };
      let spec: Sample.capture_spec = { refs: refs };
      if (List.is_empty(refs) && Id.Map.mem(acc, id)) {
        acc;
      } else {
        Id.Map.set(acc, ~key=id, ~data=spec);
      };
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

/* Checking source against an expected type can supply labels, rearrange
   fields or insert a type abstraction. A value in the result has already
   been elaborated. If a cast failed but that inference hid the error,
   show the value's own type, synthesized without the expectation. */
let mark_cast = (m, cast, v: Exp.t, ana) => {
  /* A tuple already has its shape even when a field is unfinished.
     A cast waiting for a label hole has not failed. */
  let ready = () =>
    switch (v.term, Ascriptions.head_of(ana)) {
    | (Tuple(es), { term: Prod(ts), _ }) =>
      switch (
        TupleEntry.line_up_all(
          List.map(es, ~f=TupleEntry.value_claim),
          List.map(ts, ~f=Typ.label_claim),
        )
      ) {
      | MayFit(_) => false
      | Fit(_)
      | Misfit => true
      }
    | (Tuple(_), _) => true
    | _ => Ascriptions.is_finished(v)
    };
  /* A callable can itself retain a cast. Only its value is visible. */
  let site = List.last_exn(Exp.value_path(v));
  switch (Statics.Map.lookup_exp(Exp.rep_id(site), m)) {
  | Some({ marks: [], ctx, _ })
      when
        !Ascriptions.is_finished(cast)
        && ready()
        && Option.is_none(Ascriptions.transition(cast)) =>
    let (own, _, _) =
      Statics.uexp_to_info_map(
        ~ctx,
        ~ancestors=[],
        ~only_type=true,
        v,
        Statics.Map.empty,
      );
    let written_size =
      switch (v.term) {
      | Tuple(es) => Some(List.length(es))
      | _ => None
      };
    Statics.set_marks_exp(
      m,
      site,
      [
        ExpectationMismatch({
          ana,
          syn: own.syn_ty,
          written_size,
          is_undecided: false,
        }),
      ],
    );
  | _ => m
  };
};

/* Only inspect strict positions of the displayed term. */
let mark_dynamic_errors = (term, info_map) => {
  let rec visit = (m, e: Exp.t) => {
    switch (e.term) {
    | Match(v, rules) =>
      check(m, Exp.rep_id(e), List.map(rules, ~f=fst), v)
    | Let(p, v, _) => check(m, Exp.rep_id(e), [p], v)
    | Ap(_, { term: Fun(p, _, _, _), _ } as fn, v) =>
      check(m, Exp.rep_id(fn), [p], v)
    | Module(items) =>
      /* Later definitions are suspended until the first pending pattern
         matches. An already bound value can still contain a failed check. */
      let (prefix, pending) = Mod.split_pending(items);
      let m = List.fold(Mod.modval_defs(prefix), ~init=m, ~f=visit);
      switch (pending) {
      | Some(({ term: ModLet(p, v) | ModRenamed(_, p, v), _ } as item, _)) =>
        check(m, Mod.rep_id(item), [p], v)
      | Some(({ term: ModExp(v), _ }, _)) => visit(m, v)
      /* The other items have no definition to evaluate here. */
      | _ => m
      };
    | Asc(v, t) => mark_cast(visit(m, v), e, v, t)
    | If(v, _, _)
    | Seq(v, _)
    | Test(v)
    | HintedTest(v, _)
    | TypAp(v, _)
    | Dot(v, _)
    | UnOp(_, v)
    | Filter(_, v)
    | BinOp(Bool(And | Or), v, _) => visit(m, v)
    | BinOp(_, a, b)
    | Cons(a, b, _)
    | ListConcat(a, b, _)
    | TupleExtension(a, b)
    | Ap(_, a, b) => visit(visit(m, a), b)
    | DeferredAp(f, es) => fields(visit(m, f), es)
    | Tuple(es) => fields(m, es)
    | ListLit((vs, _)) => List.fold(vs, ~init=m, ~f=visit)
    /* No match is attempted inside a function, suspended term, or leaf value. */
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | Constructor(_)
    | Fun(_)
    | TypFun(_)
    | LabelLit(_)
    | LivelitName(_)
    | Var(_)
    | Theorem(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
    | Closure(_)
    | BuiltinFun(_)
    | Parens(_)
    | Projector(_)
    | ModuleExp(_) => m
    };
  }
  and fields = (m, es) =>
    List.fold(es, ~init=m, ~f=(m, e) => visit(m, TupleEntry.value(e)))
  /* A case that coverage could not refute can miss the value actually
     shown. For instance C(L) still has type + C(?) in the result of
     matching it against C(K), and K is all there is of its own sum. Report the existing missing-case error
     with the value that failed, leaving source coverage alone. */
  and check = (m, id, patterns, value) => {
    /* A partial application can be a value and have a supplied argument
       that needs a mark of its own. */
    let m = visit(m, value);
    let misses = p =>
      switch (PatternMatch.matches(Sample.no_targets, p, value).matches) {
      | DoesNotMatch => true
      | Matches(_)
      | IndetMatch => false
      };
    if (!Ascriptions.is_finished(value) || !List.for_all(patterns, ~f=misses)) {
      m;
    } else {
      let missed = marks => [Mark.InexhaustiveMatch(marks, Exp(value))];
      switch (Statics.Map.lookup(id, m)) {
      | Some(
          InfoExp({ marks: [InexhaustiveMatch(_), ..._], _ }) |
          InfoMod({ marks: [InexhaustiveMatch(_), ..._], _ }),
        ) => m
      /* A call can still take a step that supplies a required label. */
      | Some(InfoExp({ user_term, marks, _ })) =>
        Option.is_some(Ascriptions.cast_to_labels(~fn=user_term, value))
          ? m : Statics.set_marks_exp(m, user_term, missed(marks))
      | Some(InfoMod(item)) =>
        Statics.Map.add_info(
          IdTagged.ids(item.user_term),
          InfoMod({
            ...item,
            marks: missed(item.marks),
          }),
          m,
        )
      /* Only an expression or a module binding can match a value. */
      | _ => m
      };
    };
  };
  /* A displayed term can still have written annotations, for instance
     while editing a pattern. The matcher and the cast rules read
     signatures by their closed member references. Keep the displayed
     value exactly as it is, including its labels, and supply just the
     checked annotations to those rules. */
  let written =
    Id.Map.exists(info_map, ~f=info =>
      switch (info) {
      | Info.InfoTyp({ user_term: { term: Sig(Open(_)), _ }, _ }) => true
      | _ => false
      }
    );
  let term =
    if (written) {
      let f_typ = (_, t) =>
        if (!Typ.has_open_sig(t)) {
          t;
        } else {
          switch (Statics.Map.lookup_typ(Typ.rep_id(t), info_map)) {
          | Some({ ctx, ty, _ }) => StaticsBase.embedded_typ(ctx, ty)
          | None => TypeDecl.close(Ctx.empty, t)
          };
        };
      Exp.map_term(~f_typ, term);
    } else {
      term;
    };
  visit(info_map, term);
};

let starting_context = (~is_dynamic_term) =>
  Builtins.ctx_init(is_dynamic_term ? None : Some(Int));

/* A page history keeps statics for display. It must not keep walks too.
   A live editor presents its last completed Info map on refresh. During
   page calculation only editors still on screen carry a walk forward,
   including one waiting for the end of a burst of typing. */
module Walks = {
  let eligible = (~settings: CoreSettings.t, ~is_dynamic_term, ~ctx, ~ana) =>
    settings.statics
    && !is_dynamic_term
    && Option.is_none(ctx)
    && Option.is_none(ana);

  type entry =
    | Saved(Sort.t, Statics.cache)
    | Absent
    | Forgotten;
  type table = ObjectTable.t(Statics.Map.t, entry);
  let live: ref(table) = ref(ObjectTable.create());
  let incoming: ref(option(table)) = ref(None);
  let owner = ref(None);
  let reset = () => {
    live := ObjectTable.create();
    incoming := None;
    owner := None;
  };
  let during = (~key, calculate) => {
    incoming :=
      Option.some_if(Option.equal(String.equal, owner^, Some(key)), live^);
    live := ObjectTable.create();
    owner := Some(key);
    Exn.protect(~finally=() => incoming := None, ~f=calculate);
  };
  let lookup = (table, m) =>
    switch (ObjectTable.find(table, m)) {
    | Some(Saved(root, walk)) => Some((root, walk))
    | Some(Absent | Forgotten)
    | None => None
    };
  let saved = (s: t) =>
    switch (lookup(live^, s.info_map)) {
    | Some(_) as hit => hit
    | None => Option.bind(incoming^, ~f=lookup(_, s.info_map))
    };
  let forget = (s: t) =>
    if (!Id.Map.is_empty(s.info_map)) {
      ObjectTable.set(live^, s.info_map, Forgotten);
      Option.iter(incoming^, ~f=table =>
        ObjectTable.set(table, s.info_map, Forgotten)
      );
    };
  let previous = (~root, s) =>
    Option.bind(saved(s), ~f=((old, walk)) =>
      Option.some_if(Sort.equal(root, old), walk)
    );
  let publish = (~root, m, cache) =>
    if (!Id.Map.is_empty(m)) {
      ObjectTable.set(live^, m, Saved(root, cache));
    };
  /* Undo or a slide change can restore the displayed answer directly.
     Only recover its own walk, never an older version with the same ids. */
  let restore = (~root, s: t) =>
    switch (previous(~root, s)) {
    | Some(_) as walk => walk
    | None when Id.Map.is_empty(s.info_map) => None
    | None =>
      Statics.recalled(
        ~probe_ids=s.probe_ids,
        starting_context(~is_dynamic_term=false),
        s.term,
        s.info_map,
      )
    };
  /* Remember when an active map has no walk (e.g. stitched cells or
     evicted maps) so idle frames do not repeat Statics.recalled. */
  let keep = (~root, s: t) =>
    if (!Id.Map.is_empty(s.info_map)) {
      switch (ObjectTable.find(live^, s.info_map)) {
      | Some(Saved(_) | Absent) => ()
      | Some(Forgotten)
      | None =>
        let entry =
          switch (Option.bind(incoming^, ~f=ObjectTable.find(_, s.info_map))) {
          | Some(Saved(old, walk)) when Sort.equal(root, old) =>
            Saved(old, walk)
          | Some(Absent) => Absent
          | Some(Saved(_) | Forgotten)
          | None =>
            switch (restore(~root, s)) {
            | Some(walk) => Saved(root, walk)
            | None => Absent
            }
          };
        ObjectTable.set(live^, s.info_map, entry);
      };
    };
};

let from_term =
    (
      ~previous=?,
      ~root,
      ~settings,
      ~is_dynamic_term,
      ~ctx=?,
      ~ana=?,
      ~probe_ids=Id.Map.empty,
      term,
    )
    : t => {
  let ctx_init =
    Option.value(~default=starting_context(~is_dynamic_term), ctx);
  let (info_map, elaborated) =
    switch (previous) {
    | Some(before)
        when Walks.eligible(~settings, ~is_dynamic_term, ~ctx, ~ana) =>
      let previous = Walks.restore(~root, before);
      let (m, elab, cache, _) =
        Statics.incremental(~previous, ~probe_ids, ctx_init, term);
      Walks.forget(before);
      Walks.publish(~root, m, cache);
      (m, elab);
    | None
    | Some(_) =>
      Option.iter(previous, ~f=Walks.forget);
      Statics.mk(~ana?, ~probe_ids, settings, ctx_init, term);
    };
  let info_map =
    is_dynamic_term && settings.statics
      ? mark_dynamic_errors(term, info_map) : info_map;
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
  {
    term,
    elaborated,
    info_map,
    error_ids,
    warning_ids,
    completion: None,
    targets,
    probe_ids,
    probe_all: settings.probe_all,
    catch_up: None,
  };
};

let init_from_term = from_term(~root=Exp);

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
      ~previous=?,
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
  let previous =
    if (phys_equal(term, make_term_result.term)) {
      previous;
    } else {
      Option.iter(previous, ~f=Walks.forget);
      None;
    };
  let probe_ids = probe_ids_of_zipper(z);

  let st = {
    ...
      from_term(
        ~root,
        ~previous?,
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
  if (Walks.eligible(~settings, ~is_dynamic_term, ~ctx, ~ana)
      && Sort.equal(root, Sort.Exp)
      && phys_equal(term, make_term_result.term)) {
    remember(entry(~settings, z, st));
  };
  st;
};

let init =
    (
      ~previous=?,
      ~settings: CoreSettings.t,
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
    : {
      Option.iter(previous, ~f=Walks.forget);
      empty;
    };
