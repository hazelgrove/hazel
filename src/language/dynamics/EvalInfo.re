open Util;

/* What a run looks for inside an expression of the program: the samples of a
   probe, with what each captures; and, at an application that is part of the
   pinned call, that this call was made. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type target =
  | Probe(Id.t, Sample.capture_spec)
  | InPinned(Id.t, list(Id.t));

/* All that a run looks for inside an expression, itself included: what a
   reused result has the answers to. With every probe on (settings.probe_all)
   these are nearly all its ids. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_targets = MerkleSet.t(target);

let equal_probe_targets: (probe_targets, probe_targets) => bool = MerkleSet.equal;

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  /* The expression of the elaborated program at the id: the one evaluated
     there. Info's elab_term is another thing: what the rule for the
     expression made of it, before the ones around it label it, name it or
     put something else at its id. */
  program_term: Exp.t,
  /* The names that what is recorded for program_term depends on: those it
     reads, and those that the probes inside capture. Probes take theirs from
     the co_ctx of what the user wrote, which has names that program_term
     does not: a module used only for a type of it, say. */
  names: list(Var.t),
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

/* What the run looks for inside each expression of `program`, by its id, from
   the ids that `program` has. Not from the statics of what the user wrote, which
   also has what elaboration leaves out. Terms are compared without their ids,
   so this is what tells that another expression is probed, or that a call of
   the pinned one is another now. None at an id that expressions with different
   targets share. */
let probe_targets_in =
    (~targets: Sample.targets, ~pinned: list(Id.t), program: Exp.t)
    : Id.Map.t(option(probe_targets)) => {
  /* [PERF] A recursive call has many frames of few ids. */
  let in_pinned =
    List.fold(pinned, ~init=Id.Map.empty, ~f=(ids, id) =>
      Id.Map.set(ids, ~key=id, ~data=())
    );
  let found = ref(Id.Map.empty);
  /* The targets found so far in the term being walked. */
  let inside = ref(MerkleSet.empty);
  let walk = (id, continue, t) => {
    let outside = inside^;
    inside := MerkleSet.empty;
    let t = continue(t);
    let look_for = target =>
      inside := MerkleSet.union(MerkleSet.singleton(target), inside^);
    Option.iter(Id.Map.find(targets, id), ~f=spec =>
      look_for(Probe(id, spec))
    );
    if (Id.Map.mem(in_pinned, id)) {
      look_for(InPinned(id, pinned));
    };
    let here = inside^;
    inside := MerkleSet.union(outside, here);
    (here, t);
  };
  let f_exp = (continue, e: Exp.t) => {
    let id = Exp.rep_id(e);
    let (here, e) = walk(id, continue, e);
    let data =
      switch (Id.Map.find(found^, id)) {
      | None => Some(here)
      | Some(Some(other)) when equal_probe_targets(other, here) =>
        Some(other)
      | Some(Some(_) | None) => None
      };
    found := Id.Map.set(found^, ~key=id, ~data);
    e;
  };
  let f_pat = (continue, p: Pat.t) =>
    snd(walk(Pat.rep_id(p), continue, p));
  ignore(Exp.map_term(~f_exp, ~f_pat, program));
  found^;
};

/* Whether statics has info on this expression of the program, or it is a cast
   that statics put around one, as it does around a partial application. Such a
   cast has an id of its own; without an entry there, what is bound to it would
   count as new in each run. */
let rec is_known = (info_map: StaticsBase.Map.t, d: Exp.t): bool =>
  Option.is_some(StaticsBase.Map.lookup_exp(Exp.rep_id(d), info_map))
  || (
    switch (d.term) {
    | Asc(d, _) => is_known(info_map, d)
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

let of_info_map =
    (
      ~targets: Sample.targets,
      ~pinned: option(list(Id.t))=?,
      ~program: Exp.t,
      info_map: StaticsBase.Map.t,
    )
    : t => {
  /* None at an id that two different expressions share: no one term is
     evaluated there. */
  let terms: ref(Id.Map.t(option((Exp.t, String.Set.t)))) =
    ref(Id.Map.empty);
  let captured = (e: Exp.t): list(Var.t) =>
    switch (Id.Map.find(targets, Exp.rep_id(e))) {
    | Some({ refs }) => List.map(refs, ~f=(b: Binding.t) => b.name)
    | None => []
    };
  Exp.iter_with_free_vars(
    ~also_reads=captured,
    program,
    ~f=(program_term, names) => {
      let id = Exp.rep_id(program_term);
      if (is_known(info_map, program_term)) {
        let data =
          switch (Id.Map.find(terms^, id)) {
          | None => Some((program_term, names))
          | Some(Some((other, _)) as term)
              when Exp.fast_equal_with_annotations(other, program_term) => term
          | Some(Some(_) | None) => None
          };
        terms := Id.Map.set(terms^, ~key=id, ~data);
      };
    },
  );
  /* [PERF] Mostly there are no probes and no pin, and so no second walk. */
  let probe_targets_at =
    if (Id.Map.is_empty(targets) && Option.is_none(pinned)) {
      _ => Some(MerkleSet.empty);
    } else {
      let found =
        probe_targets_in(
          ~targets,
          ~pinned=Option.value(pinned, ~default=[]),
          program,
        );
      id => Option.join(Id.Map.find(found, id));
    };
  {
    statics:
      Id.Map.filter_mapi(terms^, ~f=(~key as id, ~data as term) =>
        Option.map2(
          term,
          probe_targets_at(id),
          ~f=((program_term, names), probe_targets) =>
          {
            program_term,
            names: Set.to_list(names),
            probe_targets,
          }
        )
      ),
    targets,
    pinned,
  };
};
