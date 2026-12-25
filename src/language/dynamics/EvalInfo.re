open Util;

/* The probe targets inside an expression of the program, itself included,
   each with what a sample there captures: what a reused result has samples
   of. With every probe on (settings.probe_all) these are nearly all its ids. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_targets = MerkleSet.t((Id.t, Sample.capture_spec));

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
  targets: Sample.targets /* IDs of expressions/patterns to sample */
};

let empty: t = {
  statics: Id.Map.empty,
  targets: Sample.no_targets,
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

/* The probe targets inside each expression of `program`, by its id, from the
   ids that `program` has. Not from the statics of what the user wrote, which
   also has what elaboration leaves out. Terms are compared without their ids,
   so this is what tells that another expression is probed. None at an id that
   expressions with different targets share. */
let probe_targets_in =
    (~targets: Sample.targets, program: Exp.t)
    : Id.Map.t(option(probe_targets)) => {
  let found = ref(Id.Map.empty);
  /* The targets found so far in the term being walked. */
  let inside = ref(MerkleSet.empty);
  let walk = (id, continue, t) => {
    let outside = inside^;
    inside := MerkleSet.empty;
    let t = continue(t);
    switch (Id.Map.find(targets, id)) {
    | Some(spec) =>
      inside := MerkleSet.union(MerkleSet.singleton((id, spec)), inside^)
    | None => ()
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

/* What statics says of this expression of the program. For a cast that statics
   put around one, as it does around a partial application, that is what it
   says of the expression. Such a cast has an id of its own; without an entry
   there, what is bound to it would count as new in each run. */
let rec info_of = (info_map: StaticsBase.Map.t, d: Exp.t): option(Info.exp) =>
  switch (StaticsBase.Map.lookup_exp(Exp.rep_id(d), info_map)) {
  | Some(_) as info => info
  | None =>
    switch (d.term) {
    | Asc(d, _) => info_of(info_map, d)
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
    | ModuleExp(_) => None
    }
  };

let of_info_map =
    (~targets: Sample.targets, ~program: Exp.t, info_map: StaticsBase.Map.t)
    : t => {
  /* None at an id that two different expressions share: no one term is
     evaluated there. */
  let terms: ref(Id.Map.t(option((Exp.t, list(Var.t))))) =
    ref(Id.Map.empty);
  let f_exp = (continue, program_term: Exp.t) => {
    switch (info_of(info_map, program_term)) {
    | None => ()
    | Some({ co_ctx, _ }) =>
      let data =
        switch (Id.Map.find(terms^, Exp.rep_id(program_term))) {
        | None =>
          Some((program_term, List.map(VarMap.to_list(co_ctx), ~f=fst)))
        | Some(Some((other, _)) as term)
            when Exp.fast_equal_with_annotations(other, program_term) => term
        | Some(Some(_) | None) => None
        };
      terms := Id.Map.set(terms^, ~key=Exp.rep_id(program_term), ~data);
    };
    continue(program_term);
  };
  /* Not the expressions in types, which are not evaluated. */
  ignore(Exp.map_term(~f_exp, ~f_typ=(_, t) => t, program));
  /* [PERF] Mostly there are no probes, and so no second walk. */
  let probe_targets_at =
    if (Id.Map.is_empty(targets)) {
      _ => Some(MerkleSet.empty);
    } else {
      let found = probe_targets_in(~targets, program);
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
            names,
            probe_targets,
          }
        )
      ),
    targets,
  };
};
