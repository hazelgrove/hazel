open Language;
open Util;

/* The law that the incremental cache rests on. Evaluation looks up an entry by
   the id of the expression that it evaluates, and compares what EvalInfo says
   of that id. Statics makes both, and nothing in the types says that they fit:
   a rule can put another expression at an id than its Info has. So, at every
   expression of the elaborated program that has an entry,

   - the entry's program_term is that expression,
   - its co_ctx has at least the names that the expression reads, and those that
     the probes inside it capture,
   - a let includes the definition's dependencies outside its pattern, and
   - its probe targets include all the probes that evaluation can visit.

   A rule that breaks this gives a stale result after some edit. It must say
   what it puts there (Statics.in_program). */

/* What the entries of `term` have wrong, with a probe on each of its
   expressions and patterns */
let differences = (~ctx=Builtins.ctx_init(Some(Int)), term: Exp.t) => {
  let probe_ids = ref(Id.Map.empty);
  let probe = (continue, t: IdTagged.t(_)) => {
    probe_ids := Id.Map.set(probe_ids^, ~key=IdTagged.rep_id(t), ~data=());
    continue(t);
  };
  ignore(Exp.map_term(~f_exp=probe, ~f_pat=probe, term));
  let probe_ids = probe_ids^;
  let (info_map, elab) = Statics.mk(~probe_ids, CoreSettings.on, ctx, term);
  let eval_info =
    EvalInfo.of_info_map(~probe_all=false, ~targets=Id.Map.empty, info_map);
  let found = ref([]);
  let differs = (id, e: Exp.t, what) =>
    found :=
      [
        Printf.sprintf(
          "%s\n  at %s\n  in the program: %s",
          what,
          Id.show(id),
          QCheck_Util.show_core_exp(e),
        ),
        ...found^,
      ];
  let ids_of = (targets: EvalInfo.probe_targets) => {
    let ids = ref(Id.Set.empty);
    let note = ((id, _)) => {
      ids := Id.Set.add(ids^, id);
      Sexplib.Sexp.Atom("");
    };
    switch (targets) {
    | ProbeAll({ probe_ids })
    | ProbeTargets({ probe_ids }) =>
      ignore(MerkleSet.sexp_of_t(note, probe_ids))
    };
    ids^;
  };
  /* The probes inside the expression being walked, so far */
  let inside = ref(Id.Set.empty);
  let within = (id, walk) => {
    let outside = inside^;
    inside := Id.Map.mem(probe_ids, id) ? Id.Set.singleton(id) : Id.Set.empty;
    let result = walk();
    let here = inside^;
    inside := List.fold(Id.Set.to_list(here), ~init=outside, ~f=Id.Set.add);
    (here, result);
  };
  /* The expressions in a pattern, a type or a malformed label do not run. */
  let run = ref(true);
  let not_run = (continue, t) => {
    let outside = run^;
    run := false;
    let t = continue(t);
    run := outside;
    t;
  };
  /* Compare a program and every one of its suffixes the same way
     the reevaluator does. Otherwise the law walks every shared type
     again for each suffix, including all its names and arguments. */
  let same = Equality.syntactic_with_annotations_remembering();
  /* A let depends on each name of the definition outside the pattern. */
  let check_definition = (e: Exp.t, names) =>
    switch (e.term) {
    | Let(pat, rhs, _) =>
      Option.iter(EvalInfo.find_opt(Exp.rep_id(rhs), eval_info), ~f=def =>
        List.iter(def.co_ctx.uses, ~f=((name, _)) =>
          if (!CoCtx.contains(names, name)
              && !List.mem(Pat.bound_vars(pat), name, ~equal=String.equal)) {
            differs(
              Exp.rep_id(e),
              e,
              "A dependency of the definition is missing from the let: "
              ++ name,
            );
          }
        )
      )
    /* IncrEval.reuse_check tests the reads of a definition on behalf of a
       let only. What every entry must have, of any form, check_entry asks. */
    | _ => ()
    };
  let check_entry = (e, probes, reads) => {
    let id = Exp.rep_id(e);
    switch (EvalInfo.find_opt(id, eval_info)) {
    | None => ()
    | Some({ program_term, co_ctx, probe_targets }) =>
      check_definition(e, co_ctx);
      if (!same.exp(program_term, e)) {
        differs(
          id,
          e,
          "Another program_term: " ++ QCheck_Util.show_core_exp(program_term),
        );
      };
      let missing =
        reads
        /* These two stand for any term in the pattern of a filter. */
        |> List.filter(~f=x =>
             !List.mem(["$e", "$v"], x, ~equal=String.equal)
           )
        |> List.filter(~f=x => !CoCtx.contains(co_ctx, x))
        |> List.dedup_and_sort(~compare=String.compare);
      if (!List.is_empty(missing)) {
        differs(
          id,
          e,
          "Names not in the co_ctx: " ++ String.concat(~sep=", ", missing),
        );
      };
      let ids = ids_of(probe_targets);
      let missing =
        List.filter(Id.Set.to_list(probes), ~f=id => !Id.Set.mem(ids, id));
      if (!List.is_empty(missing)) {
        differs(
          id,
          e,
          "Probe targets that are missing: "
          ++ String.concat(~sep=", ", List.map(missing, ~f=Id.show)),
        );
      };
    };
  };
  /* A suffix shares the program items and runs with earlier bindings
     already in scope. Each such entry must cover just as much as a
     source expression, measured independently of its enclosing module. */
  let item_probes = ref(Id.Map.empty);
  let f_mod = (continue, item: Mod.t) => {
    let id = Mod.rep_id(item);
    let (probes, item) = within(id, () => continue(item));
    item_probes := Id.Map.set(item_probes^, ~key=id, ~data=probes);
    item;
  };
  let rec suffixes = (items: list(Mod.t), captured) =>
    switch (items, captured) {
    | ([item, ...rest], [_, ...tail]) =>
      let probes =
        List.fold(
          Id.Set.to_list(Id.Map.find_exn(item_probes^, Mod.rep_id(item))),
          ~init=suffixes(rest, tail),
          ~f=Id.Set.add,
        );
      if (Option.is_some(Mod.suffix_id(item))) {
        check_entry(
          Mod.suffix(items),
          probes,
          Exp.free_vars(Mod.suffix(captured)),
        );
      };
      probes;
    | _ => Id.Set.empty
    };
  /* As on the enclosing term, a suffix needs only the reads of each
     child, including its probes. A module binds its members in order
     over the children that remain in the suffix. */
  let f_run = (continue, e: Exp.t): Exp.t => {
    let id = Exp.rep_id(e);
    let (probes, child_reads: Exp.t) = within(id, () => continue(e));
    switch (e.term, child_reads.term) {
    | (Module([_, ...items]), Module([_, ...captured])) =>
      ignore(suffixes(items, captured))
    | _ => ()
    };
    let free = Exp.free_vars(child_reads);
    let reads =
      Id.Map.mem(probe_ids, id)
        ? free
          @ List.map(Statics.Map.refs_in(info_map, id), ~f=(b: Binding.t) =>
              b.name
            )
        : free;
    check_entry(e, probes, reads);
    TempGrammar.Exp.(tuple(List.map(reads, ~f=x => var(x))));
  };
  let f_exp = (continue, e) =>
    run^ ? f_run(continue, e) : Exp.fresh(EmptyHole);
  /* A malformed pattern matches nothing, so nothing inside it is sampled. */
  let f_pat = (continue, p: Pat.t) =>
    switch (p.term) {
    | MultiHole(_) => p
    /* Matching goes through all the others. */
    | _ => snd(within(Pat.rep_id(p), () => not_run(continue, p)))
    };
  ignore(
    Exp.map_term(
      ~f_exp,
      ~f_pat,
      ~f_mod,
      ~f_typ=(_, _) => Typ.temp(Unknown(Internal)),
      ~f_label=not_run,
      /* A fact name is never evaluated or matched. Even a pattern kept
         inside an unfinished name cannot sample anything. The statement
         and body are separate children, both walked as usual. */
      ~f_hyp=(_, name) => name,
      elab,
    ),
  );
  List.rev(found^);
};

let check = (~ctx=?, ~what="", term: Exp.t): unit =>
  switch (differences(~ctx?, term)) {
  | [] => ()
  | [first, ..._] as all =>
    Alcotest.failf(
      "%d entries are not of the program's expressions. The first:\n%s\n%s",
      List.length(all),
      first,
      what,
    )
  };

/* For the programs of tests about something else. There are some 1,900 of them
   in the quick tests, and checking their entries took 15 s, so only a full run
   does that. The quick tests have Test_Evaluator_ProgramEntries. */
let check_in_full_run = (term: Exp.t): unit =>
  if (!QuickAndSlow.is_quick_run) {
    check(term);
  };
