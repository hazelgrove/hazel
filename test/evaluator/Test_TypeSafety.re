/* Progress and preservation for all programs (POPL 2019).
   Elaboration succeeds and has the program's type. Each step keeps
   that type. With no step left a term is final. For a fully static
   program that means a value of its type or an undefined operation.
   Here [complete] means fully static, a stronger condition than having
   filled every hole in the editor.

   Draw programs with and without holes, unknown types and marks. After
   each edit check the evaluator with the original program's cache.
   Check step prefixes as well when evaluation runs on. Report the
   number of steps checked and each bound separately for both streams. */
open Language;
module Types = Test_Statics_ElabTypes;

/* ---- What the properties are made of ---- */

/* Whether something holds of a term, or where and why it does not */
type verdict =
  | Holds
  | Fails(problem)
and problem = {
  at: Exp.t,
  why: string,
};
let fails = (at, why) =>
  Fails({
    at,
    why,
  });
let (&&&) = (first, second) =>
  switch (first) {
  | Holds => second
  | Fails(_) => first
  };

/* Read a term's type from what it carries. A function names its
   parameter's type, a list that of its elements, a constructor its
   own. A module lists its members in order. At elaboration only, use the
   marks and inferred names to check the casts. */
type said = {
  typ: option(Typ.t),
  /* the first part that its own types do not allow */
  misfit: option(string),
};

/* A tuple with a label hole records its inferred labels on the
   tuple until the cast can supply them. Read just those names and
   check the types of the actual fields, even beneath inserted casts
   and implicit type functions. */
let with_inferred_labels = (info, e: Exp.t, from: Typ.t) =>
  switch (e.term, Typ.written_term(from)) {
  | (Asc(v, _), Prod(ts)) when List.exists(ts, ~f=TupleEntry.label_unknown) =>
    let v = Exp.strip_wrappers(v);
    switch (v.term, Statics.Map.lookup_exp(Exp.rep_id(v), info)) {
    | (
        Tuple(_),
        Some({
          label_inference:
            Some(MultiLabelInference({ introduced_labels, _ })),
          elab_syn_ty,
          _,
        }),
      ) =>
      switch (Typ.written_term(elab_syn_ty)) {
      | Prod(recorded) when List.length(ts) == List.length(recorded) =>
        let field = (t, label) =>
          switch (t, TupleEntry.known_label_name(label)) {
          | (Grammar.Unlabeled(ty), Some(name))
              when List.mem(introduced_labels, name, ~equal=String.equal) =>
            TupleEntry.labeled(name, ty)
          | _ => t
          };
        Typ.temp(Prod(List.map2_exn(ts, recorded, ~f=field)));
      | _ => from
      }
    | _ => from
    };
  | _ => from
  };

/* Wrong arity is marked on the call. Its check of the argument list
   can put an ascription around the whole list or on its tuple entries.
   Count just that inserted cast at the marked call. In particular,
   f() and g() have the same dummy id for their empty arguments. */
let checks_arity = (info, cast: Exp.t) => {
  let rec checks = arg =>
    switch (Exp.strip_wrappers(arg)) {
    | { term: Tuple(entries), _ } =>
      List.exists(entries, ~f=entry => checks(TupleEntry.value(entry)))
    | arg => phys_equal(arg, cast)
    };
  switch (cast.term) {
  | Asc(v, _) when IdTagged.is_elab_ascription(cast, v) =>
    List.exists(Statics.Map.error_ids(info), ~f=id =>
      switch (Statics.Map.lookup_exp(id, info)) {
      | Some({ elab_term: { term: Ap(_, _, arg), _ }, marks, _ }) =>
        List.exists(
          marks,
          ~f=
            fun
            | BadTrivAp(_)
            | BuiltinError(Exactly2Arguments | AtLeast2Arguments) => true
            | _ => false,
        )
        && checks(arg)
      | _ => false
      }
    )
  | _ => false
  };
};

/* A recovery cast may surround the error. Walk its own syntax only,
   including the operand of a cast that has no source id of its own. */
let covers_error = (info, e) => {
  /* Embedded types can have fresh ids. The written parent of a marked
     annotation or type member still has to be inside this cast. */
  let marked_parents =
    List.filter_map(Statics.Map.error_ids(info), ~f=id =>
      switch (Statics.Map.lookup(id, info)) {
      | Some(InfoTyp(_) as ty) => Info.parent_id_of(ty)
      | _ => None
      }
    );
  let marked = id =>
    !Id.equal(id, Id.invalid)
    && (
      Option.exists(Statics.Map.lookup(id, info), ~f=Info.is_error)
      || List.mem(marked_parents, id, ~equal=Id.equal)
    );
  let found = ref(false);
  Exp.each_tag(
    ({ ids, _ }) =>
      found := found^ || List.exists(IdTagged.own_ids(ids), ~f=marked),
    e,
  );
  found^ || checks_arity(info, e);
};

/* A cast can seal a module, leaving out members at any depth. Read
   the members it demands, independently of what statics chose to hide.
   A hole in a written module can supply only its own kind of member. */
let cast_fits = (e: Exp.t, from, to_) => {
  let ctx = Final.variables(from, to_);
  let holes =
    switch (e.term) {
    | Asc(v, _) =>
      switch (Exp.strip_wrappers(v).term) {
      | Module(items) => Mod.holes(items)
      | _ => Sig.no_holes
      }
    | _ => Sig.no_holes
    };
  /* A seal checks a module at the signature it unfolds to. The
     declaration can be a recursive entry even when the implementation
     is a finite literal. Check the same members and kinds there. At a
     repeated pair, only the same instantiations close the proof. */
  let rec fits = (seen, holes, from, to_) =>
    Typ.is_consistent(ctx, from, to_)
    || (
      switch (Typ.head_sig(ctx, from), Typ.head_sig(ctx, to_)) {
      | (Some(s), Some(t)) =>
        let key = ty => Typ.callee(Typ.folded_head(ctx, ty));
        let left = key(from);
        let right = key(to_);
        switch (
          List.find(seen, ~f=((a, b, _, _)) =>
            Typ.fast_equal(a, left) && Typ.fast_equal(b, right)
          )
        ) {
        | Some((_, _, a, b)) =>
          Typ.fast_equal(a, from) && Typ.fast_equal(b, to_)
        | None =>
          let seen = [(left, right, from, to_), ...seen];
          let have = Typ.sig_members(~ctx, s);
          let holes = Sig.holes(~init=holes, Sig.items(s));
          let rec definition = (members, path) =>
            switch (path) {
            | [] => None
            | [x] => Sig.find_type_def(members, x)
            | [x, ...rest] =>
              Option.bind(Sig.find_value(members, x), ~f=t =>
                Option.bind(Typ.head_sig(ctx, t), ~f=inner =>
                  definition(Typ.sig_members(~ctx, inner), rest)
                )
              )
            };
          let instance = Types.instance(definition(have));
          List.for_all(Typ.sig_members(~ctx, t), ~f=(m: Sig.member) =>
            switch (m) {
            | Val(x, ty) =>
              Option.value_map(
                Sig.find_value(have, x), ~default=holes.values, ~f=own =>
                fits(seen, Sig.no_holes, own, instance(ty))
              )
            | TypeAbstract(x, params) =>
              switch (Sig.lookup(have, TypeRoot(x))) {
              | Abstract(_, _, actual) =>
                List.length(actual) == List.length(params)
              | Manifest(actual) =>
                TypKind.consistent(
                  Sig.hidden_kind(params),
                  Kinding.kind_of_typ(ctx, actual),
                )
              | Missing => holes.types
              }
            | TypeManifest(x, ty) =>
              switch (Sig.lookup(have, TypeRoot(x))) {
              | Manifest(own) => Typ.is_consistent(ctx, own, instance(ty))
              | Abstract(_, _, params) =>
                /* When a named module witnesses its own equation,
                   elaboration erases the selected type in the cast.
                   A concrete representation is never that witness. */
                let erased =
                  Typ.type_function(params, Typ.temp(Unknown(Internal)));
                Typ.somewhere(
                  ty =>
                    switch (Typ.written_term(ty)) {
                    | Unknown(Erased(_)) => true
                    | _ => false
                    },
                  ty,
                )
                && Typ.equal_up_to_aliases(ctx, ty, erased);
              | Missing => holes.types
              }
            }
          );
        };
      | _ => false
      }
    );
  fits([], holes, from, to_);
};

let read = (~source=?, ~complete=false, e: Exp.t): said => {
  let misfit = ref(None);
  let note = why =>
    if (Option.is_none(misfit^)) {
      misfit := Some(why());
    };
  let at = (e: Exp.t, said: Types.said) =>
    switch (said) {
    | Type(_) => ()
    | Missing => note(() => "no type for " ++ Types.text(e))
    | Types(ts) =>
      note(() =>
        Printf.sprintf(
          "in %s there are the types %s",
          Types.text(e),
          String.concat(~sep=" and ", List.map(ts, ~f=Typ.pretty_print)),
        )
      )
    | Cast(from, to_) =>
      /* Only recovery from an error may demand a type the operand
         cannot supply, even after sealing. */
      if (Option.exists(source, ~f=info =>
            !cast_fits(e, with_inferred_labels(info, e, from), to_)
            && !covers_error(info, e)
          )) {
        note(() =>
          Printf.sprintf(
            "unmarked cast from %s to %s in %s",
            Typ.pretty_print(from),
            Typ.pretty_print(to_),
            Types.text(e),
          )
        );
      }
    };
  let typ =
    Types.type_of(
      ~stage=
        switch (source) {
        | Some(info) => Elaboration(info)
        | None => Residual(complete)
        },
      ~at,
      Lazy.force(Types.builtins),
      e,
    );
  {
    typ,
    misfit: misfit^,
  };
};

/* A residual can be more precise than its slot. */
let has_type = (~source=?, ~complete=false, e: Exp.t, typ: Typ.t): verdict =>
  switch (read(~source?, ~complete, e)) {
  | { misfit: Some(why), _ } => fails(e, why)
  | { typ: None, _ } => fails(e, "it does not say its type")
  | { typ: Some(t), _ } =>
    Types.at_least(t, Typ.erase_hidden(Ctx.empty, typ))
    || Option.is_none(source)
    && Typ.hides_members(Ctx.empty, typ)
    && Types.at_least(t, Types.published(typ))
      ? Holds
      : fails(
          e,
          "it is of type "
          ++ Typ.pretty_print(t)
          ++ ", not "
          ++ Typ.pretty_print(typ),
        )
  };

let has_static_error = (info_map: Statics.Map.t): bool =>
  List.exists(Statics.Map.error_ids(info_map), ~f=id =>
    switch (Info.marks_of(Id.Map.find_exn(info_map, id))) {
    /* An error in a quotation has no mark of its own. */
    | [] => true
    | marks =>
      List.exists(
        marks,
        ~f=
          fun
          /* An error of the evaluation, which only a result can have */
          | DynamicError(_) => false
          | _ => true,
      )
    }
  );

let has_no_static_error = (e: Exp.t): verdict => {
  /* Each step is checked once. Keeping the previous thousand info
     maps in the editor's cache can exhaust the heap on a long trace.
     We need the marks, without copies at the equivalent cursor ids. */
  let (_, _, info_map) =
    Statics.uexp_to_info_map(
      ~ctx=Builtins.ctx_init(None),
      ~ancestors=[],
      e,
      Statics.Map.empty,
    );
  has_static_error(info_map)
    ? fails(
        e,
        "it has a static error\n"
        ++ String.concat(~sep="\n", Haz3lcore.ErrorPrint.all(info_map)),
      )
    : Holds;
};

/* A missing expression or pattern and a gradual type are separate reasons
   to relax the static guarantee. The latter includes explicit dynamic types
   and types left unknown by statics. See also [unknown_builtins]. */
type gaps = {
  hole: bool,
  typ: bool,
};
/* An abstract selection erased by elaboration has a known type.
   Unknown arguments of that selection still count.
   Only the stronger static guarantees require every type to be known.
   A dynamic annotation and a hole can both hide a failing cast. */
let needs_runtime_checks =
  Typ.somewhere(t =>
    switch (Typ.written_term(t)) {
    | Unknown(Erased(path)) => Typ.has_unknown(path)
    | Unknown(_) => true
    | Sig(s) =>
      List.exists(Sig.items(s), ~f=item =>
        Sig.is_hole(item) || Sig.has_unknown_type(item)
      )
    | _ => false
    }
  );

let gaps = (e: Exp.t): gaps => {
  let hole = ref(false);
  let typ = ref(false);
  let rec f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | LivelitName(_)
    | EmptyHole
    | MultiHole(_)
    | Invalid(_)
    | Undefined => hole := true
    | DrvQuote(drv, _) when Drv.Any.contains_hole(drv) => hole := true
    | Constructor(_, Some(Some(t)))
    | Fun(_, _, Some(t), _) when needs_runtime_checks(t) => typ := true
    /* No other form is a hole, or has a type that the walk does not visit. */
    | _ => ()
    };
    /* A livelit name waits for a model (Triggers.expand_livelit).
       When it has one, check that model for gaps like any argument. */
    switch (e.term) {
    | Ap(_, fn, model) =>
      switch (Exp.strip_wrappers(fn).term) {
      | LivelitName(_) => f_exp(continue, model)
      | _ => continue(e)
      }
    | _ => continue(e)
    };
  };
  let check_hole = (wrap, continue, node) => {
    switch ((wrap(node): Any.t)) {
    | Pat({ term: EmptyHole | MultiHole(_) | Invalid(_), _ })
    | TPat({ term: EmptyHole | MultiHole(_) | Invalid(_), _ })
    | Label({ term: EmptyHole | MultiHole(_) | Invalid(_), _ })
    | Sig({ term: EmptyHole | MultiHole(_) | Invalid(_), _ })
    | Mod({ term: EmptyHole | MultiHole(_) | Invalid(_), _ })
    | Hyp({ term: EmptyHole | MultiHole(_) | Invalid(_), _ })
    | MPat({ term: EmptyHole | MultiHole(_) | Invalid(_), _ }) => hole := true
    /* Other forms in these sorts are not holes. */
    | _ => ()
    };
    continue(node);
  };
  let f_typ = (continue, t) => {
    /* A list as the user wrote it has a type that statics is to settle. */
    if (needs_runtime_checks(t) && !Typ.is_syn_switch(t)) {
      typ := true;
    };
    continue(t);
  };
  ignore(
    Exp.map_term(
      ~f_exp,
      ~f_typ,
      ~f_pat=check_hole(p => Pat(p)),
      ~f_tpat=check_hole(p => TPat(p)),
      ~f_label=check_hole(l => Label(l)),
      ~f_sig=check_hole(s => Sig(s)),
      ~f_mod=check_hole(m => Mod(m)),
      ~f_hyp=check_hole(h => Hyp(h)),
      ~f_mpat=check_hole(p => MPat(p)),
      e,
    ),
  );
  {
    hole: hole^,
    typ: typ^,
  };
};
let has_hole = e => gaps(e).hole;
let has_unknown_type = e => gaps(e).typ;

/* The builtins with a `?` in their type that a program names, given its
   elaboration. A name that the program defines itself is not free in it. */
let unknown_builtins = (elab: Exp.t): list(Var.t) =>
  List.filter(Exp.free_vars(elab), ~f=x =>
    Option.exists(
      Ctx.lookup_var(Builtins.ctx_init(None), x), ~f=(entry: Ctx.var_entry) =>
      needs_runtime_checks(entry.typ)
    )
  );

type endpoint =
  | Finished
  | Size_limit
  | Step_limit;

type trace = {
  steps: int,
  endpoint,
  evaluated: bool,
  complete: bool,
  other_steps: int,
};
type judged =
  | Safe(trace)
  | Breaks(string);

let evaluator_limit = 100_000;
let step_limit = 512;
let size_limit = 3000;

/* A probe may have captured a closure over the local environment. */
let sample_value = (sample: Sample.t) =>
  Substitution.in_exp(Builtins.env_init, sample.value);

/* A probe may be on the body inside transparent wrappers. */
let rec probes = (state, e: Exp.t) =>
  switch (
    Sample.Map.lookup(Exp.rep_id(e), EvaluatorState.get_probes(state)),
    e.term,
  ) {
  | (Some(samples), _) => samples
  | (None, Asc(v, _) | Parens(v) | Projector(_, v)) => probes(state, v)
  | (None, _) => []
  };

/* Measure the result as in EvalResult, with the ordinary display settings. */
let result_editor = e => {
  let settings = Web.Settings.Model.init.core;
  let editor =
    Web.CodeSelectable.Model.mk_from_exp(
      ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
      ~settings,
      ~root=Exp,
      e,
    );
  Web.CodeSelectable.Update.calculate(
    ~settings,
    ~is_dynamic_term=true,
    ~stitch=_ => e,
    ~dynamics=Dynamics.Map.empty,
    ~is_edited=true,
    editor,
  );
};

/* Keep only errors with a place on the page, keyed by the term at fault. */
let displayed_errors = (editor: Web.CodeSelectable.Model.t) => {
  let measured = editor.editor.syntax.measured;
  let info_map = editor.statics.info_map;
  List.fold(editor.statics.error_ids, ~init=Statics.Map.empty, ~f=(shown, id) =>
    switch (Haz3lcore.ErrorSites.located(~info_map, ~measured, id)) {
    | None => shown
    | Some(_) =>
      Id.Map.set(shown, ~key=id, ~data=Id.Map.find_exn(info_map, id))
    }
  );
};

/* Ask for the marks only after deciding what failed independently. */
let classify_observed = (~probe=false, info, e, observed: Final.observation) => {
  switch (observed.required) {
  | [] => observed.status
  | [_, ..._] =>
    /* A probe, unlike a displayed result, can share a function between
       several calls. Give each occurrence its own id as the editor does. */
    let (e, observed) =
      if (probe) {
        let e = Exp.replace_all_ids(e);
        (e, Final.observe(~probe, info, e));
      } else {
        (e, observed);
      };
    Final.classify(~shown=displayed_errors(result_editor(e)), observed);
  };
};

let classify = (~probe=false, info, e) =>
  classify_observed(~probe, info, e, Final.observe(~probe, info, e));

/* A test steps to (), so check each report against the return from that call. */
let test_results = (~complete, info, state) => {
  let agrees = (sample, report: TestMap.instance_report) => {
    let e = sample_value(sample);
    switch (e.term, report.status) {
    | (Atom(Bool(b)), Pass) => b
    | (Atom(Bool(b)), Fail) => !b
    | (Atom(Bool(_)), Indet)
    | (_, Pass | Fail) => false
    | (_, Indet) =>
      /* Any non-Bool value fails the test's unboxing demand. */
      switch (classify(~probe=true, info, e)) {
      | Indeterminate(Undefined_operation | Proposition) => true
      | Value
      | Indeterminate(Hole | Failed_cast | Marked | Unbound) => !complete
      | Unexplained(_) => false
      }
    };
  };
  /* A test can run several times or not at all. The samples of
     executed source sites and the reports must agree in both directions.
     The bodies of the reports include the casts the evaluator saw. */
  let calls =
    Id.Map.filter_mapi(
      EvaluatorState.get_probes(state), ~f=(~key as id, ~data as samples) =>
      switch (Statics.Map.lookup_exp(id, info)) {
      | Some({ user_term: { term: Test(_) | HintedTest(_), _ } as site, _ }) =>
        Some((site, List.length(samples)))
      | _ => None
      }
    );
  let reports = TestMap.to_list(EvaluatorState.get_tests(state));
  let mismatch = ((id, instances): TestMap.report) =>
    switch (Id.Map.find(calls, id), instances) {
    | (
        Some((_, n)),
        [{ exp: { term: Test(body) | HintedTest(body, _), _ }, _ }, ..._],
      ) =>
      let returns = probes(state, body);
      n == List.length(instances)
      && n == List.length(returns)
      && List.for_all2_exn(returns, instances, ~f=agrees)
        ? None : Some(body);
    | (_, [r, ..._]) => Some(r.exp)
    | (_, []) => None
    };
  switch (List.find_map(reports, ~f=mismatch)) {
  | Some(body) =>
    fails(body, "a test did not give the reported Bool or a reason")
  | None =>
    Id.Map.fold(calls, ~init=Holds, ~f=(~key as id, ~data as (site, _), ok) =>
      Option.is_some(TestMap.lookup(id, reports))
        ? ok : fails(site, "a test has no report")
    )
  };
};

/* The evaluator records each return, including separate calls at the same
   site. Close each sample over the library as for the final result. */
let samples = state =>
  EvaluatorState.get_probes(state) |> Id.Map.data |> List.concat;
let rec all = (xs, ~f) =>
  switch (xs) {
  | [] => Holds
  | [x, ...xs] =>
    switch (f(x)) {
    | Holds => all(xs, ~f)
    | Fails(_) as failed => failed
    }
  };

/* Puts the property's name before why it fails, and the term before the step. */
let property = (~after_step_from=?, name, verdict) =>
  switch (verdict) {
  | Holds => Holds
  | Fails(problem) =>
    let step =
      switch (after_step_from) {
      | Some(e) => "after a step from\n" ++ Types.text(e) ++ "\n"
      | None => ""
      };
    Fails({
      ...problem,
      why: name ++ ": " ++ step ++ problem.why,
    });
  };

/* The reasons for indeterminacy. */
let reason =
  fun
  | Final.Hole => "A hole needs filling, as in ? + 1."
  | Failed_cast => "A value fails a type demand, as in (true : ?) + 1."
  | Marked => "Statics marks the operation, as in let (a=a) = (a=3) in a.a."
  | Unbound => "A name has no binding, as in nope + 1."
  | Undefined_operation => "The operation has no value on its arguments, as in 1 / 0."
  | Proposition => "A proposition is not computed, as in forall x -> true.";

/* ---- The properties ---- */

/* A fully static program has no errors, holes or gradual types in the source,
   elaboration or types of the builtins it uses. */
let is_fully_static = (info_map: Statics.Map.t, exp: Exp.t, elab: Exp.t): bool =>
  !has_static_error(info_map)
  && List.for_all(
       [exp, elab],
       ~f=e => {
         let { hole, typ } = gaps(e);
         !hole && !typ;
       },
     )
  && List.is_empty(unknown_builtins(elab));

/* If a program has type typ, so does its elaboration. */
let elaboration_keeps_type = (info, elab: Exp.t, typ: Typ.t): verdict =>
  property("elaboration keeps the type", has_type(~source=info, elab, typ));

/* Every step keeps the program's type. */
let preservation = (~complete, ~check_statics, e, next, typ) =>
  property(
    "preservation",
    ~after_step_from=e,
    has_type(~complete, next, typ)
    &&& (check_statics ? has_no_static_error(next) : Holds),
  );

/* When no step is possible, every strict part is a value or has a reason to stop. */
let progress = status =>
  property(
    "progress",
    switch (status) {
    | Final.Value
    | Indeterminate(_) => Holds
    | Unexplained(e) => fails(e, "no reason to stop")
    },
  );

/* A fully static program can still demand an undefined operation or stop at a proposition. */
let progress_for_static_programs = (e, status) =>
  property(
    "progress for fully static programs",
    switch (status) {
    | Final.Value
    | Indeterminate(Undefined_operation | Proposition) => Holds
    | Indeterminate((Hole | Failed_cast | Marked | Unbound) as why) =>
      fails(e, "expected a value. " ++ reason(why))
    | Unexplained(stuck) => fails(stuck, "no reason to stop")
    },
  );

let final = (~complete, ~probe=false, info, e) => {
  let status = classify(~probe, info, e);
  progress(status)
  &&& (complete ? progress_for_static_programs(e, status) : Holds);
};

/* Every sampled return is final, even if discarded, and a test needs a Bool or a reason. */
let nothing_stuck_inside = (~complete, info, state) =>
  property(
    "nothing stuck inside",
    all(samples(state), ~f=s =>
      final(~complete, ~probe=true, info, sample_value(s))
    )
    &&& test_results(~complete, info, state),
  );

/* The evaluator reports an operation without a result, for the list of the
   problems, exactly if one was tried, also if its value is dropped. */
let errors_are_reported = (e, state) => {
  let tried =
    List.exists(samples(state), ~f=s =>
      !List.is_empty(Final.error_holes(sample_value(s)))
    );
  let reported = !Id.Map.is_empty(EvaluatorState.get_errors(state));
  property(
    "errors are reported",
    Bool.equal(tried, reported)
      ? Holds
      : fails(
          e,
          tried ? "an error is not reported" : "there is no such error",
        ),
  );
};

/* A completed evaluation preserves the program's type. */
let result_keeps_type = (~complete, v, typ) =>
  property("the evaluator preserves the type", has_type(~complete, v, typ));

/* ---- How they are tested ---- */

let breaks = ({ at, why }) => Breaks(why ++ "\n" ++ Types.text(at));

/* Check each step, up to the work limits, and progress when no step is offered. */
let check_casts =
    (~order, ~max_steps, ~complete, ~evaluated, info_map, elab, typ) => {
  let other = ref(0);
  let choose =
    Option.map(order, ~f=seed =>
      Test_Evaluator_Prelude.choose_step(seed, other)
    );
  /* Substitution can expose unelaborated library bodies. Only the
     additional source check needs the program to be library-free. */
  let check_statics = complete && List.is_empty(Exp.free_vars(elab));
  let rec steps = (n, e) => {
    let stop = endpoint =>
      Safe({
        steps: n,
        other_steps: other^,
        endpoint,
        evaluated,
        complete,
      });
    if (n >= max_steps) {
      stop(Step_limit);
    } else if (Test_Evaluator_Prelude.is_larger_than(size_limit, e)) {
      stop(Size_limit);
    } else {
      switch (Test_Evaluator_Prelude.single_step(~choose?, e)) {
      | None =>
        switch (final(~complete, info_map, e)) {
        | Holds => stop(Finished)
        | Fails(problem) => breaks(problem)
        }
      | Some(next) =>
        switch (preservation(~complete, ~check_statics, e, next, typ)) {
        | Fails(problem) => breaks(problem)
        | Holds => steps(n + 1, next)
        }
      };
    };
  };
  /* StepperView also starts with the library substituted. */
  let first = Substitution.in_exp(Builtins.env_init, elab);
  switch (
    property("closing over the library", has_type(~complete, first, typ))
  ) {
  | Holds => steps(0, first)
  | Fails(problem) => breaks(problem)
  };
};

let evaluate = (~prev, info, exp, elab) => {
  let eval_info =
    Test_Evaluator_Prelude.eval_info_with_probes(
      {
        all: true,
        own: [],
      },
      exp,
      info,
    );
  Evaluator.evaluate_and_limit(
    ~prev,
    ~eval_info,
    ~env=Builtins.env_init,
    ~step_limit=evaluator_limit,
    elab,
  );
};

/* Check elaboration, the evaluator and its discarded results, then the stepper. */
let run = (~prev, ~order=?, ~max_steps, info, exp, elab) => {
  let typ =
    Test_Evaluator_Prelude.elaborated_type(info, exp)
    |> Types.at_evaluation(info, Ctx.empty);
  let complete = is_fully_static(info, exp, elab);
  switch (elaboration_keeps_type(info, elab, typ)) {
  | Fails(problem) => (breaks(problem), IncrEval.empty)
  | Holds =>
    switch (evaluate(~prev, info, exp, elab)) {
    | StepLimitExceeded => (
        check_casts(
          ~order,
          ~max_steps,
          ~complete,
          ~evaluated=false,
          info,
          elab,
          typ,
        ),
        IncrEval.empty,
      )
    | LimitedCompleted((v, state)) =>
      let result =
        switch (
          final(~complete, info, v)
          &&& nothing_stuck_inside(~complete, info, state)
          &&& errors_are_reported(elab, state)
          &&& result_keeps_type(~complete, v, typ)
        ) {
        | Fails(problem) => breaks(problem)
        | Holds =>
          check_casts(
            ~order,
            ~max_steps,
            ~complete,
            ~evaluated=true,
            info,
            elab,
            typ,
          )
        };
      (result, EvaluatorState.get_incr_eval(state));
    }
  };
};

/* What a program applies type functions to */
type applied = {
  at_two_types: bool,
  at_labels: bool,
};
let applied = (elab: Exp.t): applied => {
  let all = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | TypAp(f, t) => all := [(Types.text(f), t), ...all^]
    /* No other form applies one. */
    | _ => ()
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, elab));
  let has_label = (t: Typ.t) =>
    switch (Typ.written_term(t)) {
    | Prod(entries) =>
      List.exists(entries, ~f=entry =>
        Option.is_some(TupleEntry.known_label_name(entry))
      )
    /* No other form has labels of its own. */
    | _ => false
    };
  {
    at_two_types:
      List.exists(all^, ~f=((f, t)) =>
        List.exists(all^, ~f=((f', t')) =>
          String.equal(f, f') && !Typ.fast_equal(t, t')
        )
      ),
    at_labels:
      List.exists(all^, ~f=((_, t)) => Typ.somewhere(has_label, t)),
  };
};

/* Each edit starts with the same program and its evaluation cache. */
type case = {
  exp: Exp.t,
  edits: list(ProgramEdits.edit),
  order: option(int),
  may_diverge: bool,
};

/* Most draws show just one result. Keep the full generator in both
   streams, including programs that show every recursive call together.
   Long runs and sweeps add new programs as well as new edits. */
let gen = (~original, st): case => {
  let quick = QuickAndSlow.is_quick_run;
  let wide = !quick && Programs.percent(5, st);
  let size = wide && Programs.percent(20, st) ? Programs.running.size : 1;
  let options =
    original
      ? {
        ...Programs.running,
        shadows: true,
        unknowns: false,
        quotations: Programs.percent(50, st),
        size,
      }
      : {
        ...Programs.running,
        shadows: true,
        stuck: Programs.percent(70, st),
        unknowns: Programs.percent(70, st),
        quotations: Programs.percent(50, st),
        size,
      };
  /* Also exercise other orders, including substituting a definition
     before it has been evaluated. Replay the choices on an edit. */
  let order =
    Programs.percent(25, st)
      ? Some(QCheck.Gen.int_bound(1_000_000, st)) : None;
  let edit = _ =>
    Programs.percent(75, st)
      ? ProgramEdits.Misplace(QCheck.Gen.int_range(0, 5999, st))
      : ProgramEdits.gen(st);
  /* The statics generator draws arbitrary patterns, label builtins and
     mutually recursive functions. Only Programs ensures calls terminate. */
  let labeled = !original && (quick || Programs.percent(10, st));
  let src =
    labeled && Programs.percent(25, st)
      ? {
        let (_, cast, pending) =
          Test_Evaluator_Casts.mixed_tuple(
            ~in_list=Programs.percent(50, st),
            st,
          );
        Programs.pick([cast, pending], st);
      }
      : labeled
          ? Test_Statics_Let.gen_labeled(quick ? 1 : 2, st)
          : quick
              ? Programs.gen_typed(options, st).alone
              : Programs.gen(~one_result=!wide, options, st);
  {
    exp: Programs.parse(src),
    edits: List.init(original && !quick ? 20 : 1, ~f=edit),
    order,
    may_diverge: labeled,
  };
};

/* Each edit gets its own trace. Its evaluation uses the original cache. */
let judge_edit = (~prev, ~order, ~max_steps, exp, edit) => {
  let edited = ProgramEdits.apply(edit, exp);
  let (info, elab) = StandaloneProgram.statics_and_elab(edited);
  let (judged, cache) = run(~prev, ~order?, ~max_steps, info, edited, elab);
  let judged =
    switch (judged) {
    | Breaks(why) =>
      Breaks(
        Printf.sprintf(
          "with %s, %s\nThe edited program:\n%s",
          ProgramEdits.show(edit),
          why,
          Programs.show(edited),
        ),
      )
    | Safe(_) => judged
    };
  (judged, has_static_error(info), !Id.Map.is_empty(cache.reused));
};

/* A labeled let or an edit can introduce an unbounded recursive call.
   Count its checked step prefix separately from a returned result. */
let trace_counts = what => {
  let count = text => QuickAndSlow.aim(what ++ " " ++ text);
  let steps = count("steps checked");
  let other = count("choices beyond the first");
  let finished = count("traces to the end");
  let limited =
    count(Printf.sprintf("traces stopped at %d steps", step_limit));
  let large =
    count(Printf.sprintf("traces over %d expressions", size_limit));
  let ran_on =
    count(Printf.sprintf("evaluations over %d steps", evaluator_limit));
  let record = (~compared, trace: trace) => {
    steps.reached = steps.reached + trace.steps;
    other.reached = other.reached + trace.other_steps;
    QuickAndSlow.reach(
      switch (trace.endpoint) {
      | Finished => finished
      | Size_limit => large
      | Step_limit => limited
      },
    );
    QuickAndSlow.reach(trace.evaluated ? compared : ran_on);
  };
  ([steps, other, finished, limited, large, ran_on], record);
};

/* Count fully static programs separately even though the laws check every draw. */
let coverage = (~original) => {
  let aim = QuickAndSlow.aim;
  let compared = aim(~minimum=20, "compared");
  let complete = aim(~minimum=original ? 20 : 0, "fully static programs");
  let complete_edits = aim(~minimum=original ? 50 : 0, "fully static edits");
  let (program_counts, record_program) = trace_counts("program");
  let (edit_counts, record_edit) = trace_counts("edit");
  let left_out = aim(~minimum=2, "with a quantifier left out");
  let at_two_types = aim("with a type function at two types");
  let at_labels = aim("with one at a type with labels");
  let no_rules = aim("with a case without rules");
  let modules = aim("with a module");
  let theorem = aim("with a theorem");
  let tested = aim(~minimum=1, "with a test");
  let with_error = aim("with an error");

  let edited = aim(~minimum=50, "edits compared");
  let marked = aim(~minimum=1, "edits with an error");
  let reused = aim(~minimum=1, "edits reusing a result");

  let aims =
    [
      compared,
      complete,
      complete_edits,
      left_out,
      at_two_types,
      at_labels,
      no_rules,
      modules,
      theorem,
      tested,
      with_error,
      edited,
      marked,
      reused,
    ]
    @ program_counts
    @ edit_counts;
  let reach = QuickAndSlow.reach;
  let program = (~may_diverge, info, exp, elab, judged) => {
    switch (judged) {
    | Breaks(why) => Alcotest.fail(why)
    | Safe(trace) =>
      record_program(~compared, trace);
      if (!trace.evaluated && !may_diverge) {
        Alcotest.fail("a generated program exceeded the evaluation limit");
      };
      if (has_static_error(info)) {
        reach(with_error);
      };
      let applied = applied(elab);
      List.iter(
        [
          (complete, trace.complete),
          (left_out, Test_ImplicitQuantificationLaws.inserts(elab)),
          (at_two_types, applied.at_two_types),
          (at_labels, applied.at_labels),
          (no_rules, Programs.has_empty_case(exp)),
          (modules, Programs.has_module(exp)),
          (theorem, Programs.has_theorem(exp)),
          (tested, Programs.has_test(exp)),
        ],
        ~f=((aim, is_reached)) =>
        is_reached ? reach(aim) : ()
      );
    };
  };
  let edit = ((result, has_error, did_reuse)) => {
    switch (result) {
    | Breaks(why) => Alcotest.fail(why)
    | Safe(trace) =>
      record_edit(~compared=edited, trace);
      if (trace.complete && trace.evaluated) {
        reach(complete_edits);
      };
      if (has_error) {
        reach(marked);
      };
      if (did_reuse) {
        reach(reused);
      };
    };
  };
  (aims, program, edit);
};

/* Both streams check every program and edit, including incomplete ones. */
let law = (~original) => {
  let max_steps = QuickAndSlow.is_quick_run ? 2 : step_limit;
  let (aims, program, edited) = coverage(~original);
  QuickAndSlow.law(
    ~quick=1,
    ~count=80,
    /* The original stream checks twenty edits per program. Give each
       draw a part so shards can divide the work without sharing a cache. */
    ~parts=original ? 80 : 16,
    ~aims,
    original
      ? "Progress and preservation for fully static programs"
      : "Progress and preservation for all programs",
    QCheck.make(
      ~print=
        ({ exp, order, _ }) =>
          switch (order) {
          | None => Programs.show(exp)
          | Some(seed) =>
            Printf.sprintf(
              "step choices from %d\n%s",
              seed,
              Programs.show(exp),
            )
          },
      ~shrink=
        (drawn, yield) =>
          Programs.shrink(drawn.exp, exp =>
            yield({
              ...drawn,
              exp,
            })
          ),
      gen(~original),
    ),
    ({ exp, edits, order, may_diverge }) => {
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      let (judged, prev) =
        run(~prev=IncrEval.empty, ~order?, ~max_steps, info, exp, elab);
      program(~may_diverge, info, exp, elab, judged);
      List.iter(edits, ~f=edit =>
        edited(judge_edit(~prev, ~order, ~max_steps, exp, edit))
      );
      true;
    },
  );
};

/* Use the same limits and counters as a draw from gen_labeled. */
let recursive_let = () => {
  let (aims, program, _) = coverage(~original=false);
  let check = src => {
    let exp = Programs.parse(src);
    let (info, elab) = StandaloneProgram.statics_and_elab(exp);
    let (judged, _) =
      run(~prev=IncrEval.empty, ~max_steps=step_limit, info, exp, elab);
    program(~may_diverge=true, info, exp, elab, judged);
  };
  let count = (what, expected) => {
    let aim = List.find_exn(aims, ~f=a => String.equal(a.what, what));
    Alcotest.(check(int))(what, expected, aim.reached);
  };
  check("(let (f, g) = (fun x -> f(1), fun y -> 1) in f(1))");
  count("program steps checked", step_limit);
  count(
    Printf.sprintf("program evaluations over %d steps", evaluator_limit),
    1,
  );
  count("compared", 0);
  check("(let (f, g) = (fun x -> 1, fun y -> 1) in f(1))");
  count("program traces to the end", 1);
  count("compared", 1);
  /* The call finished. For static completeness the parameters also need
     known types. */
  check(
    "(let (f : Int -> Int, g : Int -> Int) = (fun x -> 1, fun y -> 1) in f(1))",
  );
  count("fully static programs", 1);
};

/* With fewer [max_steps] than [step_limit] only the first steps are asked about. */
let check_example = (~max_steps=step_limit, info, exp, elab) =>
  switch (fst(run(~prev=IncrEval.empty, ~max_steps, info, exp, elab))) {
  | Safe({ evaluated: false, _ }) =>
    Alcotest.fail("the example exceeded the evaluation limit")
  | Safe({ endpoint: Finished, complete, _ }) => complete
  | Safe({ endpoint: Step_limit, complete, _ }) when max_steps < step_limit => complete
  | Safe(_) => Alcotest.fail("the example exceeded a stepper limit")
  | Breaks(why) => Alcotest.fail(why)
  };

let check_client = (~max_steps=?, src) => {
  let exp = Programs.parse(src);
  let (info, elab) = StandaloneProgram.statics_and_elab(exp);
  check_example(~max_steps?, info, exp, elab)
  || QCheck.Test.fail_report(
       src
       ++ "\nexpected a fully static client\n"
       ++ String.concat(~sep="\n", Haz3lcore.ErrorPrint.all(info)),
     );
};

/* Programs normally picks exhaustive cases and safe divisors and
   exponents. Call the same function just below, at and above a
   literal. Each call tests both a pattern whose payload type is open
   and an operation whose right operand crosses zero. */
let near_a_literal = {
  let gen = st => {
    let n = QCheck.Gen.int_range(1, 100, st);
    let p = Printf.sprintf("C(%d)", n);
    let branch =
      Programs.pick(
        [
          "case C(x) | " ++ p ++ " => true end",
          "let " ++ p ++ " = C(x) in true",
          "(fun " ++ p ++ " -> true)(C(x))",
        ],
        st,
      );
    let use =
      Programs.pick(
        [
          "(" ++ branch ++ ")",
          "test " ++ branch ++ " end",
          "(let _ = (" ++ branch ++ ") in ())",
        ],
        st,
      );
    Printf.sprintf(
      "type T = + C(?) in let f = fun x : Int -> (%s, x %s (x - %d)) in (f(%d), f(%d), f(%d))",
      use,
      Programs.pick(["/", "**"], st),
      n,
      n - 1,
      n,
      n + 1,
    );
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=18,
    "Progress and preservation on either side of a literal",
    QCheck.make(~print=Fn.id, gen),
    src => {
      let exp = Programs.parse(src);
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      ignore(check_example(info, exp, elab));
      true;
    },
  );
};

/* Draw the operands independently, including values at both ends of
   each range. Keep large exponents outside machine range so the
   evaluator rejects them before attempting to allocate a huge result. */
let partial_call = st => {
  module Lists = Test_Evaluator_Builtins_Lists;
  let pick = choices => Programs.pick(choices, st);
  let text = () =>
    pick([{|""|}, {|"a"|}, {|"1"|}, {|"true"|}, {|"-1"|}, "?"]);
  let pattern = () => pick([{|"["|}, {|"a"|}, "?"]);
  let small = () => pick(["0", "1", "(-1)", "?"]);
  let integer = () => pick([small(), "2147483648", "(-2147483649)"]);
  let decimal = () =>
    pick(["0.", "1.", "(-1.)", "2147483648.", "nan", "infinity", "?"]);
  let xs = () => pick(["[]", Lists.literal(Lists.lists.gen(st))]);
  let pairs = () => Test_LabelSoundness.label_value_pairs(st).pairs;
  let color = () => {
    let rgb = "Rgb(" ++ integer() ++ ", " ++ small() ++ ", 0)";
    pick(["Transparent", rgb, "Fade(" ++ rgb ++ ", 50.)"]);
  };
  let nat = () => pick(["0", "1", "?"]);
  let (names, args) =
    pick([
      (["from_lvs"], [pairs]),
      (["head", "tail"], [xs]),
      (["nth"], [xs, () => pick([small(), "8", "1 / 0"])]),
      (["find"], [xs, () => "fun x -> " ++ pick(["false", "true", "?"])]),
      (["assoc"], [() => pick(["[]", "[(0,1)]", "[(0,1),(0,2)]"]), small]),
      (["string_match"], [pattern, text]),
      (["string_replace"], [pattern, text, text]),
      (["string_search"], [pattern, text, integer]),
      (["string_sub"], [text, integer, integer]),
      (["string_unescaped"], [() => pick([text(), {|"\q"|}, {|"\123"|}])]),
      (
        [
          "int_of_string",
          "sint_of_string",
          "nat_of_string",
          "float_of_string",
          "bool_of_string",
        ],
        [text],
      ),
      (["nat_of_int", "sint_of_int"], [integer]),
      (["nat_of_sint"], [small]),
      (["sint_of_nat"], [() => pick([nat(), "2147483648"])]),
      (["int_of_float", "sint_of_float", "nat_of_float"], [decimal]),
      (["int_divide", "int_mod"], [integer, small]),
      (["int_power"], [small, () => pick([small(), "2147483648"])]),
      (["sint_divide", "sint_mod", "sint_power"], [small, small]),
      (["nat_divide", "nat_mod"], [nat, nat]),
      (["nat_power"], [nat, () => pick([nat(), "2147483648"])]),
      (["float_mod"], [decimal, decimal]),
      (["color_lightness"], [color]),
      (
        [
          "color_lighten",
          "color_darken",
          "color_saturate",
          "color_rotate",
          "color_with_lightness",
          "color_fade",
        ],
        [color, decimal],
      ),
      (["color_mix"], [color, color, decimal]),
    ]);
  let name = pick(names);
  let call =
    name
    ++ "("
    ++ String.concat(~sep=", ", List.map(args, ~f=f => f()))
    ++ ")";
  switch (name) {
  | "sint_power"
  | "sint_divide"
  | "sint_mod"
  | "nat_of_sint" => "(use SInt in " ++ call ++ ")"
  | "nat_power"
  | "nat_divide"
  | "nat_mod"
  | "sint_of_nat" => "(use Nat in " ++ call ++ ")"
  | _ => call
  };
};

/* Each operation must progress and preserve its type, including when
   it stops at a hole or a marked error inside a larger result. */
let operations_progress = src => {
  let exp = Programs.parse(src);
  let (info, elab) = StandaloneProgram.statics_and_elab(exp);
  ignore(check_example(info, exp, elab));
  true;
};

let operations_on_any_operands = {
  let gen = st => {
    let pick = options => Programs.pick(options, st);
    let value = () =>
      pick([
        "1",
        {|"a"|},
        "?",
        "A",
        "B(1)",
        "B(true)",
        "[]",
        "[A]",
        "(A, 1)",
        "(1, fun x -> x)",
        "fun x -> A",
        "int_plus(_, ?)",
        "?(_, 1)",
        "fun x -> B(1)",
        "string_length",
        "B",
      ]);
    let number = () => pick(["0", "1", "(-1)", "?"]);
    let comparison = operand =>
      Printf.sprintf(
        "((%s) : ?) %s ((%s) : ?)",
        operand(),
        pick(["==", "!="]),
        operand(),
      );
    let operation = () =>
      switch (pick([`Compare, `Compare, `Module, `List, `Arithmetic])) {
      | `Compare => comparison(value)
      | `Module =>
        let label = () => pick(["?", "a", "b"]);
        let member = () => "type U=(" ++ label() ++ "=Int)";
        if (Programs.percent(50, st)) {
          comparison(() => "{" ++ member() ++ "}");
        } else {
          /* Differing siblings can settle the data comparison even when
             the payloads disagree. The label can then matter again. */
          "(type S = + C(?) in "
          ++ comparison(() =>
               Printf.sprintf(
                 "{%s; let x=C(%s); let y=%s}",
                 member(),
                 pick(["1", "true"]),
                 pick(["0", "1"]),
               )
             )
          ++ ")";
        };
      | `List =>
        /* An empty list can supply the only evidence of a label or function. */
        comparison(() =>
          Test_Evaluator_ListTypes.empty(
            pick(["?", "Int -> Int", "(?=Int)", "(a=Int)", "(b=Int)"]),
          )
        )
      | `Arithmetic =>
        let mode = pick(["", "use SInt in ", "use Nat in "]);
        "(" ++ mode ++ number() ++ pick([" / ", " ** "]) ++ number() ++ ")";
      };
    let payload = pick(["?", "Int", "(a=Int)", "(?=Int)", "(?=Int)"]);
    Printf.sprintf("type T = + A + B(%s) in ", payload)
    ++ {
      let operations =
        [operation(), partial_call(st), partial_call(st), partial_call(st)]
        |> String.concat(~sep=", ");
      Programs.percent(30, st)
        ? "let x = (" ++ operations ++ ") in fun y -> (x, y)"
        : "(" ++ operations ++ ")";
    };
  };
  QuickAndSlow.law(
    ~quick=2,
    ~count=150,
    "Progress and preservation for an operation on any operands",
    QCheck.make(~print=Fn.id, gen),
    operations_progress,
  );
};

let holds_of = (~speed=`Slow, ~max_steps=?, ~require_complete=false, src) =>
  Alcotest.test_case(
    src,
    speed,
    () => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      let complete = check_example(~max_steps?, info, exp, elab);
      if (require_complete && !complete) {
        Alcotest.fail("expected a fully static program");
      };
    },
  );

/* No static error and no hole, and yet the builtin can hide a
   failing cast behind a gradual type. Write the other types explicitly
   because `Some(1)` in an argument of option_bind is `Some@<?>(1)`. */
let names_unknown_builtin = src =>
  Alcotest.test_case(
    "Gradual builtin in " ++ src,
    `Slow,
    () => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      Alcotest.(check(bool))(
        "no other gradual type",
        false,
        has_unknown_type(exp) || has_unknown_type(elab),
      );
      Alcotest.(check(bool))(
        "a gradual type in the builtin",
        true,
        !has_static_error(info) && !List.is_empty(unknown_builtins(elab)),
      );
      Alcotest.(check(bool))(
        "fully static",
        false,
        check_example(info, exp, elab),
      );
    },
  );

/* A definition of the same name whose type is written in full, and a call */
let own_option_bind = "let option_bind : (Option(Int), Int -> Option(Int)) -> Option(Int) = fun (o, f) -> case o | None => None | Some(x) => f(x) end";
let bound_number = "case option_bind(Some(3), fun (x : Int) -> Some(x + 1)) | None => 0 | Some(y) => y end";
/* The result of option_bind has an unknown payload type. Its caller can
   use the string as a number, a Bool or a function without a static error. */
let bound_string = {|case option_bind((Some(1) : Option(Int)), fun (x : Int) -> (Some("s") : Option(String))) | None => |};

/* Present proposed stopping places to the judge without running them.
   A hole elsewhere cannot explain a reducible sibling or an invented error. */
let expect_stop = (msg, expected, e) =>
  Alcotest.(check(bool))(
    msg,
    expected,
    switch (Final.classify(Final.observe(Statics.Map.empty, e))) {
    | Value
    | Indeterminate(_) => true
    | Unexplained(_) => false
    },
  );

let quotations = () =>
  List.iter(
    [
      "of_alfa_exp $e + 1 end",
      "of_alfa_exp $e + ? end",
      "of_alfa_pat $p : Num end",
      "of_alfa_typ $t -> Num end",
      "of_alfa_tpat $a end",
    ],
    ~f=src => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      expect_stop(src, false, exp);
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      ignore(check_example(info, exp, elab));
    },
  );

let arguments = () => {
  let i = Typ.temp(Atom(Int));
  let tag =
    ConstructorMap.Variant("A", ConstructorMap.empty_variant_ann, Some(i));
  let arrow = Typ.temp(Arrow(i, Typ.temp(Sum([tag]))));
  let apply = f =>
    Exp.temp(Ap(Forward, Exp.temp(f), Exp.temp(Atom(Bool(true)))));
  let stored = apply(Constructor("A", Some(Some(arrow))));
  let demand = apply(BuiltinFun("int_of_string"));
  let wrong = (msg, expected, reading) =>
    Alcotest.(check(bool))(msg, expected, Option.is_some(reading.misfit));
  wrong("the constructor stores this argument", true, read(stored));
  wrong(
    "the elaboration must check it",
    true,
    read(~source=Statics.Map.empty, demand),
  );
  wrong(
    "a fully static call must agree",
    true,
    read(~complete=true, demand),
  );
  wrong("a call can expose a failed demand", false, read(demand));
  let label_hole = entry =>
    Grammar.Labeled(IdTagged.IdTag.temp(), Label.temp(EmptyHole), entry);
  let b = Exp.temp(Atom(Bool(true)));
  let pair = Exp.temp(Tuple([Unlabeled(b), label_hole(b)]));
  let target = Typ.temp(Prod([Unlabeled(i), label_hole(Types.unknown)]));
  wrong(
    "a label hole cannot justify a cast of Bool to Int",
    true,
    read(~source=Statics.Map.empty, Exp.temp(Asc(pair, target))),
  );
};

let branches = () => {
  let residual = src => read(Test_Evaluator_Prelude.parse_exp(src));
  let pair =
    Typ.temp(
      Prod([
        Unlabeled(Typ.temp(Atom(Int))),
        Unlabeled(Typ.temp(Atom(Bool))),
      ]),
    );
  let together = src => {
    let { typ, misfit } = residual(src);
    Alcotest.(check(bool))(
      src,
      true,
      Option.is_none(misfit) && Option.exists(typ, ~f=Types.agree(pair)),
    );
  };
  together("if ? then (1, ?) else (?, true)");
  together("case ? | true => (?, true) | false => (1, ?) end");
  Alcotest.(check(bool))(
    "Int and Bool still conflict",
    true,
    Option.is_some(residual("if ? then 1 else true").misfit),
  );
};

let branch_examples = [
  Alcotest.test_case("complementary branch refinements", `Quick, branches),
  holds_of(
    ~speed=`Quick,
    "let a : ? = 1 in let b : ? = true in if ? then (a, ?) else (?, b)",
  ),
  /* Binding the holes too leaves the tuples without outer casts. */
  holds_of(
    ~speed=`Quick,
    "let a : ? = 1 in let b : ? = true in let c : ? = ? in if ? then (a, c) else (c, b)",
  ),
  holds_of(
    ~speed=`Quick,
    "let a : ? = 1 in let b : ? = true in case ? | true => (x=a,y=?) | false => (x=?,y=b) end",
  ),
];

/* Compare against a small exact power. Every intermediate used by
   the estimate must itself fit the simulated host limit. */
let power_fits = ((x, shift, n)) => {
  let base = Z.shift_left(Z.of_int(x), shift);
  let bits = Z.numbits(Z.pow(base, n));
  let too_big = limit => {
    let multiply = (a, b) => {
      let product = Z.mul(a, b);
      if (Z.numbits(product) > limit) {
        QCheck.Test.fail_reportf("a product exceeds the %d-bit limit", limit);
      };
      product;
    };
    FinalOps.oversized_power(
      ~limit,
      ~multiply,
      Bigint.of_zarith_bigint(base),
      Bigint.of_int(n),
    );
  };
  !too_big(bits) && too_big(bits - 1);
};

let power_size =
  QuickAndSlow.law(
    ~quick=24,
    ~count=120,
    "A power fits in its exact bit count and testing it stays within the limit",
    QCheck.triple(
      QCheck.int_range(2, 1000),
      QCheck.int_range(0, 64),
      QCheck.int_range(1, 24),
    ),
    power_fits,
  );

let operations = () => {
  /* Whether to stop here is right, before asking for the marks. */
  let expect_stop = (msg, expected, e) =>
    Alcotest.(check(bool))(
      msg,
      expected,
      switch (Final.observe(Statics.Map.empty, e).status) {
      | Value
      | Indeterminate(_) => true
      | Unexplained(_) => false
      },
    );
  let n = i => Exp.temp(Atom(Int(Bigint.of_int(i))));
  let div = b => Exp.temp(BinOp(Int(Divide), n(8), n(b)));
  let error = (e, err) => Exp.temp(DynamicErrorHole(e, err));
  let parse = s =>
    Exp.temp(
      Ap(
        Forward,
        Exp.temp(BuiltinFun("int_of_string")),
        Exp.temp(Atom(String(s))),
      ),
    );
  expect_stop(
    "an unwritten undefined",
    false,
    Exp.replace_all_ids(Exp.fresh(Undefined)),
  );
  expect_stop("a call still to perform", false, parse("not a number"));
  expect_stop(
    "a partial conversion",
    true,
    error(parse("not a number"), InvalidOfString),
  );
  expect_stop("a defined conversion", false, parse("34"));
  expect_stop("an operation still to perform", false, div(0));
  expect_stop("the right error", true, error(div(0), DivideByZero));
  expect_stop("the wrong error", false, error(div(0), NegativeExponent));
  expect_stop("no error", false, error(div(2), DivideByZero));
  /* Check the two powers on either side of Node's bit limit without
     asking the evaluator to allocate either of them. */
  let overflow = (base, exponent) =>
    error(
      Exp.temp(BinOp(Int(Power), n(base), n(exponent))),
      IntegerTooBig,
    );
  expect_stop("large power that fits", false, overflow(3, 677455664));
  expect_stop("first power too large", true, overflow(3, 677455665));
  expect_stop("negative base", true, overflow(-3, 1000000000));
  /* Both 32-bit estimates straddle the limit. The logarithms to
     base two lie about 0.00075 below and 0.0071 above it. */
  expect_stop("fits after refinement", false, overflow(1830, 99075354));
  expect_stop("too big after refinement", true, overflow(472, 120880893));
  /* The base fits but its cube would need one more bit than Node
     allows. Construct only the base, and test the size check directly. */
  let wide = Bigint.of_zarith_bigint(Z.shift_left(Z.of_int(3), 357913940));
  Alcotest.(check(bool))(
    "a cube too large even as an intermediate",
    true,
    FinalOps.oversized_power(wide, Bigint.of_int(3)),
  );
  /* The mark has to say what went wrong, at the operation itself. */
  let marked = (msg, expected, ~marks, e, op) => {
    let (info, _) = StandaloneProgram.statics_and_elab(e);
    let shown = Statics.set_marks_exp(info, op, marks);
    Alcotest.(check(bool))(
      msg,
      expected,
      switch (Final.classify(~shown, Final.observe(Statics.Map.empty, e))) {
      | Value
      | Indeterminate(Undefined_operation) => true
      | Indeterminate(_)
      | Unexplained(_) => false
      },
    );
  };
  let op = Exp.fresh(BinOp(Int(Divide), n(8), n(0)));
  let hole = Exp.fresh(DynamicErrorHole(op, DivideByZero));
  let within = body => Exp.fresh(Fun(Pat.fresh(Wild), body, None, None));
  let f = within(hole);
  expect_stop(
    "an error without a reason, in a function",
    false,
    within(error(div(2), DivideByZero)),
  );
  let call = (name, args) =>
    Exp.temp(
      Ap(
        Forward,
        Exp.temp(BuiltinFun(name)),
        Exp.temp(Tuple(List.map(args, ~f=x => Grammar.Unlabeled(x)))),
      ),
    );
  let lookup = (name, arg) =>
    call(
      name,
      [IdTagged.FreshGrammar.Exp.list_lit(~ty=Types.unknown, []), arg],
    );
  let missing = key => error(lookup("assoc", key), MissingKey);
  expect_stop("computed key", true, missing(n(3)));
  expect_stop(
    "unfinished key",
    false,
    missing(Exp.temp(BinOp(Int(Plus), n(1), n(2)))),
  );
  expect_stop("indeterminate key", true, missing(Exp.temp(EmptyHole)));
  let nth = lookup("nth");
  expect_stop("unmarked empty lookup", false, nth(Exp.temp(EmptyHole)));
  expect_stop(
    "unfinished index",
    false,
    error(
      nth(Exp.temp(BinOp(Int(Plus), n(1), n(2)))),
      ListIndexOutOfBounds,
    ),
  );
  let s = s => Exp.temp(Atom(String(s)));
  let open_ = Exp.temp(EmptyHole);
  List.iter(
    [
      (true, "string_match", [s("["), s("x")]),
      (false, "string_match", [s("["), open_]),
      (true, "string_replace", [s("["), s("x"), s("y")]),
      (false, "string_replace", [s("["), s("x"), open_]),
      (true, "string_search", [s("["), s("x"), n(0)]),
      (false, "string_search", [s("["), open_, n(0)]),
    ],
    ~f=((expected, name, args)) => {
      let e = call(name, args);
      expect_stop(Types.text(e), expected, error(e, InvalidPattern));
    },
  );
  List.iter(
    [("on its own", hole), ("in a function", f)],
    ~f=((where, e)) => {
      let marked = (msg, expected, marks) =>
        marked(msg ++ " " ++ where, expected, ~marks, e, op);
      marked("the error", true, [DynamicError(DivideByZero)]);
      marked("another error", false, [DynamicError(NegativeExponent)]);
      marked("no mark", false, []);
    },
  );
  expect_stop(
    "numbers compare",
    false,
    Exp.temp(BinOp(Poly(Equals), n(1), n(2))),
  );
  let variant = c =>
    ConstructorMap.Variant(
      c,
      ConstructorMap.empty_variant_ann,
      Some(Types.unknown),
    );
  let sum = Typ.temp(Sum([variant("A"), variant("B")]));
  let tag = c =>
    Exp.temp(
      Constructor(c, Some(Some(Typ.temp(Arrow(Types.unknown, sum))))),
    );
  let wrap = (c, v) => Exp.temp(Ap(Forward, tag(c), v));
  let eq = (x, y) =>
    error(Exp.temp(BinOp(Poly(Equals), x, y)), Incomparable);
  let partial = arg =>
    IdTagged.FreshGrammar.Exp.(
      deferred_ap(builtin_fun("int_plus"), [deferral(InAp), arg])
    );
  expect_stop(
    "unmarked comparison of partial applications",
    false,
    Exp.temp(BinOp(Poly(Equals), partial(open_), partial(n(1)))),
  );
  expect_stop(
    "unfinished captured argument",
    false,
    eq(partial(div(2)), partial(n(1))),
  );
  let values = (x, y) =>
    Exp.fresh(
      Module([Mod.fresh(ModVal(x, n(1))), Mod.fresh(ModVal(y, n(2)))]),
    );
  expect_stop(
    "module members compare by name",
    false,
    eq(values("x", "y"), values("y", "x")),
  );
  let evidence = ty =>
    Exp.fresh(
      Module([
        Mod.fresh(
          ModType(
            TPat.fresh(Var(TyVar.of_written("T"))),
            Typ.temp(Atom(ty)),
          ),
        ),
      ]),
    );
  expect_stop(
    "matching manifest types",
    false,
    eq(evidence(Int), evidence(Int)),
  );
  expect_stop(
    "incompatible manifest types",
    true,
    eq(evidence(Int), evidence(Bool)),
  );
  let left = wrap("A", n(0));
  let right = wrap("A", Exp.temp(Atom(Bool(true))));
  let pair = (k, v) => Exp.temp(Tuple([Unlabeled(n(k)), Unlabeled(v)]));
  expect_stop("the hidden data disagree", true, eq(left, right));
  expect_stop(
    "two different tags",
    false,
    eq(left, wrap("B", Exp.temp(Atom(Bool(true))))),
  );
  expect_stop(
    "an earlier difference",
    false,
    eq(pair(1, left), pair(2, right)),
  );
  let reversed = (k, v) =>
    Exp.temp(Tuple([Unlabeled(v), Unlabeled(n(k))]));
  expect_stop(
    "a later difference",
    false,
    eq(reversed(1, left), reversed(2, right)),
  );
  expect_stop("the same prefix", true, eq(pair(1, left), pair(1, right)));
  expect_stop(
    "a strict sibling",
    false,
    Exp.temp(Tuple([Unlabeled(Exp.temp(EmptyHole)), Unlabeled(div(2))])),
  );
  Alcotest.(check(bool))(
    "an undefined cons tail cannot hide a failed cast in the head",
    true,
    Poly.equal(
      Final.observe(
        Statics.Map.empty,
        Exp.temp(
          Cons(
            Exp.temp(
              Asc(Exp.temp(Atom(Bool(true))), Typ.temp(Atom(Int))),
            ),
            error(div(0), DivideByZero),
            Types.unknown,
          ),
        ),
      ).
        status,
      Final.Indeterminate(Failed_cast),
    ),
  );
};

/* The error of one wrong name is no reason for another theorem to stop. */
let theorem_names = () => {
  let exp =
    Test_Evaluator_Prelude.parse_exp(
      "((theorem 3 = true in 1), (theorem (a, b) = true in 1), (theorem (c, d) = true in 1))",
    );
  let (info, elab) = StandaloneProgram.statics_and_elab(exp);
  let result = Test_Evaluator_Prelude.evaluate(elab);
  let explained = info =>
    switch (Final.classify(Final.observe(info, result))) {
    | Value
    | Indeterminate(_) => true
    | Unexplained(_) => false
    };
  Alcotest.(check(bool))("each has its error", true, explained(info));
  let names =
    List.filter(Statics.Map.error_ids(info), ~f=id =>
      switch (Id.Map.find_exn(info, id)) {
      | InfoHyp(_) => true
      /* No other error is on the name itself. */
      | _ => false
      }
    );
  Alcotest.(check(list(bool)))(
    "with the error of one name missing",
    [false, false, false],
    List.map(names, ~f=id => explained(Id.Map.remove(info, id))),
  );
};

/* Ask about the proposed stop before requiring a visible mark. A missing
   mark would otherwise make even a failed cast look like a missed step. */
let check_cast = (~steps, e) => {
  let judge =
    switch (Final.observe(Statics.Map.empty, e).status) {
    | Unexplained(site) when phys_equal(site, e) => true
    | Indeterminate(Failed_cast | Hole) => false
    | _ => Alcotest.fail("unexpected reason for " ++ Types.text(e))
    };
  Alcotest.(check(bool))("judge on " ++ Types.text(e), steps, judge);
  Alcotest.(check(bool))(
    "stepper on " ++ Types.text(e),
    steps,
    Option.is_some(Test_Evaluator_Prelude.single_step(e)),
  );
};

/* Judge possible stops before the stepper has taken the available steps.
   A seal checks names and manifest definitions, and can forget a member.
   A hole for a type cannot supply a missing value, or conversely. */
let module_casts = () => {
  let one = Exp.fresh(Atom(Int(Bigint.one)));
  let int = Typ.temp(Atom(Int));
  let bool = Typ.temp(Atom(Bool));
  let signature = items =>
    Typ.temp(Sig(Closed(ClosedSig.of_items(items))));
  let x = Sig.val_item("x", int);
  let t = ty => Sig.type_item(~id=Id.mk(), "T", ty);
  let member = Mod.fresh(ModVal("x", one));
  let value =
    Exp.fresh(
      Module([
        member,
        Mod.fresh(ModType(TPat.fresh(Var(TyVar.of_written("T"))), int)),
      ]),
    );
  let cast = (v, items) => Exp.fresh(Asc(v, signature(items)));
  check_cast(~steps=true, cast(value, [x]));
  check_cast(~steps=true, cast(value, [t(int), x]));
  check_cast(~steps=false, cast(value, [t(bool), x]));
  check_cast(~steps=false, cast(value, [x, Sig.val_item("y", int)]));
  let own = signature([x]);
  let both = signature([x, t(int)]);
  let fits = (msg, v, from, to_, expected) =>
    Alcotest.(check(bool))(
      msg,
      expected,
      cast_fits(Exp.fresh(Asc(v, to_)), from, to_),
    );
  fits("leaving out a type", value, both, own, true);
  fits("an absent type", value, own, both, false);
  let sealed = {
    let ctx = Ctx.empty;
    let written = Test_Statics_Prelude.parse_typ("{type T; let x : T}");
    TypeDecl.close(ctx, Typ.resolve_vars(ctx, written));
  };
  fits("hiding a definition", value, both, sealed, true);
  fits("a missing abstract member", value, own, sealed, false);
  fits("a seal does not disclose its type", value, sealed, both, false);
  fits(
    "a plain unknown is no sharing witness",
    value,
    sealed,
    signature([t(Typ.temp(Unknown(Internal))), x]),
    false,
  );
  let recursive =
    Test_Statics_Prelude.parse_typ(
      "rec R -> { type T; let x:T; let back:[R] }",
    )
    |> Typ.resolve_vars(Ctx.empty)
    |> TypeDecl.close(Ctx.empty);
  let back = Sig.val_item("back", Typ.temp(List(recursive)));
  fits(
    "a finite module at a recursive signature",
    value,
    signature([x, t(int), back]),
    recursive,
    true,
  );
  fits(
    "a wrong representation at a recursive signature",
    value,
    signature([x, t(bool), back]),
    recursive,
    false,
  );
  fits(
    "a value at the wrong representation",
    value,
    signature([x, t(bool)]),
    sealed,
    false,
  );
  check_cast(~steps=true, Exp.fresh(Asc(value, sealed)));
  check_cast(
    ~steps=false,
    Exp.fresh(Asc(Exp.fresh(Module([member])), sealed)),
  );
  fits(
    "a different value type",
    value,
    both,
    signature([Sig.val_item("x", bool)]),
    false,
  );
  let type_hole = Mod.fresh(ModType(TPat.fresh(EmptyHole), int));
  let module_hole = Exp.fresh(Module([type_hole]));
  fits(
    "a type name can be T",
    module_hole,
    signature([]),
    signature([t(int)]),
    true,
  );
  fits("a type name cannot be x", module_hole, signature([]), own, false);
  let pending = Mod.fresh(ModLet(Pat.fresh(Var("x")), one));
  let project = items =>
    Exp.fresh(Dot(Exp.fresh(Module(items)), Label.temp(Label("x"))));
  let stuck = Mod.fresh(ModLet(Pat.fresh(EmptyHole), one));
  expect_stop(
    "a pending shadow hides x",
    true,
    project([member, stuck, pending]),
  );
  expect_stop("a prior binding can step", false, project([member, stuck]));
  expect_stop(
    "a member can still bind",
    false,
    Exp.fresh(Module([pending])),
  );
  /* A module containing a hole or guarded by a signature can still lift
     into a labeled singleton tuple (a=?). */
  let prod_a_hole =
    Typ.temp(
      Prod([
        Labeled(
          IdTagged.IdTag.temp(),
          Label.temp(Label("a")),
          Typ.temp(Unknown(Hole(EmptyHole))),
        ),
      ]),
    );
  let mod_with_hole = Exp.fresh(Module([Mod.fresh(EmptyHole)]));
  check_cast(~steps=true, Exp.fresh(Asc(mod_with_hole, prod_a_hole)));
  let guarded_mod =
    Exp.fresh(
      Asc(
        Exp.fresh(Module([member, Mod.fresh(EmptyHole)])),
        Typ.any_module,
      ),
    );
  check_cast(~steps=true, Exp.fresh(Asc(guarded_mod, prod_a_hole)));
};

/* Hiding T forgets its definition, but a client still knows how many
   arguments T takes. Exercise the cast directly, before a guard through
   unknown could reject the demand for a different reason. */
let module_arities = () => {
  let typ = Test_Statics_Prelude.parse_typ;
  let families =
    List.map(
      [
        ("Int", "{type T}"),
        ("abs a -> a", "{type T(a)}"),
        ("abs (a,b) -> (a,b)", "{type T(a,b)}"),
      ],
      ~f=((def, decl)) =>
      (typ(def), TypeDecl.close(Ctx.empty, typ(decl)))
    );
  let check = (~steps, def, target) => {
    let t =
      Mod.fresh(ModType(TPat.fresh(Var(TyVar.of_written("T"))), def));
    check_cast(~steps, Exp.fresh(Asc(Exp.fresh(Module([t])), target)));
  };
  List.iteri(families, ~f=(i, (def, hidden)) =>
    List.iteri(
      families,
      ~f=(j, (want, target)) => {
        let steps = i == j;
        check(~steps, def, target);
        let erased = Typ.temp(Unknown(Erased(hidden)));
        check(~steps, erased, target);
        let manifest =
          Typ.temp(
            Sig(
              Closed(
                ClosedSig.of_items([Sig.type_item(~id=Id.mk(), "T", want)]),
              ),
            ),
          );
        check(~steps, erased, manifest);
      },
    )
  );
};

let recursive_labels = () => {
  let typ = Test_Statics_Prelude.parse_typ;
  let family = typ("rec R -> abs a -> (x=a)");
  let rec nested = n =>
    n == 0 ? typ("Int") : Typ.temp(TypParamAp(family, nested(n - 1)));
  let cast = ty => Exp.fresh(Asc(Exp.fresh(Atom(Int(Bigint.one))), ty));
  check_cast(~steps=true, cast(nested(3)));
  /* It does not come back to itself, so its labels end, however many. */
  check_cast(~steps=true, cast(nested(18)));
  check_cast(~steps=false, cast(typ("rec R -> (x=R)")));
  let growing = typ("rec R -> abs a -> (x=R([a]))");
  check_cast(
    ~steps=false,
    cast(Typ.temp(TypParamAp(growing, typ("Int")))),
  );
};

let nested_casts = () => {
  let one = Exp.fresh(Atom(Int(Bigint.one)));
  let hole = Exp.fresh(EmptyHole);
  let cast = (v, t) =>
    Exp.fresh(Asc(v, Test_Statics_Prelude.parse_typ(t)));
  let twice = (v, a, b) => cast(cast(v, a), b);
  check_cast(~steps=false, cast(one, "Bool"));
  check_cast(~steps=true, twice(one, "Bool", "Bool"));
  check_cast(~steps=false, twice(one, "Bool", "Int"));
  check_cast(~steps=true, twice(one, "(Int, ?)", "(?, Bool)"));
  check_cast(~steps=true, twice(one, "[Int]", "[?]"));
  check_cast(~steps=true, twice(hole, "[Int]", "[?]"));
  check_cast(~steps=true, twice(hole, "[?]", "[Int]"));
  check_cast(~steps=true, twice(hole, "[Int] -> Int", "[?] -> Int"));
  check_cast(~steps=true, twice(hole, "[?] -> Int", "[Int] -> Int"));
  check_cast(~steps=false, twice(hole, "(a=Int)", "(?=Int)"));
  check_cast(~steps=true, cast(twice(one, "Bool", "Int"), "Bool"));
  check_cast(~steps=false, cast(twice(hole, "Bool", "Int"), "Bool"));
};

let observations = () => {
  let one = Exp.temp(Atom(Int(Bigint.one)));
  let hole = Exp.temp(EmptyHole);
  let wild = Pat.fresh(Wild);
  let lit = Pat.fresh(Atom(Int(Bigint.one)));
  let pair = (x, y) => Exp.temp(Tuple([Unlabeled(x), Unlabeled(y)]));
  let bind = (p, v) => Exp.temp(Let(p, v, one));
  let cast = (v, t) => Exp.temp(Asc(v, Typ.temp(t)));
  let labeled = (n, x) => TupleEntry.labeled(n, x);
  let ab = Exp.temp(Tuple([labeled("a", one), labeled("b", hole)]));
  let ba = Pat.fresh(Tuple([labeled("b", wild), labeled("a", lit)]));
  let row =
    Exp.temp(
      Tuple([
        labeled("a", one),
        Labeled(IdTagged.IdTag.temp(), Label.temp(EmptyHole), one),
      ]),
    );
  let ask = (builtin, receiver, name) =>
    Exp.temp(
      Ap(
        Forward,
        Exp.temp(BuiltinFun(builtin)),
        pair(receiver, Exp.temp(LabelLit(name))),
      ),
    );
  List.iter(
    ["project_labels", "select_labels", "omit_labels"],
    ~f=builtin => {
      expect_stop("a tuple supplies a", false, ask(builtin, ab, "a"));
      expect_stop(
        "a module cannot supply tuple entries",
        true,
        ask(builtin, Exp.temp(Module([])), "a"),
      );
      expect_stop(
        "a label is not a tuple",
        true,
        ask(builtin, Exp.temp(LabelLit("b")), "a"),
      );
    },
  );
  let distinct =
    Test_Evaluator_Prelude.parse_and_evaluate(
      {|[(label="a", value=1), (label="b", value=1)]|},
    );
  expect_stop(
    "equal values with distinct labels still form a tuple",
    false,
    Exp.temp(Ap(Forward, Exp.temp(BuiltinFun("from_lvs")), distinct)),
  );
  let omit = ask("omit_labels", row, _);
  expect_stop("the hole could supply b", true, omit("b"));
  expect_stop("the hole cannot supply another a", false, omit("a"));
  let plain =
    Grammar.Labeled(
      IdTagged.IdTag.temp(),
      Label.temp(ExplicitNonlabel),
      hole,
    );
  expect_stop(
    "the _ keeps a singleton a tuple",
    true,
    Exp.temp(Tuple([plain])),
  );
  expect_stop(
    "a leftover explicit nonlabel",
    false,
    Exp.temp(Tuple([plain, Unlabeled(one)])),
  );
  expect_stop("a wildcard needs no observation", false, bind(wild, hole));
  expect_stop("a literal needs an atom", true, bind(lit, hole));
  expect_stop(
    "a literal mismatch needs a coverage error",
    false,
    bind(lit, Exp.temp(Atom(Int(Bigint.zero)))),
  );
  /* Being marked is evidence about just this mismatch. It cannot
     turn a possible step into a final result. */
  let zero = Exp.fresh(Atom(Int(Bigint.zero)));
  let missed = Exp.fresh(Let(lit, zero, one));
  let fits = Exp.fresh(Let(lit, one, zero));
  let mark = (site, value) => {
    let (m, _) = StandaloneProgram.statics_and_elab(site);
    Statics.set_marks_exp(m, site, [InexhaustiveMatch([], Exp(value))]);
  };
  let check = (msg, expected, shown, e) =>
    Alcotest.(check(bool))(
      msg,
      expected,
      switch (Final.classify(~shown, Final.observe(Statics.Map.empty, e))) {
      | Indeterminate(Marked) => true
      | _ => false
      },
    );
  check("the rejected value", true, mark(missed, zero), missed);
  check("a different value", false, mark(missed, one), missed);
  check("a different site", false, mark(fits, zero), missed);
  check("a match still steps", false, mark(fits, one), fits);
  expect_stop("a tuple can be matched by name", false, bind(ba, ab));
  /* Judge the match itself, before source checking removes repeated
     labels. Each occurrence needs a field of its own. */
  let raw_match = (src, expected) =>
    switch (Test_Evaluator_Prelude.parse_exp(src).term) {
    | Match(v, [(p, _)]) =>
      let actual = Final.pattern(p, Exp.strip_wrappers(v));
      Alcotest.(check(bool))(src, true, Poly.equal(expected, actual));
    | _ => Alcotest.fail(src)
    };
  expect_stop(
    "a later arm ruled out by the prefix cannot block a choice",
    false,
    Test_Evaluator_Prelude.parse_exp("case 1::? | ? => 1 | [2] => 2 end"),
  );
  raw_match("case (a=1,b=2) | (a=x,a=y) => x end", FinalPattern.Next);
  raw_match("case (a=1,a=2) | (a=x,a=y) => x end", Select);
  raw_match("case (a=1,?=2) | (a=x,a=y) => x end", Next);
  raw_match("case (a=1,?=2) | (a=x,b=y) => x end", Blocked);
  raw_match("case (a=1,b=2,a=3) | (a=x,a=y,b=z) => x end", Blocked);
  raw_match("case (a=1,b=2,a=3) | (a=x,a=y,z) => x end", Next);
  /* Ask the judge about the match after the scrutinee has stepped.
     Running the whole program alone would never test an early stop. */
  let through = (src, v, expected) => {
    let exp = Test_Evaluator_Prelude.parse_exp(src);
    let (info, elab) = StandaloneProgram.statics_and_elab(exp);
    ignore(check_example(info, exp, elab));
    switch (elab.term) {
    | Match(_, [(p, _), ..._]) =>
      Alcotest.(check(bool))(
        src,
        true,
        Poly.equal(expected, Final.pattern(p, v)),
      )
    | _ => Alcotest.fail(src)
    };
  };
  through(
    "case (1 : ?) | ((a=x) : (a=Int)) => x end",
    one,
    FinalPattern.Select,
  );
  through("case (? : ?) | ((a=x) : (a=Int)) => x end", hole, Blocked);
  through("case (1 : ?) | ((a=0) : (a=?)) => 4 | _ => 3 end", one, Next);
  through("case (1 : ?) | ((a=(b=1)) : (a=(b=Int))) => 2 end", one, Select);
  through("case (1 : ?) | (((a=x) : (a=Int)) : Int) => x end", one, Select);
  through("case (1 : ?) | (((a=x) : (a=Int)) : Bool) => x end", one, Blocked);
  expect_stop("a successful cast", false, cast(one, Atom(Int)));
  expect_stop("a failed cast needs a mark", false, cast(one, Atom(Bool)));
  expect_stop(
    "casts should reach both fields",
    false,
    cast(
      pair(hole, one),
      Prod([Unlabeled(Types.unknown), Unlabeled(Types.unknown)]),
    ),
  );
  expect_stop(
    "a missing label needs a cast or a mark",
    false,
    bind(
      Pat.fresh(Tuple([labeled("a", wild), Unlabeled(wild)])),
      pair(one, one),
    ),
  );
};

/* The outside cast would conceal an incorrect answer for the bare
   call. Check both the type we recover and what statics recorded. */
let omission = () => {
  let check = (args, expected) => {
    let src = "omit_labels(" ++ args ++ ")";
    let exp = Test_Evaluator_Prelude.parse_exp(src);
    let (info, elab) = StandaloneProgram.statics_and_elab(exp);
    let shown = Test_Evaluator_Prelude.elaborated_type(info, exp);
    Alcotest.(check(string))(src, expected, Typ.pretty_print(shown));
    switch (read(~source=info, elab).typ) {
    | Some(ty) =>
      Alcotest.(check(string))(src, expected, Typ.pretty_print(ty))
    | None => Alcotest.fail(src)
    };
  };
  check("(a=1,b=true), ?", "?");
  check("(a=1,b=true), `b`", "(a=Int)");
  check("(a=1,b=true), `b`, ?", "?");
  check("(a=1,b=true), 1", "(a=Int, b=Bool)");
  check("(a=1,?=true), `b`", "?");
  check("(a=1,?=true), `a`", "(?=Bool)");
};

/* Check the actual glyph the editor marks, including a value that
   appears only as a fold or under other hidden casts. */
let cast_mark = (~expected, ~actual, src) => {
  let exp = Test_Evaluator_Prelude.parse_exp(src);
  let (info, elab) = StandaloneProgram.statics_and_elab(exp);
  ignore(check_example(info, exp, elab));
  let result = Test_Evaluator_Prelude.evaluate(elab);
  let rec operand = (e: Exp.t) =>
    switch (e.term) {
    | Let(_, v, _)
    | Asc(v, _) => operand(v)
    | _ => e
    };
  let id = Exp.rep_id(operand(result));
  let visible =
    Exp.rep_id(operand(ImplicitQuantification.strip_exp(result)));
  let editor = result_editor(result);
  let drawn =
    Haz3lcore.ErrorSites.drawn(
      ~info_map=editor.statics.info_map,
      ~measured=editor.editor.syntax.measured,
      editor.statics.error_ids,
    );
  Alcotest.(check(bool))(
    "the value itself is marked",
    true,
    List.mem(drawn, visible, ~equal=Id.equal),
  );
  switch (Statics.Map.lookup_exp(id, displayed_errors(editor))) {
  | Some({ marks: [ExpectationMismatch({ ana, syn, _ })], _ }) =>
    Alcotest.(check(string))(
      "the demanded type",
      expected,
      Typ.pretty_print(ana),
    );
    Alcotest.(check(string))(
      "the type of the displayed value",
      actual,
      Typ.pretty_print(syn),
    );
  | _ => Alcotest.fail("expected the value's type mismatch")
  };
  switch (Final.classify(Final.observe(info, result))) {
  | Unexplained(v) when Id.equal(id, Exp.rep_id(v)) => ()
  | _ => Alcotest.fail("the hidden cast alone explained the stop")
  };
};

/* A cast through Bool and back through ? keeps the pair's reported
   type. Only the consistency check can catch the first cast. */
let recovery_casts = () => {
  let boolean = Typ.temp(Atom(Bool));
  let cast = (v, ty) => IdTagged.elab_ascription(v, Asc(v, ty): Exp.term);
  let bad = v =>
    cast(cast(cast(v, boolean), Types.unknown), Typ.temp(Atom(Int)));
  let check = (src, marked) => {
    let exp = Programs.parse(src);
    let (info, elab) = StandaloneProgram.statics_and_elab(exp);
    let typ = Test_Evaluator_Prelude.elaborated_type(info, exp);
    let pair = Exp.strip_wrappers(elab);
    let wrong: Exp.t =
      switch (pair.term) {
      | Tuple([left, right]) => {
          ...pair,
          term: Tuple([left, TupleEntry.map(bad, right)]),
        }
      | _ => Alcotest.fail("expected a pair")
      };
    let accepted = (e, ty) =>
      switch (elaboration_keeps_type(info, e, ty)) {
      | Holds => true
      | Fails({ why, _ })
          when String.is_substring(why, ~substring="unmarked cast") =>
        false
      | Fails({ why, _ }) => Alcotest.fail(why)
      };
    Alcotest.(check(bool))(
      src ++ " in the second field",
      false,
      accepted(wrong, typ),
    );
    Alcotest.(check(bool))(
      src ++ " around the pair",
      marked,
      accepted(cast(elab, boolean), boolean),
    );
  };
  check("(1, 1)", false);
  check("(nope, 1)", true);
  check("(group_by_label(), 1)", true);
  check(
    "((let f : poly a -> a -> [Bool] = (fun x:a -> []):(a -> [a]) in 1), 1)",
    true,
  );
};

/* Rechecking after each step is the costly part. Keep the basic
   sharing, substitution and scope-exit cases quick and try the full
   combinations of owners and calls in the slow run. */
let calls_of = (~speed=`Slow, ~before="", body) =>
  holds_of(
    ~speed,
    ~require_complete=true,
    before
    ++ {|type C = { type T; let v : T; let read : T -> Int } in
let mk = typfun a -> fun (x : Int) -> ({ type T = Int; let v = x; let read = fun y -> y + 1 } : C) in
|}
    ++ body,
  );

/* The marks that are drawn in a result: the text of the expression and what
   the inspector says there. */
let undefined_marks = {
  let check = (src, expected) =>
    Alcotest.test_case(
      "The marks in the result of " ++ src,
      `Quick,
      () => {
        let (_, elab) =
          StandaloneProgram.statics_and_elab(
            Test_Evaluator_Prelude.parse_exp(src),
          );
        let editor = result_editor(Test_Evaluator_Prelude.evaluate(elab));
        let info_map = editor.statics.info_map;
        let drawn =
          Haz3lcore.ErrorSites.drawn(
            ~info_map,
            ~measured=editor.editor.syntax.measured,
            editor.statics.error_ids,
          )
          |> List.map(~f=id =>
               switch (Statics.Map.lookup_exp(id, info_map)) {
               | Some({ user_term, _ } as info) => (
                   Types.text(user_term),
                   List.is_empty(info.marks)
                     ? ""
                     : {
                       module H = Virtual_dom_test_helpers.Node_helpers;
                       let globals =
                         Web.Globals.Model.init(
                           ~settings=Web.Settings.Model.init,
                           (),
                         );
                       Web.CursorInspector.exp_view(~globals, info)
                       |> H.unsafe_convert_exn
                       |> H.inner_text;
                     },
                 )
               | None => Alcotest.fail("a mark on no expression")
               }
             );
        Alcotest.(check(list(pair(string, string))))(
          src,
          List.sort(expected, ~compare=Poly.compare),
          List.sort(drawn, ~compare=Poly.compare),
        );
      },
    );
  let zero = "Division by zero has no result";
  let says = (src, message) => check(src, [(src, message)]);
  let invalid_escape = "This text has an invalid escape sequence or an unescaped double quote";
  [
    /* Only the operation, not what is around it. */
    check("[1 / 0, 2]", [("1 / 0", zero)]),
    says("head([])", "An empty list has no head or tail"),
    check(
      {|from_lvs([("a", 1), ("a", 2)])|},
      [
        (
          {|from_lvs(^^table([(label="a", value=1), (label="a", value=2)]))|},
          {|The label "a" occurs more than once|},
        ),
      ],
    ),
    says("tail([])", "An empty list has no head or tail"),
    check("undefined", []),
    check("(1 / 0, true)", [("1 / 0", zero)]),
    check("1 / 0 + 2", [("1 / 0", zero)]),
    /* The function is folded, and the fold is marked. */
    check(
      "let x = 1 / 0 in fun y -> x + y",
      [("fun y:? -> 1 / 0 + y", "")],
    ),
    check("int_mod(1, 0)", [("int_mod(1, 0)", zero)]),
    check("[1 / 2, 3]", []),
    check("? / 0", []),
    /* What each error says. */
    check(
      "2 ** (-1)",
      [("2 ** -1", "An integer cannot be raised to a negative power")],
    ),
    says(
      {|int_of_string("a")|},
      "This text cannot be read as a number of this type",
    ),
    says({|bool_of_string("a")|}, "This text is neither true nor false"),
    says({|string_sub("abc", 5, 9)|}, "This range goes outside the text"),
    says({|string_match("[", "a")|}, "This search pattern is malformed"),
    says({|string_unescaped("\q")|}, invalid_escape),
    check(
      {|string_unescaped(string_unescaped("\034"))|},
      [({|string_unescaped(""")|}, invalid_escape)],
    ),
    says("nat_of_int(-1)", "This number is negative, and a Nat is 0 or more"),
    says("int_of_float(nan)", "nan and the infinities are not whole numbers"),
    check(
      "1 ** (2 ** 31)",
      [
        (
          "1 ** 2147483648",
          "This operation cannot take an integer of this size",
        ),
      ],
    ),
    check(
      "type T = + B(?) in B(1) == B(true)",
      [
        (
          "(type t' = + B(?) in B)(1) == (type t = + B(?) in B)(true)",
          "These values cannot be compared with each other",
        ),
      ],
    ),
  ];
};

let tests = (
  "TypeSafety",
  [
    Alcotest.test_case(
      "Recovery excuses a cast only over a mark",
      `Quick,
      recovery_casts,
    ),
    holds_of(~speed=`Quick, "case 1 | ? => 1 | _ => 2 end"),
    Alcotest.test_case(
      "A hole can name a field in from_lvs but cannot supply a string",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let call = (name, arg) => ap(Forward, builtin_fun(name), arg);
        let row =
          tuple_entries([
            labeled("label", empty_hole()),
            labeled("value", int(1)),
          ]);
        let rows =
          list_lit(~ty=IdTagged.FreshGrammar.Typ.unknown(Internal), [row]);
        check_cast(~steps=true, call("from_lvs", rows));
        check_cast(~steps=false, call("string_length", empty_hole()));
      },
    ),
    Alcotest.test_case(
      "each wrong name of a theorem needs its own error",
      `Quick,
      theorem_names,
    ),
    holds_of(~speed=`Quick, "let x = 2 in theorem t = x + x == 4 in t"),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "let t = 2 in theorem t = t + t == 4 in t",
    ),
    /* What names no theorem stops the program, with an error. */
    holds_of(~speed=`Quick, "theorem 3 = true in 1 + 1"),
    holds_of(~speed=`Quick, "theorem (a, b) = true in 1 + 1"),
    /* The program has the label once. */
    holds_of(~speed=`Quick, "theorem (a=x, a=y) = true in 1"),
    holds_of(~speed=`Quick, "(fun x -> theorem (t) = x in 1)(true)"),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "let f : Int -> () = fun n -> test if n / 0 == 0 then n == 0 else n == 1 end in f(1)",
    ),
    holds_of(
      ~speed=`Quick,
      "let x : (a=Int, ?) = (a=1, b=true) in ([x] : ?) : [(b=Bool, a=Int)]",
    ),
    Alcotest.test_case(
      "a failed cast marks the empty list with its stored type", `Quick, () =>
      cast_mark(
        ~expected="[Bool]",
        ~actual="[Int]",
        "let xs : [?] = ([] : [Int]) in xs : [Bool]",
      )
    ),
    Alcotest.test_case(
      "a failed label cast marks the displayed tuple",
      `Quick,
      () => {
        cast_mark(
          ~expected="(a=?, ?)",
          ~actual="(Int, Int)",
          "let t : (?, ?) = (1, 2) in let (a=_, _) = t in 1",
        );
        /* A recursive definition meets the same label demand as a plain one. */
        let check =
          cast_mark(
            ~expected="(z=Int -> Int, ?)",
            ~actual="(x=? -> Int, z=? -> Int)",
          );
        check(
          "let ((x=f,z=g):(z=(Int -> Int),?)):(?,?) = (x=(fun n -> 1),z=(fun n -> 2)) in 0",
        );
        check(
          "let ((x=f,z=g):(z=(Int -> Int),?)):(?,?) = (x=(fun n -> if n < 1 then 1 else f(n - 1)),z=(fun n -> 2)) in 0",
        );
      },
    ),
    Alcotest.test_case(
      "a failed cast marks the folded function",
      `Quick,
      () => {
        cast_mark(
          ~expected="[Int]",
          ~actual="? -> ?",
          "let x : ? = fun y -> y in (x : [Int])",
        );
        cast_mark(
          ~expected="poly a -> a -> a",
          ~actual="? -> ?",
          "let x : ? = fun y -> y in (x : poly a -> a -> a)",
        );
        cast_mark(
          ~expected="[Int]",
          ~actual="poly t -> t -> t",
          "let f = fun (x:t) -> x in (f : [Int])",
        );
        cast_mark(
          ~expected="poly a, b -> a -> Bool",
          ~actual="poly t -> t -> Bool",
          "let f = fun (x:t) -> true in (f : poly a,b -> a -> Bool)",
        );
        cast_mark(
          ~expected="[Int]",
          ~actual="Int -> +A(Int)",
          "type S = + A(Int) in let x : ? = A in (x : [Int])",
        );
      },
    ),
    holds_of(
      ~speed=`Quick,
      "let f1 : a -> a -> a = (fun x -> fun x4 -> x4)(5) in 7",
    ),
    holds_of(~speed=`Quick, "let t : ? = (1,a=2) in (t : (a=Int,Int))"),
    holds_of(~speed=`Quick, "let t : ? = (b=1,2) in (t : (Int,Int))"),
    holds_of(~speed=`Quick, "let (a=x,b=y):(a=Int)=(1,2) in x"),
    /* The pattern names the field explicitly. A bare variable of
       the same name would bind the whole tuple. */
    Alcotest.test_case(
      "the mark on a projection after a field pattern",
      `Quick,
      () => {
        let exp =
          Test_Evaluator_Prelude.parse_exp("let (a=a) = (a=3) in a.a");
        let (info, elab) = StandaloneProgram.statics_and_elab(exp);
        let body =
          switch (exp.term) {
          | Let(_, _, body) => body
          /* Any other parse would make this test meaningless. */
          | _ => Alcotest.fail("expected a let")
          };
        Alcotest.check(
          Alcotest.bool,
          "the dot",
          true,
          List.mem(
            Statics.Map.error_ids(info),
            Exp.rep_id(body),
            ~equal=Id.equal,
          ),
        );
        let result = Test_Evaluator_Prelude.evaluate(elab);
        Alcotest.check(
          Test_Evaluator_Prelude.testable_core_exp,
          "the result",
          Test_Evaluator_Prelude.parse_exp("3 .a"),
          result,
        );
        Alcotest.check(
          Alcotest.bool,
          "the reason for stopping at the dot",
          true,
          Poly.equal(classify(info, result), Final.Indeterminate(Marked)),
        );
      },
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "module A = { type T = (b=Int); let x : T = (b=1) } in module B=A in let y : B.T..b = B.x.b in y",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "module A : { module I : { let x : Int } } = { module I = { let h = 1; let x = 2 }; let y = 3 } in A",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "type S = { type T; let x : T } in let make : poly k -> S -> S = typfun k -> fun s -> { type T = Int; let x = 1 } in module A : { module B : S } = { module B = { type T = Int; let x = 1 } } in module N = make@<Int>(make@<Int>(A.B)) in [N.x]",
    ),
    holds_of(
      ~speed=`Quick,
      "module M : { let x : Int; let y : Int } = { let x = 1; ? } in (M.x, M.y)",
    ),
    holds_of("{ type ? = Int; let x = 1; ? }"),
    holds_of("({ let x = 1 } : ?) : { type T = Int; let x : Int }"),
    holds_of("({ let x = 1 } : ?) : { let x : Int; let y : Int }"),
    holds_of(
      "let m : { type T = ?; let x : Int } = { ?; let x = 1 } in ((m : ?) : { type T = Int; let x : Int }).x",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "theorem x = module M={} in true in 0",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "theorem x = ({}:{}) == {} in 0",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "type R = { module Self : R; type T = [Self.Self.T] } in fun (x : R..T) -> x",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "type R(a) = { module Self : R([a]); type T = (a, [Self.Self.T]) } in fun (x : R(Int)..T) -> x",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "type S = { module I : {type T}; let x : I.T } in fun (m : S) -> m",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "type R(a)={type T;module Self:R([a]);type V=(a,T,[Self.V]);let x:V} in fun (m:R(Int)) -> let z:m.V=m.x in 1",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "type R(a)={type T;module Self:R([a]);type V=(a,T,[Self.V]);let x:V} in fun (m:R(Int)) -> let z:(Int,m.T,[m.Self.V])=m.x in 1",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "type R={type T;module Self:R;type V(a)=(a,T,[Self.V([a])]);let x:V(Int)} in fun (m:R) -> let z:m.V(Int)=m.x in 1",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "type R={type T;module Self:R;type V(a)=(a,T,[Self.V([a])]);let x:V(Int)} in fun (m:R) -> let z:(Int,m.T,[m.Self.V([Int])])=m.x in 1",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "type R={type T;module Self:R;type V=(T,[Self.V]);type W=(T,[Self.W]);let x:V} in fun (m:R) -> let y:m.W=m.x in 1",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type Outer = { module I : { type T; let rd : T -> Int }; let x : I.T } in module A : Outer = { module I = { type T = Int; let rd(k : T) = k }; let x = 1 } in A.I.rd(A.x)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type S = { type T; let v : T; let rd : T -> Int } in let p = (module A : S = { type T = Int; let v = 1; let rd(x : T) = x } in { module M = A; let k = A.v }) in p.M.rd(p.k)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|let p = (let f : Int -> { type T; let v : T; let rd : T -> Int } = fun _ -> { type T = Int; let v = 1; let rd(x : T) = x } in { let f = f; let k = f(1).v }) in p.f(1).rd(p.k)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type Outer = { module I : { type T; let rd : T -> Int }; let x : I.T } in module A : Outer = { module I = { type T = Int; let rd(k : T) = k }; let x = 1 } in A|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type S = { type T; let v : T; let rd : T -> Int } in let p = (module A : S = { type T = Int; let v = 1; let rd(x : T) = x } in { module M = A; let k = A.v }) in p|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type S = { type T; let v : T; let rd : T -> Int } in let p = (module A : S = { type T = Int; let v = 1; let rd(x : T) = x } in { let k=A.v; module M=A }) in p.M.rd(p.k)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type S = { type T; let v : T; let rd : T -> Int } in let p = (module A : S = { type T = Int; let v = 1; let rd(x : T) = x } in { module M=A; let (k,h)=(A.v,A.v) }) in p.M.rd(p.k)+p.M.rd(p.h)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type S = { type T; let v : T; let rd : T -> Int } in let p = (module A : S = { type T = Int; let v = 1; let rd(x : T) = x } in { module I={ module M=A }; let k=A.v }) in p.I.M.rd(p.k)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|let p = (let f : Int -> { type T; let v : T; let rd : T -> Int } = fun _ -> { type T = Int; let v = 1; let rd(x : T) = x } in { let f = f; let k = f(1).v }) in p|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|let complex@<a>(z:a) = type S = { type T; let v : T; let rd : T -> Int } in let p = (module A : S = { type T = Int; let v = 1; let rd(x : T) = x } in {module M=A;let k=(z,A.v)}) in p in let p=complex@<Int>(3) in let (x,k)=p.k in p.M.rd(k)+x|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type Outer = { module I : { type T; let rd : T -> Int }; type U=I.T; let x : U } in module A : Outer = { module I = { type T = Int; let rd(k : T) = k }; type U=I.T; let x = 1 } in A.I.rd(A.x)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type Outer = { module I : { type T; let rd : T -> Int }; type U=I.T; let x : U } in module A : Outer = { module I = { type T = Int; let rd(k : T) = k }; type U=I.T; let x = 1 } in A|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type S = { type T; let v : T; let rd : T -> Int } in let p = (module A : S = { type T = Int; let v = 1; let rd(x : T) = x } in { module M = A; type U=M.T;let k:U=M.v }) in p|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|let p = (let f : Int -> { type T; let v : T; let rd : T -> Int } = fun _ -> { type T = Int; let v = 1; let rd(x : T) = x } in { let f = f; type U=f(1).T;let k:U=f(1).v }) in p.f(1).rd(p.k)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type S = { type T; let v : T; let rd : T -> Int } in let p = (module A : S = { type T = Int; let v = 1; let rd(x : T) = x } in { let (k, m)=(A.v,A) }) in p.m.rd(p.k)|},
    ),
    calls_of(
      ~speed=`Quick,
      {|let a = (type N = Int in mk@<N>(1)) in
a.read(mk@<Int>(1).v)|},
    ),
    calls_of(
      ~speed=`Quick,
      {|module A : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
let r = (module B = A in mk@<B.T>(1)) in r.read(mk@<A.T>(1).v)|},
    ),
    calls_of(
      {|let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module B = B; module A = mk@<B.T>(1) }) in r.A.read(mk@<r.B.T>(1).v)|},
    ),
    calls_of(
      {|let r = { type N = Int; module A = mk@<N>(1); module B = mk@<Int>(1) } in r.A.read(r.B.v)|},
    ),
    calls_of(
      {|let f : C -> C = fun x -> x in let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module P=f(B);module A=mk@<f(B).T>(1) }) in r.A.read(mk@<r.P.T>(1).v)|},
    ),
    calls_of(
      {|let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module Inner = { module B = B };module A = mk@<B.T>(1) }) in r.A.read(mk@<r.Inner.B.T>(1).v)|},
    ),
    calls_of(
      {|let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module H = B; module A = mk@<B.T>(1) }) in r.A.read(mk@<r.H.T>(1).v)|},
    ),
    calls_of(
      {|let f : C -> C = fun x -> x in let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
module D = f(f(f(B))) in type V=D.T in { module A=mk@<V>(1);module P=f(f(f(B))) }) in r.A.read(mk@<r.P.T>(1).v)|},
    ),
    /* One step leaves the whole maker and its client to be
       rechecked with the temporary ids of elaborated arguments. */
    calls_of(
      ~before="let _ = 0 in ",
      {|let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module H = B; let y = mk@<B.T>(1).v }) in mk@<r.H.T>(1).read(r.y)|},
    ),
    calls_of(
      {|let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module H = B; type V = mk@<B.T>(1).T }) in mk@<r.H.T>(1).read((mk@<r.H.T>(1).v:r.V))|},
    ),
    calls_of(
      {|let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module H = B; let y = mk@<B.T>(1).v }) in r|},
    ),
    calls_of(
      {|let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module H = B; let y = mk@<B.T>(1).v }) in r.y|},
    ),
    /* The maker can be substituted before either call runs.
       The two names still select at the same hidden type. */
    calls_of(
      ~speed=`Quick,
      {|let r={module A=mk@<Int>(1); module B=mk@<Int>(1)} in r.A.read(r.B.v)|},
    ),
    calls_of({|let (a,b)=(mk@<Int>(1),mk@<Int>(1)) in a.read(b.v)|}),
    calls_of(
      {|let a=mk@<Int>(1) in let b=mk@<Int>(1) in let c=a in let d=b in c.read(d.v)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type C = { type T; let v : T; let read : T -> Int } in
module A : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in module P={module R=A;module S=A} in P.R.read(P.S.v)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type S = { type F(a); let mk : a -> F(a) } in module A : { module I : S } = { module I = { type F(a) = a; let mk(x) = x } } in A.I.mk@<Int>(5)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|module O : { module Inner : { type T(a); let mk : a -> T(a) } } =   { module Inner = { type T(a) = [a]; let mk = fun x -> [x] } } in O.Inner.mk@<Int>(1)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type C = { type T; let v : T } in module A : C = { type T = Int; let v = 1 } in module O : { module Inner : C; let mk : a -> Inner.T -> (a, Inner.T) } =   { module Inner = A; let mk = fun x -> fun t -> (x, t) } in O.mk@<String>("hi")(O.Inner.v)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type C = { type T; let v : T } in module A : C = { type T = Int; let v = 1 } in module O : { module Inner : C; let mk : a -> Inner.T -> (a, Inner.T) } =   { module Inner : C = A; let mk = fun x -> fun t -> (x, t) } in O.mk@<String>("hi")(O.Inner.v)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|module O : { module Inner : { type T; let v : T }; let c : + A(Inner.T) + B } = { module Inner = { type T = Int; let v = 1 }; let c = A(Inner.v) } in O.c|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|module O:{module I:{type T;let v:T};module J:{type U;let mk:a -> (a,I.T)}}={module I={type T=Int;let v=0};module J={type U=Bool;let mk(x)=(x,I.v)}} in O.J.mk@<String>("w")|},
    ),
    holds_of(~require_complete=true, "theorem x = use Int in true in 0"),
    holds_of("theorem x = type x = { ? } in () in []"),
    /* A constructor keeps its sum after its declaration leaves scope,
       even when a module or a second sum has the same name. */
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "module M={let y=true} in type S=+M in {let x:S=M}",
    ),
    holds_of(
      ~require_complete=true,
      "type S=+M(Int) in type U=+M(Bool) in {let x:S=M(1);let y:U=M(true)}",
    ),
    /* The constructor keeps its sum but now holds a guarded argument. */
    holds_of(
      ~speed=`Quick,
      "type Box = + B({let x:Int}) in (B({let x=2; ?}) : ?)",
    ),
    holds_of("type Box = + B([{let x:Int; ?}]) in (B([{let x=2; ?}]) : ?)"),
    holds_of(
      "type Box = + B({let x:Int; ?}) in let b : {let x:Int; ?} -> ? = B in case (b({let x=2; ?}) : Box) | B(p) => (p : {let x:Int}).x end",
    ),
    holds_of("({ let x = 1; ? } : ?).x"),
    holds_of("({ ?; let x = 1 } : ?).x"),
    holds_of(
      ~speed=`Quick,
      "type S=+A(?) + B in [A({type T=Int}), B] == [B, A({type T=Bool})]",
    ),
    holds_of(
      "type S=+A(?) + B in [(A({type T=Int}),3),(B,2)] == [(B,3),(A({type T=Bool}),2)]",
    ),
    holds_of("{ let a = (a=false) }"),
    holds_of("{ let a = case ? | x => (a=x) end }"),
    /* 2955 */
    holds_of(
      "module N = { module M : { let x : Int } = { let x = 1 } } in N.M.x + 1",
    ),
    holds_of("(fun (x : Int, y : Int) -> x + y)(_, 2)(1)"),
    /* A function in a result is done, though its parameter has no value. */
    holds_of("(fun (x : Int) -> x, 1)"),
    /* A `case` without rules is of type `?`, whatever is expected of it. */
    holds_of("fun x : Void -> case x end"),
    holds_of(
      "let g : (Void -> String) -> (Void -> String) = fun f -> fun y -> f(y) in g(fun x : Void -> case x end)",
    ),
    holds_of(
      "(fun f : (Void -> Int) -> fun y : Void -> f(y) + 1)(fun x -> case x end)",
    ),
    /* These went wrong without an error when they counted as complete. */
    names_unknown_builtin(
      "case option_bind((Some(3) : Option(Int)), fun (x : Int) -> (Some(1) : Option(Int))) | None => true | Some(y) => y end",
    ),
    names_unknown_builtin(
      "let a = (a=1) in " ++ bound_string ++ "0 | Some(y) => y + 1 end",
    ),
    names_unknown_builtin(bound_string ++ "() | Some(y) => test y end end"),
    names_unknown_builtin(
      "let _ = "
      ++ bound_string
      ++ "(fun x : Int -> x) | Some(f) => (f : Int -> Int) end in 0",
    ),
    names_unknown_builtin(
      bound_string
      ++ "(fun (x : Int, y : Int) -> x + y)(_, 1) | Some(f) => f(_, 1) end",
    ),
    names_unknown_builtin(
      "type T = + A + B(Int) in case option_bind((Some(1) : Option(Int)), fun (x : Int) -> (Some(A) : Option(T))) | None => (fun (x : Int, y : Int) -> x)(_, 1) | Some(f) => f(_, 1) end",
    ),
    names_unknown_builtin(
      "option_bind((Some(0) : Option(Int)), Some@<Bool>)",
    ),
    names_unknown_builtin(
      "let x : Option(Float) = option_bind((Some(2) : Option(Int)), fun f : Int -> (None : Option(Int))) in x",
    ),
    /* These do not go wrong, but name such a builtin too. */
    names_unknown_builtin(
      "fun (x : Int) -> option_bind((Some(x) : Option(Int)), Some@<Int>)",
    ),
    names_unknown_builtin("(map : ([Int], (Int -> Int)) -> [Int])"),
    /* A program's own function of the same name, also as a module's member */
    holds_of(
      ~require_complete=true,
      own_option_bind ++ " in " ++ bound_number,
    ),
    holds_of(
      ~require_complete=true,
      "module M = { "
      ++ own_option_bind
      ++ "; let x = "
      ++ bound_number
      ++ " } in M.x",
    ),
    /* A displayed step must not infer a second pattern for the
       member when its pairing with the source id has gone. */
    holds_of(~speed=`Quick, ~require_complete=true, "({ let a=(a=1) }).a.a"),
    holds_of(~require_complete=true, "(fun () -> { let a=(a=1) })().a.a"),
    holds_of(
      ~require_complete=true,
      "let (a=x,b=y) : (a=(a=Int),b=Bool) = (fun () -> (a=(a=1), b=false))() in x.a",
    ),
    holds_of(
      ~require_complete=true,
      "let m : { let a : (a=Int); let b : Bool } = (fun () -> { let a=(a=1); let b=false })() in m.a.a",
    ),
    holds_of(~require_complete=true, "let a=(a=1) in a.a+1"),
    holds_of(~require_complete=true, "let (a=a)=(a=1) in a+1"),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "{ let (a=a) = (a=(a=1)) }",
    ),
    holds_of(
      ~require_complete=true,
      "module M = { let (a=x) = (a=(x=1)) } in M.x.x+1",
    ),
    holds_of(
      ~require_complete=true,
      "module M = { type T = Int; let (x=x,z) = (x=(x=(2:T)),true) } in M.x.x+1",
    ),
    holds_of(~speed=`Quick, "test true end : (a=())"),
    holds_of(
      "let f = fun n : Int -> (test n==1 end : (a=(b=()))) in (f(1),f(2))",
    ),
    holds_of("if false then test true end else ()"),
    holds_of("module M : { let x : Int } = { let x : ? = true } in M.x"),
    holds_of(
      "module M : { let f : ? } = { let f = fun x:Int -> x } in M.f(true)",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type S = { type T; let v : T } in module A : S = { type T = Int; let v = 1 } in module B : S = { type T = Bool; let v = true } in let _ = if true then A else B in 0|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type S = { type T; let v : T } in module A : S = { type T = Int; let v = 1 } in module B : S = { type T = Bool; let v = true } in let _ = [A, B] in 0|},
    ),
    holds_of(~speed=`Quick, "let t : (?,?) = (1,2) in let (a=_,_) = t in 1"),
    holds_of("let t : (?,?) = (a=1,2) in let (a=x,_) = t in x"),
    Test_Evaluator_Prelude.regression(
      "a parameter's type is retained outside of the module that has it",
      () => {
        let (info_map, _) =
          Test_Evaluator_Prelude.parse_exp(
            "(module M = { type T = Int } in fun x : M.T -> x + 1)(true)",
          )
          |> StandaloneProgram.statics_and_elab;
        has_static_error(info_map);
      },
    ),
    Test_Evaluator_Prelude.regression(
      "a member's annotation beside a value of unknown type", () =>
      String.equal(
        {|"s":Int + 1|},
        Types.text(
          Test_Evaluator_Prelude.parse_and_evaluate(
            {|module M = { let x : Int = ("s" : ?) } in M.x + 1|},
          ),
        ),
      )
    ),
    holds_of("(module M = { type T = Int } in fun x : M.T -> x + 1)(true)"),
    holds_of({|module M = { let x : Int = ("s" : ?) } in M.x|}),
    holds_of("let f = string_length in (f, 1)"),
    holds_of("let f = range in (f, 1)"),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|module M={let n= ^slider(2); let s= ^js("1","1")} in (M.n,M.s)|},
    ),
    holds_of(~require_complete=true, "(^emotion)(50)"),
    Alcotest.test_case(
      "A missing livelit model is a hole",
      `Quick,
      () => {
        let parse = Test_Evaluator_Prelude.parse_exp;
        let status = src =>
          Final.observe(Statics.Map.empty, parse(src)).status;
        Alcotest.(check(bool))(
          "reason for the stop",
          true,
          Poly.equal(status("^slider + 1"), Final.Indeterminate(Hole)),
        );
        Alcotest.(check(bool))(
          "an unknown inside a supplied model",
          true,
          has_unknown_type(parse("(^slider)(1 : ?)")),
        );
        expect_stop(
          "the other field still steps",
          false,
          parse("(^slider, 1 + 2)"),
        );
      },
    ),
    holds_of(~speed=`Quick, {|(a= ^js(42, "1"))|}),
    holds_of(~speed=`Quick, "fun n -> ^slider(n)"),
    holds_of(~speed=`Quick, "fun (n : ?) -> ^slider(n)"),
    holds_of({|let n = 1 in {let t = (^slider(n), 1)}|}),
    holds_of(
      {|let (f,g):(Int -> Float, Int -> (Int, Int)) = (fun n -> 0.5, fun n -> (^slider(n), 1)) in g(2)|},
    ),
    holds_of({|^js("1", ^emotion)|}),
    holds_of({|let x:String = ^js in x|}),
    holds_of({|case [fun x:String -> 2] | [f] => f(^js) | _ => 0 end|}),
    holds_of("range(1, _)"),
    Alcotest.test_case(
      "holes in binders, signatures, quotations and livelits", `Quick, () =>
      List.iter(
        [
          "theorem ? = true in 1",
          "theorem (?) = true in 1",
          "let f : poly ? -> Int = typfun (a, b) -> 1 in f@<Int>",
          "module M : { ?; let x : Int } = { let x = 1 } in M",
          "of_alfa_exp ? + 1 end",
          "^slider + 1",
          "(fun s:String -> s)(^js)",
          "module M={let x= ^emotion} in M.x",
          "test ^slider == 2 end",
          "(^slider)(^slider)",
          {|^js(?, "1")|},
        ],
        ~f=src => {
          let exp = Test_Evaluator_Prelude.parse_exp(src);
          let (info, elab) = StandaloneProgram.statics_and_elab(exp);
          Alcotest.(check(bool))(src, true, has_hole(exp));
          Alcotest.(check(bool))(
            "incomplete",
            false,
            check_example(info, exp, elab),
          );
        },
      )
    ),
    holds_of("let a = (a=3) in a.a"),
    holds_of(~speed=`Quick, "(?, 1 / 0, 2 ** (-1), true + 1, nope)"),
    holds_of(~speed=`Quick, "(undefined, 1 / 0)"),
    holds_of(~speed=`Quick, "nth([], ?)"),
    holds_of(~speed=`Quick, "nth([], 1 / 0)"),
    holds_of(~speed=`Quick, "(int_plus(_, ?) : ?) == (int_plus(_, 1) : ?)"),
    holds_of(~speed=`Quick, "(?(_, 1) : ?) == (int_plus(_, 1) : ?)"),
    holds_of(
      ~speed=`Quick,
      "(int_plus(_, 1 / 0) : ?) == (int_plus(_, 1) : ?)",
    ),
    holds_of(~speed=`Quick, "let x = undefined in (x, x, 1 / 0)"),
    holds_of("[1 / 0, 2]"),
    holds_of("^^fold(1 / 0)"),
    holds_of("let x = 1 / 0 in fun y -> x + y"),
    holds_of("let x = 1 / 0 in let f = fun y -> x + y in (f, 1)"),
    holds_of("test 1 / 0 == 1 end"),
    holds_of("use Nat in 3 - 1"),
    holds_of({|int_of_string("a")|}),
    holds_of("let 1 = 2 in 3"),
    holds_of("case true | false => 1 end"),
    holds_of("if ? then 1 + 1 else 2 + 2"),
    holds_of("(true : ?) + 1"),
    holds_of("[1,true]"),
    holds_of("(a=1,a=true).a"),
    holds_of("((fun x : Int -> x) : ?) : Bool -> String"),
    holds_of({|string_sub("abc", 5, 9)|}),
    holds_of("let x : (a=Int) = true in x"),
    holds_of("forall x -> true"),
    holds_of("let f = fun n : Int -> test n == 1 end in (f(1), f(2))"),
    holds_of("test ? end"),
    holds_of("test 1 end"),
    holds_of("let x = 1 in option_bind(None, fun x : Int -> Some(x))"),
    holds_of("((fun (x : Int, y : String) -> y) : ?)(_,42)(0)"),
    holds_of("(?, true + 1, 2 + 3, (3 : Int))"),
    holds_of("let _ = (?, true + 1, 2 + 3, (3 : Int)) in ()"),
    holds_of("let (x,y) = (true : ?) in x"),
    holds_of("((fun x -> x) : ?) : Int -> Int"),
    holds_of("option_bind(?, fun x : Int -> Some(x))"),
    holds_of("?(_,1)"),
    holds_of("(_=false):(?=Bool)"),
    holds_of("case true | None => 1 | Some(x) => 0 end"),
    holds_of(
      {|let $e = of_alfa_exp 1 end in fun (y : Int) -> (string_length("a"), of_alfa_exp $e + 2 end)|},
    ),
    holds_of("let (a=x,b=y):(Int,Int)=(1,2) in x"),
    holds_of("option_bind(Some(1), (fun f:(Int,Int) -> None)(_,3))"),
    holds_of("let (x,x) = (1,true) in x"),
    holds_of(
      "let t=(a=1,b=true) in (project_labels(t,`a`), omit_all_labels(t))",
    ),
    holds_of("to_lvs(1)"),
    holds_of(
      ~speed=`Quick,
      {|from_lvs([(label="a", value=1), (label="a", value=2)])|},
    ),
    holds_of("let (a=f,b=_):(c=(Int->Int),d=Int)=? in f(1)"),
    holds_of("let (b=x,b=y):(a=Int,b=Bool)=(a=1,b=true) in x"),
    holds_of(
      "let f:(poly t -> String -> Int) = fun y:String -> 1 in f @<Bool,Int>(7)",
    ),
    holds_of("let (a=_,_=x):(a=Int,b=Int)=(a=1,b=2) in x"),
    holds_of("if true then 1 else 2"),
    holds_of("let f:Int -> Int = fun x -> x in f(1)"),
    holds_of("let (a=x,y):? = (1,2) in 0"),
    holds_of("let ((a=x,y):?) = (a=1,2) in x"),
    holds_of("let (a=x,y):(?,?) = (_=1,2) in 0"),
    holds_of(
      ~require_complete=true,
      {|(int_of_string(""), nat_of_string("-"), int_of_string("0x"), int_of_string("0x+1"), sint_of_float(nan), sint_of_float(2147483648.))|},
    ),
    holds_of(
      ~require_complete=true,
      "(2 ** 2147483647, int_power(2, 2147483647), 1 ** 2147483647)",
    ),
    holds_of(
      ~require_complete=true,
      "(int_of_float(nan), int_of_float(infinity), int_of_float(neg_infinity), int_of_float(1.5))",
    ),
    holds_of(
      ~require_complete=true,
      "(nat_of_float(nan), nat_of_float(infinity), nat_of_float(neg_infinity), nat_of_float(1.5))",
    ),
    holds_of("((let z=1 in fun x:Bool -> x):?)(3)"),
    holds_of("(typfun a -> let z=1 in fun x:Bool -> x)@<Int,Int>(3)"),
    holds_of(
      "let f=typfun a,b -> fun x:Int -> fun y:Int -> x in f@<Int>(true)(true)",
    ),
    holds_of("let f=typfun a,b -> int_of_string in f@<Int>(true)"),
    holds_of("type T(a,b) = +A(Int) in A@<Int>(true)"),
    holds_of("let x : ? = int_of_string in x(true)"),
    holds_of("((case true | _ => fun x:Bool -> x end):?)(3)"),
    holds_of(
      "let f=typfun a,b -> fun x:(Int,Int) -> x in f@<Int>(_,true)(true)",
    ),
    Alcotest.test_case(
      "when a call must check its argument",
      `Quick,
      arguments,
    ),
    holds_of(
      ~require_complete=true,
      {|(string_match("[","a"), string_replace("[","a","b"), string_search("[","a",0))|},
    ),
    holds_of(
      ~require_complete=true,
      {|(string_unescaped("\q"), string_unescaped("\x"), string_unescaped("\256"), string_unescaped("\123"))|},
    ),
    holds_of(
      ~require_complete=true,
      "(1 ** (2 ** 31), int_power(1, 2 ** 31), 1 ** (-(2 ** 31)))",
    ),
    holds_of(
      ~require_complete=true,
      "use Nat in (1 ** (2 ** 31), nat_power(1, 2 ** 31))",
    ),
    holds_of(~require_complete=true, "int_mod(7, -2)"),
    holds_of("type T = + B(?) in B(1) == B(true)"),
    holds_of("type T = + A + B((?=Int)) in (fun x -> A) == (fun x -> A)"),
    /* The label can still turn out to be a. */
    holds_of(~speed=`Quick, "({type T=(?=Int)}:?) == ({type T=(a=Int)}:?)"),
    holds_of(
      ~speed=`Quick,
      "let x : + A + B((?=Int)) = A in let y : + A + B((a=Int)) = A in { let v = (x : ?) } == { let v = (y : ?) }",
    ),
    holds_of(
      "let x : + A + B((?=Int)) = A in let y : + A + B((a=Int)) = A in (x : ?) == (y : ?)",
    ),
    holds_of("type T = + B(?) in B(fun x -> x) == B(fun x -> x)"),
    holds_of("type T = + B(?) in [B(true)] != [B(3)]"),
    holds_of("type T = + B(?) in B((1,true)) == B((1,3))"),
    Alcotest.test_case(
      "evidence for a partial operation",
      `Quick,
      operations,
    ),
    Alcotest.test_case(
      "lifting through recursive labels",
      `Quick,
      recursive_labels,
    ),
    Alcotest.test_case("adjacent casts", `Quick, nested_casts),
    Alcotest.test_case("sealing and selecting members", `Quick, module_casts),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|{let m={};let p=fun (v:{module f:{} -> {type T};let x:f(m).T}) -> 1}|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|{module M={};let p=fun (v:{module f:{} -> {type T};let x:f(M).T}) -> 1}|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|{let (m,n)=({},{});let p=fun (v:{module f:{} -> {type T};let x:f(m).T;let y:f(n).T}) -> 1}|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|{let f=fun (m:{}) -> ({type T=Int}:{type T});let p=fun (v:{module M:{};let x:f(M).T}) -> 1}|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|{module M={module N={}};let p=fun (v:{module f:{} -> {type T};let x:f(M.N).T}) -> 1}|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|let m=1 in {let m={};let p=fun (v:{module f:{} -> {type T};let x:f(m).T}) -> 1}|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "module A:{type T}={type T=Int} in let f:{type T=A.T}->Int=fun _ -> 1 in f(A)",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "type Box(s)={type P=s;module I:P} in type H={type T;let x:T} in module A:Box(H)={type P=H;module I={type T=Int;let x=3}} in let f:{type P=H;module I:{type T=A.I.T;let x:A.I.T}}->Int=fun _ -> 0 in f(A)",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "module A:{module I:{type T(b);let x:T(Int)}}={module I={type T(b)=Int;let x=1}} in let f:{module I:{type T(b)=A.I.T(b);let x:A.I.T(Int)}}->Int=fun _ -> 0 in f(A)",
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "module A:{let y:Int;type T(a,b)}={let y=0;type T(a,b)=Int} in let f:{let y:Int;type T=A.T}->Int=fun _ -> 0 in f(A)",
    ),
    Alcotest.test_case(
      "sealing preserves the arity of a member",
      `Quick,
      module_arities,
    ),
    Alcotest.test_case(
      "observations through patterns and casts",
      `Quick,
      observations,
    ),
    Alcotest.test_case(
      "an abbreviation in a quotation must be resolved",
      `Quick,
      quotations,
    ),
    Alcotest.test_case("what omit_labels leaves", `Quick, omission),
    holds_of(~speed=`Quick, "omit_labels((a=1,b=true), ?) : (a=Int)"),
    holds_of(~speed=`Quick, "omit_labels((a=1,b=true), `b`) : (a=Int)"),
    holds_of(~speed=`Quick, "project_labels(`b`, `a`)"),
    holds_of(
      ~speed=`Quick,
      "let m : ? = {let a=1} in project_labels(m, `a`)",
    ),
    holds_of(~speed=`Quick, "select_labels(?, _)"),
    holds_of(~speed=`Quick, "let m : ? = {let a=1} in select_labels(m, `a`)"),
    holds_of("omit_labels(((a=1,?=true):?),`b`)"),
    holds_of("omit_labels((a=1,?=true),`a`)"),
    holds_of("group_by_label(?,`a`)"),
    holds_of("group_by_label(5,`a`)"),
    holds_of("group_by_label()"),
    holds_of("group_by_label(1)"),
    holds_of("group_by_label(1,2,3)"),
    holds_of("group_by_label((1,2))"),
    holds_of("(int_of_string(), (fun x:() -> x)())"),
    holds_of("(group_by_label(), (fun x:() -> x)())"),
    holds_of("group_by_label(5,_)"),
    holds_of("group_by_label(5,_)(`a`)"),
    holds_of("group_by_label((1:?),_)(`a`)"),
    holds_of({|let t : ? = [(a="x",b=2)] in group_by_label(t,`a`)|}),
    holds_of("let t : (a=Int,b=Bool) = (1, ?=true) in t"),
    holds_of("((1,?=true) : (a=poly t -> Int,b=Bool))"),
    holds_of("type U=+C(Int) in ((C,?=true) : (a=Int -> U,b=Bool))"),
    holds_of("(fun x : (b=Int,a=Bool) -> x)((?=1, true))"),
    holds_of("type T=+C((_=Int,a=Bool)) in C((?=1,true))"),
    holds_of("case ((2 : ?), 1) | (3, _) => 0 end"),
    holds_of("(fun 3 : ? -> 3)(2)"),
    holds_of("let f = fun 3 : ? -> 3 in (f(2), f(4))"),
    holds_of(
      "let f = fun 3 : ? -> 3 in let g = fun (x,y) -> x in (fun 0 : ? -> 1)(g(_,f(2)))",
    ),
    holds_of("(fun (x,a=y) : ? -> x)(1,2)"),
    holds_of("type T = + C(?) in case C(2) | C(1) => 0 end"),
    holds_of("type T = + C(?) in let C(1) = C(2) in 3"),
    holds_of(~speed=`Quick, "{ let 1 = 2; let y = 3 }"),
    holds_of(
      ~speed=`Quick,
      "type S = + A + B in type T = + C(?) in { let x = C(B); let C(A) = x; let z = 0 }",
    ),
    holds_of(
      "{ let a = 1; let x = ((true : ?) : Int); let 1 = 2; let y = 3 }",
    ),
    holds_of("type T = + C(?) in (fun C(1) -> 0)(C(2))"),
    holds_of("type T = + C(?) in (case C(2) | C(1) => 0 end, ?)"),
    holds_of("type T = + C(?) in let _ = (case C(2) | C(1) => 0 end) in 3"),
    holds_of("type T = + C(?) in test case C(2) | C(1) => true end end"),
    holds_of("case ((a=1):?) | (b=x) => x | (a=y) => y end"),
    /* Those of each kind that take long have a smaller quick one at the end. */
    holds_of(
      ~require_complete=true,
      {|type H={type T;let x:T} in type R(a)={module N:a;let xs:[R(a)]} in module B:{module M:R(R(H));let x:M.N.N.T}={module M={module N={module N={type T=Int;let x=1}; let xs=[]}; let xs=[]};let x=1} in 0|},
    ),
    holds_of(
      ~require_complete=true,
      {|type H={type T;let x:T} in type R(a)={module N:a;let xs:[R(a)]} in module A:R(R(H))={module N={module N={type T=Int;let x=1}; let xs=[]}; let xs=[]} in let f:{module N:{module N:{type T=A.N.N.T;let x:A.N.N.T};let xs:[R(H)]};let xs:[R(R(H))]} -> Int=fun _ -> 3 in f(A)|},
    ),
    holds_of(
      ~require_complete=true,
      {|type H={type T;let x:T} in type R(a)={module N:a;let xs:[R(a)]} in module B:{module M:R(R(R(H)));let x:M.N.N.N.T}={module M={module N={module N={module N={type T=Int;let x=1}; let xs=[]}; let xs=[]}; let xs=[]};let x=1} in 0|},
    ),
    holds_of(
      ~require_complete=true,
      {|type H={type T;let x:T} in type R(a)={module N:a;let xs:[R(a)]} in module A:R(R(R(H)))={module N={module N={module N={type T=Int;let x=1}; let xs=[]}; let xs=[]}; let xs=[]} in let f:{module N:{module N:{module N:{type T=A.N.N.N.T;let x:A.N.N.N.T};let xs:[R(H)]};let xs:[R(R(H))]};let xs:[R(R(R(H)))]} -> Int=fun _ -> 3 in f(A)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type Wrap(a)={type U=Bool;module J:a} in type S={type U;module M:Wrap({type T=U;let x:T});let g:U -> Int} in module A:S={type U=Int;module M={type U=Bool;module J={type T=Int;let x=3}};let g(x)=x+1} in A.g(A.M.J.x)|},
    ),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|type Wrap(a)={type U=Bool;module J:a} in type S={type U;module M:Wrap(Wrap({type T=U;let x:T}));let g:U -> Int} in module A:S={type U=Int;module M={type U=Bool;module J={type U=Bool;module J={type T=Int;let x=3}}};let g(x)=x+1} in A.g(A.M.J.J.x)|},
    ),
    holds_of(
      ~require_complete=true,
      {|type H(a)={type V=a; type T; let x:T} in type R(a)={module N:a; let xs:[R(a)]} in module A:{type U;module M:R(R(H(U)));let x:M.N.N.T}={type U=Bool;module M={module N={module N={type V=Bool;type T=Int;let x=1}; let xs=[]}; let xs=[]};let x=1} in 0|},
    ),
    holds_of(
      ~speed=`Quick,
      {|type H(a)={type V=a; type T; let x:T} in type R(a)={module N:a; let xs:[R(a)]} in module A:{type U;module M:R(R(H(U)));let x:M.N.N.T}={module M={module N={module N={type V=Bool;type T=Int;let x=1}; let xs=[]}; let xs=[]};type U=Bool;let x=1} in 0|},
    ),
    holds_of(
      ~require_complete=true,
      {|type H(a)={type V=a; type T; let x:T} in type R(a)={module N:a; let xs:[R(a)]} in module A:{type U;module M:R(R({type V=U;type T;let x:T}));let x:M.N.N.T}={type U=Bool;module M={module N={module N={type V=Bool;type T=Int;let x=1}; let xs=[]}; let xs=[]};let x=1} in 0|},
    ),
    holds_of(
      ~speed=`Quick,
      {|type H(a)={type V=a; type T; let x:T} in type R(a)={module N:a; let xs:[R(a)]} in module A:{type U;module M:R(R({type V=U;type T;let x:T}));let x:M.N.N.T}={module M={module N={module N={type V=Bool;type T=Int;let x=1}; let xs=[]}; let xs=[]};type U=Bool;let x=1} in 0|},
    ),
    holds_of(
      ~require_complete=true,
      {|type H(a)={type V=a; type T; let x:T} in type R(a)={module N:a; let xs:[R(a)]} in module A:{type U;module M:R(R(R(H(U))));let x:M.N.N.N.T}={type U=Bool;module M={module N={module N={module N={type V=Bool;type T=Int;let x=1}; let xs=[]}; let xs=[]}; let xs=[]};let x=1} in 0|},
    ),
    holds_of(
      ~speed=`Quick,
      {|type H(a)={type V=a; type T; let x:T} in type R(a)={module N:a; let xs:[R(a)]} in module A:{type U;module M:R(R(R(H(U))));let x:M.N.N.N.T}={module M={module N={module N={module N={type V=Bool;type T=Int;let x=1}; let xs=[]}; let xs=[]}; let xs=[]};type U=Bool;let x=1} in 0|},
    ),
    holds_of(
      ~require_complete=true,
      {|type H(a)={type V=a; type T; let x:T} in type R(a)={module N:a; let xs:[R(a)]} in module A:{type U;module M:R(R(R({type V=U;type T;let x:T})));let x:M.N.N.N.T}={type U=Bool;module M={module N={module N={module N={type V=Bool;type T=Int;let x=1}; let xs=[]}; let xs=[]}; let xs=[]};let x=1} in 0|},
    ),
    holds_of(
      ~speed=`Quick,
      {|type H(a)={type V=a; type T; let x:T} in type R(a)={module N:a; let xs:[R(a)]} in module A:{type U;module M:R(R(R({type V=U;type T;let x:T})));let x:M.N.N.N.T}={module M={module N={module N={module N={type V=Bool;type T=Int;let x=1}; let xs=[]}; let xs=[]}; let xs=[]};type U=Bool;let x=1} in 0|},
    ),
    holds_of(
      ~require_complete=true,
      {|type R(a) = { type Slot = { module J : a; let back : [R(a)..Slot] } } in
type B = { module K : { type U; type S = { type W = U; type T } }; module I : R(K.S)..Slot } in
module A : B = {
  module K = { type U = Bool; type S = { type W = U; type T } };
  module I = { module J = { type W = Bool; type T = Int }; let back = [] }
} in 1|},
    ),
    holds_of(
      ~require_complete=true,
      {|type R = { type Slot(a) = { module J : a; let back : [R..Slot(a)] } } in
type B = { module K : { type U; type S = { type W = U; type T } }; type F(a) = a; module I : R..Slot(F(K.S)) } in
module A : B = {
  module K = { type U = Bool; type S = { type W = U; type T } };
  type F(a) = a;
  module I = { module J = { type W = Bool; type T = Int }; let back = [] }
} in 1|},
    ),
    Alcotest.test_case(
      "a recursive let can keep stepping without returning",
      `Slow,
      recursive_let,
    ),
    ...List.concat([
         undefined_marks,
         law(~original=true),
         law(~original=false),
         near_a_literal,
         Programs.hidden_law(
           ~quick=1,
           ~parts=8,
           ~count=80,
           "Progress and preservation for fully static clients of hidden types",
           check_client(
             ~max_steps=QuickAndSlow.is_quick_run ? 2 : step_limit,
           ),
         ),
         Programs.SignaturePrograms.law(
           "Each step of a computed signature client preserves its type",
           ({ client, _ }) =>
           ignore(check_client(client))
         ),
         operations_on_any_operands,
         power_size,
         branch_examples,
         [
           holds_of(
             ~speed=`Quick,
             ~require_complete=true,
             {|module A : { type U; type G(a) = (x=U, z=a); let y : G(Int)..x } = { type U = Bool; type G(a) = (x=U, z=a); let y = true } in 1|},
           ),
           holds_of(
             ~speed=`Quick,
             ~require_complete=true,
             {|module A : { module I : { type V; type P = (x=V) }; type W = I.P..x } = { module I = { type V = Bool; type P = (x=V) }; type W = Bool } in 1|},
           ),
           holds_of(
             ~speed=`Quick,
             ~require_complete=true,
             {|type P = (x=Int) in module A : { type U; type P = (x=U); let y : P..x } = { type U = Bool; type P = (x=U); let y = true } in 1|},
           ),
           holds_of(
             ~speed=`Quick,
             ~require_complete=true,
             {|module A : { type U; type P = (x=U); module N : { let y : P..x } } = { type U = Bool; type P = (x=U); module N = { let y = true } } in 1|},
           ),
           holds_of(
             ~speed=`Quick,
             ~require_complete=true,
             {|module A : { type U; type P = (x=U); type W = P..x } =
          { type U = Bool; type P = (x=U); type W = Bool } in 1|},
           ),
           holds_of(
             ~speed=`Quick,
             ~require_complete=true,
             {|module A : { type U; type P = (x=U); let y : P..x } =
          { type U = Bool; type P = (x=U); let y = true } in 1|},
           ),
         ],
         /* Smaller ones of the kinds that only the slow run has in full. What is wrong
            with one of these shows in its first steps, and each step takes long. */
         [
           /* A module in a type that contains itself, one level down. */
           holds_of(
             ~speed=`Quick,
             ~max_steps=2,
             ~require_complete=true,
             {|type H={type T} in type R(a)={module N:a;let xs:[R(a)]} in module B:{module M:R(H);type P=M.N.T}={module M={module N={type T=Int};let xs=[]};type P=M.N.T} in 0|},
           ),
           holds_of(
             ~speed=`Quick,
             ~max_steps=2,
             ~require_complete=true,
             {|type H={type T;let x:T} in type R(a)={module N:a;let xs:[R(a)]} in module A:R(H)={module N={type T=Int;let x=1};let xs=[]} in let b:{module N:{type T=A.N.T;let x:A.N.T}}=A in 0|},
           ),
           holds_of(
             ~speed=`Quick,
             ~max_steps=2,
             ~require_complete=true,
             {|type H(a)={type V=a;type T} in type R(a)={module N:a;let xs:[R(a)]} in module A:{type U;module M:R(H(U));type P=M.N.T}={type U=Bool;module M={module N={type V=Bool;type T=Int};let xs=[]};type P=M.N.T} in 0|},
           ),
           holds_of(
             ~speed=`Quick,
             ~max_steps=2,
             ~require_complete=true,
             {|type R(a)={module N:a;let xs:[R(a)]} in module A:{type U;module M:R({type V=U;type T});type P=M.N.T}={type U=Bool;module M={module N={type V=Bool;type T=Int};let xs=[]};type P=M.N.T} in 0|},
           ),
           /* The argument of an entry that contains itself is another member. */
           holds_of(
             ~speed=`Quick,
             ~max_steps=2,
             ~require_complete=true,
             {|type R(a)={type Slot={module J:a;let back:[R(a)..Slot]}} in module A:{type U;type S={type W=U};module I:R(S)..Slot}={type U=Bool;type S={type W=U};module I={module J={type W=Bool};let back=[]}} in 1|},
           ),
           holds_of(
             ~speed=`Quick,
             ~max_steps=2,
             ~require_complete=true,
             {|type R={type Slot(a)={module J:a;let back:[R..Slot(a)]}} in module A:{type U;type S={type W=U};type F(a)=a;module I:R..Slot(F(S))}={type U=Bool;type S={type W=U};type F(a)=a;module I={module J={type W=Bool};let back=[]}} in 1|},
           ),
           /* A call's type argument is of a module that goes out of scope. */
           holds_of(
             ~speed=`Quick,
             ~require_complete=true,
             {|type C={type T;let v:T} in let mk=typfun a -> fun (x:Int) -> ({type T=Int;let v=x}:C) in let f:C->C=fun x -> x in let r=(module B:C={type T=Bool;let v=true} in {module P=f(B);module A=mk@<f(B).T>(1)}) in (mk@<r.P.T>(1).v:r.A.T)|},
           ),
           holds_of(
             ~speed=`Quick,
             ~require_complete=true,
             {|let _=0 in type C={type T;let v:T} in let mk=typfun a -> fun (x:Int) -> ({type T=Int;let v=x}:C) in (module B:C={type T=Bool;let v=true} in {module H=B;let y=mk@<B.T>(1).v})|},
           ),
         ],
       ]),
  ],
);
