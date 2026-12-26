/* The central law of Hazel's types: a program without static errors and without
   unknown types never gets stuck. It ends in a value of its type, and on the way
   there each step keeps the type.

   - The program: any that statics finds no error in, whether Programs drew it
     so or an edit left it so. One with a hole, or with a type that is `?` as
     written or as statics leaves it, is left out: a hole may well stop a run,
     and a cast from `?` may fail while it runs, which is what they are for.
   - Its type: what statics says of it. `Test_Statics_ElabTypes.type_of` reads the
     type of an elaborated term, of a step and of a result alike, from what the
     term itself says: a function names its parameter's type, a list that of its
     elements, a constructor its own, and a module is a tuple with labels. The
     type may be more precise than the program's, not less, and no part may be of
     another type than its place takes. No cast may stand between two types that
     cannot agree.
   - A value: what `ValueChecker` finds nothing left to do in. A function is one,
     whatever is in its body. A cast stays only around a function or a type
     function, which has nothing to show for it until it is applied; around
     anything else it is stuck, though ValueChecker takes it for done.
   - Stuck: a result that is no value. So is what the evaluator, or the stepper
     when it has no step left, stops at.
   - A step: what it gives is of the program's type and has no static error.
   - A program that has not ended after [evaluator_limit] steps says nothing. All
     of Programs do end, but an edit can make a recursive call go on. The stepper
     takes the first steps only, as each costs a run of statics.
   - A program that names a builtin function is evaluated and not stepped:
     `type_of` knows builtins by their names, and a step puts their insides in. */
open Language;
module Types = Test_Statics_ElabTypes;

/* The type that a term has by what is in it, and what is wrong with its parts,
   with nothing from statics */
type said = {
  typ: option(Typ.t),
  /* the first part that its own types do not allow */
  misfit: option(string),
};
let read = (e: Exp.t): said => {
  let misfit = ref(None);
  let note = why =>
    if (Option.is_none(misfit^)) {
      misfit := Some(why());
    };
  let at = (e: Exp.t, said: Types.said) =>
    switch (said) {
    | Type(_) => ()
    | Types(ts) =>
      note(() =>
        Printf.sprintf(
          "in %s there are the types %s",
          Types.text(e),
          String.concat(~sep=" and ", List.map(ts, ~f=Typ.pretty_print)),
        )
      )
    | Cast(from, to_) =>
      if (!Typ.is_consistent(Ctx.empty, from, to_)) {
        note(() =>
          Printf.sprintf(
            "a cast from %s to %s can only fail: %s",
            Typ.pretty_print(from),
            Typ.pretty_print(to_),
            Types.text(e),
          )
        );
      }
    };
  let typ = Types.type_of(~at, Lazy.force(Types.builtins), e);
  {
    typ,
    misfit: misfit^,
  };
};

/* Why `e` is not of type `typ`, if it is not */
let not_of_type = (e: Exp.t, typ: Typ.t): option(string) =>
  switch (read(e)) {
  | { misfit: Some(why), _ } => Some(why)
  | { typ: None, _ } => Some("it does not say its type")
  | { typ: Some(t), _ } =>
    Types.at_least(t, typ)
      ? None : Some("it is of type " ++ Typ.pretty_print(t))
  };

/* Why `e` is not a value, if it is not */
let not_a_value = (e: Exp.t): option(string) => {
  /* ValueChecker takes a cast that is stuck for done with, and only a function
     is a value under one. */
  let stuck = ref(None);
  let f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    /* The body has not run. */
    | Fun(_)
    | TypFun(_)
    | FixF(_) => e
    | Asc(_, t) =>
      switch (Types.head(t)) {
      | Arrow(_)
      | Poly(_) => ()
      /* No value of any other type keeps a cast. */
      | _ => stuck := Some("a cast is stuck: " ++ Types.text(e))
      };
      continue(e);
    /* Any other form is what its parts are. */
    | _ => continue(e)
    };
  ignore(Exp.map_term(~f_exp, e));
  ValueChecker.is_value(e) ? stuck^ : Some("it is not a value");
};

/* What makes a program one that the law says nothing of. A hole, and a type that
   is `?` as written or as statics leaves it: that of a parameter that nothing
   says, or of an empty list. The `?` in the type of a builtin is not the
   program's. */
type unknown = {
  hole: bool,
  typ: bool,
};
let unknown = (e: Exp.t): unknown => {
  let hole = ref(false);
  let typ = ref(false);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | EmptyHole
    | MultiHole(_)
    | Invalid(_)
    | Undefined => hole := true
    | Constructor(_, Some(Some(t)))
    | Fun(_, _, Some(t), _) when Typ.has_unknown(t) => typ := true
    /* No other form is a hole, or has a type that the walk does not visit. */
    | _ => ()
    };
    continue(e);
  };
  let f_pat = (continue, p: Pat.t) => {
    switch (p.term) {
    | EmptyHole
    | MultiHole(_)
    | Invalid(_) => hole := true
    /* No other form is a hole. */
    | _ => ()
    };
    continue(p);
  };
  let f_label = (continue, l: Label.t) => {
    switch (l.term) {
    | EmptyHole
    | MultiHole(_)
    | Invalid(_) => hole := true
    | Label(_)
    | ExplicitNonlabel => ()
    };
    continue(l);
  };
  let f_typ = (continue, t) => {
    /* A list as the user wrote it has a type that statics is to settle. */
    if (Typ.has_unknown(t) && !Typ.is_syn_switch(t)) {
      typ := true;
    };
    continue(t);
  };
  ignore(Exp.map_term(~f_exp, ~f_pat, ~f_label, ~f_typ, e));
  {
    hole: hole^,
    typ: typ^,
  };
};

type judged =
  /* outside of the law */
  | Marked
  | With_hole
  | With_unknown_type
  | Too_long
  /* how many steps were looked at, and whether that is all */
  | Safe(int, bool)
  | Breaks(string);

let errors = (info_map: Statics.Map.t): int =>
  List.length(Statics.Map.error_ids(info_map));

let evaluator_limit = 100_000;

let judge = (~max_steps: int, exp: Exp.t): judged => {
  let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
  let breaks = (what, e, why) =>
    Breaks(Printf.sprintf("%s: %s\n%s", what, why, Types.text(e)));
  /* Statics leaves out some annotations of a module's members. */
  let unknown =
    lazy({
      let written = unknown(exp);
      let left = unknown(elab);
      {
        hole: written.hole || left.hole,
        typ: written.typ || left.typ,
      };
    });
  if (errors(info_map) > 0) {
    Marked;
  } else if (Lazy.force(unknown).hole) {
    With_hole;
  } else if (Lazy.force(unknown).typ) {
    With_unknown_type;
  } else {
    let typ = Test_Evaluator_Prelude.elaborated_type(info_map, exp);
    let wrong_result = v =>
      Option.first_some(not_a_value(v), not_of_type(v, typ));
    let rec steps = (n, e) =>
      if (n >= max_steps) {
        Safe(n, false);
      } else {
        switch (Test_Evaluator_Prelude.single_step(e)) {
        | None =>
          switch (wrong_result(e)) {
          | Some(why) => breaks("where the stepper ends", e, why)
          | None => Safe(n, true)
          }
        | Some(next) =>
          let (info_map, _) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(None), next);
          switch (not_of_type(next, typ)) {
          | Some(why) => breaks("after a step", next, why)
          | None when errors(info_map) > 0 =>
            breaks("after a step", next, "it has a static error")
          | None => steps(n + 1, next)
          };
        };
      };
    switch (not_of_type(elab, typ)) {
    | Some(why) => breaks("elaborated", elab, why)
    | None =>
      switch (
        Evaluator.evaluate_and_limit(
          ~env=Builtins.env_init,
          ~step_limit=evaluator_limit,
          elab,
        )
      ) {
      | StepLimitExceeded => Too_long
      | LimitedCompleted((v, _)) =>
        switch (wrong_result(v)) {
        | Some(why) => breaks("the result", v, why)
        /* `type_of` does not know the builtins as the stepper puts them in. */
        | None when !List.is_empty(Exp.free_vars(elab)) => Safe(0, false)
        | None => steps(0, elab)
        }
      }
    };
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
    switch (Typ.term_of(t)) {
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

/* Half of the programs are edited, mostly so that they have an error. Without
   members that have the name of a label: see "a member with the name of its
   value's only field" in Test_Evaluator_Properties. */
let arb =
  QCheck.make(
    ~print=Programs.show,
    ~shrink=Programs.shrink,
    st => {
      let options = {
        ...Programs.running,
        shadows: true,
        own_label: false,
        unknowns: false,
        quotations: Programs.percent(50, st),
      };
      let exp = Programs.parse(Programs.gen(options, st));
      Programs.percent(50, st)
        ? ProgramEdits.apply(ProgramEdits.gen(st), exp) : exp;
    },
  );

let law = {
  let aim = QuickAndSlow.aim;
  let compared = aim("compared");
  let stepped = aim("of them stepped to the end");
  let left_out = aim("with a quantifier left out");
  let at_two_types = aim("with a type function at two types");
  let at_labels = aim("with one at a type with labels");
  let marked = aim("with an error");
  let open_ = aim("with a hole");
  let unknown = aim("with an unknown type");
  let too_long = aim("too long");
  let max_steps = QuickAndSlow.is_quick_run ? 10 : 60;
  QuickAndSlow.law(
    ~quick=4,
    ~count=150,
    ~aims=[
      compared,
      stepped,
      left_out,
      at_two_types,
      at_labels,
      marked,
      open_,
      unknown,
      too_long,
    ],
    "A program without errors and unknown types never gets stuck",
    arb,
    exp => {
      switch (judge(~max_steps, exp)) {
      | Marked => QuickAndSlow.reach(marked)
      | With_hole => QuickAndSlow.reach(open_)
      | With_unknown_type => QuickAndSlow.reach(unknown)
      | Too_long => QuickAndSlow.reach(too_long)
      | Breaks(why) => Alcotest.fail(why)
      | Safe(_, is_all) =>
        let (_, elab) = StandaloneProgram.statics_and_elab(exp);
        let applied = applied(elab);
        List.iter(
          [
            (compared, true),
            (stepped, is_all),
            (left_out, Test_ImplicitQuantificationLaws.inserts(elab)),
            (at_two_types, applied.at_two_types),
            (at_labels, applied.at_labels),
          ],
          ~f=((aim, is_reached)) =>
          is_reached ? QuickAndSlow.reach(aim) : ()
        );
      };
      true;
    },
  );
};

/* The law of one program that it speaks of */
let holds_of = src =>
  Alcotest.test_case(src, `Quick, () =>
    switch (judge(~max_steps=100, Test_Evaluator_Prelude.parse_exp(src))) {
    | Safe(_) => ()
    | Breaks(why) => Alcotest.fail(why)
    | Marked
    | With_hole
    | With_unknown_type
    | Too_long => Alcotest.fail("the law says nothing of it")
    }
  );

let tests = (
  "TypeSafety",
  [
    holds_of(
      "module N = { module M : { let x : Int } = { let x = 1 } } in N.M.x + 1",
    ),
    /* A function in a result is done, though its parameter has no value. */
    holds_of("(fun (x : Int) -> x, 1)"),
    ...law,
  ],
);
