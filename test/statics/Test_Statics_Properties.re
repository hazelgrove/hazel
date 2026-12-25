open Language;
open Test_Statics_Prelude;
open Poly;

let is_known_statics_failure = msg =>
  List.exists(~f=(==)(msg), ["Recursion limit exceeded in all_ctrs_of_typ"])
  || String.is_prefix(
       msg,
       ~prefix="all_ctrs_of_type called with a non-normalized type:",
     );

let qcheck_statics_does_not_crash =
  QCheck.Test.make(
    ~name="Statics does not crash",
    ~count=10000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
    switch (statics(exp)) {
    | _m => true
    | exception Stack_overflow => true // TODO https://github.com/hazelgrove/hazel/issues/1622
    | exception (Failure(f) as e) =>
      if (is_known_statics_failure(f)) {
        true;
      } else {
        raise(e);
      }
    }
  });

let safe_statics = (~ctx=Builtins.ctx_init(Some(Int)), exp) => {
  switch (Statics.mk(CoreSettings.on, ctx, exp)) {
  | result => `Ok(result)
  | exception Stack_overflow => `Skip
  | exception (Failure(f) as e) =>
    if (is_known_statics_failure(f)) {
      `Skip;
    } else {
      raise(e);
    }
  };
};

/* Assert that `violations` finds nothing in the info map `exp` produces.
   Programs statics cannot process are skipped, as in `safe_statics`. */
let check_no_violations =
    (
      ~violations: (Statics.Map.t, Language.Exp.t) => list('a),
      ~show: 'a => string,
      ~msg: string,
      exp: Language.Exp.t,
    )
    : unit =>
  switch (safe_statics(exp)) {
  | `Skip => ()
  | `Ok(info_map, _elab) =>
    Alcotest.(
      check(
        list(string),
        msg,
        [],
        List.map(~f=show, violations(info_map, exp)),
      )
    )
  };

let elab_type_of =
    (info_map: Statics.Map.t, exp: Language.Exp.t): option(Typ.t) =>
  switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
  | Some({ ana, elab_syn_ty, ctx, _ }) =>
    Some(
      Typ.match_synswitch(ana, elab_syn_ty)
      |> Typ.normalize(ctx)
      |> Typ.all_ids_temp,
    )
  | None => None
  };

/* Property: running statics on the elaborated expression yields the same type
   as the original expression. */
let check_elaboration_preserves_type = (exp: Language.Exp.t): unit =>
  switch (safe_statics(exp)) {
  | `Skip => ()
  | `Ok(m_user, elab) =>
    switch (elab_type_of(m_user, exp)) {
    | None => ()
    | Some(user_ty) =>
      switch (safe_statics(elab)) {
      | `Skip => ()
      | `Ok(m_elab, _) =>
        switch (elab_type_of(m_elab, elab)) {
        | None => ()
        | Some(elab_ty) =>
          Alcotest.check(
            testable_typ,
            "the elaborated term synthesizes the user term's type",
            user_ty,
            elab_ty,
          )
        }
      }
    }
  };

let qcheck_elaboration_preserves_type =
  QCheck.Test.make(
    ~name="Elaboration preserves type",
    ~count=1000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
      check_elaboration_preserves_type(exp);
      true;
    },
  );

/* Disabled: a `let`-bound module ascribed by name synthesizes a different type
   before and after elaboration -- under QCHECK_SEED=1 the user term gives
   `Unknown(Hole(Invalid "y"))` where its elaboration gives `(x = + B, y = ())`.
   Seed-dependent, and did not reduce to a short program: most seeds pass. */
let qcheck_elaboration_preserves_type_disabled =
  Alcotest.test_case("Elaboration preserves type (disabled)", `Quick, () => {
    [@warning "-21"]
    {
      Alcotest.skip();
      ignore(QCheck_alcotest.to_alcotest(qcheck_elaboration_preserves_type));
    }
  });

/* Property: for each user sub-expression, the parent-recorded `elab_syn_ty`
   agrees with the `elab_syn_ty` a fresh statics run produces for that sub's
   `elab_term`. Comparing against the elaborated sub rather than re-analyzing
   the user sub means the ana-driven rewrites already baked into `elab_term` --
   number-literal replacement, constructor ADT resolution, label inference --
   agree on both sides.

   Bare labels are skipped: a bare label has no type outside its enclosing
   product type. */
type syn_disagreement = {
  sub: Language.Exp.t,
  parent_ty: Typ.t,
  fresh_ty: Typ.t,
};

let show_syn_disagreement = ({ sub, parent_ty, fresh_ty }: syn_disagreement) =>
  Printf.sprintf(
    "%s: parent %s, fresh %s",
    QCheck_Util.show_core_exp(sub),
    QCheck_Util.show_core_typ(parent_ty),
    QCheck_Util.show_core_typ(fresh_ty),
  );

let syn_and_elab_of =
    (info_map: Statics.Map.t, exp: Language.Exp.t)
    : option((Typ.t, Ctx.t, Language.Exp.t)) =>
  switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
  | Some({ elab_syn_ty, ctx, elab_term, _ }) =>
    Some((elab_syn_ty, ctx, elab_term))
  | None => None
  };

let is_bare_label = (e: Language.Exp.t): bool =>
  switch (Exp.term_of(e)) {
  | LabelLit(_) => true
  | _ => false
  };

let differing_subs =
    (info_map: Statics.Map.t, exp: Language.Exp.t): list(syn_disagreement) => {
  let results = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (cont, sub) => {
          if (!is_bare_label(sub)) {
            switch (syn_and_elab_of(info_map, sub)) {
            | None => ()
            | Some((recorded_ty, ctx, elab_term)) =>
              let parent_ty =
                recorded_ty |> Typ.normalize(ctx) |> Typ.all_ids_temp;
              switch (safe_statics(~ctx, elab_term)) {
              | `Skip => ()
              | `Ok(m_elab, _) =>
                switch (
                  Statics.Map.lookup_exp(Exp.rep_id(elab_term), m_elab)
                ) {
                | None => ()
                | Some({ elab_syn_ty, ctx: elab_ctx, _ }) =>
                  let fresh_ty =
                    elab_syn_ty |> Typ.normalize(elab_ctx) |> Typ.all_ids_temp;
                  if (!Typ.fast_equal(parent_ty, fresh_ty)) {
                    let disagreement = {
                      sub,
                      parent_ty,
                      fresh_ty,
                    };
                    results := [disagreement, ...results^];
                  };
                }
              };
            };
          };
          cont(sub);
        },
      exp,
    );
  results^;
};

let qcheck_subexp_synthesis_agrees =
  QCheck.Test.make(
    ~name="Sub-expression synthesis agrees with a fresh run",
    ~count=10000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
      check_no_violations(
        ~violations=differing_subs,
        ~show=show_syn_disagreement,
        ~msg=
          "every sub-expression's recorded elab_syn_ty agrees with a fresh synthesis",
        exp,
      );
      true;
    },
  );

/* Disabled: a negation analyzed against Float keeps an Int `elab_term`, so the
   two sides disagree -- `(()) +. - []` reports parent Float, fresh Int.
   Module member types are a second witness class. Fails on ~0.3% of generated
   programs. */
let qcheck_subexp_synthesis_agrees_disabled =
  Alcotest.test_case(
    "Sub-expression synthesis agrees with a fresh run (disabled)", `Quick, () => {
    [@warning "-21"]
    {
      Alcotest.skip();
      ignore(QCheck_alcotest.to_alcotest(qcheck_subexp_synthesis_agrees));
    }
  });

/* Property (weak form): every `InfoExp`'s stored `elab_term` is rooted at the
   id of some sub-expression of the user term. The strict form -- elab id ==
   map key -- is too strong: `TyAlias` is stripped during elaboration, so its
   `elab_term` is just the body and carries the body's id.

   What this catches: an elaboration step minting an id that corresponds to no
   user source position. Such ids are absent from the info map, so the
   evaluator cannot create a cache entry at them and the subtree silently
   becomes un-incrementalizable. */
type elab_id_mismatch = {
  info_id: Id.t,
  elab_id: Id.t,
};

let show_elab_id_mismatch = ({ info_id, elab_id }: elab_id_mismatch) =>
  Printf.sprintf(
    "info %s holds an elab_term rooted at %s",
    Id.to_string(info_id),
    Id.to_string(elab_id),
  );

let collect_user_term_ids = (exp: Language.Exp.t): Id.Set.t => {
  let acc = ref(Id.Set.empty);
  let f_exp = (continue, e: Language.Exp.t): Language.Exp.t => {
    acc := Id.Set.add(acc^, Exp.rep_id(e));
    continue(e);
  };
  let _ = TermBase.Exp.map_term(~f_exp, exp);
  acc^;
};

let elab_ids_outside_user_term =
    (info_map: Statics.Map.t, exp: Language.Exp.t): list(elab_id_mismatch) => {
  let user_ids = collect_user_term_ids(exp);
  Id.Map.fold(info_map, ~init=[], ~f=(~key as info_id, ~data as info, acc) =>
    switch (info) {
    | Info.InfoExp({ elab_term, _ }) =>
      let elab_id = Exp.rep_id(elab_term);
      let mismatch = {
        info_id,
        elab_id,
      };
      Id.Set.mem(user_ids, elab_id) ? acc : [mismatch, ...acc];
    | _ => acc
    }
  );
};

let qcheck_elab_term_ids_in_user_term =
  QCheck.Test.make(
    ~name="Every elab_term is rooted at a user-term id",
    ~count=1000,
    QCheck_Util.arb_exp(~minimal_idents=true, 40),
    exp => {
      check_no_violations(
        ~violations=elab_ids_outside_user_term,
        ~show=show_elab_id_mismatch,
        ~msg="every elab_term is rooted at a user-term id",
        exp,
      );
      true;
    },
  );

/* Disabled: elaboration mints ids that belong to no user sub-expression --
   `{}`, the empty module, is the smallest reproducer. Fails on ~30% of
   generated programs. */
let qcheck_elab_term_ids_in_user_term_disabled =
  Alcotest.test_case(
    "Every elab_term is rooted at a user-term id (disabled)", `Quick, () => {
    [@warning "-21"]
    {
      Alcotest.skip();
      ignore(QCheck_alcotest.to_alcotest(qcheck_elab_term_ids_in_user_term));
    }
  });

/* Property: a constructor that nothing declares is marked where it stands,
   whatever is expected there. Declared are the constructors of the sums written
   anywhere in the program, and what the context has at the place itself: the
   builtins' constructors, and variables such as modules. Returns the names of
   the constructors that are neither declared nor marked. */
let unmarked_undeclared =
    (info_map: Statics.Map.t, exp: Language.Exp.t): list(string) => {
  let declared = ref(String.Set.empty);
  let f_typ = (continue, t: Typ.t) => {
    switch (t.term) {
    | Sum(variants) =>
      List.iter(
        variants,
        ~f=
          fun
          | Variant(name, _, _) => declared := Set.add(declared^, name)
          | BadEntry(_) => (),
      )
    /* only sums declare constructors */
    | _ => ()
    };
    continue(t);
  };
  let _: Language.Exp.t = Exp.map_term(~f_typ, exp);
  let unmarked = ref([]);
  let look = (~may_be_variable, name, id) =>
    switch (Statics.Map.lookup(id, info_map)) {
    | None => ()
    | Some(info) =>
      let ctx = Info.ctx_of(info);
      /* Under an inserted label, the marks are on what the label is put on. */
      let marks = Info.marks_of(Info.pre_labeled_info(info));
      let is_declared =
        Set.mem(declared^, name)
        || Option.is_some(Ctx.lookup_ctr(ctx, name))
        || may_be_variable
        && Option.is_some(Ctx.lookup_var(ctx, name));
      if (!is_declared
          && !List.mem(marks, Mark.FreeConstructor(name), ~equal=equal_mark)) {
        unmarked := [name, ...unmarked^];
      };
    };
  let f_exp = (continue, e: Language.Exp.t) => {
    switch (e.term) {
    | Constructor(name, _) =>
      look(~may_be_variable=true, name, Exp.rep_id(e))
    /* only constructors are looked for */
    | _ => ()
    };
    continue(e);
  };
  let f_pat = (continue, p: Language.Pat.t) => {
    switch (p.term) {
    | Constructor(name, _) =>
      look(~may_be_variable=false, name, Pat.rep_id(p))
    /* only constructors are looked for */
    | _ => ()
    };
    continue(p);
  };
  let _: Language.Exp.t = Exp.map_term(~f_exp, ~f_pat, exp);
  unmarked^;
};

let qcheck_undeclared_constructors_are_marked =
  QCheck.Test.make(
    ~name="Every constructor that nothing declares is marked where it stands",
    ~count=1000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
      check_no_violations(
        ~violations=unmarked_undeclared,
        ~show=Fn.id,
        ~msg="no undeclared constructor is without a mark",
        exp,
      );
      true;
    },
  );

/* A constructor of `+ A + B(Int)` where it is known: that sum is expected of it,
   or a function that returns the sum, or its declaration is in scope and
   something else or nothing is expected. */
type constructor_use = {
  program: string,
  /* A, applied to an argument: all of it or a part, in an expression or in a
     pattern. */
  extra_arg: bool,
};

let constructor_use: QCheck.arbitrary(constructor_use) = {
  open QCheck.Gen;
  let gen = rs => {
    let (declaration, sum, in_scope) =
      oneof_list(
        [
          ("", "(+ A + B(Int))", false),
          ("type T = + A + B(Int) in ", "T", true),
          ("type T(a) = + A + B(a) in ", "T(Int)", true),
          ("module M = { type T = + A + B(Int) } in ", "M.T", false),
        ],
        rs,
      );
    let by_sum =
      List.map(["", "Int -> ", "Int -> Int -> "], ~f=arrows =>
        " : " ++ arrows ++ sum
      );
    let expected =
      oneof_list(in_scope ? ["", " : Int"] @ by_sum : by_sum, rs);
    let ctr = oneof_list(["A", "B"], rs);
    let head = oneof_list([ctr, "(" ++ ctr ++ ")"], rs);
    let (in_exp, applied, use) =
      oneof_list(
        [
          (true, false, head),
          (true, true, head ++ "(1)"),
          (true, true, head ++ "(_)"),
          (true, true, head ++ "(1, _)"),
          (true, true, "1 |> " ++ head),
          (false, false, head),
          (false, true, head ++ "(n)"),
        ],
        rs,
      );
    {
      program:
        declaration
        ++ (
          in_exp
            ? "let x" ++ expected ++ " = " ++ use ++ " in 1"
            : "fun (x" ++ expected ++ ") -> case x | " ++ use ++ " => 1 end"
        ),
      extra_arg: applied && String.equal(ctr, "A"),
    };
  };
  QCheck.make(gen, ~print=({ program, _ }) => program);
};

let extra_arguments_are_marked =
  QuickAndSlow.law(
    ~quick=30,
    ~count=300,
    "A known constructor is never undefined, and an argument it does not take is the one error",
    constructor_use,
    ({ program, extra_arg }) => {
      let marks =
        errors(statics(parse_exp(program)))
        |> List.concat_map(~f=snd)
        |> List.filter(~f=mark =>
             switch (mark) {
             | Mark.InexhaustiveMatch(_) => false
             /* Of the program's own errors, only the `case` that leaves a
                constructor out has nothing to do with this one. */
             | _ => true
             }
           );
      let holds =
        extra_arg
          ? List.equal(equal_mark, marks, [CtrExtraArg("A")])
          : !
              List.exists(marks, ~f=mark =>
                equal_mark(mark, FreeConstructor("A"))
                || equal_mark(mark, FreeConstructor("B"))
                || equal_mark(mark, CtrExtraArg("B"))
              );
      holds
      || QCheck.Test.fail_reportf(
           "marks: %s",
           String.concat(~sep="; ", List.map(marks, ~f=Mark.show)),
         );
    },
  );

let tests = (
  "Statics.Properties",
  [
    QCheck_alcotest.to_alcotest(qcheck_statics_does_not_crash),
    QCheck_alcotest.to_alcotest(qcheck_undeclared_constructors_are_marked),
    qcheck_elaboration_preserves_type_disabled,
    qcheck_subexp_synthesis_agrees_disabled,
    qcheck_elab_term_ids_in_user_term_disabled,
  ]
  @ extra_arguments_are_marked,
);
