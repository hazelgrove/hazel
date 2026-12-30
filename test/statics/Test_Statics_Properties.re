open Language;
open Test_Statics_Prelude;

let qcheck_statics_does_not_crash =
  QCheck.Test.make(
    ~name="Statics does not crash",
    ~count=10000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
      ignore(statics(exp));
      true;
    },
  );

/* Statics terminates without raising an exception over every AST constructor,
   including loose rules and module/signature items. */
let statics_does_not_crash_full =
  QuickAndSlow.law(
    ~quick=30,
    ~count=2000,
    "Statics does not crash (all forms, loose rules)",
    QCheck_Util.arb_exp_full(~fuel=3, ~loose_rules=true, ()),
    exp => {
      ignore(statics(exp));
      true;
    },
  )
  @ QuickAndSlow.law(
      ~quick=25,
      ~count=1000,
      "Statics does not crash (module and signature items)",
      QCheck_Util.arb_exp_full(~fuel=3, ~items=true, ()),
      exp => {
        ignore(statics(exp));
        true;
      },
    );

let safe_statics = (~ana=?, ~ctx=Builtins.ctx_init(Some(Int)), exp) =>
  `Ok(Statics.mk(~ana?, CoreSettings.on, ctx, exp));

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

/* Property: running statics on the elaborated expression yields a type
   consistent with that of the original expression. It is often another, as one
   of the two says `?` for a part that the other knows:
   - `module M = { type T = Int } in (1 : M.T)`: `?`, as M is gone, and Int
   - `{ let f : Int -> [Int] = fun x -> [] }`: `[Int]` and `[?]`
   - `let f = fun x -> f in f`: `? -> ?` and `?`

   With `exactly` they are to be the same. Gives whether there were two types to
   compare. */
let check_elaboration_preserves_type =
    (~exactly=false, exp: Language.Exp.t): bool => {
  let mk = Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)));
  let (m_user, elab) = mk(exp);
  switch (elab_type_of(m_user, exp)) {
  | None => false
  | Some(user_ty) =>
    let (m_elab, _) = mk(elab);
    switch (elab_type_of(m_elab, elab)) {
    | None => false
    | Some(elab_ty) =>
      let holds =
        exactly
          ? Alcotest.equal(testable_typ, user_ty, elab_ty)
          : Typ.is_consistent(Ctx.empty, user_ty, elab_ty);
      if (!holds) {
        Alcotest.failf(
          "the program has the type %s, its elaboration %s",
          QCheck_Util.show_core_typ(user_ty),
          QCheck_Util.show_core_typ(elab_ty),
        );
      };
      true;
    };
  };
};

let elaboration_law = (~quick, ~count, name, programs) => {
  let left_out = QuickAndSlow.aim("compared with a quantifier left out");
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~aims=[left_out],
    "Elaboration preserves type: " ++ name,
    programs,
    exp => {
      check_elaboration_preserves_type(exp)
        ? {
          let (_, elab) = Language.StandaloneProgram.statics_and_elab(exp);
          if (Test_ImplicitQuantificationLaws.inserts(elab)) {
            QuickAndSlow.reach(left_out);
          };
        }
        : Alcotest.fail(
            "missing root information for the program or its elaboration",
          );
      true;
    },
  );
};

let elaboration_laws =
  /* Without what Test_Evaluator_Properties has as a known fault */
  elaboration_law(
    ~quick=2,
    ~count=1000,
    "programs that run",
    Programs.arb({
      ...Programs.running,
      shadows: true,
      own_label: false,
    }),
  )
  @ elaboration_law(
      ~quick=30,
      ~count=1000,
      "any expressions",
      QCheck_Util.arb_exp(~minimal_idents=true, 50),
    )
  @ elaboration_law(
      ~quick=25,
      ~count=500,
      "all AST forms",
      QCheck_Util.arb_exp_full(~fuel=3, ()),
    );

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
              let (m_elab, _) = Statics.mk(CoreSettings.on, ctx, elab_term);
              switch (Statics.Map.lookup_exp(Exp.rep_id(elab_term), m_elab)) {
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

/* Disabled: under a type function that it does not write, `() : (poly x -> x)`,
   the `()` is recorded with the poly and gives its body `x` when checked again.
   Around a parenthesized type definition the two can differ in parentheses
   alone, `((?), (?))` and `(?, (?))` (seed 1). */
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

/* Each program under two type aliases of the names it uses, an expression also
   in a `proof_of` type, checked against a type from outside. */
let qcheck_types_resolved = (~name, ~count) =>
  QCheck.Test.make(
    ~name,
    ~count,
    QCheck.pair(
      QCheck_Util.arb_exp(~minimal_idents=true, 40),
      QCheck_Util.arb_exp(~minimal_idents=true, 10),
    ),
    ((exp, prop)) => {
      let alias = (name, body) =>
        Exp.fresh(
          TyAlias(
            IdTagged.FreshGrammar.TPat.var(name),
            IdTagged.FreshGrammar.Typ.int(),
            body,
          ),
        );
      let program =
        alias(
          "x",
          alias("A", Exp.fresh(Asc(exp, Typ.fresh(ProofOf(prop))))),
        );
      switch (
        safe_statics(
          ~ana=Typ.fresh(Var(TyVar.of_written("JSON"))),
          program,
        )
      ) {
      | `Skip => true
      | `Ok(info_map, _) =>
        switch (unresolved_types(info_map)) {
        | [] => true
        | unresolved =>
          QCheck.Test.fail_report(String.concat(~sep="\n", unresolved))
        }
      };
    },
  );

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

/* The elaboration of `exp`, checked again, has just the type recorded. */
let check_elaboration_has_type = (exp: Language.Exp.t): unit =>
  Alcotest.(check(bool))(
    "there are two types to compare",
    true,
    check_elaboration_preserves_type(~exactly=true, exp),
  );

/* ---- Every error has a place and a message ---- */

let collect_all_user_ids = (exp: Language.Exp.t): Id.Set.t => {
  let acc = ref(Id.Set.empty);
  Exp.each_tag(
    ({ ids, _ }) => acc := List.fold(ids, ~init=acc^, ~f=Id.Set.add),
    exp,
  );
  acc^;
};

/* Every error id in Statics.Map.error_ids belongs to the user term. */
let errors_belong_to_user_term =
    (info_map: Statics.Map.t, exp: Language.Exp.t): bool => {
  let user_ids = collect_all_user_ids(exp);
  List.for_all(Statics.Map.error_ids(info_map), ~f=id =>
    Id.Set.mem(user_ids, id)
    || QCheck.Test.fail_reportf(
         "error on id %s not present in user term",
         Id.to_string(id),
       )
  );
};

/* Every marked Info produces a specific, non-placeholder message in
   ErrorPrint, and ErrorPrint.all succeeds without raising. */
let every_error_has_a_message = (info_map: Statics.Map.t): bool => {
  ignore(Haz3lcore.ErrorPrint.all(info_map));
  Id.Map.for_alli(info_map, ~f=(~key as id, ~data as info: Info.t) =>
    if (!Id.equal(id, Info.id_of(info)) || !Info.is_error(info)) {
      true;
    } else {
      let msg =
        Haz3lcore.ErrorPrint.string_of_marks(info, Info.marks_of(info));
      let bad =
        String.is_empty(msg)
        || String.equal(msg, "(static error)")
        || String.equal(msg, "(internal)");
      !bad
      || QCheck.Test.fail_reportf(
           "placeholder error message %S on %s (marks: %s)",
           msg,
           Sort.show(Info.sort_of(info)),
           String.concat(
             ~sep=", ",
             List.map(Info.marks_of(info), ~f=Mark.show),
           ),
         );
    }
  );
};

/* Every InfoExp/InfoPat has a valid TypeReadings entry, and every unmarked
   InfoTyp/InfoTPat carries its ok message payload. */
let every_info_has_valid_reading = (info_map: Statics.Map.t): bool =>
  Id.Map.for_alli(info_map, ~f=(~key as id, ~data as info: Info.t) =>
    if (!Id.equal(id, Info.id_of(info))) {
      true;
    } else {
      switch (info) {
      | Info.InfoExp(e) =>
        ignore(Haz3lcore.TypeReadings.exp(e));
        true;
      | InfoPat(p) =>
        ignore(Haz3lcore.TypeReadings.pat(p));
        true;
      | InfoTyp({ marks: [], message: Some(TypOk(_)), _ }) => true
      | InfoTyp({ marks: [], message, _ }) =>
        QCheck.Test.fail_reportf(
          "unmarked InfoTyp missing TypOk: %s",
          Option.value_map(message, ~default="None", ~f=Message.show),
        )
      | InfoTPat({ marks: [], message: Some(TPatOk(_)), _ }) => true
      | InfoTPat({ marks: [], message, _ }) =>
        QCheck.Test.fail_reportf(
          "unmarked InfoTPat missing TPatOk: %s",
          Option.value_map(message, ~default="None", ~f=Message.show),
        )
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoLabel(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoMPat(_)
      | InfoDrv(_)
      | Secondary(_) => true
      };
    }
  );

/* Every error on a parsed program resolves to a measured editor position,
   even when hidden inside a fold projector. */
let every_error_is_located = (src: string): bool => {
  let editor = Test_ProblemCollection.editor_of_src(src);
  let cached = Test_ProblemCollection.statics_of_editor(editor);
  let info_map = cached.info_map;
  let measured = editor.syntax.measured;
  let all_located =
    List.for_all(cached.error_ids, ~f=id =>
      Option.is_some(Haz3lcore.ErrorSites.located(~info_map, ~measured, id))
      || QCheck.Test.fail_reportf(
           "error id %s has no located position in %S",
           Id.to_string(id),
           src,
         )
    );
  /* CursorInspector also renders a specific error without falling back to
     the generic "Type error" or "(internal)" placeholder. */
  let globals = Web.Globals.Model.init(~settings=Web.Settings.Model.init, ());
  let inspector_ok =
    List.for_all(cached.error_ids, ~f=id =>
      switch (Statics.Map.lookup(id, info_map)) {
      | None => true
      | Some(info) =>
        let text =
          Web.CursorInspector.view(
            ~globals,
            {
              ...Web.Cursor.empty,
              inspected: Some(info),
            },
          )
          |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
          |> Virtual_dom_test_helpers.Node_helpers.inner_text
          |> String.strip;
        let bad =
          String.is_substring(text, ~substring="(internal)")
          || String.is_suffix(text, ~suffix="Type error");
        !bad
        || QCheck.Test.fail_reportf(
             "CursorInspector showed placeholder %S for %S",
             text,
             src,
           );
      }
    );
  all_located
  && every_error_has_a_message(info_map)
  && every_info_has_valid_reading(info_map)
  && inspector_ok;
};

/* Programs with diverse static errors, including under unknown ascriptions
   (`: ?`) and inside fold projectors (`^^fold(...)`). */
let gen_error_program: QCheck.Gen.t(string) =
  QCheck.Gen.(
    let* inner =
      oneof_list([
        "(if true then 1 else \"a\") : ?",
        "(case true | true => 1 | false => \"a\" end) : ?",
        "(?)(if true then 1 else \"a\")",
        "use Bool in 1 + 2",
        "use String in 1",
        "(a=1) ... 2",
        "1 ... (a=2)",
        "1.a",
        "hint 1 test true end",
        "(fun (x : Int) -> x)()",
        "(typfun a -> 1)@<Int, Bool>",
        "(fun (x : Int) -> x) == (fun (x : Int) -> x)",
        "!1",
        "project_labels(1, `a`)",
        "let x : (Int, Int) = (a=1, 2) in x",
        "let x : (a=Int) = (b=1) in x",
        "case 1 | _ => 0 | f(x) => 1 end",
        "[1, \"a\"] : ?",
      ]);
    let+ wrap =
      oneof_list([
        s => s,
        s => Printf.sprintf("^^fold(%s)", s),
        s => Printf.sprintf("let _ = ^^fold(%s) in 0", s),
        s => Printf.sprintf("(%s) : ?", s),
      ]);
    wrap(inner)
  );

let error_place_and_message_laws =
  QuickAndSlow.law(
    ~quick=25,
    ~count=1000,
    "Every error has a place and a message (all AST forms)",
    QCheck_Util.arb_exp_full(~fuel=3, ~loose_rules=true, ()),
    exp => {
      let info_map = statics(exp);
      errors_belong_to_user_term(info_map, exp)
      && every_error_has_a_message(info_map)
      && every_info_has_valid_reading(info_map);
    },
  )
  @ QuickAndSlow.law(
      ~quick=25,
      ~count=500,
      "Every error has a place and a message (module and signature items)",
      QCheck_Util.arb_exp_full(~fuel=3, ~items=true, ()),
      exp => {
        let info_map = statics(exp);
        errors_belong_to_user_term(info_map, exp)
        && every_error_has_a_message(info_map)
        && every_info_has_valid_reading(info_map);
      },
    )
  @ QuickAndSlow.law(
      ~quick=30,
      ~count=200,
      "Every error is located in the editor and rendered by the inspector",
      QCheck.make(~print=Fn.id, gen_error_program),
      every_error_is_located,
    );

/* ---- Core static checks mark invalid forms ---- */

/* `use T in e` is valid iff T reduces to a numeric mode (Int/Nat/SInt/Float)
   or is an unknown hole, regardless of parentheses around T. */
let use_mode_law =
  QuickAndSlow.law(
    ~quick=30,
    ~count=200,
    "use T in e accepts numeric modes (with or without parens) and marks others",
    QCheck.make(
      ~print=
        ((t, _, p)) =>
          p
            ? Printf.sprintf("use (%s) in 1", t)
            : Printf.sprintf("use %s in 1", t),
      QCheck.Gen.(
        let* (t, valid) =
          oneof_list([
            ("Int", true),
            ("Nat", true),
            ("SInt", true),
            ("Float", true),
            ("?", true),
            ("Bool", false),
            ("String", false),
            ("[Int]", false),
            ("(Int, Int)", false),
            ("Int -> Int", false),
          ]);
        let+ parens = bool;
        (t, valid, parens)
      ),
    ),
    ((t, valid, parens)) => {
      let src =
        parens
          ? Printf.sprintf("use (%s) in 1", t)
          : Printf.sprintf("use %s in 1", t);
      let info_map = statics(AtOnce.exp(src));
      let has_invalid_use =
        Id.Map.exists(info_map, ~f=info =>
          List.exists(
            Info.marks_of(info),
            ~f=
              fun
              | Mark.InvalidUseMode(_) => true
              | _ => false,
          )
        );
      Bool.equal(!valid, has_invalid_use)
      && every_error_has_a_message(info_map);
    },
  );

/* Core expression and label rules mark every invalid form. */
type rule_check = {
  src: string,
  must_have: Mark.t => bool,
  what: string,
};

let gen_invalid_form_check: QCheck.Gen.t(rule_check) =
  QCheck.Gen.(
    let* non_tuple = oneof_list(["1", "true", "\"a\"", "[1]", "fun x -> x"]);
    let* non_str_hint = oneof_list(["1", "true", "\"a\" ++ \"b\"", "(1, 2)"]);
    let* bad_unop = oneof_list(["!1", "!\"a\"", "-true", "-\"a\""]);
    /* Each predicate matches only the single Mark constructor its rule
       requires; every other mark is a different error. */
    oneof_list([
      {
        src: "(fun (x : Int) -> x) == (fun (x : Int) -> x)",
        must_have:
          fun
          | Mark.CompareFun(_) => true
          | _ => false,
        what: "CompareFun on function equality",
      },
      {
        src: Printf.sprintf("(%s).a", non_tuple),
        must_have:
          fun
          | Mark.DotOperatorRequiresTuple => true
          | _ => false,
        what: "DotOperatorRequiresTuple on non-tuple",
      },
      {
        src: Printf.sprintf("hint %s test true end", non_str_hint),
        must_have:
          fun
          | Mark.ExpectedStringLiteral => true
          | _ => false,
        what: "ExpectedStringLiteral on non-literal hint",
      },
      {
        src: Printf.sprintf("(fun (x : %s) -> x)()", "Int"),
        must_have:
          fun
          | Mark.BadTrivAp(_) => true
          | _ => false,
        what: "BadTrivAp on nullary call to non-unit function",
      },
      {
        src: "(typfun a -> fun (x : a) -> x)@<Int, Bool>",
        must_have:
          fun
          | Mark.TypFunApplyArityMismatch(_) => true
          | _ => false,
        what: "TypFunApplyArityMismatch on wrong type-arg count",
      },
      {
        src: bad_unop,
        must_have:
          fun
          | Mark.ExpectationMismatch(_) => true
          | _ => false,
        what: "ExpectationMismatch on ill-typed unary operand",
      },
      {
        src: Printf.sprintf("(a=1) ... (%s)", non_tuple),
        must_have:
          fun
          | Mark.TupleExtensionRequiresTuples => true
          | _ => false,
        what: "TupleExtensionRequiresTuples on non-tuple rhs",
      },
      {
        src: "let x : (Int, Int) = ((a=1, 2) : (a=Int, Int)) in x",
        must_have:
          fun
          | Mark.InvalidLabel("a", _) => true
          | _ => false,
        what: "InvalidLabel on misfit ascribed tuple label",
      },
      {
        src: Printf.sprintf("project_labels(%s, `a`)", non_tuple),
        must_have:
          fun
          | Mark.BuiltinError(ArgumentMustBeTuple) => true
          | _ => false,
        what: "BuiltinError(ArgumentMustBeTuple) on project_labels",
      },
    ])
  );

let invalid_forms_marked_law =
  QuickAndSlow.law(
    ~quick=35,
    ~count=200,
    "Core static checks mark invalid expression, ascription, and builtin forms",
    QCheck.make(~print=c => c.src, gen_invalid_form_check),
    ({ src, must_have, what }) => {
      let info_map = statics(AtOnce.exp(src));
      let marked =
        Id.Map.exists(info_map, ~f=info =>
          List.exists(Info.marks_of(info), ~f=must_have)
        );
      (marked || QCheck.Test.fail_reportf("missing mark: %s", what))
      && every_error_has_a_message(info_map);
    },
  );

let tests = (
  "Statics.Properties",
  [
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      qcheck_types_resolved(
        ~name="Statics resolves every type to the bindings it names",
        ~count=15,
      ),
    ),
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Slow,
      qcheck_types_resolved(
        ~name="Statics resolves every type to the bindings it names, more",
        ~count=3000,
      ),
    ),
    /* `fix` types itself from its binder, so the fixpoint a recursive
       `let` elaborates to must carry the function's type there. */
    Alcotest.test_case(
      "A recursive let's fixpoint re-checks at the function's type", `Quick, () =>
      check_elaboration_has_type(parse_exp("let f = fun x -> f(x) in f"))
    ),
    /* A type written on the binder can say less than the definition's, which is
       the one recorded: in `let f : Int -> ? = …` it is `Int -> Int`, and
       the fixpoint is of type `Int -> ?`. */
    Alcotest.test_case(
      "A recursive definition's elaboration re-checks at the type recorded",
      `Quick,
      () =>
      List.iter(
        [
          "let f : ? = fun n -> if n == 0 then 0 else f(n - 1) in f",
          "let f : Int -> ? = fun n -> if n == 0 then 0 else f(n - 1) in f",
          /* 2892/F14, F15 */
          "let (f : Int -> ?) = fun n -> if n == 0 then 0 else f(n - 1) in f",
          "let (e : Int -> ?, o) = (fun n -> if n == 0 then 0 else o(n - 1), fun n -> e(n)) in (e, o)",
          "let (e : Int -> ?, o : Int -> Int) = (fun n -> if n == 0 then 0 else o(n - 1), fun n -> e(n)) in (e, o)",
          "let f = fun n -> if n == 0 then 0 else f(n - 1) in f",
        ],
        ~f=program => {
          let exp = parse_exp(program);
          Alcotest.(
            check(
              list(string),
              program,
              [],
              differing_subs(statics(exp), exp)
              |> List.map(~f=show_syn_disagreement),
            )
          );
        },
      )
    ),
    Alcotest.test_case(
      "Mutually recursive functions' fixpoint re-checks at their types",
      `Quick,
      () =>
      check_elaboration_has_type(
        parse_exp(
          {|let (even, odd) = (
  fun n -> if n == 0 then true else odd(n - 1),
  fun n -> if n == 0 then false else even(n - 1)) in
(even, odd)|},
        ),
      )
    ),
    Alcotest.test_case(
      "A partly annotated recursive let's fixpoint re-checks at its type",
      `Quick,
      () => {
        check_elaboration_has_type(
          parse_exp("let f : Int -> ? = fun n -> f(n) + 1 in f"),
        );
        check_elaboration_has_type(
          parse_exp(
            {|let (f : Int -> Int, g) = (fun n -> g(n), fun n -> f(n)) in
(f, g)|},
          ),
        );
      },
    ),
    Alcotest.test_case(
      "A polymorphic recursive function's fixpoint re-checks at its type",
      `Quick,
      () => {
        check_elaboration_has_type(
          parse_exp("let f = typfun A -> fun x : A -> f@<A>(x) in f"),
        );
        check_elaboration_has_type(
          parse_exp(
            {|let f : poly A -> A -> Int =
  typfun A -> fun x -> f@<[A]>([x]) in
f|},
          ),
        );
      },
    ),
    /* Fails once the exception is not needed. */
    Alcotest.test_case(
      "Elaboration preserves type: a label written twice", `Quick, () =>
      Alcotest.(check(bool))(
        "holds",
        true,
        check_elaboration_preserves_type(
          parse_exp("fix (y=false, y=_, 0, ?) -> ()"),
        ),
      )
    ),
    QCheck_alcotest.to_alcotest(qcheck_statics_does_not_crash),
    ...statics_does_not_crash_full
       @ [
         QCheck_alcotest.to_alcotest(
           qcheck_undeclared_constructors_are_marked,
         ),
         qcheck_subexp_synthesis_agrees_disabled,
         qcheck_elab_term_ids_in_user_term_disabled,
       ]
       @ elaboration_laws
       @ error_place_and_message_laws
       @ use_mode_law
       @ invalid_forms_marked_law,
  ]
  @ [
    /* Found at seed 101 of qcheck_types_resolved: without the mark that y is
       not bound, it looks like the inner alias. */
    Alcotest.test_case(
      "The product check keeps the unbound name in a proof type",
      `Quick,
      () => {
        let exp = parse_exp("(type y = ? in ?) : proof_of ? : y.x end");
        Alcotest.(
          check(
            list(string),
            "unresolved",
            [],
            unresolved_types(statics_unchecked(exp)),
          )
        );
      },
    ),
  ],
);
