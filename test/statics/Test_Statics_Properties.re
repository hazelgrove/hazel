open Language;
open Test_Statics_Prelude;

/* Every program elaborates and has static information at its root. */
let statics_covers_root = exp => Id.Map.mem(statics(exp), Exp.rep_id(exp));

/* The full grammar rarely calls a label builtin by name. Give those calls
   arbitrary arguments, including holes and modules (see "Known fault"). */
let label_calls = {
  open MenhirParser.AST;
  let call = {
    open QCheck.Gen;
    let* name =
      oneof_list(["select_labels", "omit_labels", "project_labels"]);
    let* arg = gen_exp_full();
    let+ labels = list_size(int_range(1, 2), oneof_list(["x", "y"]));
    ApExp(
      Var(name),
      TupleExp([arg, ...List.map(labels, ~f=l => Label(l))]),
    );
  };
  QCheck_Util.core_exps(QCheck.make(~shrink=shrink_exp, call));
};

/* As before the switch to full syntax, half the draws use the full
   generator at its default depth. One of the 35 choices for the other
   half was a call to a label builtin. */
let any_programs = () =>
  QCheck.oneof_weighted([
    (35, QCheck_Util.arb_exp_full()),
    (34, QCheck_Util.arb_exp(~minimal_idents=true, 50)),
    (1, label_calls),
  ]);

let all_syntax = (~quick, ~count, ~aims=[], name, holds) =>
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~aims,
    ~slow_cases=any_programs(),
    name,
    QCheck_Util.arb_exp_full(~fuel=2, ()),
    holds,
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

/* Statics closes every signature where its enclosing type is well formed. */
let signatures_are_closed = exp =>
  switch (open_signatures_of(exp)) {
  | [] => true
  | found =>
    QCheck.Test.fail_reportf(
      "open signatures in: %s",
      String.concat(~sep=", ", found),
    )
  };

/* An alias of a sum with a signature as payload, or of a recursive type with
   one in its body. A random program seldom has a signature there, and each of
   the two types is closed in a place of its own. */
let signature_inside_type = {
  open MenhirParser.AST;
  let program = {
    open QCheck.Gen;
    let* signature = gen_signature_member(~size=2, ~fuel=2, ());
    let+ ty =
      oneof_list([
        SumTyp([Variant("C", Some(signature))]),
        RecType(VarTPat("T"), signature),
        RecType(VarTPat("T"), ArrayType(signature)),
      ]);
    TyAlias(VarTPat("T"), ty, EmptyHole);
  };
  QCheck_Util.core_exps(QCheck.make(program));
};

/* Statics must succeed before the assertion about its map can hold. */
let check_no_violations =
    (
      ~violations: (Statics.Map.t, Language.Exp.t) => list('a),
      ~show: 'a => string,
      ~msg: string,
      exp: Language.Exp.t,
    )
    : unit =>
  Alcotest.(
    check(
      list(string),
      msg,
      [],
      List.map(~f=show, violations(statics_unchecked(exp), exp)),
    )
  );

let elab_type_of = (info_map, exp) =>
  switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
  | Some({ ana, elab_syn_ty, ctx, _ }) =>
    Typ.match_synswitch(ana, elab_syn_ty)
    |> Typ.normalize(ctx)
    |> Typ.all_ids_temp
  | None =>
    Alcotest.fail(
      "missing root information for the program or its elaboration",
    )
  };

/* Only an editable empty hole can still acquire a label. Rechecking
   (?, 1) may close that slot, giving ((?), 1), never the reverse. */
let close_open_entries = t =>
  Typ.map_term(
    ~f_typ=
      TypWalk.once((cont, ty) =>
        switch (Typ.written_term(ty)) {
        | Prod(entries) =>
          cont(
            Typ.with_term(
              ty,
              Prod(List.map(entries, ~f=TupleEntry.close_type_if(true))),
            ),
          )
        /* Only product entries can be open; every other type form is unchanged. */
        | _ => cont(ty)
        }
      ),
    t,
  );

let same_type = (~on_closed_hole, ctx, before, after) =>
  if (Typ.equal_up_to_aliases(ctx, before, after)) {
    true;
  } else if (Typ.is_more_precise(ctx, after, before)
             && Typ.equal_up_to_aliases(
                  ctx,
                  close_open_entries(before),
                  close_open_entries(after),
                )) {
    on_closed_hole();
    true;
  } else {
    false;
  };

/* Only a loss of precision at or around an actual label builtin call
   can be the known fault. Naming the function alone is insufficient. */
let loses_label_information = (exp, before, after) => {
  let found = ref(false);
  let reads_labels = fn =>
    switch (Exp.strip_wrappers(fn).term) {
    | Var(name)
    | BuiltinFun(name) =>
      Option.exists(Ctx.lookup_var(Builtins.ctx_init(None), name), ~f=entry =>
        Option.is_some(entry.custom_statics)
      )
    | _ => false
    };
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | Ap(_, fn, _)
    | DeferredAp(fn, _) => found := found^ || reads_labels(fn)
    | _ => ()
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, exp));
  found^ && Typ.is_more_precise(Ctx.empty, before, after);
};

/* A disagreement about such a program's own type is excused, and counted. */
let for_a_label_builtin = (aim, exp, before, after) => {
  let excused = loses_label_information(exp, before, after);
  if (excused) {
    QuickAndSlow.reach(aim);
  };
  excused;
};

/* Rechecking the elaboration, with its numeric kinds already chosen,
   must give the original type. Intact module interfaces require equality.
   Broken items can gain information, so check their consistency. */
let check_elaboration_preserves_type =
    (
      ~relation=`CloseSlots,
      ~on_closed_hole=() => (),
      ~on_elab=_ => (),
      ~excused=(_, _, _) => false,
      exp,
    )
    : bool => {
  let (m_user, elab) = StandaloneProgram.statics_and_elab(exp);
  on_elab(elab);
  let (m_elab, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(None), elab);
  let before = elab_type_of(m_user, exp);
  let after = elab_type_of(m_elab, elab);
  let holds =
    switch (relation) {
    | `Equal => Typ.equal_up_to_aliases(Ctx.empty, before, after)
    | `Consistent => Typ.is_consistent(Ctx.empty, before, after)
    | `CloseSlots => same_type(~on_closed_hole, Ctx.empty, before, after)
    };
  holds
  || excused(exp, before, after)
  || Alcotest.failf(
       "Elaboration preserves type: the program has type %s, its elaboration %s",
       QCheck_Util.show_core_typ(before),
       QCheck_Util.show_core_typ(after),
     );
};

let elaboration_law = (~quick, ~count, ~slow_cases=?, name, programs) => {
  let inserted = QuickAndSlow.aim("with a quantifier inserted");
  let closed =
    QuickAndSlow.aim(~maximum=count / 100, "with an open tuple hole closed");
  let label_builtin =
    QuickAndSlow.aim(~maximum=count / 200, "excused for a label builtin");
  let on_elab = elab =>
    if (Test_ImplicitQuantificationLaws.inserts(elab)) {
      QuickAndSlow.reach(inserted);
    };
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~slow_cases?,
    ~aims=[inserted, closed, label_builtin],
    "Elaboration preserves type: " ++ name,
    programs,
    check_elaboration_preserves_type(
      ~on_elab,
      ~excused=for_a_label_builtin(label_builtin),
      ~on_closed_hole=() =>
      QuickAndSlow.reach(closed)
    ),
  );
};

let elaboration_laws =
  elaboration_law(
    ~quick=2,
    ~count=1000,
    "programs that run",
    Programs.arb({
      ...Programs.running,
      size: QuickAndSlow.is_quick_run ? 2 : Programs.running.size,
      shadows: true,
    }),
  )
  @ elaboration_law(
      ~quick=20,
      ~count=2000,
      ~slow_cases=any_programs(),
      "any expressions",
      QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
    );

/* Info gives an inserted typfun's type but stores its body in elab_term.
   Only implicit binder IDs identify the wrappers, as a written poly inside
   can bind the same name. */
let rec without_implicit_polys = ty =>
  switch (ImplicitQuantification.split_implicit_poly(ty)) {
  | Some((_, body)) => without_implicit_polys(body)
  | None => ty
  };

type syn_disagreement = {
  sub: Language.Exp.t,
  parent_ty: Typ.t,
  fresh_ty: Typ.t,
};

let show_syn_disagreement = ({ sub, parent_ty, fresh_ty }: syn_disagreement) => {
  let parent_s = QCheck_Util.show_core_typ(parent_ty);
  let fresh_s = QCheck_Util.show_core_typ(fresh_ty);
  if (String.equal(parent_s, fresh_s)) {
    Printf.sprintf(
      "%s: parent %s, fresh %s",
      Exp.show(sub),
      Typ.show(parent_ty),
      Typ.show(fresh_ty),
    );
  } else {
    Printf.sprintf(
      "%s: parent %s, fresh %s",
      QCheck_Util.show_core_exp(sub),
      parent_s,
      fresh_s,
    );
  };
};

/* The disagreements that no label builtin accounts for: a part that does not
   hold the call is excused nothing. */
let beside_label_builtins =
    (~on_excused=() => (), found: list(syn_disagreement))
    : list(syn_disagreement) => {
  let (excused, reported) =
    List.partition_tf(found, ~f=({ sub, parent_ty, fresh_ty }) =>
      loses_label_information(sub, parent_ty, fresh_ty)
    );
  if (!List.is_empty(excused)) {
    on_excused();
  };
  reported;
};

/* Synthesize the elaborated part alone, in its lexical context with
   no expected type or numeric mode to decide its operators again. */
let fresh_type = (ctx, elab_term) => {
  let (m, _) =
    Statics.mk(CoreSettings.on, Ctx.set_use_mode(ctx, None), elab_term);
  switch (Statics.Map.lookup_exp(Exp.rep_id(elab_term), m)) {
  | None =>
    Alcotest.fail("missing root info for a sub-expression's elaboration")
  | Some({ elab_syn_ty, ctx, _ }) =>
    Typ.normalize(ctx, elab_syn_ty) |> Typ.all_ids_temp
  };
};

/* A label has a type, its own name, only as the argument of a builtin that reads
   it. Alone it is an error, and `?`. */
let is_label_argument = (sub: Exp.t, recorded: Typ.t) =>
  switch (sub.term, Typ.written_term(recorded)) {
  | (LabelLit(name), Label(label)) => String.equal(name, label)
  /* Only these two are a label and its type. */
  | _ => false
  };

/* Every part must synthesize the type recorded for it in the whole program. */
let differing_subs =
    (
      ~only=_ => true,
      ~on_closed_hole=() => (),
      ~on_implicit_poly=() => (),
      info_map: Statics.Map.t,
      exp: Language.Exp.t,
    )
    : list(syn_disagreement) => {
  let results = ref([]);
  let seen = ref(0);
  let check = (cont, sub) => {
    let i = seen^;
    incr(seen);
    switch (Statics.Map.lookup_exp(Exp.rep_id(sub), info_map)) {
    | None =>
      Alcotest.failf(
        "missing sub-expression info for %s",
        QCheck_Util.show_core_exp(sub),
      )
    | Some(_) when !only(i) => ()
    | Some({ elab_syn_ty, ctx, typ_ctx, elab_term, _ }) =>
      let recorded =
        phys_equal(ctx, typ_ctx)
          ? elab_syn_ty : without_implicit_polys(elab_syn_ty);
      if (!phys_equal(recorded, elab_syn_ty)) {
        on_implicit_poly();
      };
      let parent_ty = Typ.normalize(ctx, recorded) |> Typ.all_ids_temp;
      let fresh_ty = fresh_type(ctx, elab_term);
      if (!(
            is_label_argument(sub, parent_ty)
            && Typ.written_unknown(fresh_ty)
          )
          && !same_type(~on_closed_hole, ctx, parent_ty, fresh_ty)) {
        results :=
          [
            {
              sub,
              parent_ty,
              fresh_ty,
            },
            ...results^,
          ];
      };
    };
    cont(sub);
  };
  ignore(Exp.map_term(~f_exp=check, exp));
  results^;
};

/* Of the sub-expressions, by their number, those for which [only] holds. */
let check_subexp_synthesis_agrees =
    (
      ~only=?,
      ~on_closed_hole=?,
      ~on_implicit_poly=?,
      ~excuse=Fn.id,
      exp: Language.Exp.t,
    )
    : unit => {
  let info_map = statics_unchecked(exp);
  let found =
    differing_subs(
      ~only?,
      ~on_closed_hole?,
      ~on_implicit_poly?,
      info_map,
      exp,
    );
  Alcotest.(
    check(
      list(string),
      "Sub-expression synthesis agrees with a fresh run",
      [],
      List.map(excuse(found), ~f=show_syn_disagreement),
    )
  );
};

let has_module = (exp: Language.Exp.t): bool => {
  let found = ref(false);
  let f_exp = (continue, e: Language.Exp.t) => {
    switch (e.term) {
    | Module(_)
    | ModuleExp(_) => found := true
    /* Only module expressions are looked for. */
    | _ => ()
    };
    found^ ? e : continue(e);
  };
  let f_typ = (continue, t: Typ.t) => {
    switch (Typ.written_term(t)) {
    | Sig(_) => found := true
    /* Only signatures are looked for. */
    | _ => ()
    };
    found^ ? t : continue(t);
  };
  ignore(Exp.map_term(~f_exp, ~f_typ, exp));
  found^;
};

let subexp_synthesis_laws = {
  let modules =
    QuickAndSlow.aim(~minimum=600, "compared a program with modules");
  /* The three excuses. Of 3000 programs, at four seeds, 31 to 39 needed the
     first, 1 to 11 the second and up to 3 the last. */
  let closed_hole =
    QuickAndSlow.aim(~maximum=75, "with an open tuple hole closed");
  let implicit_poly = QuickAndSlow.aim(~maximum=30, "with an implicit poly");
  let label_builtin =
    QuickAndSlow.aim(~maximum=15, "excused for a label builtin");
  all_syntax(
    ~quick=15,
    ~count=3000,
    ~aims=[modules, closed_hole, implicit_poly, label_builtin],
    "Sub-expression synthesis agrees with a fresh run",
    exp => {
      let did_closed_hole = ref(false);
      let did_poly = ref(false);
      check_subexp_synthesis_agrees(
        ~on_closed_hole=() => did_closed_hole := true,
        ~on_implicit_poly=() => did_poly := true,
        ~excuse=
          beside_label_builtins(~on_excused=() =>
            QuickAndSlow.reach(label_builtin)
          ),
        exp,
      );
      if (has_module(exp)) {
        QuickAndSlow.reach(modules);
      };
      if (did_closed_hole^) {
        QuickAndSlow.reach(closed_hole);
      };
      if (did_poly^) {
        QuickAndSlow.reach(implicit_poly);
      };
      true;
    },
  );
};

let alias = (name, body) =>
  IdTagged.FreshGrammar.(Exp.ty_alias(TPat.var(name), Typ.int(), body));

/* Each program under two type aliases of the names it uses, another expression
   as a theorem statement, checked against a type from outside. */
let qcheck_types_resolved = (~name, ~count, ~exp_arb, ~prop_arb) =>
  QCheck.Test.make(
    ~name,
    ~count,
    QCheck.pair(exp_arb, prop_arb),
    ((exp, prop)) => {
      let program =
        alias(
          "x",
          alias("A", Exp.fresh(Theorem(Hyp.fresh(Var("t")), prop, exp))),
        );
      let (info_map, _) =
        Statics.mk(
          ~ana=Typ.fresh(Var(TyVar.of_written("JSON"))),
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          program,
        );
      switch (unresolved_types(info_map)) {
      | [] => true
      | unresolved =>
        QCheck.Test.fail_report(String.concat(~sep="\n", unresolved))
      };
    },
  );

/* The annotation is outside the expression's bindings. Neither an
   unbound maker nor a path resolved to an outer maker can acquire a
   new meaning at a binder with the same spelling. Exercise type calls,
   value calls and aliases, including ill-typed calls. */
let path_types_resolved =
  QuickAndSlow.law(
    ~quick=6,
    ~count=120,
    "a type path keeps its outer bindings under a shadow",
    QCheck_Util.core_typs(QCheck.make(MenhirParser.AST.gen_module_path)),
    t => {
      let source =
        "(module M=() in module Make=() in let make=() in module A=() in ^y) : "
        ++ QCheck_Util.show_core_typ(t);
      let makers =
        "type Ord={let n:Int} in module A={let n=1} in module N=A in "
        ++ "module M@<a> = {type T=a; module Inner={type T=a}} in "
        ++ "module Make(x:Int)={type T=Int} in "
        ++ "let make@<a>(x:a)={type T=a} in ";
      List.iter([source, makers ++ source], ~f=program =>
        ignore(statics(parse_exp(program)))
      );
      true;
    },
  );

/* Manifest type members remain in the stepped term. */
let module_interface_preservation =
  Alcotest.test_case(
    "module elaboration retains the full manifest interface",
    `Quick,
    () => {
      List.iter(
        [
          "{type T = Int}",
          "{type T = Int; let x : T = 1}",
          "type A = Int in {type T = A; let x : T = 1}",
          "{type T = Int; type U = T; type T = Bool; let x : U = 1}",
          "{module N = {type T = Int; let x : T = 1}}",
          "{ module N : { let x : Int } = ? }",
          "{ module y = (y=1) }",
          "{ let y = (y=1) }",
        ],
        ~f=code =>
        Alcotest.(check(bool))(
          code,
          true,
          check_elaboration_preserves_type(
            ~relation=`Equal,
            parse_exp(code),
          ),
        )
      );
      /* Modules with junk/multihole items still preserve consistent type (#2912). */
      List.iter(
        ["{ let a = 1 x let b = 2 }", "{ module x = ? x + x }"], ~f=code =>
        Alcotest.(check(bool))(
          code,
          true,
          check_elaboration_preserves_type(
            ~relation=`Consistent,
            parse_exp(code),
          ),
        )
      );
    },
  );

let multihole_recheck =
  Alcotest.test_case("Recheck expressions in broken fields too", `Quick, () => {
    List.iter(["y.(74)", "(). (())", "[? . (())]"], ~f=code =>
      check_no_violations(
        ~violations=differing_subs,
        ~show=show_syn_disagreement,
        ~msg=code,
        parse_exp(code),
      )
    )
  });

let analytic_expectation_regressions =
  Alcotest.test_case(
    "subexpression recheck retains the recorded expectation", `Quick, () => {
    List.iter(
      [
        "() +. - []",
        "(). (test - 66.100444 end)",
        "let x : Float = -5 in x",
        "type S = + A + B(Int) in (A : S)",
        "type S = + A + B(Float) in (B(-5) : S)",
        "{} : (poly (x) -> (abs (y) -> ()))",
        "{} : (poly x -> ?)",
        "[] : (rec x -> ()..x)(_, ())",
        "[] : ?(_)",
        "theorem y = () in y",
      ],
      ~f=code =>
      check_no_violations(
        ~violations=differing_subs,
        ~show=show_syn_disagreement,
        ~msg="rechecking under the same expectation preserves synthesis",
        parse_exp(code),
      )
    )
  });

let recursive_member_recheck =
  Alcotest.test_case(
    "rechecking a retained recursive type member preserves its type",
    `Quick,
    () =>
    List.iter(
      [
        "{type y = Bool; type y = y}",
        "{type y = Bool; type y = [y]}",
        "{type y = Bool; type y = Int -> y}",
        "type y = Bool in type y = y in (? : y)",
        "type y = Bool in type y = [y] in (? : y)",
      ],
      ~f=code =>
      check_no_violations(
        ~violations=differing_subs,
        ~show=show_syn_disagreement,
        ~msg="recursive alias is equivalent after rechecking",
        parse_exp(code),
      )
    )
  );

let recursive_equality_checks =
  Alcotest.test_case(
    "preservation equality permits recursive unfolding without losing distinctions",
    `Quick,
    () => {
      module F = IdTagged.FreshGrammar;
      let v = F.Typ.var;
      let rec_ = (n, t) => F.Typ.rec_(F.TPat.var(n), t);
      let poly = (n, t) => F.Typ.poly(F.TPat.var(n), t);
      let poly_list = (n1, n2, n3, t) =>
        F.Typ.poly(
          TPat.fresh(
            Tuple([F.TPat.var(n1), F.TPat.var(n2), F.TPat.var(n3)]),
          ),
          t,
        );
      let list_ = t => Typ.fresh(List(t));
      let arrow = F.Typ.arrow;
      let int = F.Typ.int();
      let bool = F.Typ.bool();
      let r = rec_("a", list_(v("a")));
      let rpoly = rec_("r", poly("a", arrow(v("a"), v("r"))));
      let sum = entries =>
        Typ.fresh(
          Sum(
            List.map(entries, ~f=((name, t)) =>
              ConstructorMap.Variant(
                name,
                ConstructorMap.empty_variant_ann,
                Some(t),
              )
            ),
          ),
        );
      let signature = t =>
        TypeDecl.close(
          Ctx.empty,
          F.Typ.sig_([F.Sig.sig_type(F.TPat.var("T"), t)]),
        );
      List.iter(
        [
          ("alpha recursion", r, rec_("b", list_(v("b"))), true),
          ("one unfolding", r, list_(r), true),
          ("two unfoldings", r, list_(list_(r)), true),
          (
            "unused inner binder",
            r,
            rec_("a", rec_("b", list_(v("a")))),
            true,
          ),
          ("unused outer binder", r, rec_("b", r), true),
          (
            "noncontractive redundant binder",
            rec_("a", v("a")),
            rec_("a", rec_("b", v("a"))),
            true,
          ),
          ("noncontractive versus Int", rec_("a", v("a")), int, false),
          (
            "noncontractive versus unknown",
            rec_("a", v("a")),
            F.Typ.unknown(Internal),
            false,
          ),
          ("unknown is not Int", F.Typ.unknown(Internal), int, false),
          ("different free variables", v("a"), v("b"), false),
          (
            "bound versus free",
            poly("a", v("a")),
            poly("b", v("a")),
            false,
          ),
          (
            "alpha polymorphism",
            poly("a", arrow(v("a"), v("a"))),
            poly("b", arrow(v("b"), v("b"))),
            true,
          ),
          (
            "a repeated name is the last binder's",
            poly_list("a", "b", "a", v("a")),
            poly_list("c", "a", "b", v("b")),
            true,
          ),
          (
            "a binder of a list",
            poly_list("a", "b", "c", v("a")),
            poly_list("a", "b", "c", v("b")),
            false,
          ),
          (
            "nested poly binding identity",
            poly("a", poly("b", v("a"))),
            poly("a", poly("b", v("b"))),
            false,
          ),
          (
            "recursive polymorphic unfolding",
            rpoly,
            poly("b", arrow(v("b"), rpoly)),
            true,
          ),
          (
            "recursive polymorphic wrong argument",
            rpoly,
            poly("b", arrow(int, rpoly)),
            false,
          ),
          (
            "different recursive heads",
            r,
            rec_("a", arrow(int, v("a"))),
            false,
          ),
          ("finite versus recursive", r, list_(int), false),
          (
            "signature preserves recursive equivalence",
            signature(r),
            signature(list_(r)),
            true,
          ),
          (
            "signature distinguishes manifest definitions",
            signature(int),
            signature(bool),
            false,
          ),
          (
            "sum order",
            sum([("A", int), ("B", bool)]),
            sum([("B", bool), ("A", int)]),
            true,
          ),
          ("sum payload", sum([("A", int)]), sum([("A", bool)]), false),
          (
            "sum member loss",
            sum([("A", int), ("B", bool)]),
            sum([("A", int)]),
            false,
          ),
        ],
        ~f=((name, a, b, expected)) => {
          Alcotest.check(
            Alcotest.bool,
            name,
            expected,
            RecursiveTypeEquality.equal(a, b),
          );
          Alcotest.check(
            Alcotest.bool,
            name ++ " (reverse)",
            expected,
            RecursiveTypeEquality.equal(b, a),
          );
        },
      );
    },
  );

/* Property: a constructor that nothing declares is marked where it stands,
   whatever is expected there. Its one mark is another in `{ let A }`, a
   signature that needs a name there. Declared are the constructors of the sums written
   anywhere in the program, and what the context has at the place itself: the
   builtins' constructors, and variables such as modules. Returns the names of
   the constructors that are neither declared nor marked. */
let unmarked_undeclared =
    (~parameter, ~checked, info_map: Statics.Map.t, exp: Language.Exp.t)
    : list(string) => {
  let declared = ref(String.Set.empty);
  let f_typ = (continue, t: Typ.t) => {
    switch (Typ.written_term(t)) {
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
    | None => Alcotest.failf("missing information for %s", name)
    | Some(info) =>
      /* Under an inserted label, inspect the original occurrence. */
      let info = Info.pre_labeled_info(info);
      switch (info) {
      /* In module M(C), MPat.parameter makes C a variable binding.
         Inside a pattern such as Some(C), C remains a constructor. */
      | InfoPat({ user_term: { term: Var(_), _ }, _ }) => parameter()
      /* All other occurrences need either a declaration or a mark. */
      | _ =>
        let ctx = Info.ctx_of(info);
        let marks = Info.marks_of(info);
        let is_declared =
          Set.mem(declared^, name)
          || Option.is_some(Ctx.lookup_ctr(ctx, name))
          || may_be_variable
          && Option.is_some(Ctx.lookup_var(ctx, name));
        let is_marked =
          List.exists(
            [Mark.FreeConstructor(name), ExpectedSignatureName], ~f=mark =>
            List.mem(marks, mark, ~equal=equal_mark)
          );
        if (!is_declared) {
          checked();
          if (!is_marked) {
            unmarked := [name, ...unmarked^];
          };
        };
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

/* Every undeclared constructor carries its error at its own site. */
let undeclared_constructors_are_marked = (~parameter, ~checked, exp) => {
  check_no_violations(
    ~violations=unmarked_undeclared(~parameter, ~checked),
    ~show=Fn.id,
    ~msg="no undeclared constructor is without a mark",
    exp,
  );
  true;
};

let statics_laws = {
  let parameter = QuickAndSlow.aim("capitalized module parameters");
  let checked =
    QuickAndSlow.aim(~minimum=50, "undeclared constructors checked");
  let law = (~quick, ~aims=[], name, holds) =>
    QuickAndSlow.law(
      ~aims,
      ~quick,
      /* Deep modules cost more than shallow terms, even when very
         few of the latter contain a constructor worth checking. */
      ~parts=20,
      ~count=1000,
      ~slow_cases=QCheck_Util.arb_exp_full(),
      name,
      QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
      holds,
    );
  law(
    ~quick=10,
    "Statics does not crash and covers the root",
    statics_covers_root,
  )
  @ law(
      ~quick=100,
      ~aims=[parameter, checked],
      "Every constructor that nothing declares is marked where it stands",
      undeclared_constructors_are_marked(
        ~parameter=() => QuickAndSlow.reach(parameter),
        ~checked=() => QuickAndSlow.reach(checked),
      ),
    )
  @ law(
      ~quick=10,
      "Statics leaves no open signature where a type is well formed",
      signatures_are_closed,
    )
  @ QuickAndSlow.law(
      ~quick=40,
      ~count=500,
      "Statics leaves no open signature inside a sum or a recursive type",
      signature_inside_type,
      signatures_are_closed,
    );
};

/* The elaboration of `exp`, checked again, has just the type recorded. */
let check_elaboration_has_type = (exp: Language.Exp.t): unit =>
  Alcotest.(check(bool))(
    "the elaboration has the recorded type",
    true,
    check_elaboration_preserves_type(~relation=`Equal, exp),
  );

/* Statics says more of these calls than of their elaborations. The first is so
   on dev too: a slot that closes can no longer be the one of the label. In the
   others the check that a module goes through `?` stands around the tuple of
   arguments, where the builtin does not see the label. Remove
   loses_label_information from the law on whole programs once this row fails. */
let label_builtins_lose_their_type =
  Alcotest.test_case(
    "Known fault: the elaboration of a label builtin's call has type ?",
    `Quick,
    () =>
    List.iter(
      [
        ("select_labels((?, 1), `x`)", "(x=?)"),
        ("select_labels((a={let x=1}, b=2), `b`)", "(b=Int)"),
        ("omit_labels((a={let x=1}, b=2), `a`)", "(b=Int)"),
      ],
      ~f=((src, ty)) => {
        let exp = parse_exp(src);
        let (m, elab) = StandaloneProgram.statics_and_elab(exp);
        let (again, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(None), elab);
        Alcotest.(check(pair(string, string)))(
          src,
          (ty, "?"),
          (
            QCheck_Util.show_core_typ(elab_type_of(m, exp)),
            QCheck_Util.show_core_typ(elab_type_of(again, elab)),
          ),
        );
      },
    )
  );

let member_types = (speed, name, programs) =>
  Alcotest.test_case(name, speed, () =>
    List.iter(programs, ~f=program =>
      check_no_violations(
        ~violations=(info_map, exp) => differing_subs(info_map, exp),
        ~show=show_syn_disagreement,
        ~msg=program,
        parse_exp(program),
      )
    )
  );

/* A constructor of `+ A + B(Int)` where it is known: that sum is expected of it,
   or a function that returns the sum, or its declaration is in scope or
   named explicitly by a module path. */
type constructor_use = {
  program: string,
  /* The head that should carry the error, inside any wrappers. */
  extra_arg: option((Sort.t, string)),
};

let wrapped_constructor = head =>
  QCheck.Gen.oneof_list([
    head,
    "(" ++ head ++ ")",
    "^^fold(" ++ head ++ ")",
    "^^probe(" ++ head ++ ")",
  ]);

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
    let ctr = oneof_list(["A", "A", "B"], rs);
    let pattern = wrapped_constructor(ctr, rs);
    let name =
      switch (sum) {
      | "M.T" when bool(rs) => "M." ++ ctr
      | "T(Int)" when bool(rs) => ctr ++ "@<Int>"
      | _ => ctr
      };
    let head = wrapped_constructor(name, rs);
    let (in_exp, applied, use) =
      oneof_list(
        [
          (true, false, head),
          (true, true, head ++ "(1)"),
          (true, true, head ++ "(_)"),
          (true, true, head ++ "(1, _)"),
          (true, true, "1 |> " ++ head),
          (false, false, pattern),
          (false, true, pattern ++ "(n)"),
        ],
        rs,
      );
    let body =
      if (!in_exp) {
        "fun (x" ++ expected ++ ") -> case x | " ++ use ++ " => 1 end";
      } else if (String.equal(name, "M." ++ ctr) && bool(rs)) {
        use;
      } else {
        "let x" ++ expected ++ " = " ++ use ++ " in 1";
      };
    {
      program: declaration ++ body,
      extra_arg:
        applied && String.equal(ctr, "A")
          ? Some(in_exp ? (Exp, name) : (Pat, ctr)) : None,
    };
  };
  QCheck.make(gen, ~print=({ program, _ }) => program);
};

let constructor_errors = map => errors(map) |> List.concat_map(~f=snd);

/* A constructor supplied by the scope or the expected sum is defined. */
let known_constructor_is_defined = marks =>
  !
    List.exists(marks, ~f=mark =>
      equal_mark(mark, FreeConstructor("A"))
      || equal_mark(mark, FreeConstructor("B"))
    );

/* The only error on an applied A belongs to its head, inside any wrappers. */
let exactly_the_extra_argument = (extra_arg, marks, map) =>
  switch (extra_arg) {
  | Some((sort, head)) =>
    List.equal(equal_mark, marks, [CtrExtraArg("A")])
    && (
      switch (marked(map)) {
      | [info] =>
        let written = Haz3lcore.ErrorPrint.term_string_of(info);
        Sort.equal(sort, Info.sort_of(info))
        && String.equal(
             head,
             String.filter(written, ~f=Fn.non(Char.is_whitespace)),
           )
        && String.equal(
             Haz3lcore.ErrorPrint.string_of_marks(info, marks),
             "Constructor A takes no argument",
           );
      | _ => false
      }
    )
  | None => !List.exists(marks, ~f=Mark.is_ctrextraarg)
  };

let extra_arguments_are_marked =
  QuickAndSlow.law(
    ~quick=8,
    ~count=300,
    "A known nullary constructor gets just one error on its head when applied",
    constructor_use,
    ({ program, extra_arg }) => {
      let map = statics(parse_exp(program));
      let marks = constructor_errors(map);
      let fail = name =>
        QCheck.Test.fail_reportf(
          "%s: %s",
          name,
          String.concat(~sep="; ", List.map(marks, ~f=Mark.show)),
        );
      (
        known_constructor_is_defined(marks)
        || fail("known_constructor_is_defined")
      )
      && (
        exactly_the_extra_argument(extra_arg, marks, map)
        || fail("exactly_the_extra_argument")
      );
    },
  );

let deferred_constructor = {
  open QCheck.Gen;
  let gen = rs => {
    let (prefix, head, sum) =
      oneof_list(
        [
          ("type T(a) = + B(a) in ", "B", "T(Int)"),
          ("type T(a) = + B(a) in ", "B@<Int>", "T(Int)"),
          ("module M = { type T(a) = + B(a) } in ", "M.B", "M.T(Int)"),
        ],
        rs,
      );
    let head = wrapped_constructor(head, rs);
    let expected =
      oneof_list(
        ["Bool -> " ++ sum, "Int -> Bool", "Int -> Int -> " ++ sum],
        rs,
      );
    let program = suffix =>
      prefix ++ "(" ++ head ++ suffix ++ " : " ++ expected ++ ")";
    (program(""), program("(_)"));
  };
  QCheck.make(~print=snd, gen);
};

/* Deferring the only payload preserves the bare constructor's mismatch. */
let deferred_mismatch = ((bare, deferred)) => {
  let marks = src => constructor_errors(statics(parse_exp(src)));
  switch (marks(bare)) {
  | [Mark.ExpectationMismatch(_)] as expected =>
    List.equal(equal_mark, expected, marks(deferred))
    || QCheck.Test.fail_report("deferred_mismatch")
  | _ => QCheck.Test.fail_report("bare constructor must have one mismatch")
  };
};

let deferred_law =
  QuickAndSlow.law(
    ~quick=6,
    ~count=60,
    "Deferring a unary constructor preserves its mismatch",
    deferred_constructor,
    deferred_mismatch,
  );

let tests = (
  "Statics.Properties",
  [
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      qcheck_types_resolved(
        ~name="Statics resolves every type to the bindings it names",
        ~count=15,
        ~exp_arb=QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
        ~prop_arb=QCheck_Util.arb_exp_full(~fuel=2, ~size=3, ()),
      ),
    ),
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Slow,
      qcheck_types_resolved(
        ~name="Statics resolves every type to the bindings it names, more",
        ~count=1000,
        ~exp_arb=QCheck_Util.arb_exp_full(),
        ~prop_arb=QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
      ),
    ),
    module_interface_preservation,
    multihole_recheck,
    analytic_expectation_regressions,
    recursive_member_recheck,
    recursive_equality_checks,
    Alcotest.test_case(
      "A negation keeps the kind that `use` gave it when elaborated",
      `Quick,
      () =>
      List.iter(["use Float in - ^y", "use Float in - ?"], ~f=program =>
        Alcotest.(
          check(
            bool,
            program,
            true,
            check_elaboration_preserves_type(
              ~relation=`Equal,
              parse_exp(program),
            ),
          )
        )
      )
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
          "let f : ? -> ? = fun x -> f(x) + 1 in f",
          "let f : Int -> ? = fun x -> f(x) in f",
          "let f = fun x -> f(x) + 1 in f",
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
    Alcotest.test_case(
      "Erasing a type alias does not expose another placeholder", `Quick, () =>
      List.iter(
        ["_(_, (type t = Int in _))", "_(_, (type ? = () in _))"],
        ~f=src => {
          let exp = parse_exp(src);
          check_elaboration_has_type(exp);
          check_subexp_synthesis_agrees(exp);
        },
      )
    ),
    label_builtins_lose_their_type,
    Alcotest.test_case(
      "A wrong type beside or around a label builtin call is reported",
      `Quick,
      () => {
        let exp = parse_exp("(select_labels((x=1), `x`), 2)");
        let second =
          switch (Exp.strip_wrappers(exp).term) {
          | Tuple([_, Unlabeled(entry)]) => entry
          | _ => Alcotest.fail("expected a pair")
          };
        let plant = (info_map, e) => {
          let id = Exp.rep_id(e);
          switch (Statics.Map.lookup_exp(id, info_map)) {
          | Some(info) =>
            Id.Map.set(
              info_map,
              ~key=id,
              ~data=
                Info.InfoExp({
                  ...info,
                  elab_syn_ty: IdTagged.FreshGrammar.Typ.string(),
                }),
            )
          | None => Alcotest.fail("missing info for the planted error")
          };
        };
        let planted = plant(plant(statics_unchecked(exp), second), exp);
        let (root, rest) =
          differing_subs(planted, exp)
          |> beside_label_builtins
          |> List.partition_tf(~f=({ sub, _ }) =>
               Id.equal(Exp.rep_id(sub), Exp.rep_id(exp))
             );
        Alcotest.(check(int, "around the call", 1, List.length(root)));
        Alcotest.(
          check(
            list(string),
            "beside the call",
            ["2: parent String, fresh Int"],
            List.map(rest, ~f=show_syn_disagreement),
          )
        );
      },
    ),
    member_types(
      `Quick,
      "A checked module synthesizes its own type even with a field mismatch",
      [
        "{ let x = 48 } : (x=Bool)",
        "{ let x = 48 } : (x=?)",
        "{ let y = 48 } : ?",
        "{ let y = 1 } + 1",
        "{ let y = 48 } : (x=Bool, z=Int)",
        "{ let (x, y) = (1, 2) } : (x=Bool, y=Bool)",
      ],
    ),
    Alcotest.test_case("A module member keeps its type", `Quick, () =>
      check_elaboration_has_type(parse_exp("{ module y = (y=1) }"))
    ),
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
    Alcotest.test_case(
      "A path witnesses sharing without changing its synthesized signature",
      `Quick,
      () =>
      check_subexp_synthesis_agrees(
        parse_exp(
          {|type S = { type T; let v : T } in
             module A : S = { type T = Int; let v = 1 } in
             let f : { type T = A.T; let v : T } -> Int = fun _ -> 0 in f(A)|},
        ),
      )
    ),
    Alcotest.test_case(
      "An unlabeled tuple entry keeps its closed slot after elaboration",
      `Quick,
      () =>
      List.iter(
        [
          "(?, 1)",
          "(_=?, 1)",
          "(x=1) ... (?, 2)",
          "(?, true) ... (x=1)",
          "(x=1) ... (?=true)",
          "let t : (?, Int) = (x=true, 2) in (x=1) ... t",
          "module M = { let t = (?, 2) } in (x=1) ... M.t",
          "{ let t = (x=1) ... (?, 2) }",
          "((type x = A in ?), `x`)",
          "(use Int in ?, 1)",
          "(_, 1)",
          "(_, y=y) ... { let h = _ }",
        ],
        ~f=src =>
        check_subexp_synthesis_agrees(parse_exp(src))
      )
    ),
    Alcotest.test_case(
      "An already-elaborated numeric negation keeps its kind when re-checked",
      `Quick,
      () => {
        check_elaboration_has_type(parse_exp("use Nat in - 82"));
        List.iter(
          [
            "(- (3 : Int)) : Float",
            "() <= - 0.000002",
            "use Float in (1 : Int)",
          ],
          ~f=src =>
          check_subexp_synthesis_agrees(parse_exp(src))
        );
      },
    ),
    Alcotest.test_case(
      "Numeric negation of an unbound constructor keeps its kind",
      `Slow,
      () => {
        List.iter(["use Float in - B", "use SInt in - B"], ~f=src =>
          check_elaboration_has_type(parse_exp(src))
        );
        check_subexp_synthesis_agrees(parse_exp("(- B) : Float"));
      },
    ),
    Alcotest.test_case(
      "`use` accepts number types and a hole, also in parentheses",
      `Quick,
      () => {
        let allowed = ["Int", "Nat", "SInt", "Float", "?"];
        let refused = ["Bool", "String", "[Int]", "(Int, Int)", "Int -> Int"];
        List.iter(allowed @ refused, ~f=ty =>
          List.iter(
            [ty, "(" ++ ty ++ ")"],
            ~f=written => {
              let src = "use " ++ written ++ " in 1";
              let marks =
                marked(statics(AtOnce.exp(src)))
                |> List.concat_map(~f=Info.marks_of);
              Alcotest.(check(list(string)))(
                src,
                List.mem(allowed, ty, ~equal=String.equal)
                  ? [] : ["InvalidUseMode"],
                List.map(marks, ~f=Mark.Variants.to_name),
              );
            },
          )
        );
      },
    ),
  ]
  @ statics_laws
  @ [
    member_types(
      `Quick,
      "Each member recovers its type without the enclosing signature",
      [
        {|type S = { type T; let v : T; let rd : T -> Int } in let p = (module A : S = { type T = Int; let v = 1; let rd(x : T) = x } in { module M = A; let k = A.v }) in p.M.rd(p.k)|},
        {|type S = {type T; let v:T} in
let f : {let n:Int} -> S = fun _ -> {type T=Bool;let v=true} in
let p = (module A = {let n=1} in {let f=f;let k=f(A).v}) in p.k+1|},
        {|module A : { let a : Int } = { let a = (1 : ?) } in A|},
        {|let m : { module Sub : { let u : Int } } = { let h = 99; module Sub = { let u = 3 } } in m|},
      ],
    ),
    member_types(
      `Slow,
      "A member keeps its type through a call that returns a module",
      [
        {|type C = { type T; let v : T; let read : T -> Int } in
let mk(x : Float) : C = { type T = Int; let v = 1; let read(n) = n } in
use Float in let t : mk(1).T = mk(1.0).v in mk(1.0).read(t)|},
        {|type C = { type T; let v : T; let read : T -> Int } in
let mk = typfun a -> fun (x : Int) -> ({ type T = Int; let v = x; let read = fun y -> y + 1 } : C) in
let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module H = B; let y = mk@<B.T>(1).v }) in mk@<r.H.T>(1).read(r.y)|},
      ],
    ),
    member_types(
      `Slow,
      "Members checked alone retain their owner across calls and sibling order",
      [
        {|type S = {type T; let v:T} in
let f : {let n:Int} -> S = fun _ -> {type T=Bool;let v=true} in
let p = (module A = {let n=1} in {module P={let g=f; let k=g(A).v; module K=A}}) in p.P.k|},
        {|type C = { type T; let v : T; let read : T -> Int } in
type S = { let f : Float -> C; let v : f(1).T } in
module M:S = { let f(x:Float):C = {type T=Int; let v=1; let read(n)=n}; let v=f(1.0).v } in
M.f(1.0).read(M.v)|},
        {|let p = (let f : Int -> { type T; let v : T; let rd : T -> Int } = fun _ -> { type T = Int; let v = 1; let rd(x : T) = x } in { let f = f; let k = f(1).v }) in p.f(1).rd(p.k)|},
        {|type C = { type T; let v : T; let read : T -> Int } in
let mk = typfun a -> fun (x : Int) -> ({ type T = Int; let v = x; let read = fun y -> y + 1 } : C) in
let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{  let y = mk@<B.T>(1).v; module H=B }) in mk@<r.H.T>(1).read(r.y)|},
        {|type C = { type T; let v : T; let read : T -> Int } in
let mk = typfun a -> fun (x : Int) -> ({ type T = Int; let v = x; let read = fun y -> y + 1 } : C) in
let r = (let b : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module H = b; let y = mk@<b.T>(1).v }) in mk@<r.H.T>(1).read(r.y)|},
        {|type C = { type T; let v : T; let read : T -> Int } in
let mk = typfun a -> fun (x : Int) -> ({ type T = Int; let v = x; let read = fun y -> y + 1 } : C) in
let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
if true then {module H=B; let y=mk@<B.T>(1).v} else {module H=B; let y=mk@<B.T>(1).v}) in mk@<r.H.T>(1).read(r.y)|},
        {|type C = { type T; let v : T; let read : T -> Int } in
let mk = typfun a -> fun (x : Int) -> ({ type T = Int; let v = x; let read = fun y -> y + 1 } : C) in
let r = (module B : C = {type T = Bool;let v=true;let read(b)=if b then 1 else 0} in
{ module H = B; let y = mk@<B.T>(1).v }) in r.y|},
      ],
    ),
    member_types(
      `Quick,
      "Members checked alone keep the local type of a disputed definition",
      [
        /* The annotation in the elaboration uses the local meaning
           of a disputed submodule member. */
        {|module M:{module I:{type T=Int}; let y:I.T}={module I={type T=Bool}; let y:I.T=true} in M|},
        {|module M:{module I:{type T=Int};let y:I.T}={module I={type T=Bool};let y=(true:I.T)} in M|},
        {|module M:{module I:{type T=Int};type U=I.T}={module I={type T=Bool};type U=I.T} in M|},
        {|module M:{module I:{type T=Int};let f:I.T->I.T}={module I={type T=Bool};let f(x:I.T)=x} in M|},
      ],
    ),
    member_types(
      `Slow,
      "Members checked alone keep the type of a cast in each container",
      [
        /* A cast leaving out h keeps the other members' full types. */
        {|let p : ({ module Sub : { let u : Int } }, Int) = ({ let h = 99; module Sub = { let u = 3 } }, 1) in p|},
        {|let m : { let pair : ({ let u : Int }, Int) } = { let h = 99; let pair = ({ let u = 3 },1) } in m|},
        {|let m : { module Sub : { let u : Int } } = { let h = 99; module Sub = { let u = 3; ? } } in m.Sub.u|},
        {|let m : { module Sub : { let u : Int; ? } } = { let h = 99; module Sub = { let u = 3; ? } } in m.Sub.u|},
        {|let m : { let f : Int -> { let u:Int } } = { let h = 99; let f = fun i -> { let u=i; ? } } in m.f(3).u|},
        {|let m : { let f : { let u:Int } -> Int } = { let h = 99; let f = fun i -> i.u } in m.f({let u=3; ?})|},
        {|let m : { module P : {let x:Int} } = { module P = { let h = 1; let x = 2; let ? = 0 }; let k = 3 } in m.P|},
        {|({ let a = ? } : { let a:Int })|},
        {|let m:{let a:Int;let b:Bool}={let (a,b)=((true:?), (1:?))} in (m.a,m.b)|},
        {|module M:{module P:{let a:Int}}={module P={let a=("hi":?)}} in M.P.a|},
        {|let xs : [{let a:Int}] = [{let a=?}] in xs|},
        {|type U = + K({let a:Int}) in case K({let a=("hi":?)}) | K(m)=>m.a + 1 end|},
        {|module M:{let a:Int; let b:String}={let (a,c)=(("hi", 1):?); let b=(a:?)++"!"} in M.b|},
        {|module M:{let f:Int -> Int; let b:String}={let f(x)=("hi":?); let b=(f(0):?)++"!"} in M.b|},
        {|module M:{let a:Int; let b:String}={let a:?=("hi":?); let b=(a:?)++"!"} in M.b|},
      ],
    ),
  ]
  /* A complete client must have no static errors. */
  @ Programs.hidden_law(
      ~quick=2,
      ~count=100,
      "Statics does not crash or lose a type on a complete hidden client",
      src => {
        let info = statics(Programs.parse(src));
        switch (Haz3lcore.ErrorPrint.all(info)) {
        | [] => true
        | errors => QCheck.Test.fail_report(String.concat(~sep="\n", errors))
        };
      },
    )
  @ statics_does_not_crash_full
  @ subexp_synthesis_laws
  @ path_types_resolved
  @ Programs.hidden_law(
      ~quick=2,
      ~parts=8,
      ~count=120,
      "Sub-expression synthesis agrees under abstract declarations",
      src => {
        /* Each is checked as a program of its own. A quick run takes every third. */
        let from = String.hash(src) % 3;
        check_subexp_synthesis_agrees(
          ~only=i => !QuickAndSlow.is_quick_run || i % 3 == from,
          Programs.parse(src),
        );
        true;
      },
    )
  @ [
    /* V is T of make(A.i), a path that nobody wrote, with a dot in it. */
    Alcotest.test_case(
      "A type of a module made from a member is the same when checked again",
      `Quick,
      () =>
      check_subexp_synthesis_agrees(
        Programs.parse(
          "let make(n : Int) : {type T; type V = T} = {type T = Int; type V = Int} in module A = {let i = 1} in (? : make(A.i).V)",
        ),
      )
    ),
    /* Found at seed 101 of qcheck_types_resolved: without the mark that y is
       not bound, it looks like the inner alias. */
    Alcotest.test_case(
      "The product check keeps the unbound name in a theorem statement",
      `Quick,
      () => {
        let exp = parse_exp("theorem t = ((type y = ? in ?) : y.x) in ()");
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
  ]
  @ extra_arguments_are_marked
  @ deferred_law
  @ elaboration_laws,
);
