open Language;
open Alcotest;
let qcheck_map_annotation_test =
  QCheck.Test.make(
    ~name="Map annotation to something and back",
    ~count=100,
    MenhirParser.AST.arb_exp(7),
    exp => {
      let indicated_exp = MenhirParser.Conversion.Exp.of_menhir_ast(exp);
      let core_exp =
        Grammar.map_exp_annotation(
          _ => IdTagged.IdTag.fresh(),
          indicated_exp,
        );
      let _ = [%derive.show: Exp.t](core_exp); // Gets coverage for show
      Grammar.equal_exp_t(
        (==),
        Grammar.map_exp_annotation(Fun.id, core_exp),
        core_exp,
      );
    },
  );

/*
 * Constructs a sample expression from a given class expression.
 * This is used to make sure we have a factory function for every expression
 * and to make sure that we can actually construct one for every class.
 * The correspondence is tested below.
 */
let sample_expression = (cls_exp: Exp.cls): Grammar.UnitGrammar.exp => {
  Grammar.UnitGrammar.(
    Exp.(
      switch (cls_exp) {
      | Invalid => invalid("invalid")
      | EmptyHole => empty_hole()
      | MultiHole => multi_hole([Exp(empty_hole()), Exp(empty_hole())])
      | DynamicErrorHole => dynamic_error_hole(empty_hole(), DivideByZero)
      | Deferral => deferral(InAp)
      | Undefined => undefined()
      | Atom(Bool) => bool(true)
      | Atom(Int) => int(1)
      | Atom(SInt) => sint(1)
      | Atom(Float) => float(2.)
      | Atom(String) => string("hello")
      | Atom(Nat) => nat(Bigint.one)
      | DrvQuote => drv_exp(DrvGrammar.placeholder(), DrvSort.Jdmt)
      | ListLit => list_lit([])
      | Constructor => constructor("A", None)
      | Fun => fn(Pat.var("x"), var("x"), None, None)
      | TypFun => typ_fun(TPat.var("x"), empty_hole(), None)
      | Label => label("label")
      | ExplicitNonlabel => explicit_non_label()
      | TupLabel => tup_label(label("label"), empty_hole())
      | Tuple => tuple([])
      | TupleExtension => tuple_extension(empty_hole(), empty_hole())
      | Dot => dot(empty_hole(), empty_hole())
      | LivelitName => livelit_name("^slider")
      | LivelitAp => livelit_ap(Forward, livelit_name("^slider"), int(1))
      | Var => var("x")
      | Let => let_(Pat.empty_hole(), empty_hole(), empty_hole())
      | Theorem => theorem(Pat.empty_hole(), empty_hole(), empty_hole())
      | ProofObject => proof_object(Exp.empty_hole())
      | Forall => forall(Pat.empty_hole(), empty_hole())
      | FixF => fix_f(Pat.empty_hole(), empty_hole(), None)
      | TyAlias =>
        ty_alias(
          TPat.empty_hole(),
          Typ.unknown(Grammar.UnitGrammar.TypeProvenance.hole(EmptyHole)),
          empty_hole(),
        )
      | Use =>
        use(
          Typ.unknown(Grammar.UnitGrammar.TypeProvenance.hole(EmptyHole)),
          empty_hole(),
        )
      | Ap => ap(Forward, empty_hole(), empty_hole())
      | TypAp =>
        typ_ap(
          empty_hole(),
          Typ.unknown(Grammar.UnitGrammar.TypeProvenance.hole(EmptyHole)),
        )
      | DeferredAp => deferred_ap(empty_hole(), [empty_hole()])
      | If => if_(empty_hole(), empty_hole(), empty_hole())
      | Seq => seq(empty_hole(), empty_hole())
      | Test => test(empty_hole())
      | HintedTest => hinted_test(empty_hole(), empty_hole())
      | Filter =>
        filter(StepperFilter.residue(0, (Step, One)), empty_hole())
      | Closure => closure(Environment.empty, empty_hole())
      | Parens => parens(empty_hole())
      | Cons => cons(empty_hole(), empty_hole())
      | UnOp(op) => un_op(op, empty_hole())
      | BinOp(op) => bin_op(op, empty_hole(), empty_hole())
      | BuiltinFun => builtin_fun("string_compare")
      | Match => match(empty_hole(), [])
      | Asc => asc(empty_hole(), Typ.string())
      | ListConcat => list_concat(empty_hole(), empty_hole())
      | Projector =>
        projector(
          {
            kind: Fold,
            model: "",
          },
          empty_hole(),
        )
      | Module => module_([Mod.empty_hole()])
      | ModuleExp => module_exp(MPat.var("M"), empty_hole(), empty_hole())
      }
    )
  );
};

let sample_pattern = (cls_pat: Pat.cls): Grammar.UnitGrammar.pat => {
  Grammar.UnitGrammar.(
    Pat.(
      switch (cls_pat) {
      | Invalid => invalid("invalid")
      | EmptyHole => empty_hole()
      | MultiHole => multi_hole([Pat(empty_hole()), Pat(empty_hole())])
      | Atom(Bool) => bool(true)
      | Atom(Int) => int(1)
      | Atom(SInt) => sint(1)
      | Atom(Float) => float(2.)
      | Atom(String) => string("hello")
      | Atom(Nat) => nat(Bigint.one)
      | ListLit => list_lit([])
      | Constructor => constructor("A", None)
      | Var => var("x")
      | Tuple => tuple([])
      | Cons => cons(empty_hole(), empty_hole())
      | Label => label("label")
      | TupLabel => tup_label(label("label"), empty_hole())
      | Parens => parens(empty_hole())
      | ApCons => ap(constructor("A", None), empty_hole())
      | ApFunc => ap(empty_hole(), empty_hole())
      | Asc => asc(empty_hole(), Typ.string())
      | Wild => wild()
      | ExplicitNonlabel => explicit_non_label()
      | Projector =>
        projector(
          {
            kind: Fold,
            model: "",
          },
          empty_hole(),
        )
      }
    )
  );
};

let sample_prov = (cls_prov: Language.Prov.cls): Grammar.UnitGrammar.typ_prov => {
  Grammar.UnitGrammar.(
    TypeProvenance.(
      Typ.(
        switch (cls_prov) {
        | Invalid => hole(Invalid("invalid"))
        | EmptyHole => hole(EmptyHole)
        | CycleHole => hole(CycleHole)
        | SynSwitch => syn_switch()
        | Internal => internal()
        | LArrow => larrow(Hole(EmptyHole))
        | RArrow => rarrow(Hole(EmptyHole))
        | NProduct => nproduct(0, Hole(EmptyHole))
        | MList => mlist(Hole(EmptyHole))
        | RForall => rforall(Hole(EmptyHole))
        | TupLabelProv => tup_label_label(Hole(EmptyHole))
        | TupLabelArg => tup_label_arg(Hole(EmptyHole))
        | Meet => meet(hole(EmptyHole), hole(EmptyHole))
        | TypeSubstitution => type_substitution(unknown(hole(EmptyHole)))
        | MultiHole => hole(MultiHole([]))
        }
      )
    )
  );
};

let sample_type = (cls_typ: Typ.cls): Grammar.UnitGrammar.typ => {
  Grammar.UnitGrammar.(
    TypeProvenance.(
      Typ.(
        switch (cls_typ) {
        | Unknown(p) => unknown(sample_prov(p))
        | DrvQuoteTy => drv_typ(DrvSort.Jdmt)
        | Projector =>
          projector(
            {
              kind: Fold,
              model: "",
            },
            empty_hole(),
          )
        | Sig => assert(false)
        | Atom(Bool) => bool()
        | Atom(Int) => int()
        | Atom(SInt) => sint()
        | Atom(Float) => float()
        | Atom(String) => string()
        | Atom(Nat) => nat()
        | List => list(unknown(hole(EmptyHole)))
        | Arrow =>
          arrow(unknown(hole(EmptyHole)), unknown(hole(EmptyHole)))
        | Var => var("x")
        | Prod => prod([])
        | TupLabel =>
          tup_label(unknown(hole(EmptyHole)), unknown(hole(EmptyHole)))
        | Parens => parens(unknown(hole(EmptyHole)))
        | Rec => rec_(TPat.var("x"), unknown(hole(EmptyHole)))
        | Poly => poly(TPat.var("x"), unknown(hole(EmptyHole)))
        | Label => label("label")
        | ExplicitNonlabel => explicit_non_label()
        | ProofOf => proof_of(Exp.var("x"))
        | Sum => sum([])
        | ProdProjection =>
          prod_projection(
            unknown(hole(EmptyHole)),
            unknown(hole(EmptyHole)),
          )
        | ProdExtension =>
          prod_extension(
            unknown(hole(EmptyHole)),
            unknown(hole(EmptyHole)),
          )
        | Constructor => assert(false) // Excluded because there is no Typ constructor
        }
      )
    )
  );
};

let sample_tpat = (cls_tpat: TPat.cls): Grammar.UnitGrammar.tpat => {
  Grammar.UnitGrammar.(
    TPat.(
      TypeProvenance.(
        switch (cls_tpat) {
        | Unknown(MultiHole) =>
          unknown(
            hole(MultiHole([TPat(empty_hole()), TPat(empty_hole())])),
          )
        | Unknown(p) => unknown(sample_prov(p))
        | Var => var("x")
        }
      )
    )
  );
};

let tests = (
  "Grammar",
  [
    test_case(
      "Expression classes are correct",
      `Quick,
      () => {
        let exp_classes = Exp.all_of_cls;
        let cls_testable =
          testable(Fmt.using(Exp.show_cls, Fmt.string), Exp.equal_cls);
        List.iter(
          (cls: Exp.cls) =>
            switch (cls) {
            | Projector // Excluding projectors from cls
            | Parens => () // Parens and projectors are transparent (return inner cls)
            | _ =>
              check(
                cls_testable,
                Exp.show_cls(cls) ++ " Equivalency",
                cls,
                Exp.cls_of_term(sample_expression(cls).term),
              )
            },
          exp_classes,
        );
      },
    ),
    test_case(
      "Pattern classes are correct",
      `Quick,
      () => {
        let pat_classes = Pat.all_of_cls;
        let cls_testable =
          testable(Fmt.using(Pat.show_cls, Fmt.string), Pat.equal_cls);
        List.iter(
          cls =>
            check(
              cls_testable,
              Pat.show_cls(cls) ++ " Equivalency",
              cls,
              Pat.cls_of_term(sample_pattern(cls).term),
            ),
          pat_classes,
        );
      },
    ),
    test_case(
      "Type classes are correct",
      `Quick,
      () => {
        let typ_classes = Typ.all_of_cls;
        let cls_testable =
          testable(Fmt.using(Typ.show_cls, Fmt.string), Typ.equal_cls);
        List.iter(
          (cls: Typ.cls) => {
            switch (cls) {
            | Constructor
            | Sig => ()
            | _ =>
              check(
                cls_testable,
                Typ.show_cls(cls) ++ " Equivalency",
                cls,
                Typ.cls_of_term(sample_type(cls).term),
              )
            }
          },
          typ_classes,
        );
      },
    ),
    test_case(
      "Type pattern classes are correct",
      `Quick,
      () => {
        let tpat_classes = TPat.all_of_cls;
        let cls_testable =
          testable(Fmt.using(TPat.show_cls, Fmt.string), TPat.equal_cls);
        List.iter(
          cls =>
            check(
              cls_testable,
              TPat.show_cls(cls) ++ " Equivalency",
              cls,
              TPat.cls_of_term(sample_tpat(cls).term),
            ),
          tpat_classes,
        );
      },
    ),
    QCheck_alcotest.to_alcotest(qcheck_map_annotation_test),
  ],
);
