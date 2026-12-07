open Language;
open Alcotest;
let qcheck_map_annotation_test =
  QCheck.Test.make(
    ~name="Map annotation to something and back",
    ~count=100,
    MenhirParser.AST.arb_exp_full(),
    exp => {
      let indicated_exp = MenhirParser.Conversion.Exp.of_menhir_ast(exp);
      let core_exp =
        Grammar.map_exp_annotation(
          _ => IdTagged.IdTag.fresh(),
          indicated_exp,
        );
      let _ = [%derive.show: Exp.t](core_exp); // Gets coverage for show
      Grammar.equal_exp_t(
        Poly.equal,
        Grammar.map_exp_annotation(Fn.id, core_exp),
        core_exp,
      );
    },
  );

/* The full generator reaches every Menhir AST constructor except the ones
   it switches off with [@weight 0], and each draw starts from a fresh list
   budget and leaves the shared one as it found it. */
let full_generator_coverage = () => {
  let switched_off = [
    "ProofObject",
    "ProofOfType",
    "BinHole",
    "BinHolePat",
    "BinHoleTyp",
    "BinHoleTPat",
  ];
  let generated =
    String.split(
      ~on=' ',
      "ParenExp Atom Var LivelitName Constructor ListExp TupleExp BinExp UnOp "
      ++ "Let Theorem Fun ForallExp CaseExp Label ExplicitNonlabel TupLabel "
      ++ "Dot ApExp PipelineExp FixF Asc EmptyHole Filter BuiltinFun "
      ++ "Undefined Seq Test HintedTest Deferral TypFun Cons ListConcat If "
      ++ "InvalidExp TypAp DynamicErrorHole TyAlias Use IndicationExp "
      ++ "TupleExtension Module ModuleExp ParenPat AscPat EmptyHolePat "
      ++ "WildPat AtomPat VarPat ConstructorPat TuplePat ConsPat ListPat ApPat "
      ++ "InvalidPat TupLabelPat LabelPat IndicationPat ExplicitNonlabelPat "
      ++ "ParenTyp IntType SIntType StringType FloatType BoolType NatType "
      ++ "VoidType SumTyp UnknownType TupleType ArrayType ArrowType TypVar "
      ++ "InvalidTyp PolyType RecType LabelType ExplicitNonlabelType "
      ++ "TupLabelType IndicationTyp ProdProjection ProdExtension Sig Variant "
      ++ "BadEntry InvalidTPat EmptyHoleTPat VarTPat ModItemLet ModItemType "
      ++ "ModItemExp ModItemModule SigItemLet SigItemType",
    );
  /* Every atom of the sexp: constructor names, plus payloads, which are
     never one of the names above. */
  let seen = Hash_set.create((module String));
  let rec walk: Sexplib.Sexp.t => unit =
    fun
    | Atom(a) => Hash_set.add(seen, a)
    | List(l) => List.iter(~f=walk, l);
  let rand = Stdlib.Random.State.make([|42|]);
  let budget = MenhirParser.AST.ppx_size_budget^;
  for (_ in 1 to 3000) {
    QCheck.Gen.generate1(~rand, MenhirParser.AST.gen_exp_full())
    |> MenhirParser.AST.sexp_of_exp
    |> walk;
  };
  check(int, "shared list budget", budget, MenhirParser.AST.ppx_size_budget^);
  check(
    list(string),
    "never generated",
    [],
    List.filter(~f=c => !Hash_set.mem(seen, c), generated),
  );
  check(
    list(string),
    "generated despite [@weight 0]",
    [],
    List.filter(~f=Hash_set.mem(seen), switched_off),
  );
};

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
          Typ.unknown(Hole(EmptyHole)),
          empty_hole(),
        )
      | Use => use(Typ.unknown(Hole(EmptyHole)), empty_hole())
      | Ap => ap(Forward, empty_hole(), empty_hole())
      | TypAp => typ_ap(empty_hole(), Typ.unknown(Hole(EmptyHole)))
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

let sample_type = (cls_typ: Typ.cls): Grammar.UnitGrammar.typ => {
  Grammar.UnitGrammar.(
    Typ.(
      switch (cls_typ) {
      | Invalid => unknown(Hole(Invalid("invalid")))
      | Atom(Bool) => bool()
      | Atom(Int) => int()
      | Atom(SInt) => sint()
      | Atom(Float) => float()
      | Atom(String) => string()
      | Atom(Nat) => nat()
      | DrvQuoteTy => drv_typ(DrvSort.Jdmt)
      | List => list(unknown(Hole(EmptyHole)))
      | Arrow => arrow(unknown(Hole(EmptyHole)), unknown(Hole(EmptyHole)))
      | Var => var("x")
      | Prod => prod([])
      | TupLabel =>
        tup_label(unknown(Hole(EmptyHole)), unknown(Hole(EmptyHole)))
      | Parens => parens(unknown(Hole(EmptyHole)))
      | Rec => rec_(TPat.var("x"), unknown(Hole(EmptyHole)))
      | Poly => poly(TPat.var("x"), unknown(Hole(EmptyHole)))
      | ProofOf => proof_of(Exp.var("x"))
      | EmptyHole => unknown(Hole(EmptyHole))
      | SynSwitch => unknown(SynSwitch)
      | Internal => unknown(Internal)
      | Label => label("label")
      | ExplicitNonlabel => explicit_non_label()
      | MultiHole => unknown(Hole(MultiHole([])))
      | Sum => sum([])
      | ProdProjection =>
        prod_projection(
          unknown(Hole(EmptyHole)),
          unknown(Hole(EmptyHole)),
        )
      | ProdExtension =>
        prod_extension(unknown(Hole(EmptyHole)), unknown(Hole(EmptyHole)))
      | Constructor => assert(false) // Excluded because there is no Typ constructor
      | Projector =>
        projector(
          {
            kind: Fold,
            model: "",
          },
          unknown(Hole(EmptyHole)),
        )
      | Sig => assert(false) /* Excluded: Sig is surface syntax only */
      }
    )
  );
};

let sample_tpat = (cls_tpat: TPat.cls): Grammar.UnitGrammar.tpat => {
  Grammar.UnitGrammar.(
    TPat.(
      switch (cls_tpat) {
      | Invalid => invalid("invalid")
      | EmptyHole => empty_hole()
      | Var => var("x")
      | MultiHole => multi_hole([TPat(empty_hole()), TPat(empty_hole())])
      }
    )
  );
};

let tests = (
  "Grammar",
  [
    test_case(
      "The full generator reaches every constructor",
      `Quick,
      full_generator_coverage,
    ),
    /* A shrinker that yields its own input never stops shrinking. */
    test_case(
      "Shrinking ExplicitNonlabel ends",
      `Quick,
      () => {
        let again = ref(false);
        MenhirParser.AST.shrink_exp(MenhirParser.AST.ExplicitNonlabel, e =>
          if (Poly.equal(e, MenhirParser.AST.ExplicitNonlabel)) {
            again := true;
          }
        );
        check(bool, "shrinks to itself", false, again^);
      },
    ),
    /* Statics leaves SynSwitch types behind; Menhir's AST takes them as holes. */
    test_case(
      "A SynSwitch type converts to Menhir's AST",
      `Quick,
      () => {
        let _ =
          Typ.fresh(Unknown(SynSwitch))
          |> Grammar.map_typ_annotation(_ => false)
          |> MenhirParser.Conversion.Typ.of_core;
        ();
      },
    ),
    test_case(
      "Shrinking a string literal drops whole characters",
      `Quick,
      () => {
        let shrunk = ref([]);
        MenhirParser.AST.shrink_exp(Atom(String("a日b")), e =>
          switch (e) {
          | Atom(String(s)) => shrunk := [s, ...shrunk^]
          | _ => ()
          }
        );
        check(
          list(string),
          "shrinks",
          ["a日", "b", "ab", "日b"],
          List.rev(shrunk^),
        );
      },
    ),
    test_case(
      "Shrinking a name gives x",
      `Quick,
      () => {
        let shrunk = ref([]);
        MenhirParser.AST.shrink_non_empty_string("日", s =>
          shrunk := [s, ...shrunk^]
        );
        check(list(string), "shrinks", ["x"], shrunk^);
      },
    ),
    test_case(
      "Expression classes are correct",
      `Quick,
      () => {
        let exp_classes = Exp.all_of_cls;
        let cls_testable =
          testable(Fmt.using(Exp.show_cls, Fmt.string), Exp.equal_cls);
        List.iter(
          ~f=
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
          ~f=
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
          ~f=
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
          ~f=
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
