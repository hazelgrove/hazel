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

/* The Menhir AST's constructors, by the sort they belong to, for checking
   which ones a generator reaches: those with a payload, and those without.
   In a sexp a constructor with a payload heads a list, and one without is an
   atom on its own. A generated name is also an atom on its own, and can spell
   `If` or `Let`, so only the head of a list counts as a constructor with a
   payload. (Names have at most five ASCII letters, fewer than any constructor
   without a payload.)

   Operators, filter actions and type provenances share names with each other
   and with expressions, so they are listed with the constructor they are in,
   as `IntOp(Plus)`. */
type constructors = {
  applied: list(string),
  nullary: list(string),
};

let words = String.split(~on=' ');

let typ_constructors = {
  applied:
    words(
      "ParenTyp SumTyp UnknownType UnknownType(Internal) "
      ++ "UnknownType(EmptyHole) TupleType ArrayType ArrowType TypVar "
      ++ "InvalidTyp PolyType TypAbsType TypParamAp TypTuple RecType LabelType TupLabelType IndicationTyp "
      ++ "PathInst PathAsc PathLiteral ModuleProjection ProdProjection ProdExtension Sig Variant BadEntry InvalidTPat "
      ++ "VarTPat ParamTPat NonrecTPat TupleTPat ParenTPat SigItemLet SigItemType SigItemTypeAbstract SigItemModule ParenPat AscPat AtomPat VarPat "
      ++ "ConstructorPat TuplePat ConsPat ListPat ApPat TypeParamsPat ArgumentsMPat TypeParamsMPat InvalidPat "
      ++ "TupLabelPat LabelPat IndicationPat InvalidMPat VarMPat AscMPat",
    ),
  nullary:
    words(
      "IntType SIntType StringType FloatType BoolType NatType VoidType "
      ++ "EmptyHoleMPat SigItemHole "
      ++ "ExplicitNonlabelType EmptyHoleTPat EmptyHolePat WildPat "
      ++ "ExplicitNonlabelPat",
    ),
};

let exp_constructors = {
  applied:
    words(
      "ParenExp Atom Var LivelitName Constructor ListExp TupleExp BinExp UnOp "
      ++ "Let Theorem Fun ForallExp CaseExp Label TupLabel Dot ApExp "
      ++ "PipelineExp FixF Asc Filter BuiltinFun Seq Test HintedTest TypFun "
      ++ "Cons ListConcat If InvalidExp TypAp DynamicErrorHole TyAlias Use "
      ++ "IndicationExp TupleExtension Module ModuleExp ModItemLet "
      ++ "ModItemType ModItemExp ModItemModule "
      ++ "Filter(Pause) Filter(Debug) "
      ++ "Filter(Hide) Filter(Eval) IntOp IntOp(Plus) IntOp(Minus) "
      ++ "IntOp(Times) IntOp(Power) IntOp(Divide) IntOp(LessThan) "
      ++ "IntOp(LessThanOrEqual) IntOp(GreaterThan) "
      ++ "IntOp(GreaterThanOrEqual) FloatOp FloatOp(Plus) FloatOp(Minus) "
      ++ "FloatOp(Times) FloatOp(Power) FloatOp(Divide) FloatOp(LessThan) "
      ++ "FloatOp(LessThanOrEqual) FloatOp(GreaterThan) "
      ++ "FloatOp(GreaterThanOrEqual) FloatOp(Equals) FloatOp(NotEquals) "
      ++ "StringOp StringOp(Concat) BoolOp BoolOp(And) BoolOp(Or) PolyOp "
      ++ "PolyOp(Equals) PolyOp(NotEquals) Int Int(Minus) Bool Bool(Not)",
    ),
  nullary: words("ExplicitNonlabel EmptyHole Undefined Deferral"),
};

let switched_off = {
  applied: words("BinHole BinHolePat BinHoleTyp BinHoleTPat"),
  nullary: [],
};

/* Whether an atom is a constructor without a payload, of any sort, rather
   than a generated name. The types' own readers know, also for a constructor
   that is not listed above. They ignore the case of the first letter. */
let is_nullary_constructor = (atom: string): bool => {
  let reads = of_sexp =>
    Option.is_some(Option.try_with(() => of_sexp(Sexplib.Sexp.Atom(atom))));
  MenhirParser.AST.(
    String.length(atom) > 0
    && Char.is_uppercase(atom.[0])
    && (
      reads(typ_of_sexp)
      || reads(sumterm_of_sexp)
      || reads(pat_of_sexp)
      || reads(exp_of_sexp)
      || reads(mod_item_of_sexp)
      || reads(sig_item_of_sexp)
      || reads(tpat_of_sexp)
      || reads(mpat_of_sexp)
    )
  );
};

let sample = (~until_reached, sexp_of, gen, walk, missing) => {
  let draws = 3000;
  let rand = Stdlib.Random.State.make([|42|]);
  let rec draw = left =>
    if (left > 0 && (!until_reached || missing())) {
      QCheck.Gen.generate1(~rand, gen) |> sexp_of |> walk;
      draw(left - 1);
    } else {
      Printf.printf("%d draws\n", draws - left);
    };
  draw(draws);
};

/* Replay the Menhir and the two Printed quick laws at the CI seed.
   Draw the seeds for shadowing too, to keep the same random streams. */
let quick_sample = (walk, _missing) => {
  open MenhirParser.AST;
  let replay = (count, cases, visit) => {
    let rand = Stdlib.Random.State.make([|42|]);
    for (_i in 1 to count) {
      visit(QCheck.Gen.generate1(~rand, cases.QCheck.gen));
    };
  };
  let exp = e => walk(sexp_of_exp(e));
  Test_Menhir.(replay(quick_count, quick_cases, exp));
  Test_Printed.(
    replay(normal_form_count, quick_exp(Fn.id), ((e, _)) => exp(e));
    replay(
      normal_form_count,
      quick_pat_typ(Fn.id),
      ((p, t, _)) => {
        walk(sexp_of_pat(p));
        walk(sexp_of_typ(t));
      },
    );
  );
};

/* The sample reaches every constructor of [reached], none of [unreached], none of
   those switched off with [@weight 0], and none that is in no list; it fills
   in no constructor's type and no `fun`'s name; and each draw leaves the
   shared list budget as it found it. */
let check_generator_coverage = (~reached, ~unreached, draw) => {
  let applied = Hash_set.create((module String));
  let atoms = Hash_set.create((module String));
  let filled_in = Hash_set.create((module String));
  let rec walk: Sexplib.Sexp.t => unit =
    fun
    | Atom(a) => Hash_set.add(atoms, a)
    /* The payload is a `Language.Atom.t`, which AST.rei does not define. */
    | List([Atom(("Atom" | "AtomPat" | "PathLiteral") as c), _]) =>
      Hash_set.add(applied, c)
    /* What no user types. None is the empty list, and Some is not. */
    | List([
        Atom(("Constructor" | "ConstructorPat") as c),
        _,
        List([_, ..._]),
      ])
    | List([Atom("Fun" as c), _, _, List([_, ..._])]) =>
      Hash_set.add(filled_in, c)
    /* The constructors around operators, filter actions and provenances. One
       around a new type of that kind belongs here too. */
    | List([
        Atom(
          (
            "UnknownType" | "Filter" | "IntOp" | "FloatOp" | "StringOp" |
            "BoolOp" |
            "PolyOp" |
            "Int" |
            "Bool"
          ) as c,
        ),
        Atom(payload),
        ...args,
      ]) => {
        Hash_set.add(applied, c);
        Hash_set.add(applied, c ++ "(" ++ payload ++ ")");
        List.iter(~f=walk, args);
      }
    /* A list of one atom is not an application: it is a list or an option
       around a constructor without a payload. */
    | List([Atom(c), arg, ...args]) => {
        Hash_set.add(applied, c);
        /* such as the first of a list of constructors without payloads */
        Hash_set.add(atoms, c);
        List.iter(~f=walk, [arg, ...args]);
      }
    | List(l) => List.iter(~f=walk, l);
  let budget = MenhirParser.AST.ppx_size_budget^;
  let missing = () =>
    List.exists(reached, ~f=({ applied: a, nullary: n }) =>
      List.exists(a, ~f=c => !Hash_set.mem(applied, c))
      || List.exists(n, ~f=c => !Hash_set.mem(atoms, c))
    );
  draw(walk, missing);
  check(int, "shared list budget", budget, MenhirParser.AST.ppx_size_budget^);
  check(
    list(string),
    "generated with a type or a name filled in",
    [],
    Hash_set.to_list(filled_in),
  );
  let listed =
    List.concat_map(
      ~f=({ applied, nullary }) => applied @ nullary,
      [switched_off, ...reached @ unreached],
    )
    |> Hash_set.of_list((module String));
  check(
    list(string),
    "generated, but in no list: add it to typ_constructors or "
    ++ "exp_constructors in Test_Grammar.re",
    [],
    Hash_set.to_list(Hash_set.diff(applied, listed))
    @ List.filter(
        ~f=is_nullary_constructor,
        Hash_set.to_list(Hash_set.diff(atoms, listed)),
      )
    |> List.dedup_and_sort(~compare=String.compare),
  );
  let split = ({ applied: a, nullary: n }) => {
    let (seen_a, unseen_a) = List.partition_tf(~f=Hash_set.mem(applied), a);
    let (seen_n, unseen_n) = List.partition_tf(~f=Hash_set.mem(atoms), n);
    (seen_a @ seen_n, unseen_a @ unseen_n);
  };
  check(
    list(string),
    "never generated",
    [],
    List.concat_map(~f=cs => snd(split(cs)), reached),
  );
  check(
    list(string),
    "generated, but should not be",
    [],
    List.concat_map(~f=cs => fst(split(cs)), [switched_off, ...unreached]),
  );
};

let full_exp_coverage = (~quick, ()) =>
  check_generator_coverage(
    ~reached=[exp_constructors, typ_constructors],
    ~unreached=[],
    quick
      ? quick_sample
      : sample(
          ~until_reached=false,
          MenhirParser.AST.sexp_of_exp,
          MenhirParser.AST.gen_exp_full(),
        ),
  );

let full_typ_coverage = (~until_reached, ()) =>
  check_generator_coverage(
    ~reached=[typ_constructors],
    ~unreached=[exp_constructors],
    sample(
      ~until_reached,
      MenhirParser.AST.sexp_of_typ,
      MenhirParser.AST.gen_typ_full(),
    ),
  );

/* A draw builds only what it can use. The ppx builds a generator for every
   payload, even of a constructor at [@weight 0], and for type patterns it
   does so on every draw: with a recursive payload left in place there, a
   type took about 1.2 MB to draw, and the quick suite 3 GB. It takes under
   0.1 MB without. Adds up the growth of the JS heap from draw to draw;
   collections in between only make the sum smaller. */
let full_typ_allocation = () => {
  let heap_used = (): float =>
    Js_of_ocaml.Js.Unsafe.eval_string("process.memoryUsage().heapUsed");
  let rand = Stdlib.Random.State.make([|42|]);
  let draw = () =>
    ignore(
      QCheck.Gen.generate1(~rand, MenhirParser.AST.gen_typ_full()): MenhirParser.AST.typ,
    );
  /* The first draw builds the generator, which is then kept. */
  draw();
  let draws = 500;
  let allocated = ref(0.);
  for (_ in 1 to draws) {
    let before = heap_used();
    draw();
    allocated := allocated^ +. Float.max(0., heap_used() -. before);
  };
  let mb_per_draw = allocated^ /. Float.of_int(draws) /. 1e6;
  Printf.printf("%.3f MB per draw\n", mb_per_draw);
  if (Float.(mb_per_draw > 0.4)) {
    failf("Drawing a type allocates %.2f MB, over 0.4 MB", mb_per_draw);
  };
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
      | ListLit => list_lit(~ty=Typ.unknown(SynSwitch), [])
      | Constructor => constructor("A", None)
      | Fun => fn(Pat.var("x"), var("x"), None, None)
      | TypFun => typ_fun(TPat.var("x"), empty_hole(), None)
      | LabelLit => label_lit("label")
      | Tuple => tuple([])
      | TupleExtension => tuple_extension(empty_hole(), empty_hole())
      | Dot
      | ModuleProjection
      | TupleProjection => dot(empty_hole(), Label.empty_hole())
      | ModuleMember => label_lit("label")
      | LivelitName => livelit_name("^slider")
      | LivelitAp => livelit_ap(Forward, livelit_name("^slider"), int(1))
      | Var => var("x")
      | Let => let_(Pat.empty_hole(), empty_hole(), empty_hole())
      | Theorem => theorem(Hyp.empty_hole(), empty_hole(), empty_hole())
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
      | Cons => cons(~ty=Typ.unknown(SynSwitch), empty_hole(), empty_hole())
      | UnOp(op) => un_op(op, empty_hole())
      | BinOp(op) => bin_op(op, empty_hole(), empty_hole())
      | BuiltinFun => builtin_fun("string_compare")
      | Match => match(empty_hole(), [])
      | Asc => asc(empty_hole(), Typ.string())
      | ListConcat =>
        list_concat(~ty=Typ.unknown(SynSwitch), empty_hole(), empty_hole())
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
      | LabelLit => label_lit("label")
      | Parens => parens(empty_hole())
      | ApCons => ap(constructor("A", None), empty_hole())
      | ApFunc => ap(empty_hole(), empty_hole())
      | Asc => asc(empty_hole(), Typ.string())
      | Wild => wild()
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
      | DynamicType => unknown(Dynamic)
      | Atom(Bool) => bool()
      | Atom(Int) => int()
      | Atom(SInt) => sint()
      | Atom(Float) => float()
      | Atom(String) => string()
      | Atom(Nat) => nat()
      | DrvQuoteTy => drv_typ(DrvSort.Jdmt)
      | List => list(unknown(Hole(EmptyHole)))
      | Arrow => arrow(unknown(Hole(EmptyHole)), unknown(Hole(EmptyHole)))
      | TypAbs => typ_abs(TPat.var("x"), unknown(Hole(EmptyHole)))
      | TypParamAp => typ_param_ap(var("F"), unknown(Hole(EmptyHole)))
      | TypTuple =>
        typ_tuple([unknown(Hole(EmptyHole)), unknown(Hole(EmptyHole))])
      | Var => var("x")
      | Prod => prod([])
      | Parens => parens(unknown(Hole(EmptyHole)))
      | Rec => rec_(TPat.var("x"), unknown(Hole(EmptyHole)))
      | Poly => poly(TPat.var("x"), unknown(Hole(EmptyHole)))
      | EmptyHole => unknown(Hole(EmptyHole))
      | SynSwitch => unknown(SynSwitch)
      | Internal => unknown(Internal)
      | Label => label("label")
      | MultiHole => unknown(Hole(MultiHole([])))
      | Sum => sum([])
      | ProdProjection =>
        prod_projection(unknown(Hole(EmptyHole)), Label.empty_hole())
      | ProdExtension =>
        prod_extension(unknown(Hole(EmptyHole)), unknown(Hole(EmptyHole)))
      | Constructor => assert(false) // Excluded because there is no Typ constructor
      | Deferral => deferral()
      | ModuleRef => var("M")
      | ModuleProjection =>
        Language.Grammar.typ({
          term: Path(Select(var("M"), TypeStep, Label.label("T"))),
          annotation: (),
        })
      | ModuleMember => label("T")
      | Projector =>
        projector(
          {
            kind: Fold,
            model: "",
          },
          unknown(Hole(EmptyHole)),
        )
      | Sig => assert(false) /* Excluded: Sig is surface syntax only */
      | TypeMember => type_member(TypeRoot("T"))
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
      | Param => param(var("F"), [var("x")])
      | Tuple => tuple([var("a"), var("b")])
      | Parens => parens(var("a"))
      | MultiHole => multi_hole([TPat(empty_hole()), TPat(empty_hole())])
      }
    )
  );
};

/* A runtime list's element type through saving and loading. */
module SavedLists = {
  open Language;
  open Test_Evaluator_Prelude;
  open Alcotest;

  let tests = [
    test_case(
      "A typed list survives saving and loading",
      `Quick,
      () => {
        let value = parse_and_evaluate("[] : [Int]");
        check(
          bool,
          "still a list of Int",
          true,
          switch ((value |> Exp.sexp_of_t |> Exp.t_of_sexp).term) {
          | ListLit(([], ty)) =>
            switch (Language.Typ.written_term(ty)) {
            | Atom(Int) => true
            | _ => false
            }
          /* Intentionally a wildcard: only an empty list of Int will do, so
             any other term, of whatever form, fails. */
          | _ => false
          },
        );
      },
    ),
  ];
};

/* Each expression operand of an infix or postfix form gets half the fuel. */
let rec operands_fit = (fuel, e: MenhirParser.AST.exp) =>
  switch (e) {
  | Dot(left, right)
  | TupleExtension(left, right)
  | BinExp(left, _, right)
  | ApExp(left, right)
  | PipelineExp(left, right) =>
    fuel > 0 && operands_fit(fuel / 2, left) && operands_fit(fuel / 2, right)
  | TypAp(left, _)
  | Asc(left, _) => fuel > 0 && operands_fit(fuel / 2, left)
  | _ => true
  };

/* No tuple needs a field when the list budget is empty. */
let rec empty_tuples: Sexplib.Sexp.t => bool =
  fun
  | List([Atom("TupleExp" | "TuplePat" | "TupleType"), List([_, ..._])]) =>
    false
  | List(children) => List.for_all(children, ~f=empty_tuples)
  | Atom(_) => true;

let check_exp_fuel = () => {
  List.iter(
    [0, 1, 2, 3],
    ~f=fuel => {
      let rand = Stdlib.Random.State.make([|42|]);
      let gen = MenhirParser.AST.gen_exp_full(~size=0, ~fuel, ());
      /* Fuel 2 first admits focused draws. At seed 42 the old generator
         makes a nonempty tuple in a module on draw 718 at that fuel. */
      let draws = !QuickAndSlow.is_quick_run ? 1000 : fuel == 2 ? 750 : 200;
      for (i in 1 to draws) {
        let e = QCheck.Gen.generate1(~rand, gen);
        let tree = MenhirParser.AST.sexp_of_exp(e);
        if (!empty_tuples(tree)) {
          failf(
            "Tuple fields at size 0, fuel %d, draw %d: %s",
            fuel,
            i,
            Sexplib.Sexp.to_string_hum(tree),
          );
        };
        if (!operands_fit(fuel, e)) {
          failf(
            "Expression operand exceeds fuel %d: %s",
            fuel,
            Sexplib.Sexp.to_string_hum(tree),
          );
        };
      };
    },
  );
};

let tests = (
  "Grammar",
  [
    test_case(
      "The quick Menhir and Printed samples at seed 42 reach every enabled constructor",
      `Quick,
      full_exp_coverage(~quick=true),
    ),
    test_case(
      "The full expression generator reaches every constructor, and no other",
      `Slow,
      full_exp_coverage(~quick=false),
    ),
    test_case(
      "The full type generator reaches every constructor of types",
      `Quick,
      full_typ_coverage(~until_reached=true),
    ),
    test_case(
      "The full type generator reaches every constructor of types, and no other",
      `Slow,
      full_typ_coverage(~until_reached=false),
    ),
    test_case(
      "Generated expressions respect fuel and an empty tuple budget",
      `Quick,
      check_exp_fuel,
    ),
    test_case(
      "Drawing a type builds no dead generators",
      `Quick,
      full_typ_allocation,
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
              | ModuleProjection
              | TupleProjection
              | ModuleMember => () // Given by statics from the left side's type, not by the term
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
              | Deferral
              | ModuleRef
              | ModuleProjection
              | ModuleMember // Given by statics from where the term sits in a path
              | Sig => ()
              | _ =>
                check(
                  cls_testable,
                  Typ.show_cls(cls) ++ " Equivalency",
                  cls,
                  Typ.cls_of_term(Grammar.written(sample_type(cls)).term),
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
            (cls: TPat.cls) =>
              switch (cls) {
              | Parens => () // Parens is transparent (returns inner cls)
              /* Only `Parens` is transparent, so every other class, new ones
                 included, must come back from its own sample. */
              | _ =>
                check(
                  cls_testable,
                  TPat.show_cls(cls) ++ " Equivalency",
                  cls,
                  TPat.cls_of_term(sample_tpat(cls).term),
                )
              },
          tpat_classes,
        );
      },
    ),
    QCheck_alcotest.to_alcotest(qcheck_map_annotation_test),
  ]
  @ SavedLists.tests,
);
