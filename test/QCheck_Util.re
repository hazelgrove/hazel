open Haz3lcore;
open Language;
open QCheck;
open MenhirParser;

/**
 * Render a core expression as editable syntax, for QCheck counterexamples and
 * Alcotest failure output. Not `of_core(_, CoreSettings.off)`: that hides
 * ascriptions and folds function bodies, so expressions `Equality.semantic`
 * counts as different can print identically.
 */
let show_core_exp = exp =>
  exp
  |> ExpToSegment.exp_to_segment(
       ~settings=ExpToSegment.Settings.editable(~inline=true),
       _,
     )
  |> Printer.of_segment(~holes="?", _);

/* Types with each `proof_of` erased to `?`, for properties that compare
   types. A theorem's binder has a `proof_of` type quoting its proposition,
   which elaboration and stepping both rewrite, and a join of a `proof_of`
   with `?` can come out as either, so any generated theorem can make two
   types differ only there.
   TODO: drop once proofs are separate from expressions (#2753). */
let erase_proof_props = (ty: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      (continue, t: Typ.t) =>
        switch (t.term) {
        | ProofOf(_) => {
            ...t,
            term: Unknown(Internal),
          }
        /* Every other type is kept, with the erasure done inside it: also
           right for a type former added later. */
        | _ => continue(t)
        },
    ty,
  );

let erase_proof_props_in_exp = (e: Exp.t): Exp.t =>
  Exp.map_term(~f_typ=(_, t) => erase_proof_props(t), e);

/* Core expressions from Menhir ones: with fresh ids, shrunk as Menhir terms
   and printed as editable syntax. */
let core_exps = (menhir_arb: arbitrary(AST.exp)): arbitrary(Exp.t) =>
  map(
    ~rev=
      (core_exp: Exp.t) =>
        core_exp
        |> Grammar.map_exp_annotation(_ => false)
        |> Conversion.Exp.of_core,
    (menhir_exp: AST.exp) =>
      Conversion.Exp.of_menhir_ast(menhir_exp)
      |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh()),
    menhir_arb,
  )
  |> set_print(show_core_exp);

/**
 * An arbitrary generator for expressions of type `Exp.t`.
 * This uses the generator from the menhirParser AST to produce random instances of `Exp.t`
 * for property-based testing.
 */
let arb_exp = (~minimal_idents: bool, size: int) =>
  core_exps(AST.arb_exp(~minimal_idents, size));

/* `exp` with every second `case` as a piece of a malformed expression. The rules
   of a well-formed one are not a term of their own, and no text stands for
   these: the only ones the Menhir AST cannot say. */
let with_loose_rules = (exp: Exp.t): Exp.t => {
  let cases = ref(0);
  Exp.map_term(
    ~f_exp=
      (continue, e) => {
        let e: Exp.t = continue(e);
        switch (e.term) {
        | Match(scrutinee, rules) =>
          incr(cases);
          cases^ mod 2 == 0
            ? e
            : {
              ...e,
              term:
                MultiHole([
                  Rul(
                    IdTagged.fresh(
                      Rules(scrutinee, rules): TermBase.Rul.term,
                    ),
                  ),
                ]),
            };
        /* Only a `case` has rules. */
        | _ => e
        };
      },
    exp,
  );
};

/* Like arb_exp, over every Menhir AST constructor; see AST.arb_exp_full for
 * size and fuel. With `loose_rules`, over every sort of term: for properties
 * that neither print nor parse. */
let arb_exp_full = (~size=?, ~fuel=?, ~loose_rules=false, ()) => {
  let exps = core_exps(AST.arb_exp_full(~size?, ~fuel?, ()));
  loose_rules
    ? map(with_loose_rules, exps) |> set_print(show_core_exp) : exps;
};

/**
 * Render a type as editable syntax, for QCheck counterexamples and Alcotest
 * failure output. The `Typ.show` deriver prints the whole IdTagged record,
 * which buries the type in annotation noise.
 */
let show_core_typ = typ =>
  typ
  |> TypToSegment.typ_to_segment(
       ~settings=
         ExpToSegment.Settings.of_core(~inline=true, CoreSettings.off),
       _,
     )
  |> Printer.of_segment(~holes="?", _);

/* Core types from Menhir ones, like core_exps. */
let core_typs = (menhir_arb: arbitrary(AST.typ)): arbitrary(Typ.t) =>
  map(
    ~rev=
      (core_typ: Typ.t) =>
        core_typ
        |> Grammar.map_typ_annotation(_ => false)
        |> Conversion.Typ.of_core,
    (menhir_typ: AST.typ) =>
      Conversion.Typ.of_menhir_ast(menhir_typ)
      |> Grammar.map_typ_annotation(_ => IdTagged.IdTag.fresh()),
    menhir_arb,
  )
  |> set_print(show_core_typ);

let arb_typ = (~minimal_idents: bool, size: int) =>
  core_typs(AST.arb_typ(~minimal_idents, size));

let arb_typ_full = (~size=?, ~fuel=?, ()) =>
  core_typs(AST.arb_typ_full(~size?, ~fuel?, ()));

/* Types that hold one object in many places, as statics makes them. arb_typ
   makes a new object for each place.

   A type is made step by step, each step of one or two of the types made
   before, mostly of the latest: [n] steps are at most [n] objects and a few
   leaves, and can be 2^n parts written out. Drawn as the steps, so that a
   counterexample shrinks; [shared_typ] is the type, of new objects each time. */
type shared_step = {
  form: int,
  /* How many steps ago what it is made of was made. */
  fst: int,
  snd: int,
};

let shared_forms: list((Typ.t, Typ.t) => Typ.term) = {
  let labeled = (label: Label.term, ty): TupleEntry.t(Typ.t) =>
    Labeled(IdTagged.IdTag.fresh(), IdTagged.fresh(label), ty);
  let var = name => Typ.fresh(Var(TyVar.of_written(name)));
  let binder = (name): TPat.t =>
    IdTagged.fresh(Var(TyVar.of_written(name)): TPat.term);
  let entry = (name, ty) =>
    ConstructorMap.Variant(name, ConstructorMap.empty_variant_ann, ty);
  [
    (a, b) => Prod([Unlabeled(a), Unlabeled(b)]),
    (a, b) => Prod([labeled(Label("a"), a), labeled(EmptyHole, b)]),
    (a, b) => Arrow(a, b),
    (a, b) => TypParamAp(var("F"), Typ.fresh(TypTuple([a, b]))),
    (a, b) =>
      Sum([entry("A", Some(a)), entry("N", None), entry("B", Some(b))]),
    (a, b) => Rec(binder("R"), Typ.fresh(Arrow(a, b))),
    (a, _) => List(a),
    (a, _) => Parens(a),
  ];
};

let shared_typ = (steps: list(shared_step)): Typ.t => {
  let leaves: list(Typ.t) = [
    Typ.fresh(Atom(Int)),
    Typ.fresh(Unknown(Hole(EmptyHole))),
    Typ.fresh(Var(TyVar.of_written("x"))),
  ];
  let nth = (made, n) => List.nth_exn(made, n mod List.length(made));
  List.fold(steps, ~init=leaves, ~f=(made, { form, fst, snd }) =>
    [
      Typ.fresh(nth(shared_forms, form, nth(made, fst), nth(made, snd))),
      ...made,
    ]
  )
  |> List.hd_exn;
};

let arb_shared_typ = (~steps: int): arbitrary(list(shared_step)) => {
  open Gen;
  let ago =
    oneof_weighted([(6, pure(0)), (2, pure(1)), (1, int_bound(8))]);
  let step =
    map3(
      (form, fst, snd) =>
        {
          form,
          fst,
          snd,
        },
      int_bound(List.length(shared_forms) - 1),
      ago,
      ago,
    );
  make(
    ~shrink=Shrink.list,
    ~print=steps => show_core_typ(shared_typ(steps)),
    list_size(int_bound(steps), step),
  );
};

/* Replace the i-th whitespace run according to choices[i mod len]:
   0 → single space, 1 → double space, 2 → newline, 3 → newline+indent,
   4 → space, newline, space, 5 → a comment. String literals and quoted labels are left
   untouched. */
let fuzz_whitespace = (choices: array(int), s: string): string => {
  let buf = Core.Buffer.create(String.length(s) + 32);
  let n = String.length(s);
  let n_choices = Array.length(choices);
  let is_quote = c => Char.equal(c, '"') || Char.equal(c, '`');
  let rec go = (i: int, run_idx: int, quote: option(char)) =>
    if (i >= n) {
      ();
    } else {
      let c = s.[i];
      if (Option.is_some(quote)) {
        Core.Buffer.add_char(buf, c);
        switch (c) {
        | c when Option.equal(Char.equal, quote, Some(c)) =>
          go(i + 1, run_idx, None)
        | _ => go(i + 1, run_idx, quote)
        };
      } else if (Char.equal(c, ' ')
                 || Char.equal(c, '\n')
                 || Char.equal(c, '\t')) {
        /* consume the whole run */
        let j = ref(i);
        while (j^ < n
               && (
                 Char.equal(s.[j^], ' ')
                 || Char.equal(s.[j^], '\n')
                 || Char.equal(s.[j^], '\t')
               )) {
          incr(j);
        };
        let replacement =
          switch (n_choices == 0 ? 0 : choices[run_idx mod n_choices]) {
          | 0 => " "
          | 1 => "  "
          | 2 => "\n"
          | 3 => "\n  "
          | 5 => " #comment# "
          | _ => " \n "
          };
        Core.Buffer.add_string(buf, replacement);
        go(j^, run_idx + 1, None);
      } else {
        Core.Buffer.add_char(buf, c);
        go(i + 1, run_idx, is_quote(c) ? Some(c) : None);
      };
    };
  go(0, 0, None);
  Core.Buffer.contents(buf);
};

/* Core trees for structural laws. The Menhir generator supplies surface
   expressions, but cannot express arbitrary mixed holes, runtime forms or
   derivations. Draw only the chosen branch and bound every recursive edge
   by depth. Give every occurrence (including each "=") its own id. */
module Terms = {
  open Language;
  let children = (rs, draw) =>
    List.init(Gen.int_bound(3, rs), ~f=_ => draw());
  let choose = (rs, depth, leaf, forms) =>
    depth <= 0 ? leaf : Gen.oneof_list(forms, rs, ());

  let derivation = (depth, rs): DrvTermBase.any_t => {
    open DrvGrammar;
    let rec any_ = (n): DrvTermBase.any_t =>
      Gen.oneof_list(
        [
          () => Exp(exp_(n)),
          () => Pat(pat_(n)),
          () => Typ(typ_(n)),
          () => TPat(tpat_(n)),
        ],
        rs,
        (),
      )
    and hole = (n): DrvTermBase.type_hole =>
      Gen.oneof_list(
        [
          AbbrNotVar,
          AbbrNotFound,
          AbbrNotDrvTerm,
          Invalid("x"),
          EmptyHole,
          MultiHole(children(rs, () => any_(n - 1))),
        ],
        rs,
      )
    and exp_ = (n): DrvTermBase.exp_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Var("x"): DrvTermBase.exp_term,
          [
            () => Hole(hole(n)),
            () => Quote("x"),
            () => Var("x"),
            () => Parens(exp_(n - 1)),
            () => Tuple(children(rs, () => exp_(n - 1))),
            () => Val(exp_(n - 1)),
            () => Eval(exp_(n - 1), exp_(n - 1)),
            () => Entail(exp_(n - 1), exp_(n - 1)),
            () => Consistent(typ_(n - 1), typ_(n - 1)),
            () => MatchedArrow(typ_(n - 1), typ_(n - 1)),
            () => MatchedProd(typ_(n - 1), typ_(n - 1)),
            () => MatchedSum(typ_(n - 1), typ_(n - 1)),
            () => Ctx(children(rs, () => exp_(n - 1))),
            () => Cons(exp_(n - 1), exp_(n - 1)),
            () => Concat(exp_(n - 1), exp_(n - 1)),
            () => Type(typ_(n - 1)),
            () => HasType(exp_(n - 1), typ_(n - 1)),
            () => Syn(exp_(n - 1), typ_(n - 1)),
            () => Ana(exp_(n - 1), typ_(n - 1)),
            () => And(exp_(n - 1), exp_(n - 1)),
            () => Or(exp_(n - 1), exp_(n - 1)),
            () => Impl(exp_(n - 1), exp_(n - 1)),
            () => Truth,
            () => Falsity,
            () => NumLit(Util.Bigint.of_int(1)),
            () => Neg(exp_(n - 1)),
            () => BinOp(Plus, exp_(n - 1), exp_(n - 1)),
            () => True,
            () => False,
            () => If(exp_(n - 1), exp_(n - 1), exp_(n - 1)),
            () => Let(pat_(n - 1), exp_(n - 1), exp_(n - 1)),
            () => Fix(pat_(n - 1), exp_(n - 1)),
            () => Fun(pat_(n - 1), exp_(n - 1)),
            () => Ap(exp_(n - 1), exp_(n - 1)),
            () => Pair(exp_(n - 1), exp_(n - 1)),
            () => Triv,
            () => PrjL(exp_(n - 1)),
            () => PrjR(exp_(n - 1)),
            () => InjL(exp_(n - 1)),
            () => InjR(exp_(n - 1)),
            () =>
              Case(
                exp_(n - 1),
                pat_(n - 1),
                exp_(n - 1),
                pat_(n - 1),
                exp_(n - 1),
              ),
            () => Roll(exp_(n - 1)),
            () => Unroll(exp_(n - 1)),
            () => ExpHole,
          ],
        ),
      )
    and pat_ = (n): DrvTermBase.pat_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Var("x"): DrvTermBase.pat_term,
          [
            () => Hole(hole(n)),
            () => Quote("x"),
            () => Var("x"),
            () => Parens(pat_(n - 1)),
            () => Cast(pat_(n - 1), typ_(n - 1)),
            () => InjL(pat_(n - 1)),
            () => InjR(pat_(n - 1)),
            () => Pair(pat_(n - 1), pat_(n - 1)),
          ],
        ),
      )
    and typ_ = (n): DrvTermBase.typ_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Var("x"): DrvTermBase.typ_term,
          [
            () => Hole(hole(n)),
            () => Quote("x"),
            () => Var("x"),
            () => Parens(typ_(n - 1)),
            () => Num,
            () => Bool,
            () => Arrow(typ_(n - 1), typ_(n - 1)),
            () => Prod(typ_(n - 1), typ_(n - 1)),
            () => Unit,
            () => Sum(typ_(n - 1), typ_(n - 1)),
            () => Rec(tpat_(n - 1), typ_(n - 1)),
            () => TypHole,
          ],
        ),
      )
    and tpat_ = (n): DrvTermBase.tpat_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Var("x"): DrvTermBase.tpat_term,
          [() => Hole(hole(n)), () => Quote("x"), () => Var("x")],
        ),
      );
    any_(depth);
  };

  let surface = arb_exp_full(~size=5, ~fuel=2, ()).gen;
  let core = (depth, rs): (TermBase.any_t, TermBase.stepper_filter_kind_t) => {
    open Grammar;
    let projector = {
      kind: Fold,
      model: "",
    };

    let env = e => Environment.extend(Empty, ("x", e));
    let variant = () =>
      ConstructorMap.mk_variant_ann(~ids=IdTagged.IdTag.fresh().ids, ());

    let entries = (label, value) =>
      children(rs, () =>
        Gen.bool(rs)
          ? Labeled(IdTagged.IdTag.fresh(), label(), value())
          : Unlabeled(value())
      );
    let rec any_ = (n): TermBase.any_t =>
      Gen.oneof_list(
        [
          () => Exp(exp_(n)),
          () => Pat(pat_(n)),
          () => Typ(typ_(n)),
          () => TPat(tpat_(n)),
          () => Rul(rul_(n)),
          () => Mod(mod_(n)),
          () => Sig(sig_(n)),
          () => MPat(mpat_(n)),
          () => Label(label_(n)),
          () => Drv(derivation(2, rs)),
          () => Any(),
          () => Exp(surface(rs)),
        ],
        rs,
        (),
      )
    and filter = (n): TermBase.stepper_filter_kind_t =>
      Gen.oneof_list(
        [
          () =>
            Filter({
              pat: exp_(n - 1),
              act: (Step, One),
            }),
          () =>
            Filter({
              pat: IdTagged.fresh(Module([mod_(n - 1)])),
              act: (Step, All),
            }),
          () => Residue(0, (Eval, One)),
        ],
        rs,
        (),
      )
    and exp_ = (n): TermBase.exp_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Invalid("x"): TermBase.exp_term,
          [
            () => Invalid("x"),
            () => EmptyHole,
            () => MultiHole(children(rs, () => any_(n - 1))),
            () => DynamicErrorHole(exp_(n - 1), DivideByZero),
            () => Deferral(InAp),
            () => Undefined,
            () => Atom(Bool(true)),
            () => DrvQuote(derivation(1, rs), Exp),
            () => ListLit((children(rs, () => exp_(n - 1)), typ_(n - 1))),
            () => Constructor("x", Some(Some(typ_(n - 1)))),
            () => Fun(pat_(n - 1), exp_(n - 1), Some(typ_(n - 1)), None),
            () => TypFun(tpat_(n - 1), exp_(n - 1), None),
            () => Tuple(entries(() => label_(n - 1), () => exp_(n - 1))),
            () => LabelLit("x"),
            () => Dot(exp_(n - 1), label_(n - 1)),
            () => LivelitName("x"),
            () => Var("x"),
            () => Let(pat_(n - 1), exp_(n - 1), exp_(n - 1)),
            () => Theorem(pat_(n - 1), exp_(n - 1), exp_(n - 1)),
            () => ProofObject(exp_(n - 1)),
            () => Forall(pat_(n - 1), exp_(n - 1)),
            () => FixF(pat_(n - 1), exp_(n - 1), Some(env(exp_(n - 1)))),
            () => TyAlias(tpat_(n - 1), typ_(n - 1), exp_(n - 1)),
            () => Use(typ_(n - 1), exp_(n - 1)),
            () => Ap(Forward, exp_(n - 1), exp_(n - 1)),
            () => TypAp(exp_(n - 1), typ_(n - 1)),
            () =>
              DeferredAp(
                exp_(n - 1),
                entries(() => label_(n - 1), () => exp_(n - 1)),
              ),
            () => If(exp_(n - 1), exp_(n - 1), exp_(n - 1)),
            () => Seq(exp_(n - 1), exp_(n - 1)),
            () => Test(exp_(n - 1)),
            () => HintedTest(exp_(n - 1), exp_(n - 1)),
            () => Filter(filter(n), exp_(n - 1)),
            () => Closure(env(exp_(n - 1)), exp_(n - 1)),
            () => Parens(exp_(n - 1)),
            () => Projector(projector, exp_(n - 1)),
            () => Cons(exp_(n - 1), exp_(n - 1), typ_(n - 1)),
            () => ListConcat(exp_(n - 1), exp_(n - 1), typ_(n - 1)),
            () => UnOp(Bool(Not), exp_(n - 1)),
            () => BinOp(Int(Plus), exp_(n - 1), exp_(n - 1)),
            () => BuiltinFun("x"),
            () =>
              Match(
                exp_(n - 1),
                children(rs, () => (pat_(n - 1), exp_(n - 1))),
              ),
            () => TupleExtension(exp_(n - 1), exp_(n - 1)),
            () => Asc(exp_(n - 1), typ_(n - 1)),
            () => Module(children(rs, () => mod_(n - 1))),
            () => ModuleExp(mpat_(n - 1), exp_(n - 1), exp_(n - 1)),
          ],
        ),
      )
    and pat_ = (n): TermBase.pat_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Invalid("x"): TermBase.pat_term,
          [
            () => Invalid("x"),
            () => EmptyHole,
            () => MultiHole(children(rs, () => any_(n - 1))),
            () => Wild,
            () => Atom(Bool(true)),
            () => ListLit(children(rs, () => pat_(n - 1))),
            () => Constructor("x", Some(Some(typ_(n - 1)))),
            () => Cons(pat_(n - 1), pat_(n - 1)),
            () => Var("x"),
            () => Tuple(entries(() => label_(n - 1), () => pat_(n - 1))),
            () => LabelLit("x"),
            () => Parens(pat_(n - 1)),
            () => Projector(projector, pat_(n - 1)),
            () => Ap(pat_(n - 1), pat_(n - 1)),
            () => Asc(pat_(n - 1), typ_(n - 1)),
          ],
        ),
      )
    and typ_ = (n): TermBase.typ_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Atom(Int): TermBase.typ_term,
          [
            () => Unknown(Hole(MultiHole(children(rs, () => any_(n - 1))))),
            () => Atom(Bool),
            () => DrvQuoteTy(Exp),
            () => Var(TyVar.of_written("A")),
            () => List(typ_(n - 1)),
            () => Arrow(typ_(n - 1), typ_(n - 1)),
            () => TypAbs(tpat_(n - 1), typ_(n - 1)),
            () => TypParamAp(typ_(n - 1), typ_(n - 1)),
            () => TypTuple(children(rs, () => typ_(n - 1))),
            () => Deferral,
            () =>
              Sum([
                Variant("A", variant(), Some(typ_(n - 1))),
                BadEntry(typ_(n - 1)),
              ]),
            () => Prod(entries(() => label_(n - 1), () => typ_(n - 1))),
            () => Label("x"),
            () => Parens(typ_(n - 1)),
            () => Projector(projector, typ_(n - 1)),
            () => Rec(tpat_(n - 1), typ_(n - 1)),
            () => Poly(tpat_(n - 1), typ_(n - 1)),
            () => ProofOf(exp_(n - 1)),
            () => ProdProjection(typ_(n - 1), label_(n - 1)),
            () => ProdExtension(typ_(n - 1), typ_(n - 1)),
            () => Sig(children(rs, () => sig_(n - 1))),
            () => Unknown(SynSwitch),
            () => Unknown(Internal),
            () => Unknown(Hole(Invalid("x"))),
            () => Unknown(Hole(EmptyHole)),
          ],
        ),
      )
    and tpat_ = (n): TermBase.tpat_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Invalid("x"): TermBase.tpat_term,
          [
            () => Invalid("x"),
            () => EmptyHole,
            () => MultiHole(children(rs, () => any_(n - 1))),
            () => Var(TyVar.of_written("A")),
            () => Param(tpat_(n - 1), children(rs, () => tpat_(n - 1))),
            () => Tuple(children(rs, () => tpat_(n - 1))),
            () => Parens(tpat_(n - 1)),
          ],
        ),
      )
    and rul_ = (n): TermBase.rul_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Invalid("x"): TermBase.rul_term,
          [
            () => Invalid("x"),
            () => MultiHole(children(rs, () => any_(n - 1))),
            () =>
              Rules(
                exp_(n - 1),
                children(rs, () => (pat_(n - 1), exp_(n - 1))),
              ),
          ],
        ),
      )
    and mod_ = (n): TermBase.mod_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Invalid("x"): TermBase.mod_term,
          [
            () => Invalid("x"),
            () => EmptyHole,
            () => MultiHole(children(rs, () => any_(n - 1))),
            () => ModLet(pat_(n - 1), exp_(n - 1)),
            () => ModType(tpat_(n - 1), typ_(n - 1)),
            () => ModExp(exp_(n - 1)),
            () => ModuleMod(mpat_(n - 1), exp_(n - 1)),
          ],
        ),
      )
    and sig_ = (n): TermBase.sig_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Invalid("x"): TermBase.sig_term,
          [
            () => Invalid("x"),
            () => EmptyHole,
            () => MultiHole(children(rs, () => any_(n - 1))),
            () => SigLet(pat_(n - 1)),
            () => SigType(tpat_(n - 1), typ_(n - 1)),
            () => SigModule(mpat_(n - 1)),
          ],
        ),
      )
    and mpat_ = (n): TermBase.mpat_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Invalid("x"): TermBase.mpat_term,
          [
            () => Invalid("x"),
            () => EmptyHole,
            () => MultiHole(children(rs, () => any_(n - 1))),
            () => Var("x"),
            () => Asc(mpat_(n - 1), typ_(n - 1)),
          ],
        ),
      )
    and label_ = (n): TermBase.label_t =>
      IdTagged.fresh(
        choose(
          rs,
          n,
          Invalid("x"): TermBase.label_term,
          [
            () => Invalid("x"),
            () => EmptyHole,
            () => MultiHole(children(rs, () => any_(n - 1))),
            () => Label("x"),
            () => ExplicitNonlabel,
          ],
        ),
      );

    /* Favour labels below binders, types in patterns and modules in
       filters (#2910). The last two roots exercise the type shortcut
       with just f_any or just f_exp, respectively. */
    let labeled = () =>
      IdTagged.fresh(
        Prod([Labeled(IdTagged.IdTag.fresh(), label_(depth), typ_(1))]): TermBase.typ_term,
      );
    let binder = () =>
      IdTagged.fresh(MultiHole([Typ(labeled())]): TermBase.tpat_term);
    let root: TermBase.any_t =
      switch (Gen.int_bound(15, rs)) {
      | 0 => TPat(IdTagged.fresh(Parens(binder())))
      | 1 =>
        Sig(
          IdTagged.fresh(
            SigModule(IdTagged.fresh(Asc(mpat_(depth), labeled()))),
          ),
        )
      | 2 =>
        Pat(
          IdTagged.fresh(Asc(pat_(depth), typ_(depth)): TermBase.pat_term),
        )
      | 3 =>
        Exp(
          IdTagged.fresh(
            Filter(filter(depth), exp_(depth)): TermBase.exp_term,
          ),
        )
      | 4 =>
        Typ(IdTagged.fresh(Unknown(Hole(MultiHole([Typ(typ_(0))])))))
      | 5 => Typ(IdTagged.fresh(ProofOf(exp_(depth))))
      | _ => any_(depth)
      };
    (root, filter(depth));
  };
};
