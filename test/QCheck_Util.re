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
let editable_segment = exp =>
  exp
  |> ExpToSegment.exp_to_segment(
       ~ctx=ExpToSegment.in_scope_everywhere,
       ~settings=ExpToSegment.Settings.editable(~inline=true),
       _,
     );

let show_core_exp = exp =>
  editable_segment(exp) |> Printer.of_segment(~holes="?", _);

/* A dynamic error hole is stripped before printing, but the parenthesizer,
   which strips it, does not go into modules, and the printer raises on one it
   finds there. So strip them here, everywhere. */
let rec strip_error_hole = (continue, e: Exp.t): Exp.t =>
  switch (e.term) {
  | DynamicErrorHole(inner, _) => strip_error_hole(continue, inner)
  /* Every other form is kept, with the stripping done inside it: also right
     for a form added later. */
  | _ => continue(e)
  };

/* Two readings of one text, up to parentheses and projectors. Nothing was
   printed in between, so this is stricter than `same_term`, which takes any
   two type holes, constructor types or function names to be equal. */
let same_reading: (Exp.t, Exp.t) => bool =
  Equality.(
    equality({
      ...syntactic_settings,
      ignore_parens: true,
      ignore_projectors: true,
    })
  ).
    exp;

/* Strip forms that Menhir intentionally leaves to the editor's parser
   (Invalid tokens in any sort, and `test`/`hint` inside a `hint`), replacing
   them with empty holes. Shared by Test_Menhir and Test_MenhirFuzz. */
let clean_for_menhir = (e: Any.t): Any.t => {
  let no_test =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | Test(_)
          | HintedTest(_) => {
              ...e,
              term: EmptyHole,
            }
          /* no other form has the keyword */
          | _ => continue(e)
          },
      _,
    );
  /* Below, no other form is one Menhir leaves. */
  Any.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Invalid(_) => {
            ...e,
            term: EmptyHole,
          }
        | HintedTest(body, hint) =>
          continue({
            ...e,
            term: HintedTest(body, no_test(hint)),
          })
        | _ => continue(e)
        },
    ~f_pat=
      (continue, p) =>
        switch (p.term) {
        | Invalid(_) => {
            ...p,
            term: EmptyHole,
          }
        | _ => continue(p)
        },
    ~f_typ=
      (continue, t) =>
        switch (Typ.written_term(t)) {
        | Unknown(Hole(Invalid(_))) =>
          Typ.with_term(t, Unknown(Hole(EmptyHole)))
        | _ => continue(t)
        },
    ~f_hyp=
      (continue, h) =>
        switch (h.term) {
        | Invalid(_) => {
            ...h,
            term: EmptyHole,
          }
        | _ => continue(h)
        },
    ~f_label=
      (continue, l) =>
        switch (l.term) {
        | Invalid(_) => {
            ...l,
            term: EmptyHole,
          }
        | _ => continue(l)
        },
    e,
  );
};

let without_reasons_to_give_up = (e: Exp.t): Exp.t =>
  clean_for_menhir(Exp(e)) |> Any.is_exp |> Option.value_exn;

/* Draw the forms the grammar can write. The recursive AST can put
   a parameter after a result annotation. In M:A(x) it belongs to A.
   Keep every parameter and annotation, in the order of appliedMPat. */
let for_printing = (e: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_mpat=
      (continue, mp) => {
        let mp: MPat.t = continue(mp);
        let rec before = (head: MPat.t, attach: MPat.t => MPat.term): MPat.t =>
          switch (head.term) {
          | Asc(inner, t) => {
              ...head,
              term: Asc(before(inner, attach), t),
            }
          /* A head with no outer annotation can take the parameter here. */
          | _ => {
              ...mp,
              term: attach(head),
            }
          };
        switch (mp.term) {
        | Arguments(head, p) => before(head, m => Arguments(m, p))
        | TypeParams(head, t) => before(head, m => TypeParams(m, t))
        /* A bare or ascribed name already has its parameters in order. */
        | _ => mp
        };
      },
    /* A field that is no name keeps its error mark inside a hole.
       The field prints without the mark. */
    ~f_label=
      (continue, l) =>
        switch (l.term) {
        | MultiHole([Exp({ term: DynamicErrorHole(field, _), _ })]) =>
          let field =
            Conversion.Exp.of_core(
              Grammar.map_exp_annotation(_ => false, field),
            );
          let dot =
            Conversion.Exp.of_menhir_ast(AST.Dot(Var("x"), field))
            |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh());
          switch (dot.term) {
          | Dot(_, l) => l
          /* Keep the original label if conversion did not make a dot. */
          | _ => l
          };
        /* Keep the rest of the label syntax, including its holes. */
        | _ => continue(l)
        },
    e,
  );

let generated_segment = (~settings, e: AST.exp): Segment.t =>
  Conversion.Exp.of_menhir_ast(e)
  |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh())
  |> for_printing
  |> Exp.map_term(~f_exp=strip_error_hole)
  |> ExpToSegment.exp_to_segment(
       ~ctx=ExpToSegment.in_scope_everywhere,
       ~settings,
     );

let print_generated = (~settings, e: AST.exp): string =>
  generated_segment(~settings, e)
  |> Printer.of_segment(~holes="?", ~refractors=[]);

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

/* Generators over every Menhir AST constructor; see AST.arb_exp_full for
 * size and fuel. With `loose_rules`, over every sort of term: for properties
 * that neither print nor parse. With `items`, start at a module or signature
 * item in a program of its own. */
let arb_exp_full = (~size=?, ~fuel=?, ~loose_rules=false, ~items=false, ()) => {
  let arb = AST.arb_exp_full(~size?, ~fuel?, ());
  let exps =
    core_exps(
      items ? set_gen(AST.gen_item_exp_full(~size?, ~fuel?, ()), arb) : arb,
    );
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
       ~ctx=ExpToSegment.in_scope_everywhere,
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

/* The Menhir AST cannot put a projector around a type. Let a law draw
   such an annotation (bare or parenthesized) while keeping both of the
   original shrinkers. */
let with_folded_type = (~ratio, types, expressions) =>
  map(
    ~rev=
      (e: Exp.t) =>
        switch (e.term) {
        | Asc(body, ty) =>
          let (wrapped, inner) =
            switch (Typ.written_term(ty)) {
            | Parens(inner) => (true, inner)
            | _ => (false, ty)
            };
          switch (Typ.written_term(inner)) {
          | Projector({ kind: Fold, _ }, typ) => (
              body,
              Some((wrapped, typ)),
            )
          | _ => (e, None)
          };
        /* Any other expression carries no folded-type annotation added here. */
        | _ => (e, None)
        },
    fun
    | (e, None) => e
    | (e, Some((wrapped, ty))) => {
        let folded =
          Typ.fresh(
            Projector(
              {
                kind: Fold,
                model: "",
              },
              ty,
            ),
          );
        Exp.fresh(Asc(e, wrapped ? Typ.fresh(Parens(folded)) : folded));
      },
    pair(expressions, option(~ratio, pair(bool, types))),
  )
  |> set_print(show_core_exp);

let arb_typ_full = (~size=?, ~fuel=?, ()) =>
  core_typs(AST.arb_typ_full(~size?, ~fuel?, ()));

/* The sized draws for binding laws can force repeated identifiers. */
let sized = (~minimal_idents, arb: arbitrary('a)) =>
  minimal_idents ? set_gen(AST.with_minimal_names(arb.gen), arb) : arb;
let arb_exp = (~minimal_idents, size) =>
  sized(~minimal_idents, arb_exp_full(~size, ~fuel=2, ()));
let arb_typ = (~minimal_idents, size) =>
  sized(~minimal_idents, arb_typ_full(~size, ~fuel=2, ()));

/* The core grammar also has terms that cannot be printed or parsed. For
   structural laws, extend the full generators with these and with roots of
   every sort. Choose a builder before drawing its children, so the depth
   bound costs nothing for branches we don't take. */
module Terms = {
  let choose = (st, forms) => Gen.oneof_list(forms, st, ());

  /* A path to a free variable under binders. In ShadowPair the reference
     uses the second binder even when both names coincide. The other arm
     of a case shadows the variable being replaced. */
  type scope =
    | Fun
    | Fix
    | Let
    | PairLet
    | ShadowPair
    | Left
    | Right;
  let scopes = n =>
    Gen.list_size(
      Gen.int_range(1, n),
      Gen.oneof_list([Fun, Fix, Let, PairLet, ShadowPair, Left, Right]),
    );

  let under_scopes = (layers, ~binder, ~leaf) => {
    let var = x => Drv.Exp.fresh(Var(x));
    let pat = x => Drv.Pat.fresh(Var(x));
    let wrap = ((i, layer), body) => {
      let y = binder(2 * i);
      let p = pat(y);
      let body = Drv.Exp.fresh(Pair(var(y), body));
      let case = (l, a, r, b) =>
        Drv.Exp.fresh(
          Case(
            var(leaf),
            Drv.Pat.fresh(InjL(l)),
            a,
            Drv.Pat.fresh(InjR(r)),
            b,
          ),
        );
      switch (layer) {
      | Fun => Drv.Exp.fresh(Fun(p, body))
      | Fix => Drv.Exp.fresh(Fix(p, body))
      | Let => Drv.Exp.fresh(Let(p, var(leaf), body))
      | PairLet =>
        Drv.Exp.fresh(
          Let(Drv.Pat.fresh(Pair(p, pat("w"))), var(leaf), body),
        )
      | ShadowPair =>
        let first = pat(binder(2 * i + 1));
        Drv.Exp.fresh(
          Let(Drv.Pat.fresh(Pair(first, p)), var(leaf), body),
        );
      | Left => case(p, body, pat("x"), var("x"))
      | Right => case(pat("x"), var("x"), p, body)
      };
    };
    List.fold_right(
      List.mapi(layers, ~f=(i, layer) => (i, layer)),
      ~init=var(leaf),
      ~f=wrap,
    );
  };

  /* Derivations have their own grammar, inside quotes and broken terms. */
  let rec drv = (depth, st): Drv.Any.t => {
    open DrvGrammar;
    let pick = forms => choose(st, forms);
    let hole = () =>
      depth <= 0
        ? EmptyHole
        : pick([
            () => AbbrNotVar,
            () => AbbrNotFound,
            () => AbbrNotDrvTerm,
            () => Invalid("!"),
            () => EmptyHole,
            /* As in the core grammar, every callback can be needed
               inside a broken piece, even in a type pattern. */
            () =>
              MultiHole([
                drv(depth - 1, st),
                Exp(Drv.Exp.fresh(True)),
                Pat(Drv.Pat.fresh(Var("x"))),
                Typ(Drv.Typ.fresh(Num)),
                TPat(Drv.TPat.fresh(Var("a"))),
              ]),
          ]);
    let tp = () =>
      Drv.TPat.fresh(
        pick([() => Var("a"), () => Quote("x"), () => Hole(hole())]),
      );
    let rec typ = n => {
      let t = () => typ(n - 1);
      Drv.Typ.fresh(
        n <= 0
          ? Num
          : pick([
              () => (Hole(hole()): Drv.Typ.term),
              () => Quote("x"),
              () => Var("a"),
              () => Parens(t()),
              () => Num,
              () => Bool,
              () => Unit,
              () => Arrow(t(), t()),
              () => Prod(t(), t()),
              () => Sum(t(), t()),
              () => Rec(tp(), t()),
              () => TypHole,
            ]),
      );
    };
    let t = () => typ(depth);
    let rec pat = n => {
      let p = () => pat(n - 1);
      Drv.Pat.fresh(
        n <= 0
          ? Var("x")
          : pick([
              () => (Hole(hole()): Drv.Pat.term),
              () => Quote("x"),
              () => Var("x"),
              () => Parens(p()),
              () => Cast(p(), t()),
              () => InjL(p()),
              () => InjR(p()),
              () => Pair(p(), p()),
            ]),
      );
    };
    let p = () => pat(depth);
    let rec exp = n => {
      let e = () => exp(n - 1);
      Drv.Exp.fresh(
        n <= 0
          ? True
          : pick([
              () => (Hole(hole()): Drv.Exp.term),
              () => Quote("x"),
              () => Var("x"),
              () => Parens(e()),
              () => Tuple([e(), e()]),
              () => Val(e()),
              () => Eval(e(), e()),
              () => Entail(e(), e()),
              () => Consistent(t(), t()),
              () => MatchedArrow(t(), t()),
              () => MatchedProd(t(), t()),
              () => MatchedSum(t(), t()),
              () => Ctx([e()]),
              () => Cons(e(), e()),
              () => Concat(e(), e()),
              () => Type(t()),
              () => HasType(e(), t()),
              () => Syn(e(), t()),
              () => Ana(e(), t()),
              () => And(e(), e()),
              () => Or(e(), e()),
              () => Impl(e(), e()),
              () => Truth,
              () => Falsity,
              () => NumLit(Bigint.one),
              () => Neg(e()),
              () => BinOp(Plus, e(), e()),
              () => True,
              () => False,
              () => If(e(), e(), e()),
              () => Let(p(), e(), e()),
              () => Fix(p(), e()),
              () => Fun(p(), e()),
              () => Ap(e(), e()),
              () => Pair(e(), e()),
              () => Triv,
              () => PrjL(e()),
              () => PrjR(e()),
              () => InjL(e()),
              () => InjR(e()),
              () => Case(e(), p(), e(), p(), e()),
              () =>
                under_scopes(scopes(n, st), ~binder=_ => "y", ~leaf="x")
                |> Drv.Exp.term_of,
              () => Roll(e()),
              () => Unroll(e()),
              () => ExpHole,
            ]),
      );
    };
    pick([
      () =>
        Exp(pick([() => exp(depth), () => Drv.Exp.fresh(Hole(hole()))])),
      () => Pat(p()),
      () => Typ(t()),
      () => TPat(tp()),
    ]);
  };

  let surface_exp = arb_exp_full(~fuel=2, ~size=5, ()).gen;
  let surface_typ = arb_typ_full(~fuel=2, ~size=5, ()).gen;
  let surface_pat = st =>
    AST.gen_pat_full(~fuel=2, ~size=5, (), st)
    |> Conversion.Pat.of_menhir_ast
    |> Grammar.map_pat_annotation(_ => IdTagged.IdTag.fresh());

  let rec any = (depth, st): Any.t => {
    open Grammar;
    let pick = forms => choose(st, forms);
    /* An unfinished operand can carry every sort through its parent.
       A labeled entry gives even a shallow hole an equals sign. */
    let small = () => {
      let field =
        TupleEntry.labeled("x", Typ.fresh(Unknown(Hole(EmptyHole))));
      [
        Exp(Exp.fresh(EmptyHole)),
        Pat(Pat.fresh(EmptyHole)),
        Typ(Typ.fresh(Prod([field]))),
        TPat(TPat.fresh(EmptyHole)),
        Rul(IdTagged.fresh(Invalid("!"): Rul.term)),
        Mod(Mod.fresh(EmptyHole)),
        Sig(Sig.fresh(EmptyHole)),
        Hyp(Hyp.fresh(EmptyHole)),
        MPat(MPat.fresh(EmptyHole)),
        Label(IdTagged.fresh(EmptyHole: Label.term)),
        Drv(drv(0, st)),
        Any(),
      ];
    };
    let pieces = () =>
      depth <= 0 ? small() : [any(depth - 1, st), any(depth - 1, st)];
    let operand = (surface, hole, fresh) =>
      Stdlib.Random.State.int(st, 4) == 0
        ? fresh(hole(small())) : surface(st);
    let e = () => operand(surface_exp, Exp.hole, Exp.fresh);
    let t = () => operand(surface_typ, Typ.hole, Typ.fresh);
    let p = () => operand(surface_pat, Pat.hole, Pat.fresh);
    let projector: projector_data = {
      kind: Fold,
      model: "",
    };
    let label = (): Label.t =>
      IdTagged.fresh(
        pick([
          () => (Label("a"): Label.term),
          () => ExplicitNonlabel,
          () => EmptyHole,
          () => Invalid("!"),
          () => MultiHole(pieces()),
        ]),
      );
    let entry = v => Labeled(IdTagged.IdTag.fresh(), label(), v);
    let product = () => Typ.fresh(Prod([entry(t())]));
    let tp = () =>
      TPat.fresh(
        pick([
          () => (Invalid("!"): TPat.term),
          () => EmptyHole,
          () => Var(TyVar.of_written("a")),
          () => MultiHole(pieces()),
          () => MultiHole([Typ(product())]),
        ]),
      );
    let binder = () =>
      TPat.fresh(
        pick([
          () => Param(tp(), [tp()]),
          () => Tuple([tp(), tp()]),
          () => Parens(tp()),
        ]),
      );
    let mp = () =>
      MPat.fresh(
        pick([
          () => (Invalid("!"): MPat.term),
          () => EmptyHole,
          () => Var("M"),
          () => MultiHole(pieces()),
        ]),
      );
    let head = () =>
      pick([
        mp,
        () => MPat.fresh(Arguments(mp(), p())),
        () => MPat.fresh(TypeParams(mp(), binder())),
      ]);
    let ascribed = () => MPat.fresh(Asc(head(), product()));
    let hyp = () =>
      Hyp.fresh(
        pick([
          () => (Invalid("!"): Hyp.term),
          () => EmptyHole,
          () => MultiHole(pieces()),
          () => Var("h"),
        ]),
      );
    let item = () =>
      Mod.fresh(
        pick([
          () => (Invalid("!"): Mod.term),
          () => EmptyHole,
          () => MultiHole(pieces()),
          () => ModLet(p(), e()),
          () => ModRenamed([("x'", "x")], p(), e()),
          () => ModVal("x", e()),
          () => ModType(binder(), t()),
          () => ModExp(e()),
          () => ModuleMod(ascribed(), e()),
        ]),
      );
    let signature = () =>
      Sig.fresh(
        pick([
          () => (Invalid("!"): Sig.term),
          () => EmptyHole,
          () => MultiHole(pieces()),
          () => SigLet(p()),
          () => SigType(binder(), Some(t())),
          () => SigType(binder(), None),
          () => SigHole(pieces(), product()),
          () => SigModule(ascribed()),
        ]),
      );
    let rules = (): Rul.t =>
      IdTagged.fresh(
        pick([
          () => (Invalid("!"): Rul.term),
          () => MultiHole(pieces()),
          () => Rules(e(), [(p(), e())]),
        ]),
      );
    let pat = () =>
      Pat.fresh(
        pick([
          () => (MultiHole(pieces()): Pat.term),
          () => Projector(projector, p()),
          () => Asc(p(), t()),
          () => Constructor("A", Some(Some(t()))),
          () => Qualified(e(), label()),
          () => TypeParams(p(), binder()),
          () => Tuple([entry(p())]),
        ]),
      );
    let typ = () =>
      Typ.fresh(
        pick([
          () => Unknown(Hole(MultiHole(pieces()))),
          () => Unknown(Hole(MultiHole([Typ(t())]))),
          () => Unknown(Hole(Invalid("!"))),
          () => Projector(projector, t()),
          () => Unknown(Erased(t())),
          () => Unknown(Internal),
          () => Unknown(SynSwitch),
          () => Rec(tp(), t()),
          () => Poly(binder(), t()),
          () => TypAbs(binder(), t()),
          () => Sig(Open([signature()])),
          () => Sig(Closed(ClosedSig.of_items([signature()]))),
          () =>
            TypeMember({
              up: 0,
              root: TypeRoot("T"),
            }),
          () =>
            TypeMember({
              up: 1,
              root: ValueRoot("M"),
            }),
          () =>
            Path(
              Select(t(), pick([() => TypeStep, () => ModuleStep]), label()),
            ),
          () => Path(Literal(Bool(true))),
          () => Path(Call(t(), t())),
          () => Path(Instantiate(t(), t())),
          () => Path(Narrow(t(), t())),
          () =>
            Sum([
              Variant(
                "A",
                ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
                Some(t()),
              ),
              BadEntry(t()),
            ]),
          () => DrvQuoteTy(Jdmt),
          () =>
            TypParamAp(
              t(),
              Typ.fresh(TypTuple([t(), Typ.fresh(Deferral)])),
            ),
        ]),
      );
    let filter = () => {
      let act: FilterAction.t = (Step, One);
      let kind: TermBase.StepperFilterKind.t =
        pick([
          () =>
            Filter({
              pat: Exp.fresh(Module([item()])),
              act,
            }),
          () =>
            Filter({
              /* Keep a module item on the path through the filter even
                 when the shallow generator draws an ordinary expression. */
              pat:
                depth <= 0
                  ? Exp.fresh(Module([Mod.fresh(ModExp(e()))])) : e(),
              act,
            }),
          () => Residue(0, act),
        ]);
      Exp.fresh(Filter(kind, e()));
    };
    let exp = () =>
      Exp.fresh(
        pick([
          () => (MultiHole(pieces()): Exp.term),
          () => Theorem(hyp(), e(), e()),
          () => Test(e()),
          () => TyAlias(binder(), t(), e()),
          () => TypFun(binder(), e(), None),
          () => ModuleExp(ascribed(), e(), e()),
          () => DrvQuote(drv(2, st), Jdmt),
          () => Constructor("A", Some(Some(t()))),
          () => Projector(projector, e()),
          () => Dot(e(), label()),
          () => Closure(Environment.of_list([("x", e())]), e()),
          () =>
            Closure(
              Environment.extend_fact(Environment.empty, (Id.mk(), e())),
              e(),
            ),
          () => FixF(p(), e(), Some(Environment.of_list([("x", e())]))),
          () =>
            DeferredAp(e(), [entry(Exp.fresh(Deferral(InApNth(1))))]),
          () => Fun(pat(), e(), Some(typ()), None),
        ]),
      );
    pick([
      () => Exp(e()),
      () => Exp(exp()),
      () => Exp(filter()),
      () => Pat(p()),
      () => Pat(pat()),
      () => Typ(t()),
      () => Typ(typ()),
      () => TPat(binder()),
      () => Rul(rules()),
      () => Mod(item()),
      () => Sig(signature()),
      () => MPat(ascribed()),
      () => Hyp(hyp()),
      () => Label(label()),
      () => Drv(drv(2, st)),
      () => Any(),
    ]);
  };
};

/* Types that hold one object in many places, as statics makes them. arb_typ_full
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

let fresh_label_hole = (): Label.t => IdTagged.fresh(EmptyHole: Label.term);

let shared_forms =
    (~label_hole: unit => Label.t): list((Typ.t, Typ.t) => Typ.term) => {
  let labeled = (label: Label.t, ty): TupleEntry.t(Typ.t) =>
    Labeled(IdTagged.IdTag.fresh(), label, ty);
  let var = name => Typ.fresh(Var(TyVar.of_written(name)));
  let binder = (name): TPat.t =>
    IdTagged.fresh(Var(TyVar.of_written(name)): TPat.term);
  let entry = (name, ty) =>
    ConstructorMap.Variant(name, ConstructorMap.empty_variant_ann, ty);
  [
    (a, b) => Prod([Unlabeled(a), Unlabeled(b)]),
    (a, b) =>
      Prod([
        labeled(IdTagged.fresh(Label("a"): Label.term), a),
        labeled(label_hole(), b),
      ]),
    (a, b) => Arrow(a, b),
    (a, b) => TypParamAp(var("F"), Typ.fresh(TypTuple([a, b]))),
    (a, b) =>
      Sum([entry("A", Some(a)), entry("N", None), entry("B", Some(b))]),
    (a, b) => Rec(binder("R"), Typ.fresh(Arrow(a, b))),
    (a, _) => List(a),
    (a, _) => Parens(a),
  ];
};

/* Two label holes are the same unknown only at the same written place, so
   two copies of one type take the same [label_hole]. */
let shared_typ =
    (~label_hole=fresh_label_hole, steps: list(shared_step)): Typ.t => {
  let forms = shared_forms(~label_hole);
  let leaves: list(Typ.t) = [
    Typ.fresh(Atom(Int)),
    Typ.fresh(Unknown(Hole(EmptyHole))),
    Typ.fresh(Var(TyVar.of_written("x"))),
    Typ.fresh(Unknown(Dynamic)),
  ];
  let nth = (made, n) => List.nth_exn(made, n mod List.length(made));
  List.fold(steps, ~init=leaves, ~f=(made, { form, fst, snd }) =>
    [Typ.fresh(nth(forms, form, nth(made, fst), nth(made, snd))), ...made]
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
      int_bound(
        List.length(shared_forms(~label_hole=fresh_label_hole)) - 1,
      ),
      ago,
      ago,
    );
  make(
    ~shrink=Shrink.list,
    ~print=steps => show_core_typ(shared_typ(steps)),
    list_size(int_bound(steps), step),
  );
};

let gen_whitespace = Gen.(array_size(int_bound(24), int_bound(5)));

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
          | 5 => " #(comment)# "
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

/* The text of a program for the evaluator, over several lines: names are bound,
   and it ends, as no function calls itself. Definitions, also inside
   definitions, functions and modules, casts to and from `?`, and what leaves
   out a part (`if`, `case`, `&&`). With `stuck` also what never gets a value:
   holes, unbound names, divisions by zero and a cast that fails. Every
   expression is an Int. */
let gen_program_with_fuel = (~stuck: bool, fuel): Gen.t(string) => {
  let sp = Printf.sprintf;
  rs => {
    let names = ref(0);
    let fresh = prefix => {
      incr(names);
      sp("%s%d", prefix, names^);
    };
    let pick = weighted => Gen.oneof_list_weighted(weighted, rs, ());
    let rec exp = (scope, fuel) => {
      let part = () => exp(scope, fuel / 2);
      let rest = scope => exp(scope, fuel - 1);
      let leaf = () => Gen.oneof_list(["1", "2", ...scope @ scope], rs);
      let never = () => Gen.oneof_list(["?", "nope", "(1 / 0)"], rs);
      let case = () => {
        let x = fresh("x");
        let other = exp([x, ...scope], fuel / 2);
        sp("case %s\n| 0 => %s\n| %s => %s end", part(), part(), x, other);
      };
      let let_ = () => {
        let (binding, bound) = binding(scope, fuel);
        sp("%s in\n%s", binding, rest(bound @ scope));
      };
      let before = () => {
        let forms = ["type T = Int in", "use Int in", "test true end;"];
        let body = rest(scope);
        let prefix = Gen.oneof_list(forms, rs);
        /* A bare semicolon in a module separates members. Keep the test
           and its continuation together even inside a member's body. */
        let text = sp("%s\n%s", prefix, body);
        String.equal(prefix, "test true end;") ? sp("(%s)", text) : text;
      };
      fuel <= 1
        ? pick([(9, leaf), (stuck ? 1 : 0, never)])
        : pick([
            (2, () => sp("(%s) + (%s)", part(), part())),
            (
              1,
              () => sp("if 1 < (%s) then %s else %s", part(), part(), part()),
            ),
            (1, case),
            (8, let_),
            (1, before),
          ]);
    }
    /* `let` or `module` up to its end, and what it binds */
    and binding = (scope, fuel) => {
      let def = () => exp(scope, fuel / 2);
      let value = () => {
        let x = fresh("v");
        let typ =
          Gen.oneof_list(
            ["", " : ?", " : Int", " : " ++ BaseAtom.dynamic_token],
            rs,
          );
        (sp("let %s%s = %s", x, typ, def()), [x]);
      };
      let miscast = () => {
        let x = fresh("v");
        (sp("let %s : Int = false && (1 < (%s))", x, def()), [x]);
      };
      let function_ = () => {
        let (f, x) = (fresh("f"), fresh("x"));
        let body = exp([x, ...scope], fuel / 2);
        (sp("let %s = fun %s -> %s", f, x, body), [f ++ "(2)"]);
      };
      let module_ = () => {
        let m = fresh("M");
        let (item1, bound1) = binding(scope, fuel / 2);
        let (item2, bound2) = binding(bound1 @ scope, fuel / 2);
        (
          sp("module %s = {\n%s;\n%s\n}", m, item1, item2),
          List.map(bound1 @ bound2, ~f=x => m ++ "." ++ x),
        );
      };
      fuel <= 1
        ? value()
        : pick([
            (4, value),
            (stuck ? 1 : 0, miscast),
            (1, function_),
            (2, module_),
          ]);
    };
    exp([], fuel(rs));
  };
};

let gen_program = (~stuck) =>
  gen_program_with_fuel(~stuck, Gen.int_range(4, 12));

/* Multiline blocks for typing. As in TypingOrder's gen_tree, put a
   program in an expression slot. Here each slot starts on a line of
   its own, so the text also gives the expected column at a cut. */
let gen_block = (~depth) => {
  open Gen;
  let nest = ((first, last), body) => [
    first,
    ...List.map(body, ~f=line => "  " ++ line) @ last,
  ];
  let* member = oneof_list(["max", "x", "n"]);
  let* inner =
    oneof_list([
      nest(
        ("type IGrades = {", ["} in 1"]),
        nest(
          ("module Stats : {", ["}"]),
          ["let " ++ member ++ " : Int;", "let min : Int"],
        ),
      ),
      nest(
        ("module M = {", ["} in M"]),
        nest(
          ("module N = {", ["}"]),
          ["let " ++ member ++ " = 1;", "let y = 2"],
        ),
      ),
    ]);
  let frames = [
    ("(", [")"]),
    ("[", ["]"]),
    ("case 1 | _ =>", ["end"]),
    ("let x =", ["in", "x"]),
    ("if true then", ["else", "  2"]),
    ("if", ["then", "  1", "else", "  2"]),
  ];
  let* (inner, last) =
    oneof([
      pure((inner, 3)),
      map(frame => (nest(frame, ["1"]), 1), oneof_list(frames)),
    ]);
  let+ outer = list_size(depth, oneof_list([("fun x ->", []), ...frames]));
  (List.fold_right(outer, ~init=inner, ~f=nest), List.length(outer) + last);
};

/* Surface generators finish every tile. Add an unfinished annotation
   with several tiles, each missing a different part. */
let incomplete_terms = {
  let gen = {
    open Gen;
    let+ n = int_range(2, 5);
    let ids = List.init(n, ~f=_ => Id.mk());
    let incomplete =
      List.mapi(ids, ~f=(i, id) =>
        (
          id,
          {
            IdTagged.IdTag.present: [i],
            prefixes: [],
          },
        )
      );
    let space = Haz3lcore.Secondary.mk_space(Id.mk());
    let ann = IdTagged.IdTag.mk(~incomplete, ids, ([space], []));
    IdTagged.FreshGrammar.Exp.multi_hole(
      ~ann,
      [Exp(Exp.fresh(EmptyHole))],
    );
  };
  make(~print=Exp.show, gen);
};

/* The term with every id replaced by a fresh Id.mk one, as another process
   building it would mint. */
let with_fresh_ids = (e: Exp.t): Exp.t =>
  TermTags.exp(
    ~types=Core.Fn.id,
    (tag: IdTagged.IdTag.t) =>
      IdTagged.IdTag.with_ids(tag, List.map(tag.ids, ~f=_ => Id.mk())),
    e,
  );
