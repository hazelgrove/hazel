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

let print_generated = (~settings, e: AST.exp): string =>
  Conversion.Exp.of_menhir_ast(e)
  |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh())
  |> Exp.map_term(~f_exp=strip_error_hole)
  |> ExpToSegment.exp_to_segment(~settings)
  |> Printer.of_segment(~holes="?", ~refractors=[]);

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

/* Programs, as text, in which many bindings share few names: a definition may
   read an outer variable of its own name, and a parameter, a `case` rule or a
   module's member may hide one. They have the forms that bind in different
   ways: plain, annotated, tuple, function (with `fun` or without) and recursive
   `let`s, modules (annotated, nested, and read by their labels), type aliases,
   recursive types with constructors named like modules, and quoted derivation
   terms. All end, as a recursive call is on a smaller number, and most are well
   typed. */
let gen_shadowing: Gen.t(string) = {
  open Gen;
  let sp = Printf.sprintf;
  /* The scope is a list of names, each with what it can be used as. */
  let bind = (added, scope) =>
    added
    @ List.filter(scope, ~f=((_, x)) =>
        !
          List.exists(added, ~f=((_, y)) =>
            String.equal(x, y) || String.is_prefix(x, ~prefix=y ++ ".")
          )
      );
  let named = (use, scope) =>
    List.filter_map(scope, ~f=((use', x)) =>
      Poly.equal(use, use') ? Some(x) : None
    );
  /* The modules, each with the names and the uses of its value members. */
  let modules =
    List.filter_map(_, ~f=((use, m)) =>
      switch (use) {
      | `Module(members) => Some((m, members))
      | `Int
      | `Fun
      | `Itself
      | `Type
      | `Sum
      | `Ctr
      | `Quoted => None
      }
    );
  let is_module = use => !List.is_empty(modules([(use, "")]));
  let typ = scope => oneof_list(["Int", ...named(`Type, scope)]);
  let leaf = scope =>
    oneof_weighted([
      (6, oneof_list(["1", "2", "3", ...named(`Int, scope)])),
      (1, oneof_list(["?", "free", "true"])),
    ]);
  let rec int = (scope, depth) => {
    let smaller = (~added=[], ()) => int(bind(added, scope), depth - 1);
    let x = oneof_list(["x", "y", "f"]);
    let compound = () => [
      (3, map2(sp("(%s + %s)"), smaller(), smaller())),
      (1, map(sp("^^fold(%s)"), smaller())),
      (1, map2(sp("(%s : %s)"), smaller(), typ(scope))),
      (
        1,
        {
          let* x = x;
          let* body = smaller(~added=[(`Int, x)], ());
          let+ arg = smaller();
          sp("(fun %s -> %s)(%s)", x, body, arg);
        },
      ),
      (
        1,
        {
          let* x = x;
          let* body = smaller(~added=[(`Int, x)], ());
          let* scrut = leaf(scope);
          oneof_list([
            sp("case %s | 0 => 1 | %s => %s end", scrut, x, body),
            sp("case [%s] | %s :: _ => %s | [] => 0 end", scrut, x, body),
          ]);
        },
      ),
      (
        3,
        {
          let* (binding, added) = value(scope, depth - 1);
          let+ body = smaller(~added, ());
          sp("(%s in %s)", binding, body);
        },
      ),
    ];
    let calls =
      switch (named(`Fun, scope)) {
      | [] => []
      | fns => [(3, map2(sp("%s(%s)"), oneof_list(fns), leaf(scope)))]
      };
    /* A member that is a number, by its label; through the type ? statics does
       not know of it. */
    let by_label =
      List.concat_map(modules(scope), ~f=((m, members)) =>
        named(`Int, members)
        |> List.map(~f=x => {
             let entry = ((_, y)) =>
               y ++ (String.equal(x, y) ? "=z" : "=_");
             let pattern =
               String.concat(~sep=", ", List.map(members, ~f=entry));
             oneof_list([
               sp("(let (%s) = %s in z)", pattern, m),
               sp("(case (%s : ?) | (%s) => z | _ => 0 end)", m, pattern),
             ]);
           })
      )
      |> List.map(~f=read => (2, read));
    let sums =
      List.map(named(`Ctr, scope), ~f=c =>
        (1, return(sp("(case %s | %s => 1 | _ => 2 end)", c, c)))
      )
      @ List.map(named(`Sum, scope), ~f=t =>
          (1, return(sp("(case (? : %s) | _ => 1 end)", t)))
        );
    let labeled = () => (
      1,
      {
        let* x = oneof_list(["x", "y"]);
        map2(
          (a, b) => sp("(x= %s, y= %s).%s", a, b, x),
          smaller(),
          smaller(),
        );
      },
    );
    depth <= 0
      ? leaf(scope)
      : oneof_weighted(
          [(2, leaf(scope)), labeled(), ...calls]
          @ by_label
          @ sums
          @ compound(),
        );
  }
  /* These give a binding without its `in`, and what it adds to the scope. */
  and value = (scope, depth) => {
    let* (x, y) = oneof_list([("x", "y"), ("y", "x"), ("f", "x")]);
    let* t = typ(scope);
    let* def = int(scope, depth);
    /* In a function, the only calls of it are the one written here. */
    let* in_fun =
      int(bind([(`Int, y)], bind([(`Itself, x)], scope)), depth);
    let* (pat, def) =
      oneof_weighted([
        (2, return((x, def))),
        (1, return((sp("%s : %s", x, t), def))),
        (1, return((sp("(%s, %s)", x, y), sp("(%s, %s)", def, def)))),
        (
          4,
          {
            let* body =
              oneof_list([
                in_fun,
                sp("if %s < 1 then 0 else %s(%s - 1) + %s", y, x, y, in_fun),
              ]);
            oneof_list([
              (x, sp("fun %s -> %s", y, body)),
              (sp("%s : Int -> Int", x), sp("fun %s -> %s", y, body)),
              (sp("%s(%s)", x, y), body),
              (sp("%s(%s : %s): Int", x, y, t), body),
            ]);
          },
        ),
      ]);
    let added =
      String.is_prefix(pat, ~prefix="(")
        ? [(`Int, x), (`Int, y)]
        : String.is_prefix(def, ~prefix="fun")
          || String.is_prefix(pat, ~prefix=x ++ "(")
            ? [(`Fun, x)] : [(`Int, x)];
    return((sp("let %s = %s", pat, def), added));
  };
  let alias = scope => {
    let* t = oneof_list(["T", "U"]);
    let+ def = typ(bind([(`Itself, t)], scope));
    (sp("type %s = %s", t, def), [(`Type, t)]);
  };
  /* A recursive type, and constructors that a module may hide, or that may
     hide one */
  let sum = {
    let* t = oneof_list(["T", "U"]);
    let+ (c, d) = oneof_list([("M", "N"), ("N", "M")]);
    (
      sp("type %s = +%s +%s(%s)", t, c, d, t),
      [(`Sum, t), (`Ctr, c), (`Itself, d)],
    );
  };
  let quoted = scope => {
    let* x = oneof_list(["$x", "$y"]);
    let+ operand = oneof_list(["1", ...named(`Quoted, scope)]);
    (sp("let %s = of_alfa_exp %s + 2 end", x, operand), [(`Quoted, x)]);
  };
  /* Bindings one after the other, and all that they add */
  let rec sequence = (n, one, scope) =>
    n <= 0
      ? return(([], []))
      : {
        let* (first, added) = one(scope);
        let+ (rest, added') = sequence(n - 1, one, bind(added, scope));
        ([first, ...rest], bind(added', added));
      };
  let rec modul = (depth, scope) => {
    let member = scope =>
      oneof_weighted(
        [(3, value(scope, 1)), (1, alias(scope))]
        @ (depth > 0 ? [(1, modul(depth - 1, scope))] : []),
      );
    let* m = oneof_list(["M", "N"]);
    let* n = int_range(1, 3);
    let* (members, added) = sequence(n, member, scope);
    /* A signature has the members that are numbers, functions or types. */
    let signature =
      List.filter_map(added, ~f=((use, x)) =>
        String.mem(x, '.')
          ? None
          : (
            switch (use) {
            | `Int => Some(sp("let %s : Int", x))
            | `Fun => Some(sp("let %s : Int -> Int", x))
            | `Type => Some(sp("type %s = Int", x))
            | `Module(_)
            | `Itself
            | `Sum
            | `Ctr
            | `Quoted => None
            }
          )
      );
    let+ annotation =
      oneof_weighted([
        (3, return("")),
        (
          List.is_empty(signature) ? 0 : 1,
          return(sp(" : { %s }", String.concat(~sep="; ", signature))),
        ),
      ]);
    let values =
      List.filter(added, ~f=((use, x)) =>
        !String.mem(x, '.')
        && !Poly.equal(use, `Type)
        && (String.is_empty(annotation) || !is_module(use))
      );
    (
      sp(
        "module %s%s = { %s }",
        m,
        annotation,
        String.concat(~sep="; ", members),
      ),
      [
        (`Module(values), m),
        ...List.map(added, ~f=((use, x)) => (use, m ++ "." ++ x)),
      ],
    );
  };
  let hiding = scope => {
    let* (first, added) = sum;
    let+ (second, added') = modul(0, bind(added, scope));
    (first ++ " in " ++ second, bind(added', added));
  };
  let top = scope =>
    oneof_weighted([
      (4, value(scope, 2)),
      (3, modul(1, scope)),
      (1, alias(scope)),
      (1, sum),
      (2, hiding(scope)),
      (1, quoted(scope)),
    ]);
  let* n = int_range(1, 4);
  let* (bindings, scope) = sequence(n, top, []);
  let* result = int(scope, 2);
  let one_or_none = oneofs =>
    list_size(int_range(0, 1), oneof_list(oneofs));
  let* quotes =
    one_or_none(["1", ...named(`Quoted, scope)])
    |> map(List.map(~f=sp("of_alfa_exp %s end")));
  let+ results =
    switch (List.map(modules(scope), ~f=fst)) {
    | [] => return([])
    | names => one_or_none(names)
    };
  String.concat(List.map(bindings, ~f=b => b ++ " in "))
  ++ sp("(%s)", String.concat(~sep=", ", [result, ...results @ quotes]));
};

/* The core grammar also has terms that cannot be printed or parsed. For
   structural laws, extend the full generators with these and with roots of
   every sort. Choose a builder before drawing its children, so the depth
   bound costs nothing for branches we don't take. */
module Terms = {
  let choose = (st, forms) => Gen.oneof_list(forms, st, ());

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
    AST.gen_pat_sized(~minimal_idents=false, 4, st)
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
    let ascribed = () => MPat.fresh(Asc(mp(), product()));
    let item = () =>
      Mod.fresh(
        pick([
          () => (Invalid("!"): Mod.term),
          () => EmptyHole,
          () => MultiHole(pieces()),
          () => ModLet(p(), e()),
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
          () => SigType(binder(), t()),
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
          () => ProofOf(e()),
          () => Rec(tp(), t()),
          () => Poly(binder(), t()),
          () => TypAbs(binder(), t()),
          () => Sig([signature()]),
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
          () => ProofObject(e()),
          () => Test(e()),
          () => TyAlias(binder(), t(), e()),
          () => TypFun(binder(), e(), None),
          () => ModuleExp(ascribed(), e(), e()),
          () => DrvQuote(drv(2, st), Jdmt),
          () => Constructor("A", Some(Some(t()))),
          () => Projector(projector, e()),
          () => Dot(e(), label()),
          () => Closure(Environment.of_list([("x", e())]), e()),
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
      () => Label(label()),
      () => Drv(drv(2, st)),
      () => Any(),
    ]);
  };
};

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

/* The text of a program for the evaluator, over several lines: names are bound,
   and it ends, as no function calls itself. Definitions, also inside
   definitions, functions and modules, casts to and from `?`, and what leaves
   out a part (`if`, `case`, `&&`). With `stuck` also what never gets a value:
   holes, unbound names, divisions by zero and a cast that fails. Every
   expression is an Int. */
let gen_program = (~stuck: bool): Gen.t(string) => {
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
        let typ = Gen.oneof_list(["", " : ?", " : Int"], rs);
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
    exp([], Gen.int_range(4, 12, rs));
  };
};
