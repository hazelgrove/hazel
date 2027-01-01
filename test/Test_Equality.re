open Alcotest;

open Language;
open IdTagged.FreshGrammar;

/* A module whose single item is `let <p> = 1`. */
let mod_with = p => Exp.module_([Mod.mod_let(p, Exp.int(1))]);
/* The pattern `(l=x)`. */
let label_pat = (l, x) => Pat.tuple_entries([Pat.labeled(l, Pat.var(x))]);

/* Each parse gives its terms new ids. */
let parse = (text: string): TermBase.Exp.t =>
  Haz3lcore.Parser.to_term(~root=Exp, text) |> Option.value_exn;

let tests = (
  "Equality",
  [
    test_case(
      "Alpha renaming uses the value namespace at both ends of a call",
      `Quick,
      () => {
        /* In the type position f(m).T, the application appears
           as TypParamAp until resolution turns it into Path(Call). */
        let resolve =
          Language.Exp.map_term(~f_typ=(_, t) =>
            Language.Typ.resolve_vars(Builtins.ctx_init(None), t)
          );
        let compare = (expected, a, b) => {
          let check_both = (label, read) =>
            check(
              bool,
              label ++ a ++ " and " ++ b,
              expected,
              Equality.semantic.exp(read(a), read(b)),
            );
          check_both("written ", parse);
          check_both("resolved ", text => resolve(parse(text)));
        };
        compare(true, "fun m -> (x:f(m).T)", "fun n -> (x:f(n).T)");
        compare(
          true,
          "module F(M)= (x:f(g(M)).T) in F",
          "module F(N)= (x:f(g(N)).T) in F",
        );
        compare(true, "fun m -> (x:(f((m))).T)", "fun n -> (x:f(n).T)");
        compare(
          true,
          "fun m -> (x:f((a=m, b=m)).T)",
          "fun n -> (x:f((a=n, b=n)).T)",
        );
        compare(
          false,
          "fun m -> (x:f((a=m, b=m)).T)",
          "fun n -> (x:f((a=m, b=m)).T)",
        );
        check(
          bool,
          "resolved parenthesized vs bare tuple call",
          true,
          Equality.semantic.exp(
            resolve(parse("fun m -> (x:f((a=m, b=m)).T)")),
            resolve(parse("fun n -> (x:f(a=n, b=n).T)")),
          ),
        );
        compare(false, "fun m -> (x:f(m).T)", "fun n -> (x:f(m).T)");
        compare(false, "typfun m -> (x:f(m).T)", "typfun n -> (x:f(n).T)");
        compare(
          true,
          "typfun m -> (x:f@<m>(M).T)",
          "typfun n -> (x:f@<n>(M).T)",
        );
        compare(false, "fun m -> (x:f@<m>(M).T)", "fun n -> (x:f@<n>(M).T)");
        compare(
          true,
          "typfun a -> (x:f((M:S(a))).T)",
          "typfun b -> (x:f((M:S(b))).T)",
        );
      },
    ),
    test_case(
      "Semantic: a pattern's `_=` field equals the bare pattern",
      `Quick,
      () => {
        let labeled =
          Pat.tuple_entries([
            Pat.labeled'(Label.explicit_non_label(), Pat.var("x")),
            Unlabeled(Pat.var("y")),
          ]);
        let bare = Pat.tuple([Pat.var("x"), Pat.var("y")]);
        check(
          bool,
          "let (_=x, y) = 1 in x === let (x, y) = 1 in x",
          true,
          Equality.semantic.exp(
            Exp.let_(labeled, Exp.int(1), Exp.var("x")),
            Exp.let_(bare, Exp.int(1), Exp.var("x")),
          ),
        );
        check(
          bool,
          "{ let (_=x, y) = 1 } === { let (x, y) = 1 }",
          true,
          Equality.semantic.exp(mod_with(labeled), mod_with(bare)),
        );
        check(
          bool,
          "syntactic still tells them apart",
          false,
          Equality.syntactic.exp(
            Exp.let_(labeled, Exp.int(1), Exp.var("x")),
            Exp.let_(bare, Exp.int(1), Exp.var("x")),
          ),
        );
      },
    ),
    /* One sum type in both, whose `?` holds the expression `x`: bound by the
       one function, free in the other. */
    test_case(
      "A sum type that mentions a variable is not the same under another binder",
      `Quick,
      () => {
        let mentions_x =
          Language.Typ.fresh(
            Unknown(Hole(MultiHole([Exp(Exp.var("x"))]))),
          );
        let sum =
          Language.Typ.fresh(
            Sum([
              Variant(
                "C",
                ConstructorMap.empty_variant_ann,
                Some(mentions_x),
              ),
            ]),
          );
        let under = x =>
          Exp.fn(Pat.var(x), Exp.asc(Exp.int(1), sum), None, None);
        /* With alpha-equivalence, and what a `?` holds compared. */
        let equality =
          Equality.equality({
            ...Equality.syntactic_settings,
            exp_alpha: true,
          });
        check(
          bool,
          "fun x and fun x",
          true,
          equality.exp(under("x"), under("x")),
        );
        check(
          bool,
          "fun x and fun y",
          false,
          equality.exp(under("x"), under("y")),
        );
      },
    ),
    /* A module item's pattern compares form by form. Each case builds two
       separate terms, so equality cannot come from sharing a value or an id. */
    test_case(
      "A module's labeled let binder equals an identical one",
      `Quick,
      () => {
        let m = () => mod_with(label_pat("a", "x"));
        check(bool, "syntactic", true, Equality.syntactic.exp(m(), m()));
        check(bool, "semantic", true, Equality.semantic.exp(m(), m()));
      },
    ),
    test_case(
      "A module let binder compares labels and names literally",
      `Quick,
      () => {
        let both = (msg, expected, p1, p2) => {
          check(
            bool,
            msg ++ " (syntactic)",
            expected,
            Equality.syntactic.exp(mod_with(p1()), mod_with(p2())),
          );
          check(
            bool,
            msg ++ " (semantic)",
            expected,
            Equality.semantic.exp(mod_with(p1()), mod_with(p2())),
          );
        };
        let nonlabel = () =>
          Pat.tuple_entries([
            Pat.labeled'(Label.explicit_non_label(), Pat.var("x")),
          ]);
        both(
          "(a=x) vs (b=x)",
          false,
          () => label_pat("a", "x"),
          () => label_pat("b", "x"),
        );
        both(
          "(a=x) vs (a=y)",
          false,
          () => label_pat("a", "x"),
          () => label_pat("a", "y"),
        );
        both("_=x vs _=x", true, nonlabel, nonlabel);
        both("_=x vs (a=x)", false, nonlabel, () => label_pat("a", "x"));
        both("hole vs hole", true, Pat.empty_hole, Pat.empty_hole);
      },
    ),
    test_case(
      "A module let binder's invalid tokens and multiholes",
      `Quick,
      () => {
        let eq = (settings: Equality.equality, p1, p2) =>
          settings.exp(mod_with(p1), mod_with(p2));
        check(
          bool,
          "same invalid token, syntactic",
          true,
          eq(Equality.syntactic, Pat.invalid("1x"), Pat.invalid("1x")),
        );
        check(
          bool,
          "different invalid tokens, syntactic",
          false,
          eq(Equality.syntactic, Pat.invalid("1x"), Pat.invalid("2y")),
        );
        check(
          bool,
          "different invalid tokens, semantic (unknown provenance ignored)",
          true,
          eq(Equality.semantic, Pat.invalid("1x"), Pat.invalid("2y")),
        );
        check(
          bool,
          "hole vs invalid, syntactic",
          false,
          eq(Equality.syntactic, Pat.empty_hole(), Pat.invalid("1x")),
        );
        check(
          bool,
          "hole vs invalid, semantic",
          true,
          eq(Equality.semantic, Pat.empty_hole(), Pat.invalid("1x")),
        );
        let mh = n =>
          Pat.multi_hole(List.init(n, ~f=_ => Grammar.Exp(Exp.int(1))));
        check(
          bool,
          "same multihole, syntactic",
          true,
          eq(Equality.syntactic, mh(2), mh(2)),
        );
        check(
          bool,
          "multihole lengths differ, syntactic",
          false,
          eq(Equality.syntactic, mh(1), mh(2)),
        );
        check(
          bool,
          "multihole lengths differ, semantic (unknown provenance ignored)",
          true,
          eq(Equality.semantic, mh(1), mh(2)),
        );
      },
    ),
    test_case(
      "Semantic: the holes that name a fact are all equal",
      `Quick,
      () => {
        let hole: Language.Hyp.term = MultiHole([Pat(Pat.var("x"))]);
        let holes: list(Language.Hyp.term) = [
          EmptyHole,
          Invalid("1x"),
          Invalid("2y"),
          hole,
          MultiHole([Pat(Pat.var("x")), Pat(Pat.var("y"))]),
        ];
        let theorem = h =>
          Language.Exp.fresh(
            Theorem(Language.Hyp.fresh(h), Exp.bool(true), Exp.int(0)),
          );
        List.iteri(holes, ~f=(i, h1) =>
          List.iteri(
            holes,
            ~f=(j, h2) => {
              let equal = (eq, h1, h2) => eq(theorem(h1), theorem(h2));
              check(
                bool,
                "semantic",
                true,
                equal(Equality.semantic.exp, h1, h2),
              );
              check(
                bool,
                "syntactic",
                i == j,
                equal(Equality.syntactic.exp, h1, h2),
              );
            },
          )
        );
        check(
          bool,
          "a hole and a name",
          false,
          Equality.semantic.exp(theorem(EmptyHole), theorem(Var("x"))),
        );
      },
    ),
    test_case(
      "The provenance of a module hole matters only to syntactic equality",
      `Quick,
      () => {
        let pieces: list(TermBase.Any.t) = [
          Hyp(Language.Hyp.fresh(Var("t"))),
        ];
        let item = (x): TermBase.Any.t => Mod(Language.Mod.fresh(x));
        let member = (x): TermBase.Any.t => Sig(Language.Sig.fresh(x));
        let name = (x): TermBase.Any.t => MPat(Language.MPat.fresh(x));
        let check_holes = (full, holes) =>
          List.iteri(
            holes,
            ~f=(i, a) => {
              check(
                bool,
                "not a hole",
                false,
                Equality.semantic.any(a, full),
              );
              List.iteri(
                holes,
                ~f=(j, b) => {
                  check(bool, "semantic", true, Equality.semantic.any(a, b));
                  check(
                    bool,
                    "syntactic",
                    i == j,
                    Equality.syntactic.any(a, b),
                  );
                },
              );
            },
          );
        check_holes(
          item(ModExp(Exp.int(1))),
          [item(EmptyHole), item(Invalid("!")), item(MultiHole(pieces))],
        );
        check_holes(
          member(SigLet(Pat.var("x"))),
          [
            member(EmptyHole),
            member(Invalid("!")),
            member(MultiHole(pieces)),
            member(SigHole(pieces, Typ.int())),
          ],
        );
        check_holes(
          name(Var("M")),
          [name(EmptyHole), name(Invalid("!")), name(MultiHole(pieces))],
        );
      },
    ),
    test_case(
      "A module let binder's projectors",
      `Quick,
      () => {
        let proj = (model, p) =>
          Pat.projector(
            {
              kind: ProjectorKind.Fold,
              model,
            },
            p,
          );
        let eq = (settings: Equality.equality, p1, p2) =>
          settings.exp(mod_with(p1), mod_with(p2));
        check(
          bool,
          "same projector data, syntactic",
          true,
          eq(
            Equality.syntactic,
            proj("m", Pat.var("x")),
            proj("m", Pat.var("x")),
          ),
        );
        check(
          bool,
          "different projector data, syntactic",
          false,
          eq(
            Equality.syntactic,
            proj("m", Pat.var("x")),
            proj("n", Pat.var("x")),
          ),
        );
        check(
          bool,
          "projector vs bare pattern, syntactic",
          false,
          eq(Equality.syntactic, proj("m", Pat.var("x")), Pat.var("x")),
        );
        check(
          bool,
          "projector vs bare pattern, semantic (projectors ignored)",
          true,
          eq(Equality.semantic, proj("m", Pat.var("x")), Pat.var("x")),
        );
        check(
          bool,
          "different projector data, semantic (projectors ignored)",
          true,
          eq(
            Equality.semantic,
            proj("m", Pat.var("x")),
            proj("n", Pat.var("x")),
          ),
        );
        /* fast_equal ignores projectors, here as at `let … in` */
        check(
          bool,
          "projector vs bare pattern, fast_equal",
          true,
          Language.Exp.fast_equal(
            mod_with(proj("m", Pat.var("x"))),
            mod_with(Pat.var("x")),
          ),
        );
      },
    ),
    test_case(
      "A signature's labeled let item compares like a module item",
      `Quick,
      () => {
        let sig_ty = p =>
          Language.Typ.temp(Sig(Open([Language.Sig.temp(SigLet(p))])));
        let eq = (settings: Equality.equality, p1, p2) =>
          settings.typ(sig_ty(p1), sig_ty(p2));
        check(
          bool,
          "(a=x) vs (a=x)",
          true,
          eq(Equality.semantic, label_pat("a", "x"), label_pat("a", "x")),
        );
        check(
          bool,
          "(a=x) vs (b=x)",
          false,
          eq(Equality.semantic, label_pat("a", "x"), label_pat("b", "x")),
        );
      },
    ),
    test_case(
      "A module let binder's ascription is skipped when ascriptions are ignored",
      `Quick,
      () => {
        let asc = () => Pat.asc(Pat.var("x"), Typ.int());
        let bare = () => Pat.var("x");
        check(
          bool,
          "x : Int vs x, ignoring ascriptions",
          true,
          Equality.ignoring_ascriptions.exp(
            mod_with(asc()),
            mod_with(bare()),
          ),
        );
        check(
          bool,
          "x : Int vs x, semantic",
          false,
          Equality.semantic.exp(mod_with(asc()), mod_with(bare())),
        );
      },
    ),
    test_case(
      "A module let binder's constructor argument types compare",
      `Quick,
      () => {
        let c = t => Pat.constructor("C", Some(Some(t())));
        check(
          bool,
          "C : Int vs C : Int",
          true,
          Equality.semantic.exp(
            mod_with(c(Typ.int)),
            mod_with(c(Typ.int)),
          ),
        );
        check(
          bool,
          "C : Int vs C : String",
          false,
          Equality.semantic.exp(
            mod_with(c(Typ.int)),
            mod_with(c(Typ.string)),
          ),
        );
      },
    ),
    test_case(
      "Paths in annotations follow the same binders as values",
      `Quick,
      () => {
        let term = (x, y, root, by_type) => {
          let use = by_type ? "([] : [(" ++ root ++ ").I.T])" : root ++ ".x";
          parse("fun " ++ x ++ " -> fun " ++ y ++ " -> " ++ use);
        };
        let reuse = Equality.syntactic_with_annotations_remembering();
        let pairs = [("a", "b"), ("b", "a"), ("b", "c"), ("a", "a")];
        let names = ["a", "b", "c"];
        /* Parse once on each side so the two terms have independent
           annotations, even when their spellings are identical. */
        let examples = () =>
          List.concat_map(pairs, ~f=((x, y)) =>
            List.map(names, ~f=p =>
              ((x, y, p), term(x, y, p, false), term(x, y, p, true))
            )
          );
        let left = examples();
        let right = examples();
        List.iter(left, ~f=((names, value, ty)) =>
          List.iter(
            right,
            ~f=((other, value', ty')) => {
              check(
                bool,
                "same correspondence",
                Equality.semantic.exp(value, value'),
                Equality.semantic.exp(ty, ty'),
              );
              check(
                bool,
                "evaluation reuse compares the written roots",
                Poly.equal(names, other),
                reuse.exp(ty, ty'),
              );
            },
          )
        );
      },
    ),
    test_case(
      "let alpha equivalence",
      `Quick,
      () => {
        let x1 = Exp.let_(Pat.var("x"), Exp.int(1), Exp.var("x"));
        let x2 = Exp.let_(Pat.var("x'"), Exp.int(1), Exp.var("x'"));
        check(
          bool,
          "let x = 1 in x === let x' = 1 in x'",
          true,
          Equality.semantic.exp(x1, x2),
        );
      },
    ),
    /* An application's head binds nothing, so only its argument can be
       renamed. */
    test_case(
      "pattern heads compare by name",
      `Quick,
      () => {
        let rule = (pat, arg) => Exp.fn(pat, Exp.var(arg), None, None);
        let head = (f, x) => rule(Pat.ap(Pat.var(f), Pat.var(x)), x);
        let check_eq = (name, expected, e1, e2) =>
          check(bool, name, expected, Equality.semantic.exp(e1, e2));
        check_eq("f(x) vs f(y)", true, head("f", "x"), head("f", "y"));
        check_eq("f(x) vs g(x)", false, head("f", "x"), head("g", "x"));
      },
    ),
    test_case(
      "duplicate binder alpha (Ap pat)",
      `Quick,
      () => {
        /* forall C(x, x) -> x  ≈  forall C(x, x') -> x'  (later binder wins) */
        let e1 =
          Exp.forall(
            Pat.ap(
              Pat.constructor("C", None),
              Pat.tuple([Pat.var("x"), Pat.var("x")]),
            ),
            Exp.var("x"),
          );
        let e2 =
          Exp.forall(
            Pat.ap(
              Pat.constructor("C", None),
              Pat.tuple([Pat.var("x"), Pat.var("x'")]),
            ),
            Exp.var("x'"),
          );
        check(
          bool,
          "forall C(x, x) -> x === forall C(x, x') -> x'",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (tuple pat, regression pin: also passes on dev)",
      `Quick,
      () => {
        let e1 =
          Exp.forall(
            Pat.tuple([Pat.var("x"), Pat.var("x")]),
            Exp.var("x"),
          );
        let e2 =
          Exp.forall(
            Pat.tuple([Pat.var("x"), Pat.var("x'")]),
            Exp.var("x'"),
          );
        check(
          bool,
          "forall (x, x) -> x === forall (x, x') -> x'",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (cons pat)",
      `Quick,
      () => {
        let e1 =
          Exp.forall(Pat.cons(Pat.var("x"), Pat.var("x")), Exp.var("x"));
        let e2 =
          Exp.forall(
            Pat.cons(Pat.var("x"), Pat.var("x'")),
            Exp.var("x'"),
          );
        check(
          bool,
          "forall x::x -> x === forall x::x' -> x'",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (cons pat, earlier binder is dead)",
      `Quick,
      () => {
        let e1 =
          Exp.forall(Pat.cons(Pat.var("x"), Pat.var("x")), Exp.var("x"));
        let e2 =
          Exp.forall(Pat.cons(Pat.var("a"), Pat.var("b")), Exp.var("a"));
        check(
          bool,
          "forall x::x -> x =/= forall a::b -> a",
          false,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (cons pat, later binder is live)",
      `Quick,
      () => {
        let e1 =
          Exp.forall(Pat.cons(Pat.var("x"), Pat.var("x")), Exp.var("x"));
        let e2 =
          Exp.forall(Pat.cons(Pat.var("a"), Pat.var("b")), Exp.var("b"));
        check(
          bool,
          "forall x::x -> x === forall a::b -> b",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (nested cons pat, later binder is live)",
      `Quick,
      () => {
        let e1 =
          Exp.forall(
            Pat.cons(Pat.var("x"), Pat.cons(Pat.var("y"), Pat.var("x"))),
            Exp.var("x"),
          );
        let e2 =
          Exp.forall(
            Pat.cons(Pat.var("p"), Pat.cons(Pat.var("q"), Pat.var("r"))),
            Exp.var("r"),
          );
        check(
          bool,
          "forall x::(y::x) -> x === forall p::(q::r) -> r",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (nested cons pat, earlier binder is dead)",
      `Quick,
      () => {
        let e1 =
          Exp.forall(
            Pat.cons(Pat.var("x"), Pat.cons(Pat.var("y"), Pat.var("x"))),
            Exp.var("x"),
          );
        let e2 =
          Exp.forall(
            Pat.cons(Pat.var("p"), Pat.cons(Pat.var("q"), Pat.var("r"))),
            Exp.var("p"),
          );
        check(
          bool,
          "forall x::(y::x) -> x =/= forall p::(q::r) -> p",
          false,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "forall type inequality",
      `Quick,
      () => {
        let forall_string =
          Exp.forall(
            Pat.asc(Pat.var("x"), Typ.string()),
            Exp.bin_op(
              Operators.Poly(Operators.Equals),
              Exp.var("x"),
              Exp.var("x"),
            ),
          );
        let forall_int =
          Exp.forall(
            Pat.asc(Pat.var("x"), Typ.int()),
            Exp.bin_op(
              Operators.Poly(Operators.Equals),
              Exp.var("x"),
              Exp.var("x"),
            ),
          );
        check(
          bool,
          "forall x : String -> x == x !== forall x : Int -> x == x",
          false,
          Equality.semantic.exp(forall_string, forall_int),
        );
      },
    ),
    test_case(
      "module item alpha equivalence (pat bindings are alpha-renamed)",
      `Quick,
      () => {
        let m1 =
          Exp.module_([
            Mod.mod_let(Pat.var("x"), Exp.int(1)),
            Mod.mod_let(Pat.var("y"), Exp.int(2)),
          ]);
        let m2 =
          Exp.module_([
            Mod.mod_let(Pat.var("a"), Exp.int(1)),
            Mod.mod_let(Pat.var("b"), Exp.int(2)),
          ]);
        /* ModLet pattern names become labels, so different names
           means different modules — no alpha-renaming. */
        check(
          bool,
          "{let x=1; let y=2} !== {let a=1; let b=2}",
          false,
          Equality.semantic.exp(m1, m2),
        );
      },
    ),
    test_case(
      "module structural equality",
      `Quick,
      () => {
        let m1 = Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]);
        let m2 = Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]);
        check(
          bool,
          "{let x=1} === {let x=1}",
          true,
          Equality.semantic.exp(m1, m2),
        );
      },
    ),
    test_case(
      "module keyword - MPat uses literal name comparison",
      `Quick,
      () => {
        let e1 =
          Exp.module_exp(
            MPat.var("M"),
            Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
            Exp.dot(Exp.var("M"), Label.label("x")),
          );
        let e2 =
          Exp.module_exp(
            MPat.var("N"),
            Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
            Exp.dot(Exp.var("N"), Label.label("x")),
          );
        /* MPat supports alpha-equivalence: M and N are just binders,
           so module M = ... in M.x === module N = ... in N.x */
        check(
          bool,
          "module M = {let x=1} in M.x === module N = {let x=1} in N.x",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "module keyword structural equality",
      `Quick,
      () => {
        let e1 =
          Exp.module_exp(
            MPat.var("M"),
            Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
            Exp.dot(Exp.var("M"), Label.label("x")),
          );
        let e2 =
          Exp.module_exp(
            MPat.var("M"),
            Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
            Exp.dot(Exp.var("M"), Label.label("x")),
          );
        check(
          bool,
          "module M = {let x=1} in M.x === module M = {let x=1} in M.x",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "an evaluated member compares with its written binder through ignored wrappers",
      `Quick,
      () => {
        let value = Language.Mod.fresh(ModVal("x", Exp.int(1)));
        let both = (eq: Equality.equality, expected, literal) => {
          check(bool, "value first", expected, eq.mod_(value, literal));
          check(bool, "value last", expected, eq.mod_(literal, value));
        };
        let bind = p => Mod.mod_let(p, Exp.int(1));
        let x = Pat.var("x");
        let folded =
          Pat.projector(
            {
              kind: ProjectorKind.Fold,
              model: "",
            },
            x,
          );
        List.iter(
          [Pat.parens(x), folded],
          ~f=p => {
            both(Equality.semantic, true, bind(p));
            both(Equality.syntactic, false, bind(p));
          },
        );
        List.iter(
          [
            bind(Pat.asc(x, Typ.int())),
            bind(Pat.parens(Pat.asc(folded, Typ.int()))),
            Mod.module_mod(MPat.asc(MPat.var("x"), Typ.int()), Exp.int(1)),
          ],
          ~f=item => {
            both(Equality.ignoring_ascriptions, true, item);
            both(Equality.semantic, false, item);
          },
        );
        both(Equality.semantic, false, bind(Pat.parens(Pat.var("y"))));
      },
    ),
    test_case(
      "A module function's name is a label and only its arguments can be renamed",
      `Quick,
      () => {
        let short = parse("{ let f(x) = x + 1 }");
        let long = parse("{ let f = fun y -> y + 1 }");
        check(
          bool,
          "binder",
          true,
          Equality.semantic.exp(short, parse("{ let f(y) = y + 1 }")),
        );
        check(bool, "function", true, Equality.semantic.exp(short, long));
        check(bool, "syntax", false, Equality.syntactic.exp(short, long));
        let value =
          Exp.module_([
            {
              ...Mod.mod_exp(Exp.var("f")),
              term: ModVal("f", parse("fun y -> y + 1")),
            },
          ]);
        check(
          bool,
          "evaluated",
          true,
          Equality.ignoring_ascriptions.exp(short, value),
        );
        check(
          bool,
          "written",
          true,
          Equality.ignoring_ascriptions.exp(value, short),
        );
        check(
          bool,
          "label",
          false,
          Equality.semantic.exp(short, parse("{ let g(x) = x + 1 }")),
        );
        check(
          list(string),
          "argument bound",
          [],
          Language.Exp.free_vars(short),
        );
        check(
          list(string),
          "argument free later",
          ["x"],
          Language.Exp.free_vars(
            parse("{ let f(x)(y) = x + y; let t = f(x) }"),
          ),
        );
      },
    ),
    test_case(
      "an evaluated module binding is alpha-equivalent to its literal binding, either side",
      `Quick,
      () => {
        let literal =
          Exp.fn(
            Pat.var("y"),
            Exp.module_([Mod.mod_let(Pat.var("x"), Exp.var("y"))]),
            None,
            None,
          );
        let evaluated =
          Exp.fn(
            Pat.var("z"),
            Exp.module_([
              {
                ...Mod.mod_exp(Exp.var("z")),
                term: ModVal("x", Exp.var("z")),
              },
            ]),
            None,
            None,
          );
        check(
          bool,
          "fun y -> {let x = y} === fun z -> {x = z}",
          true,
          Equality.semantic.exp(literal, evaluated),
        );
        check(
          bool,
          "fun z -> {x = z} === fun y -> {let x = y}",
          true,
          Equality.semantic.exp(evaluated, literal),
        );
      },
    ),
    test_case(
      "module let with a labeled pattern equals itself",
      `Quick,
      () => {
        let labeled =
          Exp.module_([
            Mod.mod_let(
              Pat.tuple_entries([Pat.labeled("a", Pat.var("x"))]),
              Exp.tuple_entries([Exp.labeled("a", Exp.int(1))]),
            ),
          ]);
        check(
          bool,
          "{let (a=x) = (a=1)} === {let (a=x) = (a=1)}",
          true,
          Language.Exp.fast_equal(labeled, labeled),
        );
      },
    ),
    test_case(
      "annotation-aware equality across sorts (Exp, Pat, Typ, Mod, Sig, Any, Drv)",
      `Quick,
      () => {
        let parse_completed = (src: string): Language.Exp.t =>
          switch (Haz3lcore.Parser.to_segment(src, ~root=Exp)) {
          | Some(seg) =>
            let result =
              Haz3lcore.CanonicalCompletion.complete_segment_deep(
                ~sort=Sort.Exp,
                seg,
              );
            let masks =
              Haz3lcore.CanonicalCompletion.masks_of_records(
                result.shard_records,
              );
            Haz3lcore.MakeTerm.go_impl(~masks, result.completed_seg).term;
          | None => Alcotest.fail("parse failed: " ++ src)
          };

        let has_masks = (any: Language.Any.t): bool =>
          !
            Util.Id.Map.is_empty(
              Haz3lcore.ExpToSegment.collect_shard_masks(any),
            );

        let check_completion_gate
            :
                'a.
                (
                  ~label: string,
                  ~blind_eq: ('a, 'a) => bool,
                  ~aware_eq: ('a, 'a) => bool,
                  ~to_any: 'a => Language.Any.t,
                  ~incomplete_1: 'a,
                  ~incomplete_2: 'a,
                  ~completed: 'a
                ) =>
                unit
               =
            (
              ~label,
              ~blind_eq,
              ~aware_eq,
              ~to_any,
              ~incomplete_1,
              ~incomplete_2,
              ~completed,
            ) => {
          check(
            bool,
            label ++ ": incomplete carries a mask",
            true,
            has_masks(to_any(incomplete_1)),
          );
          check(
            bool,
            label ++ ": completed has no mask",
            false,
            has_masks(to_any(completed)),
          );
          check(
            bool,
            label ++ ": annotation-blind fast_equal misses completion",
            true,
            blind_eq(incomplete_1, completed),
          );
          check(
            bool,
            label ++ ": annotation-aware equality detects completion",
            false,
            aware_eq(incomplete_1, completed),
          );
          check(
            bool,
            label ++ ": unchanged incomplete term still compares equal",
            true,
            aware_eq(incomplete_1, incomplete_2),
          );
          check(
            bool,
            label ++ ": unchanged completed term still compares equal",
            true,
            aware_eq(completed, completed),
          );
          let saved = Util.Calc.Calculated(incomplete_1);
          check(
            bool,
            label ++ ": Calc.set reuses unchanged term",
            false,
            Util.Calc.is_new(
              Util.Calc.set(~eq=aware_eq, incomplete_2, saved),
            ),
          );
          check(
            bool,
            label ++ ": Calc.set invalidates on tile completion",
            true,
            Util.Calc.is_new(Util.Calc.set(~eq=aware_eq, completed, saved)),
          );
        };

        let first_typ = (e: Language.Exp.t): Language.Typ.t => {
          let found = ref(None);
          let _ =
            Language.Exp.map_term(
              ~f_typ=
                (continue, t) => {
                  if (Option.is_none(found^)) {
                    found := Some(t);
                  };
                  continue(t);
                },
              e,
            );
          Option.value_exn(found^);
        };
        let first_mod = (e: Language.Exp.t): Language.Mod.t => {
          let found = ref(None);
          let _ =
            Language.Exp.map_term(
              ~f_mod=
                (continue, m) => {
                  if (Option.is_none(found^)) {
                    found := Some(m);
                  };
                  continue(m);
                },
              e,
            );
          Option.value_exn(found^);
        };
        let first_sig = (e: Language.Exp.t): Language.Sig.t => {
          let found = ref(None);
          let _ =
            Language.Exp.map_term(
              ~f_sig=
                (continue, s) => {
                  if (Option.is_none(found^)) {
                    found := Some(s);
                  };
                  continue(s);
                },
              e,
            );
          Option.value_exn(found^);
        };

        /* Exp: completing `)` in `Water(5` and `(5` */
        check_completion_gate(
          ~label="Exp (Water(5 -> Water(5))",
          ~blind_eq=Language.Exp.fast_equal,
          ~aware_eq=Language.Equality.syntactic_with_annotations.exp,
          ~to_any=e => Exp(e),
          ~incomplete_1=parse_completed("Water(5"),
          ~incomplete_2=parse_completed("Water(5"),
          ~completed=parse_completed("Water(5)"),
        );
        check_completion_gate(
          ~label="Exp ((5 -> (5))",
          ~blind_eq=Language.Exp.fast_equal,
          ~aware_eq=Language.Equality.syntactic_with_annotations.exp,
          ~to_any=e => Exp(e),
          ~incomplete_1=parse_completed("(5"),
          ~incomplete_2=parse_completed("(5"),
          ~completed=parse_completed("(5)"),
        );

        /* Pat: completing `)` in `Water(x` (exact InductionCase pipeline)
           and `]` in `[x` */
        let pat_ap_inc1 = ProofHacks.exp_to_pat(parse_completed("Water(x"));
        let pat_ap_inc2 = ProofHacks.exp_to_pat(parse_completed("Water(x"));
        let pat_ap_done = ProofHacks.exp_to_pat(parse_completed("Water(x)"));
        check_completion_gate(
          ~label="Pat (Water(x -> Water(x))",
          ~blind_eq=Language.Pat.fast_equal,
          ~aware_eq=Language.Pat.fast_equal_with_annotations,
          ~to_any=p => Pat(p),
          ~incomplete_1=pat_ap_inc1,
          ~incomplete_2=pat_ap_inc2,
          ~completed=pat_ap_done,
        );
        let pat_list_inc1 = ProofHacks.exp_to_pat(parse_completed("[x"));
        let pat_list_inc2 = ProofHacks.exp_to_pat(parse_completed("[x"));
        let pat_list_done = ProofHacks.exp_to_pat(parse_completed("[x]"));
        check_completion_gate(
          ~label="Pat ([x -> [x])",
          ~blind_eq=Language.Pat.fast_equal,
          ~aware_eq=Language.Pat.fast_equal_with_annotations,
          ~to_any=p => Pat(p),
          ~incomplete_1=pat_list_inc1,
          ~incomplete_2=pat_list_inc2,
          ~completed=pat_list_done,
        );

        /* Typ: completing `]` in `[Int` and `)` in `(Int` (InductionStep gate;
           Typ.fast_equal has ignore_parens:true so `(Int` tests parens masks too) */
        let typ_list_inc1 = first_typ(parse_completed("1 : [Int"));
        let typ_list_inc2 = first_typ(parse_completed("1 : [Int"));
        let typ_list_done = first_typ(parse_completed("1 : [Int]"));
        check_completion_gate(
          ~label="Typ ([Int -> [Int])",
          ~blind_eq=Language.Typ.fast_equal,
          ~aware_eq=Language.Typ.fast_equal_with_annotations,
          ~to_any=t => Typ(t),
          ~incomplete_1=typ_list_inc1,
          ~incomplete_2=typ_list_inc2,
          ~completed=typ_list_done,
        );
        let typ_paren_inc1 = first_typ(parse_completed("1 : (Int"));
        let typ_paren_inc2 = first_typ(parse_completed("1 : (Int"));
        let typ_paren_done = first_typ(parse_completed("1 : (Int)"));
        check_completion_gate(
          ~label="Typ ((Int -> (Int))",
          ~blind_eq=Language.Typ.fast_equal,
          ~aware_eq=Language.Typ.fast_equal_with_annotations,
          ~to_any=t => Typ(t),
          ~incomplete_1=typ_paren_inc1,
          ~incomplete_2=typ_paren_inc2,
          ~completed=typ_paren_done,
        );

        /* Mod: completing `]` in `{ let x = [1 }` */
        let mod_inc1 = first_mod(parse_completed("{ let x = [1 }"));
        let mod_inc2 = first_mod(parse_completed("{ let x = [1 }"));
        let mod_done = first_mod(parse_completed("{ let x = [1] }"));
        check_completion_gate(
          ~label="Mod ({ let x = [1 } -> { let x = [1] })",
          ~blind_eq=Language.Mod.fast_equal,
          ~aware_eq=Language.Mod.fast_equal_with_annotations,
          ~to_any=m => Mod(m),
          ~incomplete_1=mod_inc1,
          ~incomplete_2=mod_inc2,
          ~completed=mod_done,
        );

        /* Sig: completing `]` in `module M : { let x : [Int } = ...` */
        let sig_inc1 =
          first_sig(
            parse_completed(
              "module M : { let x : [Int } = { let x = [] } in M",
            ),
          );
        let sig_inc2 =
          first_sig(
            parse_completed(
              "module M : { let x : [Int } = { let x = [] } in M",
            ),
          );
        let sig_done =
          first_sig(
            parse_completed(
              "module M : { let x : [Int] } = { let x = [] } in M",
            ),
          );
        check_completion_gate(
          ~label="Sig (let x : [Int -> let x : [Int])",
          ~blind_eq=Language.Equality.syntactic.sig_,
          ~aware_eq=Language.Equality.syntactic_with_annotations.sig_,
          ~to_any=s => Sig(s),
          ~incomplete_1=sig_inc1,
          ~incomplete_2=sig_inc2,
          ~completed=sig_done,
        );

        /* the head of a type definition, which is compared apart from other
           type patterns: of an alias, and in a module and a signature */
        let head_mask: Language.IdTagged.IdTag.incomplete_mask = {
          present: [0],
          prefixes: [],
        };
        let with_open_head =
          Language.Exp.map_term(~f_tpat=(continue, tp) =>
            switch (tp.term) {
            | Param(_) =>
              let id = Language.TPat.rep_id(tp);
              {
                ...tp,
                annotation: {
                  ...tp.annotation,
                  incomplete: [(id, head_mask)],
                },
              };
            | _ => continue(tp)
            }
          );
        List.iter(
          [
            "type T(a) = [a] in 1",
            "{ type T(a) = [a] }",
            "module M : { type T(a) = [a] } = { type T(a) = [a] } in 1",
          ],
          ~f=src =>
          check_completion_gate(
            ~label="Head of a definition: " ++ src,
            ~blind_eq=Language.Exp.fast_equal,
            ~aware_eq=Language.Equality.syntactic_with_annotations.exp,
            ~to_any=e => Exp(e),
            ~incomplete_1=with_open_head(parse_completed(src)),
            ~incomplete_2=with_open_head(parse_completed(src)),
            ~completed=parse_completed(src),
          )
        );

        /* Any: generic entry point */
        check(
          bool,
          "Any: detects Pat mask completion",
          false,
          Language.Any.fast_equal_with_annotations(
            Pat(pat_ap_inc1),
            Pat(pat_ap_done),
          ),
        );
        check(
          bool,
          "Any: unchanged Pat still equal",
          true,
          Language.Any.fast_equal_with_annotations(
            Pat(pat_ap_inc1),
            Pat(pat_ap_inc2),
          ),
        );

        /* Drv.Exp: derivation sort mask completion */
        let drv_mask: IdTagged.IdTag.incomplete_mask = {
          present: [0],
          prefixes: [],
        };
        let mk_drv = (~incomplete): Drv.Exp.t => {
          let inner: Drv.Exp.term = Var("x");
          let term: Drv.Exp.term = Parens(Drv.Exp.fresh(inner));
          IdTagged.mk(
            ~incomplete,
            [Util.Id.mk()],
            IdTagged.IdTag.empty_secondary,
            term,
          );
        };
        let drv_inc1 = mk_drv(~incomplete=[(Util.Id.mk(), drv_mask)]);
        let drv_inc2 = mk_drv(~incomplete=[(Util.Id.mk(), drv_mask)]);
        let drv_done = mk_drv(~incomplete=[]);
        check(
          bool,
          "Drv.Exp: annotation-blind eq misses completion",
          true,
          Drv.Exp.eq(~skip_hole=false, drv_inc1, drv_done),
        );
        check(
          bool,
          "Drv.Exp: eq_with_annotations detects completion",
          false,
          Drv.Exp.eq_with_annotations(~skip_hole=false, drv_inc1, drv_done),
        );
        check(
          bool,
          "Drv.Exp: unchanged incomplete term still compares equal",
          true,
          Drv.Exp.eq_with_annotations(~skip_hole=false, drv_inc1, drv_inc2),
        );
      },
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=60,
      ~count=300,
      "the syntactic equality sees the annotations that a trace lists",
      QCheck.(
        triple(
          QCheck_Util.arb_exp_full(),
          nat_small,
          make(Gen.oneof_list([`Lexeme, `Mask, `Leading_plus])),
        )
      ),
      ((e, n, mark)) => {
        let e =
          switch (mark) {
          | `Lexeme
          | `Mask => e
          /* few expressions have a sum type of their own */
          | `Leading_plus =>
            let variant = name =>
              Language.ConstructorMap.Variant(
                name,
                Language.ConstructorMap.empty_variant_ann,
                None,
              );
            Exp.ty_alias(
              TPat.var("S"),
              Typ.sum([variant("A"), variant("B")]),
              e,
            );
          };
        let marked = (t: IdTagged.t(_)): IdTagged.t(_) => {
          let ids = t.annotation.ids;
          {
            ...t,
            annotation:
              switch (mark) {
              | `Lexeme => {
                  ...t.annotation,
                  lexeme: Some("marked"),
                }
              | `Mask => {
                  ...t.annotation,
                  incomplete: [
                    (
                      List.hd_exn(ids),
                      {
                        present: [0],
                        prefixes: [],
                      },
                    ),
                  ],
                }
              /* more ids than variants, or one */
              | `Leading_plus => {
                  ...t.annotation,
                  ids:
                    List.length(ids) > 1
                      ? [List.hd_exn(ids)]
                      : ids @ List.init(30, ~f=_ => Util.Id.mk()),
                }
              },
          };
        };
        /* [e] afresh, with the mark on the node that is n-th of those that
           can have it */
        let copy = (~at) => {
          let count = ref(0);
          let go = (~can, continue, t: IdTagged.t(_)) => {
            let here = can && Option.equal(Int.equal, at, Some(count^));
            if (can) {
              incr(count);
            };
            let t: IdTagged.t(_) = continue(t);
            here ? marked(t) : t;
          };
          let any_node =
            switch (mark) {
            | `Lexeme
            | `Mask => true
            | `Leading_plus => false
            };
          let f = (continue, t) => go(~can=any_node, continue, t);
          let f_typ = (continue, t: IdTagged.t(Language.Typ.term)) =>
            go(
              ~can=
                switch (t.term) {
                | Sum([_, _, ..._]) => true
                /* a sum of one variant always has the plus */
                | _ => any_node
                },
              continue,
              t,
            );
          let e =
            Language.Exp.map_term(
              ~f_exp=f,
              ~f_pat=f,
              ~f_typ=Language.Grammar.map_written(f_typ),
              ~f_tpat=f,
              ~f_rul=f,
              ~f_mod=f,
              ~f_sig=f,
              ~f_mpat=f,
              ~f_label=f,
              e,
            );
          (e, count^);
        };
        let (plain, count) = copy(~at=None);
        let at = n mod max(1, count);
        let (marked, _) = copy(~at=Some(at));
        let eq = Equality.syntactic_with_annotations.exp;
        let by_trace = Equality.(with_annotations(syntactic)).exp;
        /* not every mark is kept: a sum's constructor has no node */
        eq(e, plain)
        && Bool.equal(eq(e, marked), by_trace(e, marked))
        && (!Poly.equal(mark, `Lexeme) || at > 0 || !eq(e, marked));
      },
    )
  @ [
    test_case(
      "A multihole's parts are compared in a type variable and in rules",
      `Quick,
      () => {
        let one = (~lexeme=?, n): Any.t => {
          let e = Exp.int(n);
          Exp({
            ...e,
            annotation: {
              ...e.annotation,
              lexeme,
            },
          });
        };
        let typ_fun = x =>
          Exp.typ_fun(TPat.multi_hole([x]), Exp.int(0), None);
        let rules = (x): Any.t =>
          Rul(IdTagged.fresh(MultiHole([x]): TermBase.Rul.term));
        let check_eq = (name, expected, eq, make) =>
          check(
            pair(bool, pair(bool, bool)),
            name,
            expected,
            (
              eq(make(one(1)), make(one(1))),
              (
                eq(make(one(1)), make(one(2))),
                eq(make(one(1)), make(one(~lexeme="01", 1))),
              ),
            ),
          );
        /* the same, another number, another lexeme */
        let (plain, look) = (
          (true, (false, true)),
          (true, (false, false)),
        );
        Equality.(
          {
            check_eq("type variable", plain, syntactic.exp, typ_fun);
            check_eq("rules", plain, syntactic.any, rules);
            check_eq("look", look, syntactic_with_annotations.exp, typ_fun);
            check_eq("look", look, syntactic_with_annotations.any, rules);
          }
        );
      },
    ),
    test_case(
      "f() and f(()) differ in their annotations",
      `Quick,
      () => {
        let ap = src =>
          Haz3lcore.Parser.to_segment(src, ~root=Exp)
          |> Option.value_exn
          |> Haz3lcore.MakeTerm.go
          |> (r => r.term);
        let eq = Equality.syntactic_with_annotations.exp;
        check(bool, "the same", true, eq(ap("f()"), ap("f()")));
        check(bool, "another", false, eq(ap("f()"), ap("f(())")));
      },
    ),
    test_case(
      "Changing a theorem name hole changes its spelling",
      `Quick,
      () => {
        let a = parse("theorem ? = true in 1");
        let b = parse("theorem ?? = true in 1");
        check(bool, "same terms", true, Equality.syntactic.exp(a, b));
        check(
          bool,
          "different annotations",
          false,
          Equality.syntactic_with_annotations_remembering().exp(a, b),
        );
      },
    ),
    test_case(
      "Semantic equality ignores how an unknown label was written",
      `Quick,
      () => {
        let entry = l => Typ.prod_entries([Typ.labeled'(l, Typ.int())]);
        let hole = () => entry(Label.empty_hole());
        let invalid = () => entry(Label.invalid("1x"));
        check(
          bool,
          "semantic",
          true,
          Equality.semantic.typ(hole(), invalid()),
        );
        check(
          bool,
          "syntactic",
          false,
          Equality.syntactic.typ(hole(), invalid()),
        );
      },
    ),
    test_case(
      "Floats compare by bits, with every NaN alike",
      `Quick,
      () => {
        let eq = (x, y) =>
          Equality.semantic.exp(Exp.float(x), Exp.float(y));
        let syntactic_eq = (x, y) =>
          Equality.syntactic.exp(Exp.float(x), Exp.float(y));
        check(bool, "semantic: 0.0 is not -0.0", false, eq(0.0, -0.0));
        check(
          bool,
          "syntactic: 0.0 is not -0.0",
          false,
          syntactic_eq(0.0, -0.0),
        );
        check(bool, "semantic: nan is nan", true, eq(Float.nan, Float.nan));
        check(
          bool,
          "syntactic: nan is nan",
          true,
          syntactic_eq(Float.nan, Float.nan),
        );
        /* Native code keeps a NaN's payload; js_of_ocaml has one NaN. */
        let other_nan = Int64.float_of_bits(0x7FF0000000000001L);
        check(
          bool,
          "a NaN with another payload is a NaN",
          true,
          Float.is_nan(other_nan),
        );
        check(
          bool,
          "a NaN with another payload is nan",
          true,
          Util.FloatUtil.same(other_nan, Float.nan),
        );
      },
    ),
    test_case(
      "Syntactic: a sum's entries compare in order, every one of them",
      `Quick,
      () =>
      List.iter(
        [
          ("A + B", "B + A"),
          ("A + A", "+ A"),
          /* Only the first entry of a constructor has a meaning. */
          ("A + A(Int)", "A + A(String)"),
          ("A + B + ?", "A + ? + B"),
        ],
        ~f=((a, b)) => {
          let sum = text => parse("1 : (" ++ text ++ ")");
          let equal = (eq: Equality.equality, a, b) =>
            eq.exp(sum(a), sum(b));
          let vs = a ++ " vs " ++ b;
          check(bool, a, true, equal(Equality.syntactic, a, a));
          check(bool, vs, false, equal(Equality.syntactic, a, b));
          check(
            bool,
            vs ++ " (semantic)",
            true,
            equal(Equality.semantic, a, b),
          );
        },
      )
    ),
    test_case(
      "A malformed type pattern compares its pieces, not only their count",
      `Quick,
      () => {
        let b = "type A B = Int in 1";
        let c = "type A C = Int in 1";
        check(
          bool,
          "two parses of the same text are equal",
          true,
          Equality.syntactic.exp(parse(b), parse(b)),
        );
        check(
          bool,
          "type A B vs type A C (syntactic)",
          false,
          Equality.syntactic.exp(parse(b), parse(c)),
        );
        /* Semantic equality matches all holes, so these two as well; the
           incremental cache compares syntactically. */
      },
    ),
    test_case(
      "A renamed piece of a malformed type pattern changes the elaboration",
      `Quick,
      () => {
        /* The incremental cache compares elaborations, by the comparison that
           remembers. A type alias is gone from its elaboration; these forms
           keep their type pattern. */
        let elaborated = text =>
          snd(
            Statics.mk(
              CoreSettings.on,
              Builtins.ctx_init(Some(Int)),
              parse(text),
            ),
          );
        let same = (a, b) =>
          Equality.syntactic_with_annotations_remembering().exp(
            elaborated(a),
            elaborated(b),
          );
        List.iter(
          ~f=
            ((b, c)) => {
              check(bool, b ++ " twice", true, same(b, b));
              check(bool, b ++ " vs " ++ c, false, same(b, c));
            },
          [
            ("typfun A B -> 1", "typfun A C -> 1"),
            (
              "fun x : (poly A B -> Int) -> 1",
              "fun x : (poly A C -> Int) -> 1",
            ),
          ],
        );
      },
    ),
    test_case(
      "A malformed rule compares its pieces, not only their count",
      `Quick,
      () => {
        /* The parser builds no malformed rule, so make one directly. */
        let rule = n => Rul.rul_hole([Grammar.Exp(Exp.int(n))]);
        check(
          bool,
          "the same piece",
          true,
          Equality.syntactic.rul(rule(1), rule(1)),
        );
        check(
          bool,
          "another piece",
          false,
          Equality.syntactic.rul(rule(1), rule(2)),
        );
      },
    ),
    /* `type T(a) = t in e`: the parameters scope over `t` alone, and `T` over
       `t` and `e`. */
    test_case(
      "type aliases are equal up to renaming their binders",
      `Quick,
      () => {
        let parse = src =>
          switch (Haz3lcore.Parser.to_term(src, ~root=Exp)) {
          | Some(e) => e
          | None => fail("Failed to parse: " ++ src)
          };
        let same = (expected, src1, src2) => {
          let (e1, e2) = (parse(src1), parse(src2));
          let name = src1 ++ "  vs  " ++ src2;
          check(bool, name, expected, Equality.semantic.exp(e1, e2));
          check(
            bool,
            name ++ " (swapped)",
            expected,
            Equality.semantic.exp(e2, e1),
          );
        };
        same(true, "type T(a) = a in 0", "type T(b) = b in 0");
        same(
          true,
          "type T(a, b) = (a, b) in 0",
          "type T(b, a) = (b, a) in 0",
        );
        same(
          false,
          "type T(a, b) = (a, b) in 0",
          "type T(a, b) = (b, a) in 0",
        );
        same(
          true,
          "type T(a) = + N + C(a, T(a)) in 0",
          "type S(b) = + N + C(b, S(b)) in 0",
        );
        same(true, "type T = + A(T) in 0", "type S = + A(S) in 0");
        /* The parameter against an outer type of the other's name. */
        same(
          false,
          "typfun a -> type T(a) = a in 0",
          "typfun a -> type T(b) = a in 0",
        );
        same(
          false,
          "typfun a -> type T(b) = a in 0",
          "typfun a -> type T(b) = b in 0",
        );
        /* A parameter is out of scope after the definition. */
        same(
          true,
          "typfun a -> type T(a) = Int in (? : a)",
          "typfun b -> type T(a) = Int in (? : b)",
        );
      },
    ),
    test_case(
      "a type member's name is its label, and its parameters are binders",
      `Quick,
      () => {
        let parse = src =>
          switch (Haz3lcore.Parser.to_term(src, ~root=Exp)) {
          | Some(e) => e
          | None => fail("Failed to parse: " ++ src)
          };
        let same = (expected, src1, src2) =>
          check(
            bool,
            src1 ++ "  vs  " ++ src2,
            expected,
            Equality.semantic.exp(parse(src1), parse(src2)),
          );
        same(true, "{ type T(a) = a }", "{ type T(b) = b }");
        same(false, "{ type T = Int }", "{ type S = Int }");
        same(
          true,
          "(? : { type T(a) = a; let x : T(Int) })",
          "(? : { type T(b) = b; let x : T(Int) })",
        );
        /* The member, not the outer alias, is what later items name. */
        same(
          true,
          "type T = Int in { type T = Bool; let x : T = true }",
          "type S = Int in { type T = Bool; let x : T = true }",
        );
        same(
          true,
          "type T = Int in (? : { type T = Bool; let x : T })",
          "type S = Int in (? : { type T = Bool; let x : T })",
        );
      },
    ),
    test_case("Two parses of one derivation quote are equal", `Quick, () =>
      List.iter(
        [
          "of_alfa_exp 12345678901 end",
          "of_prop A /\\ B end",
          "of_alfa_exp 1 + ? end",
          "of_alfa_typ rec A -> A end",
          "of_alfa_typ rec ? -> Num end",
          "of_alfa_exp (1 + 2 end",
        ],
        ~f=text => {
          let (a, b) = (parse(text), parse(text));
          check(
            bool,
            text ++ " (syntactic)",
            true,
            Equality.syntactic.exp(a, b),
          );
          check(
            bool,
            text ++ " (semantic)",
            true,
            Equality.semantic.exp(a, b),
          );
          check(
            bool,
            text ++ " (with annotations)",
            true,
            Equality.syntactic_with_annotations.exp(a, b),
          );
        },
      )
    ),
    test_case(
      "The names that a derivation term quotes are renamed with their binder",
      `Quick,
      () => {
        let f = (x, y) =>
          parse(
            Printf.sprintf("fun $%s -> (of_alfa_exp $%s + $z end)", x, y),
          );
        List.iter(
          [
            (f("x", "x"), f("y", "y"), true),
            (f("x", "x"), f("y", "x"), false),
            (f("x", "y"), f("y", "y"), false),
            (f("x", "u"), f("y", "u"), true),
          ],
          ~f=((a, b, same)) =>
          check(
            bool,
            QCheck_Util.show_core_exp(a)
            ++ " and "
            ++ QCheck_Util.show_core_exp(b),
            same,
            Equality.semantic.exp(a, b),
          )
        );
      },
    ),
    test_case(
      "Derivation quotes that differ in one place are unequal", `Quick, () =>
      List.iter(
        [
          ("of_alfa_exp 12345678901 end", "of_alfa_exp 12345678902 end"),
          ("of_alfa_exp 1 + 2 end", "of_alfa_exp 1 - 2 end"),
          ("of_prop A /\\ B end", "of_prop A /\\ C end"),
          ("of_alfa_exp 1 + ? end", "of_alfa_exp 1 + 2 end"),
          ("of_alfa_typ rec A -> A end", "of_alfa_typ rec B -> B end"),
        ],
        ~f=((one, other)) => {
          let (a, b) = (parse(one), parse(other));
          let msg = one ++ " vs " ++ other;
          check(
            bool,
            msg ++ " (syntactic)",
            false,
            Equality.syntactic.exp(a, b),
          );
          check(
            bool,
            msg ++ " (semantic)",
            false,
            Equality.semantic.exp(a, b),
          );
        },
      )
    ),
    test_case(
      "A derivation term that is not quoted compares the same way",
      `Quick,
      () => {
        let truth = () => Grammar.Drv(Exp(Drv.Exp.fresh(Truth)));
        let falsity = Grammar.Drv(Exp(Drv.Exp.fresh(Falsity)));
        check(bool, "same", true, Equality.syntactic.any(truth(), truth()));
        check(
          bool,
          "different",
          false,
          Equality.syntactic.any(truth(), falsity),
        );
      },
    ),
    /* A recompute gate must see a change that only the printer can see. */
    test_case(
      "A tile completed inside a derivation quote counts with annotations",
      `Quick,
      () =>
      check(
        bool,
        "with annotations",
        false,
        Equality.syntactic_with_annotations.exp(
          parse("of_alfa_exp (1 + 2 end"),
          parse("of_alfa_exp (1 + 2) end"),
        ),
      )
    ),
    /* Equality stops at a type that is one object on both sides, or that it
       has found equal before (StaticsBase.embedded_typ makes such types). */
    test_case(
      "One type object under binders of other names is not equal",
      `Quick,
      () => {
        open Language.Typ;
        let var = x => fresh(Var(TyVar.of_written(x)));
        let pair = () =>
          fresh(Prod([Unlabeled(var("a")), Unlabeled(var("b"))]));
        let poly = (x, ty) =>
          fresh(Poly(Language.TPat.fresh(Var(TyVar.of_written(x))), ty));
        let (one, copy) = (pair(), pair());
        check(bool, "a copy is equal", true, fast_equal(one, copy));
        let swapped = (msg, ty1, ty2) =>
          check(
            bool,
            msg,
            false,
            fast_equal(
              poly("a", poly("b", ty1)),
              poly("b", poly("a", ty2)),
            ),
          );
        swapped("one object", one, one);
        swapped("a pair found equal before", one, copy);
      },
    ),
    test_case(
      "A type object that holds an expression is not equal under other binders",
      `Quick,
      () => {
        let ty = () =>
          Language.Typ.fresh(
            Prod([
              Unlabeled(
                Language.Typ.fresh(
                  Unknown(Hole(MultiHole([Exp(Exp.var("x"))]))),
                ),
              ),
            ]),
          );
        let (one, copy) = (ty(), ty());
        let settings = {
          ...Equality.syntactic_settings,
          exp_alpha: true,
        };
        let eq = Equality.equality(settings);
        check(bool, "a copy is equal", true, eq.typ(one, copy));
        let fn = (x, ty) =>
          Exp.fn(Pat.var(x), Exp.asc(Exp.int(1), ty), None, None);
        let bound_and_free = (msg, ty1, ty2) =>
          check(bool, msg, false, eq.exp(fn("x", ty1), fn("y", ty2)));
        bound_and_free("one object", one, one);
        bound_and_free("a type found equal before", one, copy);
        let env = n => Some(Environment.of_list([("x", Exp.int(n))]));
        let in_envs = (n1, n2) =>
          Equality.equality({
            ...Equality.syntactic_settings,
            env1: env(n1),
            env2: env(n2),
          }).
            typ(
            one,
            one,
          );
        check(bool, "one object in equal environments", true, in_envs(1, 1));
        check(bool, "one object in two environments", false, in_envs(1, 2));
      },
    ),
    test_case(
      "Moving parentheses invalidates the page's evaluation result", `Quick, () =>
      check(
        bool,
        "same annotation trace, different probe sites",
        false,
        Language.Exp.fast_equal_with_annotations(
          Exp.tuple([Language.Exp.fresh(Parens(Exp.int(1))), Exp.int(2)]),
          Exp.tuple([Exp.int(1), Language.Exp.fresh(Parens(Exp.int(2)))]),
        ),
      )
    ),
    test_case(
      "Annotations of a type that a term holds many times",
      `Quick,
      () => {
        let spelled = (lexeme): Language.Typ.t => {
          let ty = Language.Typ.fresh(Atom(Int));
          Grammar.typ({
            ...Grammar.written(ty),
            annotation: {
              ...Grammar.written(ty).annotation,
              lexeme,
            },
          });
        };
        let pair = lexeme =>
          Language.Typ.fresh(
            Prod([Unlabeled(spelled(lexeme)), Unlabeled(spelled(None))]),
          );
        let (plain, marked) = (pair(None), pair(Some("int")));
        let casts = tys =>
          Exp.tuple(List.map(tys, ~f=ty => Exp.asc(Exp.int(1), ty)));
        let same = (tys1, tys2) =>
          Language.Exp.fast_equal_with_annotations(
            casts(tys1),
            casts(tys2),
          );
        check(
          bool,
          "the same",
          true,
          same([plain, marked], [plain, marked]),
        );
        check(
          bool,
          "a copy",
          true,
          same([plain, marked], [pair(None), pair(Some("int"))]),
        );
        check(
          bool,
          "only the second is marked",
          false,
          same([plain, plain], [plain, marked]),
        );
        check(
          bool,
          "the other one is marked",
          false,
          same([marked, plain], [plain, marked]),
        );
      },
    ),
    test_case(
      "Abstract type parameters in signatures are bound locally and alpha-equivalent",
      `Quick,
      () => {
        let parse_typ = Test_Statics_Prelude.parse_typ;
        let close = ty => TypeDecl.close(Ctx.empty, ty);
        let check_both = (label, expected, a, b) => {
          check(
            bool,
            label ++ " (raw)",
            expected,
            Equality.semantic.typ(parse_typ(a), parse_typ(b)),
          );
          check(
            bool,
            label ++ " (closed)",
            expected,
            Equality.semantic.typ(
              close(parse_typ(a)),
              close(parse_typ(b)),
            ),
          );
        };
        check_both(
          "{ type T(a) } == { type T(b) }",
          true,
          "{ type T(a) }",
          "{ type T(b) }",
        );
        check_both(
          "two copies of { type T(a) }",
          true,
          "{ type T(a) }",
          "{ type T(a) }",
        );
        check_both(
          "{ type T(a, b) } == { type T(c, d) }",
          true,
          "{ type T(a, b) }",
          "{ type T(c, d) }",
        );
        check_both(
          "{ type T(a) } != { type T(a, b) }",
          false,
          "{ type T(a) }",
          "{ type T(a, b) }",
        );
        check_both(
          "{ type T(a) } != { type U(a) }",
          false,
          "{ type T(a) }",
          "{ type U(a) }",
        );
        check_both(
          "poly a -> { type T(a); let x : a } == poly b -> { type T(a); let x : b }",
          true,
          "poly a -> { type T(a); let x : a }",
          "poly b -> { type T(a); let x : b }",
        );
        check_both(
          "poly a -> poly b -> { type T(a); let x : a } != poly b -> poly a -> { type T(a); let x : a }",
          false,
          "poly a -> poly b -> { type T(a); let x : a }",
          "poly b -> poly a -> { type T(a); let x : a }",
        );
        check(
          bool,
          "syntactic equality still distinguishes { type T(a) } and { type T(b) }",
          false,
          Equality.syntactic.typ(
            parse_typ("{ type T(a) }"),
            parse_typ("{ type T(b) }"),
          ),
        );
      },
    ),
  ]
  /* Property law for Equality.semantic.typ vs Compare.types on closed
     hole-free types with parameterized abstract type declarations. */
  @ {
    let compare_equal = (t1, t2) =>
      switch (Compare.types(Equal, Ctx.empty, t1, t2)) {
      | Yes(_) => true
      | No => false
      | Stopped => fail("comparison stopped on a closed signature")
      };
    /* Renaming abstract type parameters leaves a closed hole-free type equal
       to itself under both Equality.semantic.typ and Compare.types. */
    let abstract_param_renaming_preserves_equality = (t, t') =>
      compare_equal(t, t') && Equality.semantic.typ(t, t');
    /* On closed hole-free types with matching signature order and no manifest
       aliases, Equality.semantic.typ agrees with Compare.types(Equal). */
    let semantic_agrees_with_compare = (t1, t2) =>
      Bool.equal(Equality.semantic.typ(t1, t2), compare_equal(t1, t2));
    let fresh_tvar = name =>
      Language.TPat.fresh(Var(TyVar.of_written(name)));
    let param_tpat = (name, params) =>
      switch (params) {
      | [] => fresh_tvar(name)
      | ps =>
        Language.TPat.fresh(
          Param(fresh_tvar(name), List.map(ps, ~f=fresh_tvar)),
        )
      };
    let rename_abstract_params = (names: array(string), ty: Language.Typ.t) => {
      let i = ref(0);
      let next = () => {
        let name = names[i^ mod Array.length(names)];
        incr(i);
        name;
      };
      let rec go_tpat = (tp: Language.TPat.t): Language.TPat.t =>
        switch (tp.term) {
        | Param(head, ps) =>
          Language.TPat.fresh(
            Param(head, List.map(ps, ~f=_ => fresh_tvar(next()))),
          )
        | Nonrec(inner) => Language.TPat.fresh(Nonrec(go_tpat(inner)))
        | Parens(inner) => Language.TPat.fresh(Parens(go_tpat(inner)))
        | Var(_)
        | Tuple(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => tp
        };
      Language.Typ.map_term(
        ~f_sig=
          (continue, item) =>
            switch (item.term) {
            | SigType(tp, None) =>
              Language.Sig.fresh(SigType(go_tpat(tp), None))
            | SigType(_, Some(_))
            | SigLet(_)
            | SigModule(_)
            | SigHole(_)
            | Invalid(_)
            | EmptyHole
            | MultiHole(_) => continue(item)
            },
        ty,
      );
    };
    let gen_closed_sig_pair = {
      open QCheck.Gen;
      let ( let* ) = bind;
      let (let+) = (g, f) => map(f, g);
      let var_pool = ["a", "b", "c", "d"];
      let alt_pool = [|"p", "q", "r", "s"|];
      let base_typ = scope =>
        oneof_list(
          [Typ.int(), Typ.bool(), Typ.string()]
          @ List.map(scope, ~f=v => Typ.var(v)),
        );
      let rec gen_typ = (depth, scope) =>
        if (depth <= 0) {
          base_typ(scope);
        } else {
          oneof([
            base_typ(scope),
            {
              let+ t = gen_typ(depth - 1, scope);
              Typ.list(t);
            },
            {
              let* t1 = gen_typ(depth - 1, scope);
              let+ t2 = gen_typ(depth - 1, scope);
              Typ.arrow(t1, t2);
            },
            {
              let* v = oneof_list(var_pool);
              let+ body = gen_typ(depth - 1, [v, ...scope]);
              Language.Typ.fresh(Poly(fresh_tvar(v), body));
            },
            gen_sig(depth - 1, scope),
          ]);
        }
      and gen_sig = (depth, scope) => {
        let gen_abs = name => {
          let* arity = int_bound(2);
          let+ names = shuffle_list(var_pool);
          let ps = List.take(names, arity);
          Language.Sig.fresh(SigType(param_tpat(name, ps), None));
        };
        let* t_item = gen_abs("T");
        let* extra_abs = bool;
        let* u_items =
          extra_abs
            ? {
              let+ u = gen_abs("U");
              [u];
            }
            : return([]);
        let* x_ty = gen_typ(depth, scope);
        let x_item =
          Language.Sig.fresh(
            SigLet(Language.Pat.fresh(Asc(Pat.var("x"), x_ty))),
          );
        let+ include_sub = depth > 0 ? bool : return(false);
        let items = [t_item, ...u_items] @ [x_item];
        let items =
          include_sub
            ? items
              @ [
                Language.Sig.fresh(
                  SigModule(
                    Language.MPat.fresh(
                      Asc(
                        MPat.var("M"),
                        Language.Typ.fresh(Sig(Open([t_item, x_item]))),
                      ),
                    ),
                  ),
                ),
              ]
            : items;
        Language.Typ.fresh(Sig(Open(items)));
      };
      /* Always wrap in 0..2 outer poly binders so abstract params can collide
         with outer type variables. */
      let* outer_n = int_bound(2);
      let* outer = list_size(return(outer_n), oneof_list(var_pool));
      let* inner = gen_sig(2, outer);
      let wrap = (vs, body) =>
        List.fold_right(vs, ~init=body, ~f=(v, acc) =>
          Language.Typ.fresh(Poly(fresh_tvar(v), acc))
        );
      let t1 = TypeDecl.close(Ctx.empty, wrap(outer, inner));
      let t_renamed =
        TypeDecl.close(Ctx.empty, rename_abstract_params(alt_pool, t1));
      /* Perturb either by keeping renamed params (equal), swapping outer
         polys (often unequal when body uses them), or changing a leaf. */
      let+ mode = int_bound(2);
      let t2 =
        switch (mode, outer) {
        | (1, [a, b]) =>
          TypeDecl.close(
            Ctx.empty,
            rename_abstract_params(alt_pool, wrap([b, a], inner)),
          )
        | (2, _) =>
          let other_sig =
            Language.Typ.fresh(
              Sig(
                Open([
                  Language.Sig.fresh(
                    SigType(param_tpat("T", ["a", "b"]), None),
                  ),
                ]),
              ),
            );
          TypeDecl.close(Ctx.empty, wrap(outer, other_sig));
        | _ => t_renamed
        };
      (t1, t_renamed, t2);
    };
    QuickAndSlow.law(
      ~quick=25,
      ~count=200,
      "Abstract type parameters in closed hole-free types: Equality.semantic.typ agrees with Compare.types",
      QCheck.make(
        ~print=
          ((t1, _, t2)) =>
            Language.Typ.pretty_print(t1)
            ++ "  vs  "
            ++ Language.Typ.pretty_print(t2),
        gen_closed_sig_pair,
      ),
      ((t1, t_renamed, t2)) => {
        if (!abstract_param_renaming_preserves_equality(t1, t_renamed)) {
          Alcotest.fail(
            "abstract_param_renaming_preserves_equality failed on "
            ++ Language.Typ.pretty_print(t1),
          );
        };
        if (!semantic_agrees_with_compare(t1, t2)) {
          Alcotest.fail(
            "semantic_agrees_with_compare failed on "
            ++ Language.Typ.pretty_print(t1)
            ++ " vs "
            ++ Language.Typ.pretty_print(t2),
          );
        };
        true;
      },
    );
  },
);
