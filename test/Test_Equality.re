open Alcotest;

/* Parse a slide the way the editor loads it (FastParse + MakeTerm, so
   projector wrappers are present). None if it needs the typing-parser
   fallback. Each call gives fresh ids. */
let parse_slide =
    (slide: Web.CellEditor.Model.persistent): option(Language.Exp.t) =>
  Haz3lcore.FastParse.of_text(
    ~materialize=Haz3lcore.Triggers.invoked_projector,
    ~collect_refractors=true,
    ~root=Exp,
    String.strip(slide.editor.zipper.backup_text),
  )
  |> Option.map(~f=seg => Haz3lcore.MakeTerm.go(seg).term);

/* Slides FastParse cannot parse. Listed so the corpus cannot shrink
   unnoticed: a slide that stops parsing fails the test below, and one that
   starts parsing should be removed from here. */
let doc_slides_skipped: list(string) = [];

/* Every shipped documentation slide that FastParse can parse, parsed twice
   (so the two copies have different ids), and the names of the slides it
   cannot parse. */
let doc_slide_terms:
  Lazy.t((list((string, Language.Exp.t, Language.Exp.t)), list(string))) =
  lazy(
    snd(Lazy.force(Web.Init.startup).documentation)
    |> List.partition_map(~f=((name, slide)) =>
         switch (parse_slide(slide), parse_slide(slide)) {
         | (Some(e), Some(e')) => First((name, e, e'))
         | (None, _)
         | (_, None) => Second(name)
         }
       )
  );

open Language;

let reflexive_on_doc_slides = (eq_name, eq: (Exp.t, Exp.t) => bool, ()) => {
  let (terms, skipped) = Lazy.force(doc_slide_terms);
  check(bool, "corpus is non-empty", true, !List.is_empty(terms));
  check(
    list(string),
    "slides FastParse cannot parse",
    doc_slides_skipped,
    skipped,
  );
  List.iter(
    ~f=
      ((name, e, e')) => {
        check(
          bool,
          eq_name ++ ".exp(e, e) for slide " ++ name,
          true,
          eq(e, e),
        );
        check(
          bool,
          eq_name ++ ".exp(e, e') for two parses of slide " ++ name,
          true,
          eq(e, e'),
        );
      },
    terms,
  );
};

open IdTagged.FreshGrammar;

/* module M = { let (a=x, b=y) = (a=1, b=2) } in M.x
   (built per call so each copy has its own ids). */
let module_with_labeled_let = () =>
  Exp.module_exp(
    MPat.var("M"),
    Exp.module_([
      Mod.mod_let(
        Pat.tuple([
          Pat.tup_label(Pat.label("a"), Pat.var("x")),
          Pat.tup_label(Pat.label("b"), Pat.var("y")),
        ]),
        Exp.tuple([
          Exp.tup_label(Exp.label("a"), Exp.int(1)),
          Exp.tup_label(Exp.label("b"), Exp.int(2)),
        ]),
      ),
    ]),
    Exp.dot(Exp.var("M"), Exp.label("x")),
  );

/* A module whose single item is `let <p> = 1`. */
let mod_with = p => Exp.module_([Mod.mod_let(p, Exp.int(1))]);
/* The pattern `(l=x)`. */
let label_pat = (l, x) =>
  Pat.tuple([Pat.tup_label(Pat.label(l), Pat.var(x))]);

/* Each parse gives its terms new ids. */
let parse = (text: string): TermBase.Exp.t =>
  Haz3lcore.Parser.to_term(~root=Exp, text) |> Option.value_exn;

let tests = (
  "Equality",
  [
    test_case(
      "Semantic: a pattern's `_=` field equals the bare pattern",
      `Quick,
      () => {
        let labeled =
          Pat.tuple([
            Pat.tup_label(
              Language.Pat.fresh(ExplicitNonlabel),
              Pat.var("x"),
            ),
            Pat.var("y"),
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
          Pat.tuple([
            Pat.tup_label(Pat.explicit_non_label(), Pat.var("x")),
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
          Language.Typ.temp(Sig([Language.Sig.temp(SigLet(p))]));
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
            Exp.dot(Exp.var("M"), Exp.label("x")),
          );
        let e2 =
          Exp.module_exp(
            MPat.var("N"),
            Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
            Exp.dot(Exp.var("N"), Exp.label("x")),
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
            Exp.dot(Exp.var("M"), Exp.label("x")),
          );
        let e2 =
          Exp.module_exp(
            MPat.var("M"),
            Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
            Exp.dot(Exp.var("M"), Exp.label("x")),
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
      "module let with labeled tuple pattern is reflexive",
      `Quick,
      () => {
        let e = module_with_labeled_let();
        check(
          bool,
          "syntactic: e === e",
          true,
          Equality.syntactic.exp(e, e),
        );
        check(bool, "semantic: e === e", true, Equality.semantic.exp(e, e));
        check(
          bool,
          "semantic: e === copy of e",
          true,
          Equality.semantic.exp(e, module_with_labeled_let()),
        );
      },
    ),
    test_case(
      "module items see earlier module let binders (no false negative)",
      `Quick,
      () => {
        /* fun x -> {let x = 2; let y = x} vs fun z -> {let x = 2; let y = x}:
           the inner x refers to the module's own x in both. */
        let f = param =>
          Exp.fn(
            Pat.var(param),
            Exp.module_([
              Mod.mod_let(Pat.var("x"), Exp.int(2)),
              Mod.mod_let(Pat.var("y"), Exp.var("x")),
            ]),
            None,
            None,
          );
        check(
          bool,
          "fun x -> {let x=2; let y=x} === fun z -> {let x=2; let y=x}",
          true,
          Equality.semantic.exp(f("x"), f("z")),
        );
      },
    ),
    test_case(
      "module items see earlier module let binders (no false positive)",
      `Quick,
      () => {
        /* fun x -> {let x = 2; let y = x} vs fun z -> {let x = 2; let y = z}:
           the first y is 2, the second is the argument. */
        let f = (param, use) =>
          Exp.fn(
            Pat.var(param),
            Exp.module_([
              Mod.mod_let(Pat.var("x"), Exp.int(2)),
              Mod.mod_let(Pat.var("y"), Exp.var(use)),
            ]),
            None,
            None,
          );
        check(
          bool,
          "fun x -> {let x=2; let y=x} !== fun z -> {let x=2; let y=z}",
          false,
          Equality.semantic.exp(f("x", "x"), f("z", "z")),
        );
      },
    ),
    test_case(
      "module type and submodule names are compared literally",
      `Quick,
      () => {
        let with_type = name =>
          Exp.module_([Mod.mod_type(TPat.var(name), Typ.int())]);
        check(
          bool,
          "{type T = Int} !== {type U = Int}",
          false,
          Equality.semantic.exp(with_type("T"), with_type("U")),
        );
        let with_submodule = name =>
          Exp.module_([Mod.module_mod(MPat.var(name), Exp.module_([]))]);
        check(
          bool,
          "{module N = {}} !== {module P = {}}",
          false,
          Equality.semantic.exp(with_submodule("N"), with_submodule("P")),
        );
        /* type T = Int; let x : T = 1 under an outer type alias T = Bool:
           T in the let refers to the module's own T. */
        let shadowing = (outer, use) =>
          Exp.ty_alias(
            TPat.var(outer),
            Typ.bool(),
            Exp.module_([
              Mod.mod_type(TPat.var("T"), Typ.int()),
              Mod.mod_let(
                Pat.asc(Pat.var("x"), Typ.var(use)),
                Exp.int(1),
              ),
            ]),
          );
        check(
          bool,
          "type T = Bool in {type T = Int; let x : T = 1} === same with S",
          true,
          Equality.semantic.exp(shadowing("T", "T"), shadowing("S", "T")),
        );
        check(
          bool,
          "type T = Bool in {type T = Int; let x : T = 1} !== outer S with let x : S",
          false,
          Equality.semantic.exp(shadowing("T", "T"), shadowing("S", "S")),
        );
      },
    ),
    test_case(
      "a recursive module type shadows the outer alias in its definition",
      `Quick,
      () => {
        let alias = (outer, use) =>
          Exp.ty_alias(
            TPat.var(outer),
            Typ.int(),
            Exp.module_([
              Mod.mod_type(TPat.var("T"), Typ.list(Typ.var(use))),
            ]),
          );
        check(
          bool,
          "recursive T differs from a reference to outer U",
          false,
          Equality.semantic.exp(alias("T", "T"), alias("U", "U")),
        );
        check(
          bool,
          "recursive T is independent of the outer alias",
          true,
          Equality.semantic.exp(alias("T", "T"), alias("U", "T")),
        );
      },
    ),
    test_case(
      "module funlet parameters bind in the function body",
      `Quick,
      () => {
        let member = (outer, name, arg, use) =>
          Exp.fn(
            Pat.var(outer),
            Exp.module_([
              Mod.mod_let(
                Pat.ap(Pat.var(name), Pat.var(arg)),
                Exp.var(use),
              ),
            ]),
            None,
            None,
          );
        let left = member("a", "f", "a", "a");
        let renamed = member("b", "f", "c", "c");
        check(
          bool,
          "f's argument differs from the outer b",
          false,
          Equality.semantic.exp(left, member("b", "f", "a", "b")),
        );
        check(
          bool,
          "f's argument shadows the outer a",
          true,
          Equality.semantic.exp(left, member("b", "f", "a", "a")),
        );
        check(
          bool,
          "local arguments may rename",
          true,
          Equality.semantic.exp(left, renamed),
        );
        check(
          bool,
          "syntactic equality keeps argument names",
          false,
          Equality.syntactic.exp(left, member("a", "f", "c", "c")),
        );
        check(
          bool,
          "the exported name stays literal",
          false,
          Equality.semantic.exp(left, member("b", "g", "c", "c")),
        );
      },
    ),
    test_case(
      "module funlet does not leak parameter names to later items",
      `Quick,
      () => {
        let with_funlet = (pat, param, use) =>
          Exp.fn(
            Pat.var(param),
            Exp.module_([
              Mod.mod_let(pat, Exp.int(1)),
              Mod.mod_let(Pat.var("y"), Exp.var(use)),
            ]),
            None,
            None,
          );
        let f_a = () => Pat.ap(Pat.var("f"), Pat.var("a"));
        check(
          bool,
          "fun a -> {let f(a)=1; let y=a} === fun b -> {let f(a)=1; let y=b}",
          true,
          Equality.semantic.exp(
            with_funlet(f_a(), "a", "a"),
            with_funlet(f_a(), "b", "b"),
          ),
        );
        check(
          bool,
          "fun a -> {let f(a)=1; let y=a} !== fun b -> {let f(a)=1; let y=a}",
          false,
          Equality.semantic.exp(
            with_funlet(f_a(), "a", "a"),
            with_funlet(f_a(), "b", "a"),
          ),
        );
        /* Funlet head name IS bound in later module items. */
        check(
          bool,
          "fun f -> {let f(a)=1; let y=f} === fun g -> {let f(a)=1; let y=f}",
          true,
          Equality.semantic.exp(
            with_funlet(f_a(), "f", "f"),
            with_funlet(f_a(), "g", "f"),
          ),
        );
        check(
          bool,
          "fun f -> {let f(a)=1; let y=f} !== fun g -> {let f(a)=1; let y=g}",
          false,
          Equality.semantic.exp(
            with_funlet(f_a(), "f", "f"),
            with_funlet(f_a(), "g", "g"),
          ),
        );
        /* Curried funlet with return-type ascription. */
        let curried = () =>
          Pat.asc(
            Pat.ap(Pat.ap(Pat.var("f"), Pat.var("a")), Pat.var("b")),
            Typ.int(),
          );
        check(
          bool,
          "curried ascribed funlet does not leak param a",
          true,
          Equality.semantic.exp(
            with_funlet(curried(), "a", "a"),
            with_funlet(curried(), "c", "c"),
          ),
        );
        check(
          bool,
          "curried ascribed funlet does not equate bound a with free a",
          false,
          Equality.semantic.exp(
            with_funlet(curried(), "a", "a"),
            with_funlet(curried(), "c", "a"),
          ),
        );
        /* Ascribed vs unascribed funlet under ignoring_ascriptions. */
        check(
          bool,
          "ascribed vs unascribed funlet under ignoring_ascriptions",
          true,
          Equality.ignoring_ascriptions.exp(
            with_funlet(Pat.asc(f_a(), Typ.int()), "a", "a"),
            with_funlet(f_a(), "b", "b"),
          ),
        );
        /* Module lowering can put a signature on the head itself. */
        let ascribed_head = () =>
          Pat.ap(
            Pat.asc(Pat.var("f"), Typ.arrow(Typ.int(), Typ.int())),
            Pat.var("a"),
          );
        check(
          bool,
          "an ascribed head still leaves a local to f",
          true,
          Equality.semantic.exp(
            with_funlet(ascribed_head(), "a", "a"),
            with_funlet(ascribed_head(), "b", "b"),
          ),
        );
        check(
          bool,
          "a remains free after the ascribed f in the second module",
          false,
          Equality.semantic.exp(
            with_funlet(ascribed_head(), "a", "a"),
            with_funlet(ascribed_head(), "b", "a"),
          ),
        );
        /* Constructor pattern `let C(a) = v` still binds `a` in later items. */
        let with_ctor = (param, use) =>
          Exp.fn(
            Pat.var(param),
            Exp.module_([
              Mod.mod_let(
                Pat.ap(Pat.constructor("C", None), Pat.var("a")),
                Exp.var("v"),
              ),
              Mod.mod_let(Pat.var("y"), Exp.var(use)),
            ]),
            None,
            None,
          );
        check(
          bool,
          "fun a -> {let C(a)=v; let y=a} === fun b -> {let C(a)=v; let y=a}",
          true,
          Equality.semantic.exp(with_ctor("a", "a"), with_ctor("b", "a")),
        );
        check(
          bool,
          "fun a -> {let C(a)=v; let y=a} !== fun b -> {let C(a)=v; let y=b}",
          false,
          Equality.semantic.exp(with_ctor("a", "a"), with_ctor("b", "b")),
        );
      },
    ),
    test_case(
      "a funlet's return type and later parameters see its parameters",
      `Quick,
      () => {
        /* {let f(<params>) : proof_of x end = p} */
        let returning = params =>
          Exp.module_([
            Mod.mod_let(
              Pat.asc(
                List.fold_left(params, ~init=Pat.var("f"), ~f=(f, x) =>
                  Pat.ap(f, Pat.var(x))
                ),
                Typ.proof_of(Exp.var("x")),
              ),
              Exp.var("p"),
            ),
          ]);
        check(
          bool,
          "f(x) : proof_of x !== f(y) : proof_of x",
          false,
          Equality.semantic.exp(returning(["x"]), returning(["y"])),
        );
        check(
          bool,
          "f(x)(y) : proof_of x !== f(y)(x) : proof_of x",
          false,
          Equality.semantic.exp(
            returning(["x", "y"]),
            returning(["y", "x"]),
          ),
        );
        let member = (x, use) =>
          Exp.module_([
            Mod.mod_let(
              Pat.asc(
                Pat.ap(
                  Pat.ap(Pat.var("f"), Pat.var(x)),
                  Pat.asc(Pat.var("q"), Typ.proof_of(Exp.var(use))),
                ),
                Typ.proof_of(Exp.var(use)),
              ),
              Exp.var("p"),
            ),
          ]);
        check(
          bool,
          "f(x)(q : proof_of x) : proof_of x === f(y)(q : proof_of y) : proof_of y",
          true,
          Equality.semantic.exp(member("x", "x"), member("y", "y")),
        );
        check(
          bool,
          "a parameter's type tells a parameter from a free variable",
          false,
          Equality.semantic.exp(member("x", "x"), member("y", "x")),
        );
      },
    ),
    test_case(
      "module functions are equal only to functions of the same name",
      `Quick,
      () => {
        let funlet = f => mod_with(Pat.ap(Pat.var(f), Pat.var("a")));
        let plain = f => mod_with(Pat.var(f));
        let eq = Equality.semantic.exp;
        check(bool, "f(a) === f(a)", true, eq(funlet("f"), funlet("f")));
        check(bool, "f(a) !== g(a)", false, eq(funlet("f"), funlet("g")));
        check(bool, "f(a) !== f", false, eq(funlet("f"), plain("f")));
        check(bool, "f !== f(a)", false, eq(plain("f"), funlet("f")));
      },
    ),
    test_case(
      "a let's function shorthand binds its parameters in the definition only",
      `Quick,
      () => {
        /* let <f>(<x>) = <def> in <body> */
        let program = (f, x, def, body) =>
          Exp.let_(Pat.ap(Pat.var(f), Pat.var(x)), def, body);
        let under = (outer, e) => Exp.fn(Pat.var(outer), e, None, None);
        let eq = Equality.semantic.exp;
        check(
          bool,
          "let f(x) = x in f === let g(y) = y in g",
          true,
          eq(
            program("f", "x", Exp.var("x"), Exp.var("f")),
            program("g", "y", Exp.var("y"), Exp.var("g")),
          ),
        );
        check(
          bool,
          "let f(x) = x in f !== let f(y) = x in f",
          false,
          eq(
            program("f", "x", Exp.var("x"), Exp.var("f")),
            program("f", "y", Exp.var("x"), Exp.var("f")),
          ),
        );
        /* fun <outer> -> let f(a) = 1 in <body> */
        let constant = (outer, body) =>
          under(outer, program("f", "a", Exp.int(1), Exp.var(body)));
        check(
          bool,
          "past the let, a is the argument",
          true,
          eq(constant("a", "a"), constant("b", "b")),
        );
        check(
          bool,
          "past the let, the argument !== a free variable",
          false,
          eq(constant("a", "a"), constant("b", "a")),
        );
      },
    ),
    test_case(
      "a definition is a function's shorthand only as Statics reads it",
      `Quick,
      () => {
        /* Around <f>(a) or around f, parentheses and projectors make the
           pattern one that binds a, see [FunctionSugar.detect]. */
        let fold = p =>
          Pat.projector(
            {
              kind: ProjectorKind.Fold,
              model: "m",
            },
            p,
          );
        let f_a = f => Pat.ap(Pat.var(f), Pat.var("a"));
        let int_to_int = Typ.arrow(Typ.int(), Typ.int());
        let not_shorthand = [
          ("(f(a))", Pat.parens(f_a("f"))),
          ("(f)(a)", Pat.ap(Pat.parens(Pat.var("f")), Pat.var("a"))),
          (
            "((f) : Int -> Int)(a)",
            Pat.ap(
              Pat.asc(Pat.parens(Pat.var("f")), int_to_int),
              Pat.var("a"),
            ),
          ),
          ("folded f(a)", fold(f_a("f"))),
          ("folded f, (a)", Pat.ap(fold(Pat.var("f")), Pat.var("a"))),
        ];
        /* fun <outer> -> {let <p> = 1; let y = <use>} */
        let program = (outer, p, use) =>
          Exp.fn(
            Pat.var(outer),
            Exp.module_([
              Mod.mod_let(p, Exp.int(1)),
              Mod.mod_let(Pat.var("y"), Exp.var(use)),
            ]),
            None,
            None,
          );
        let eq = Equality.semantic.exp;
        List.iter(
          not_shorthand,
          ~f=((name, p)) => {
            check(
              bool,
              "fun a -> {let " ++ name ++ " = 1; let y = a}: a is the module's",
              true,
              eq(program("a", p, "a"), program("b", p, "a")),
            );
            check(
              bool,
              "it is not the argument",
              false,
              eq(program("a", p, "a"), program("b", p, "b")),
            );
            check(
              bool,
              name ++ " is not the shorthand f(a)",
              false,
              eq(mod_with(p), mod_with(f_a("f"))),
            );
          },
        );
        /* The finding's own pair. */
        check(
          bool,
          "fun f -> {let (f(a)) = 1; let y = f} === fun g -> {let (f(a)) = 1; let y = g}",
          true,
          eq(
            parse("fun f -> {let (f(a)) = 1; let y = f}"),
            parse("fun g -> {let (f(a)) = 1; let y = g}"),
          ),
        );
        check(
          bool,
          "f in the module is the argument, not a name the pattern binds",
          false,
          eq(
            parse("fun f -> {let (f(a)) = 1; let y = f}"),
            parse("fun g -> {let (f(a)) = 1; let y = f}"),
          ),
        );
        check(
          bool,
          "let (f(a)) = 1 in f !== let (g(a)) = 1 in g",
          false,
          eq(parse("let (f(a)) = 1 in f"), parse("let (g(a)) = 1 in g")),
        );
      },
    ),
    test_case(
      "a module bound by let names its types too",
      `Quick,
      () => {
        /* let <m> = {<item>} in (1 : <use>.T) */
        let t = Mod.mod_type(TPat.var("T"), Typ.int());
        let path = use =>
          Exp.asc(
            Exp.int(1),
            Typ.prod_projection(Typ.var(use), Typ.label("T")),
          );
        let program = (~item=t, m, use) =>
          Exp.let_(Pat.var(m), Exp.module_([item]), path(use));
        let eq = Equality.semantic.exp;
        check(
          bool,
          "let m in m.T === let k in k.T",
          true,
          eq(program("m", "m"), program("k", "k")),
        );
        check(
          bool,
          "let m in m.T !== let k in m.T",
          false,
          eq(program("m", "m"), program("k", "m")),
        );
        let item = Mod.mod_let(Pat.var("a"), Exp.int(1));
        check(
          bool,
          "a module with no types does not bind m in m.T",
          false,
          eq(program(~item, "m", "m"), program(~item, "k", "k")),
        );
        /* type <outer> = Bool in {let n = {type T = Int}; (1 : <use>.T)} */
        let member = (outer, use) =>
          Exp.ty_alias(
            TPat.var(outer),
            Typ.bool(),
            Exp.module_([
              Mod.mod_let(Pat.var("n"), Exp.module_([t])),
              Mod.mod_exp(path(use)),
            ]),
          );
        check(
          bool,
          "in a module, n.T is the member's under an outer n and an outer s",
          true,
          eq(member("n", "n"), member("s", "n")),
        );
        check(
          bool,
          "in a module, the member's n.T !== the outer s.T",
          false,
          eq(member("n", "n"), member("s", "s")),
        );
      },
    ),
    test_case(
      "a submodule's name is also a type name",
      `Quick,
      () => {
        /* type <outer> = Bool in
           {module N = {<item>}; let x : <use>.T = 1} */
        let program =
            (~item=Mod.mod_type(TPat.var("T"), Typ.int()), outer, use) =>
          Exp.ty_alias(
            TPat.var(outer),
            Typ.bool(),
            Exp.module_([
              Mod.module_mod(MPat.var("N"), Exp.module_([item])),
              Mod.mod_let(
                Pat.asc(
                  Pat.var("x"),
                  Typ.prod_projection(Typ.var(use), Typ.label("T")),
                ),
                Exp.int(1),
              ),
            ]),
          );
        check(
          bool,
          "N.T is the submodule's under an outer N and an outer S",
          true,
          Equality.semantic.exp(program("N", "N"), program("S", "N")),
        );
        check(
          bool,
          "the submodule's N.T !== the outer S.T",
          false,
          Equality.semantic.exp(program("N", "N"), program("S", "S")),
        );
        /* A module with no types is not a type name, so N is the alias. */
        let item = Mod.mod_let(Pat.var("a"), Exp.int(1));
        check(
          bool,
          "past a submodule with no types, N.T is the outer one's",
          true,
          Equality.semantic.exp(
            program(~item, "N", "N"),
            program(~item, "S", "S"),
          ),
        );
        /* A submodule that renames another module has its types. */
        let renaming = (outer, use) =>
          Exp.ty_alias(
            TPat.var(outer),
            Typ.bool(),
            Exp.module_([
              Mod.module_mod(
                MPat.var("K"),
                Exp.module_([Mod.mod_type(TPat.var("T"), Typ.int())]),
              ),
              Mod.module_mod(MPat.var("N"), Exp.var("K")),
              Mod.mod_type(
                TPat.var("U"),
                Typ.prod_projection(Typ.var(use), Typ.label("T")),
              ),
            ]),
          );
        check(
          bool,
          "module N = K has K's types",
          true,
          Equality.semantic.exp(renaming("N", "N"), renaming("S", "N")),
        );
        check(
          bool,
          "module N = K hides the outer N",
          false,
          Equality.semantic.exp(renaming("N", "N"), renaming("S", "S")),
        );
      },
    ),
    test_case(
      "a function in a module sees its own name",
      `Quick,
      () => {
        /* fun <outer> -> {let f = <def>} */
        let program = (outer, def) =>
          Exp.fn(
            Pat.var(outer),
            Exp.module_([Mod.mod_let(Pat.var("f"), def)]),
            None,
            None,
          );
        let calls = f =>
          Exp.fn(
            Pat.var("x"),
            Exp.ap(Operators.Forward, Exp.var(f), Exp.var("x")),
            None,
            None,
          );
        check(
          bool,
          "a recursive call !== a call to the argument",
          false,
          Equality.semantic.exp(
            program("f", calls("f")),
            program("g", calls("g")),
          ),
        );
        check(
          bool,
          "a recursive call does not depend on the argument's name",
          true,
          Equality.semantic.exp(
            program("f", calls("f")),
            program("g", calls("f")),
          ),
        );
        /* A definition that is no function is not recursive. */
        check(
          bool,
          "{let f = f} takes f from outside",
          true,
          Equality.semantic.exp(
            program("f", Exp.var("f")),
            program("g", Exp.var("g")),
          ),
        );
        check(
          bool,
          "{let f = f} !== {let f = f} with another f outside",
          false,
          Equality.semantic.exp(
            program("f", Exp.var("f")),
            program("g", Exp.var("f")),
          ),
        );
        /* Several functions bound at once see each other. */
        let pair = (outer, use) =>
          Exp.fn(
            Pat.var(outer),
            Exp.module_([
              Mod.mod_let(
                Pat.tuple([Pat.var("f"), Pat.var("h")]),
                Exp.tuple([calls("h"), Exp.parens(calls(use))]),
              ),
            ]),
            None,
            None,
          );
        check(
          bool,
          "mutual recursion",
          true,
          Equality.semantic.exp(pair("f", "f"), pair("g", "f")),
        );
        check(
          bool,
          "mutual recursion !== a call to the argument",
          false,
          Equality.semantic.exp(pair("f", "f"), pair("g", "g")),
        );
      },
    ),
    test_case(
      "a function defined with let sees its own name",
      `Quick,
      () => {
        let same = (expected, one, other) =>
          check(
            bool,
            one ++ (expected ? " === " : " !== ") ++ other,
            expected,
            Equality.semantic.exp(parse(one), parse(other)),
          );
        same(
          true,
          "let f = fun x -> f(x) in f",
          "let g = fun x -> g(x) in g",
        );
        same(
          true,
          "fun f -> let f = fun x -> f(x) in f",
          "fun g -> let f = fun x -> f(x) in f",
        );
        same(
          false,
          "fun f -> let f = fun x -> f(x) in f",
          "fun g -> let f = fun x -> g(x) in f",
        );
        same(
          true,
          "let (f, h) = (fun x -> h(x), fun x -> f(x)) in f",
          "let (g, k) = (fun x -> k(x), fun x -> g(x)) in g",
        );
        /* A definition that is no function is not recursive. */
        same(true, "fun f -> let f = f in f", "fun g -> let f = g in f");
        same(false, "fun f -> let f = f in f", "fun g -> let f = f in f");
        /* Nor is one bound by a pattern that is not a variable or a tuple
           of them. */
        List.iter(
          ["[f]", "((f, h), k)"],
          ~f=p => {
            let def = f =>
              " = "
              ++ (
                String.equal(p, "[f]")
                  ? "fun x -> " ++ f ++ "(x)"
                  : "(fun x -> " ++ f ++ "(x), fun x -> x, fun x -> x)"
              );
            List.iter(
              [
                f => "let " ++ p ++ def(f) ++ " in 0",
                f => "{let " ++ p ++ def(f) ++ "}",
              ],
              ~f=program => {
                same(
                  true,
                  "fun f -> " ++ program("f"),
                  "fun g -> " ++ program("g"),
                );
                same(
                  false,
                  "fun f -> " ++ program("f"),
                  "fun g -> " ++ program("f"),
                );
              },
            );
          },
        );
      },
    ),
    test_case(
      "whether a module has types is asked of both sides",
      `Quick,
      () => {
        /* Statics gives N the types of an outer type K, though K is the
           local module: m.N.T is Int under K and an error under S. */
        let program = (outer, m) =>
          parse(
            "type "
            ++ outer
            ++ " = (T=Int) in let "
            ++ m
            ++ " = {module K = {}; module N = K} in type U = "
            ++ m
            ++ ".N.T in 1",
          );
        let eq = Equality.semantic.exp;
        let (k, s) = (program("K", "m"), program("S", "n"));
        check(bool, "under K and under S", false, eq(k, s));
        check(bool, "swapped", false, eq(s, k));
        check(bool, "both under K", true, eq(k, program("K", "n")));
      },
    ),
    test_case(
      "a module that renames a local one has types if that one has",
      `Quick,
      () => {
        /* type <outer> = (T=Bool) in
           {module M = {<items>}; let x : <use>.T = 1} */
        let program = (items, outer, use) =>
          parse(
            "type "
            ++ outer
            ++ " = (T=Bool) in {module M = {"
            ++ items
            ++ "}; let x : "
            ++ use
            ++ ".T = 1}",
          );
        let eq = Equality.semantic.exp;
        /* Around both, binders with the local modules' names. */
        let under_k = e =>
          Exp.fn(Pat.tuple([Pat.var("K"), Pat.var("k")]), e, None, None);
        List.iter(
          [
            ("module K = {}; module N = K", false),
            ("let k = 1; module N = k", false),
            ("module K = {type T = Int}; module N = K", true),
          ],
          ~f=((items, has_types)) =>
          List.iter(
            [("", e => e), (" under K", under_k)],
            ~f=((where, around)) => {
              check(
                bool,
                items ++ where ++ ": M.T is the module's",
                has_types,
                eq(
                  around(program(items, "M", "M")),
                  around(program(items, "S", "M")),
                ),
              );
              check(
                bool,
                items ++ where ++ ": M.T is the outer one's",
                !has_types,
                eq(
                  around(program(items, "M", "M")),
                  around(program(items, "S", "S")),
                ),
              );
            },
          )
        );
      },
    ),
    test_case(
      "a module's types do not depend on an ascription that is ignored",
      `Quick,
      () => {
        let check_both = (expected, one, other) => {
          let eq = Equality.ignoring_ascriptions.exp;
          let msg = one ++ " vs " ++ other;
          check(bool, msg, expected, eq(parse(one), parse(other)));
          check(
            bool,
            msg ++ ", swapped",
            expected,
            eq(parse(other), parse(one)),
          );
        };
        let ascribed = "({type T = Int} : ?)";
        let plain = "{type T = Int}";
        let forms = [
          (
            (name, def, use) =>
              "let "
              ++ name
              ++ " = "
              ++ def
              ++ " in type U = "
              ++ use
              ++ ".T in 1",
            "m",
            "n",
          ),
          (
            (name, def, use) =>
              "module "
              ++ name
              ++ " = "
              ++ def
              ++ " in type U = "
              ++ use
              ++ ".T in 1",
            "M",
            "N",
          ),
        ];
        List.iter(
          forms,
          ~f=((program, m, n)) => {
            check_both(true, program(m, ascribed, m), program(n, plain, n));
            check_both(
              true,
              program(m, ascribed, m),
              program(n, ascribed, n),
            );
            check_both(
              false,
              program(m, ascribed, m),
              program(n, plain, m),
            );
          },
        );
        /* The items of a module, whose names are literal. */
        List.iter(
          ["let n", "module N"],
          ~f=item => {
            let name = String.suffix(item, 1);
            let program = (def, outer, use) =>
              "type "
              ++ outer
              ++ " = (T=Bool) in {"
              ++ item
              ++ " = "
              ++ def
              ++ "; type U = "
              ++ use
              ++ ".T}";
            check_both(
              true,
              program(ascribed, name, name),
              program(plain, "S", name),
            );
          },
        );
      },
    ),
    test_case(
      "renaming a module renames its types' paths",
      `Quick,
      () => {
        /* module <m> = {<item>} in (1 : <use>.T) */
        let program = (~item=Mod.mod_type(TPat.var("T"), Typ.int()), m, use) =>
          Exp.module_exp(
            MPat.var(m),
            Exp.module_([item]),
            Exp.asc(
              Exp.int(1),
              Typ.prod_projection(Typ.var(use), Typ.label("T")),
            ),
          );
        check(
          bool,
          "module M in M.T === module K in K.T",
          true,
          Equality.semantic.exp(program("M", "M"), program("K", "K")),
        );
        check(
          bool,
          "module M in M.T !== module K in M.T",
          false,
          Equality.semantic.exp(program("M", "M"), program("K", "M")),
        );
        let item = Mod.mod_let(Pat.var("a"), Exp.int(1));
        check(
          bool,
          "a module with no types does not bind M in M.T",
          false,
          Equality.semantic.exp(
            program(~item, "M", "M"),
            program(~item, "K", "K"),
          ),
        );
      },
    ),
    test_case(
      "signature type names are literal and do not shadow outer types",
      `Quick,
      () => {
        let sig_ = (outer, items): Exp.t =>
          Exp.ty_alias(
            TPat.var(outer),
            Typ.bool(),
            Exp.asc(
              Exp.module_([Mod.mod_let(Pat.var("x"), Exp.bool(true))]),
              IdTagged.fresh(Sig(items): Language.Typ.term),
            ),
          );
        /* Statics and Typ.desugar_sig do not scope SigType over later
           signature items, so `let x : T` resolves to the outer alias. */
        let items = use => [
          Sig.sig_type(TPat.var("T"), Typ.int()),
          Sig.sig_let(Pat.asc(Pat.var("x"), Typ.var(use))),
        ];
        check(
          bool,
          "type T = Bool in (... : {type T = Int; let x : T}) === outer S with let x : S",
          true,
          Equality.semantic.exp(
            sig_("T", items("T")),
            sig_("S", items("S")),
          ),
        );
        check(
          bool,
          "type T = Bool in (... : {type T = Int; let x : T}) !== outer S with let x : T",
          false,
          Equality.semantic.exp(
            sig_("T", items("T")),
            sig_("S", items("T")),
          ),
        );
        check(
          bool,
          "sig {type T = Int} !== sig {type U = Int}",
          false,
          Equality.semantic.exp(
            sig_("T", [Sig.sig_type(TPat.var("T"), Typ.int())]),
            sig_("T", [Sig.sig_type(TPat.var("U"), Typ.int())]),
          ),
        );
        /* SigLet also does not scope over later signature items in Statics. */
        let sig_proof = (param, use) =>
          Exp.fn(
            Pat.var(param),
            Exp.asc(
              Exp.int(1),
              IdTagged.fresh(
                Sig([
                  Sig.sig_let(Pat.asc(Pat.var("x"), Typ.int())),
                  Sig.sig_let(
                    Pat.asc(
                      Pat.var("p"),
                      Typ.proof_of(
                        Exp.bin_op(
                          Operators.Poly(Operators.Equals),
                          Exp.var(use),
                          Exp.int(1),
                        ),
                      ),
                    ),
                  ),
                ]): Language.Typ.term,
              ),
            ),
            None,
            None,
          );
        check(
          bool,
          "SigLet does not shadow outer exp var in later sig items (alpha equiv)",
          true,
          Equality.semantic.exp(sig_proof("x", "x"), sig_proof("y", "y")),
        );
        check(
          bool,
          "SigLet does not shadow outer exp var in later sig items (not equiv)",
          false,
          Equality.semantic.exp(sig_proof("x", "x"), sig_proof("y", "x")),
        );
      },
    ),
    test_case(
      "module let constructor pattern honours ignore_constructor_types",
      `Quick,
      () => {
        let m = t =>
          Exp.module_([
            Mod.mod_let(
              Pat.constructor("A", Some(Some(t))),
              Exp.var("v"),
            ),
          ]);
        check(
          bool,
          "{let A : Int = v} !== {let A : Bool = v} (semantic)",
          false,
          Equality.semantic.exp(m(Typ.int()), m(Typ.bool())),
        );
        check(
          bool,
          "{let A : Int = v} === {let A : Bool = v} ignoring constructor types",
          true,
          Equality.equality({
            ...Equality.semantic_settings,
            ignore_constructor_types: true,
          }).
            exp(
            m(Typ.int()),
            m(Typ.bool()),
          ),
        );
      },
    ),
    test_case(
      "syntactic equality is reflexive on the doc slides",
      `Quick,
      reflexive_on_doc_slides("syntactic", Equality.syntactic.exp),
    ),
    test_case(
      "semantic equality is reflexive on the doc slides",
      `Quick,
      reflexive_on_doc_slides("semantic", Equality.semantic.exp),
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
          ~blind_eq=Language.Sig.fast_equal,
          ~aware_eq=Language.Sig.fast_equal_with_annotations,
          ~to_any=s => Sig(s),
          ~incomplete_1=sig_inc1,
          ~incomplete_2=sig_inc2,
          ~completed=sig_done,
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
      "Derivation quotes that differ in one place are unequal", `Quick, () =>
      List.iter(
        [
          ("of_alfa_exp 12345678901 end", "of_alfa_exp 12345678902 end"),
          ("of_alfa_exp 1 + 2 end", "of_alfa_exp 1 - 2 end"),
          ("of_prop A /\\ B end", "of_prop A /\\ C end"),
          ("of_alfa_exp 1 + ? end", "of_alfa_exp 1 + 2 end"),
          ("of_alfa_typ rec A -> A end", "of_alfa_typ rec B -> B end"),
          ("of_alfa_exp fun x -> x end", "of_alfa_exp fun y -> y end"),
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
  ],
);
