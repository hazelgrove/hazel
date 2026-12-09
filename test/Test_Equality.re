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

let tests = (
  "Equality",
  [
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
      "module let names stay literal under a labeled tuple pattern",
      `Quick,
      () => {
        let m = (x, y) =>
          Exp.module_([
            Mod.mod_let(
              Pat.tuple([
                Pat.tup_label(Pat.label("a"), Pat.var(x)),
                Pat.tup_label(Pat.label("b"), Pat.var(y)),
              ]),
              Exp.var("p"),
            ),
          ]);
        check(
          bool,
          "{let (a=x, b=y) = p} !== {let (a=x, b=z) = p}",
          false,
          Equality.semantic.exp(m("x", "y"), m("x", "z")),
        );
      },
    ),
    test_case(
      "module let honours ignore_ascriptions",
      `Quick,
      () => {
        let plain = Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]);
        let ascribed =
          Exp.module_([
            Mod.mod_let(Pat.asc(Pat.var("x"), Typ.int()), Exp.int(1)),
          ]);
        check(
          bool,
          "{let x : Int = 1} === {let x = 1} ignoring ascriptions",
          true,
          Equality.ignoring_ascriptions.exp(ascribed, plain),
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
        let shadowing = outer =>
          Exp.ty_alias(
            TPat.var(outer),
            Typ.bool(),
            Exp.module_([
              Mod.mod_type(TPat.var("T"), Typ.int()),
              Mod.mod_let(
                Pat.asc(Pat.var("x"), Typ.var("T")),
                Exp.int(1),
              ),
            ]),
          );
        check(
          bool,
          "type T = Bool in {type T = Int; let x : T = 1} === same with S",
          true,
          Equality.semantic.exp(shadowing("T"), shadowing("S")),
        );
      },
    ),
    test_case(
      "signature items see earlier signature type binders",
      `Quick,
      () => {
        let sig_ = (outer, items): Exp.t =>
          Exp.ty_alias(
            TPat.var(outer),
            Typ.bool(),
            Exp.asc(
              Exp.module_([]),
              IdTagged.fresh(Sig(items): Language.Typ.term),
            ),
          );
        /* type T = Bool in ({} : sig {type T = Int; let x : T}): the T in
           x's type is the signature's own T, so renaming the outer alias
           does not matter. */
        let items = () => [
          Sig.sig_type(TPat.var("T"), Typ.int()),
          Sig.sig_let(Pat.asc(Pat.var("x"), Typ.var("T"))),
        ];
        check(
          bool,
          "sig {type T = Int; let x : T} under outer T === under outer S",
          true,
          Equality.semantic.exp(sig_("T", items()), sig_("S", items())),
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
      "module let hole pattern honours ignore_unknown_provenance",
      `Quick,
      () => {
        let m = p => Exp.module_([Mod.mod_let(p, Exp.int(1))]);
        check(
          bool,
          "{let ? = 1} === {let <invalid q> = 1} (semantic)",
          true,
          Equality.semantic.exp(m(Pat.empty_hole()), m(Pat.invalid("q"))),
        );
        check(
          bool,
          "{let ? = 1} !== {let <invalid q> = 1} (syntactic)",
          false,
          Equality.syntactic.exp(m(Pat.empty_hole()), m(Pat.invalid("q"))),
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
  ],
);
