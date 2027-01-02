/* Table-driven coverage of MakeTerm against Form's definition rows.
 *
 * Form.rows_of is an open, data-driven table: adding a row (a family at
 * a new sort) does not force a MakeTerm arm into existence, so a row
 * with no parser arm silently parses to a hole. This test closes that
 * loop: for EVERY row in Form.forms it builds a minimal instance (the
 * form's tile, each inner child a minimal atom of the child's sort, and
 * a minimal operand on each concave side), parses it with MakeTerm at
 * the row's out sort, and requires that neither the root nor any kid
 * comes back a hole (EmptyHole / MultiHole / Invalid / Drv Hole /
 * Unknown(Hole) / sum BadEntry).
 *
 * Every row is run twice: once plain and once with each single-piece
 * kid wrapped in a fold projector, the shape that `for_projection`
 * allows the user to create. A projector is a convex wrapper; parsing
 * through it must yield the same kind of term as the bare kid.
 *
 * Rows that legitimately cannot parse in isolation are listed in
 * `known_failures` with a reason; the test asserts the failure set is
 * EXACTLY that list, so a newly unparseable row fails here, and fixing
 * a listed one fails here too (prompting removal from the list). */
open Alcotest;
open Haz3lcore;

/* A minimal atom of each sort. Rul and Sig have no single-token
   inhabitant, so their atoms are small compound segments. */
let tok = (sort: Sort.t, t: Token.t): Piece.t =>
  Piece.mk_tile((Form.Tok(t), sort), []);

let atom = (sort: Sort.t): Segment.t =>
  switch (sort) {
  | Label => [tok(Label, "x")]
  | Hyp => [tok(Hyp, "h")]
  | Exp
  | Any => [tok(Exp, "x")]
  | Pat => [tok(Pat, "x")]
  | Typ => [tok(Typ, "Int")]
  | TPat => [tok(TPat, "t")]
  | MPat => [tok(MPat, "M")]
  | Mod => [tok(Mod, "x")]
  | Rul => [
      tok(Exp, "x"),
      Piece.mk_tile((Compound(Rule), Rul), [[tok(Pat, "y")]]),
      tok(Exp, "z"),
    ]
  | Sig => [Piece.mk_tile((Compound(SigLet), Sig), []), tok(Pat, "x")]
  | Drv(Exp | Jdmt | Ctx | Prop) => [tok(Drv(Exp), "True")]
  | Drv(Pat) => [tok(Drv(Pat), "x")]
  | Drv(Typ) => [tok(Drv(Typ), "Num")]
  | Drv(TPat) => [tok(Drv(TPat), "a")]
  };

/* Two derivation case rules, `True | x => True | y => True`: Drv case
   takes exactly two (see drv_exp_term). */
let drv_rule = (p: Token.t): Piece.t =>
  Piece.mk_tile((Compound(Rule), Drv(Exp)), [[tok(Drv(Pat), p)]]);
let drv_rules: Segment.t = [
  tok(Drv(Exp), "True"),
  drv_rule("x"),
  tok(Drv(Exp), "True"),
  drv_rule("y"),
  tok(Drv(Exp), "True"),
];

type position =
  | L
  | In
  | R;

/* The kid at a position of a row's instance. Some rows only accept
   particular operands, where the generic atom would be a legitimate
   parse error for that row; those get the operand they need. */
let kid_atom =
    (fam: Form.family, out: Sort.t, pos: position, sort: Sort.t): Segment.t =>
  switch (fam, out, pos) {
  /* sum entries are constructors, not types: a nullary one on the
     left, a constructor application on the right, so both entry
     shapes are parsed plain and folded */
  | (Plus, Typ, L) => [tok(Typ, "A")]
  | (Plus | SumSingle, Typ, _) => [
      tok(Typ, "A"),
      Piece.mk_tile((Compound(Ap), Typ), [[tok(Typ, "Int")]]),
    ]
  /* Drv projections are only .fst/.snd */
  | (Dot, Drv(Exp), R) => [tok(Drv(Exp), "fst")]
  /* the pattern grammar only folds a minus into a literal */
  | (UnaryMinus, Pat, R) => [tok(Pat, "1")]
  /* Drv pattern applications are only L(p)/R(p) */
  | (Ap, Drv(Pat), L) => [tok(Drv(Pat), "L")]
  /* Drv case takes exactly two rules */
  | (Case, Drv(Exp), In) => drv_rules
  | (Rule, Drv(Exp), L) => [
      tok(Drv(Exp), "True"),
      drv_rule("x"),
      tok(Drv(Exp), "True"),
    ]
  | _ => atom(sort)
  };

/* Wrap a kid in a fold projector, as for_projection lets a user do.
   A projector's syntax is a single piece: a single-piece kid is the
   syntax itself, a Sig kid (no single-token inhabitant) or a Typ
   constructor application (`^^fold(A(Int))`) goes in parentheses,
   which MakeTerm strips (Piece.unparenthesize). Other multi-piece kids
   (Rul, which for_projection rejects, and the Drv case rules) stay
   bare. */
let wrap_projector = (sort: Sort.t, seg: Segment.t): Segment.t =>
  switch (seg, sort) {
  | ([p], _) => [Piece.Projector(ProjectorCore.mk(Fold, p, ""))]
  | (_, Sig | Typ) =>
    let parens = Piece.mk_tile((Compound(Parens), sort), [seg]);
    [Piece.Projector(ProjectorCore.mk(Fold, parens, ""))];
  | _ => seg
  };

let is_concave = (n: Nib.t): bool =>
  switch (n.shape) {
  | Concave(_) => true
  | Convex => false
  };

/* The instance of a row: [left operand] tile(children) [right operand].
   Returns the segment and the kid segments (to check each kid). */
let instance =
    (~wrap: bool, fam: Form.family, mold: Mold.t)
    : (Segment.t, list(Segment.t)) => {
  let kid = (pos, s) => {
    let seg = kid_atom(fam, mold.out, pos, s);
    wrap ? wrap_projector(s, seg) : seg;
  };
  let children = List.map(~f=kid(In), mold.in_);
  let tile = Piece.mk_tile((Compound(fam), mold.out), children);
  let (l, r) = mold.nibs;
  let left = is_concave(l) ? [kid(L, l.sort)] : [];
  let right = is_concave(r) ? [kid(R, r.sort)] : [];
  (
    List.concat(left) @ [tile] @ List.concat(right),
    left @ children @ right,
  );
};

let is_mod_kid: Language.Any.t => bool =
  fun
  | Mod(_) => true
  | _ => false;
let is_sig_kid: Language.Any.t => bool =
  fun
  | Sig(_) => true
  | _ => false;

/* Is this term (at its root) a parse failure? Exhaustive over sorts
   and over each sort's constructors, so a new hole form is decided
   here. Drv's ExpHole/TypHole (an explicit `?`) count, as EmptyHole
   does at Exp.
   Mod/Sig MultiHoles of two or more items are the parser's encoding of
   `;` sequences (flattened by ModBody), not holes. */
let rec is_hole = (any: Language.Any.t): bool =>
  switch (any) {
  | Exp(e) =>
    switch (e.term) {
    | Projector(_, inner) => is_hole(Exp(inner))
    | EmptyHole
    | MultiHole(_)
    | Invalid(_) => true
    | Var(_)
    | Constructor(_)
    | LabelLit(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | Dot(_)
    | LivelitName(_)
    | Let(_)
    | Theorem(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Closure(_)
    | Parens(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Module(_)
    | ModuleExp(_) => false
    }
  | Pat(p) =>
    switch (p.term) {
    | Projector(_, inner) => is_hole(Pat(inner))
    | EmptyHole
    | MultiHole(_)
    | Invalid(_) => true
    | Var(_)
    | Constructor(_)
    | LabelLit(_)
    | Qualified(_)
    | TypeParams(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Cons(_)
    | Tuple(_)
    | Parens(_)
    | Ap(_)
    | Asc(_) => false
    }
  | Typ(t) =>
    switch (t.term) {
    | Projector(_, inner) => is_hole(Typ(inner))
    | Unknown(Hole(_)) => true
    | Sum(entries) =>
      List.exists(
        ~f=
          fun
          | Language.ConstructorMap.BadEntry(_) => true
          | Variant(_) => false,
        entries,
      )
    | Unknown(SynSwitch | Erased(_) | Internal)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Prod(_)
    | Label(_)
    | Parens(_)
    | Rec(_)
    | Poly(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Deferral
    | TypeMember(_)
    | Path(_)
    | Sig(_) => false
    }
  | TPat(tp) =>
    switch (tp.term) {
    | EmptyHole
    | MultiHole(_)
    | Invalid(_) => true
    | Param(_)
    | Tuple(_)
    | Parens(_)
    | Var(_) => false
    }
  | Rul(r) =>
    switch (r.term) {
    | MultiHole(_)
    | Invalid(_) => true
    | Rules(_) => false
    }
  | Drv(Exp({ term: ExpHole, _ }) | Typ({ term: TypHole, _ })) => true
  | Drv(d) => Language.DrvTerm.Any.is_hole(d)
  | Mod(m) =>
    switch (m.term) {
    | MultiHole(kids) =>
      List.length(kids) < 2 || !List.for_all(~f=is_mod_kid, kids)
    | EmptyHole
    | Invalid(_) => true
    | ModRenamed(_)
    | ModVal(_)
    | ModLet(_)
    | ModType(_)
    | ModExp(_)
    | ModuleMod(_) => false
    }
  | Sig(s) =>
    switch (s.term) {
    | MultiHole(kids) =>
      List.length(kids) < 2 || !List.for_all(~f=is_sig_kid, kids)
    | EmptyHole
    | Invalid(_) => true
    | SigHole(_) => true
    | SigModule(_)
    | SigLet(_)
    | SigType(_) => false
    }
  | MPat(mp) =>
    switch (mp.term) {
    | EmptyHole
    | MultiHole(_)
    | Invalid(_) => true
    | Arguments(_)
    | TypeParams(_)
    | Var(_)
    | Asc(_) => false
    }
  | Hyp(h) =>
    switch (h.term) {
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => true
    | Var(_) => false
    }
  | Label(l) =>
    switch (l.term) {
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => true
    | Label(_)
    | ExplicitNonlabel => false
    }
  | Any () => true
  };

/* The top-level piece ids of a kid segment (tile or projector ids). */
let kid_ids = (seg: Segment.t): list(Id.t) =>
  seg |> List.filter(~f=p => !Piece.is_secondary(p)) |> List.map(~f=Piece.id);

let case_name = (~wrap, fam, sort) =>
  Form.show_family(fam)
  ++ " @ "
  ++ Sort.to_string(sort)
  ++ (wrap ? " (projected kids)" : "");

/* Parse a row instance; Some(reason) on failure. */
let check_row = (~wrap: bool, fam: Form.family, mold: Mold.t): option(string) => {
  let (seg, kids) = instance(~wrap, fam, mold);
  switch (MakeTerm.parse_at(mold.out, seg)) {
  | (root, map) =>
    if (is_hole(root)) {
      Some("root parses as a hole");
    } else {
      /* Sum entries are variants, not Typ terms: is_hole(root) already
         rejects a BadEntry. Check each
         variant's payload type directly instead of looking up kid_ids. */
      let bad_kid =
        switch (root) {
        | Typ({ term: Sum(entries), _ }) =>
          List.exists(
            ~f=
              fun
              | Language.ConstructorMap.Variant(_, _, Some(u)) =>
                is_hole(Typ(u))
              | Variant(_, _, None)
              | BadEntry(_) => false,
            entries,
          )
        | _ =>
          kids
          |> List.concat_map(~f=kid_ids)
          |> List.exists(~f=id =>
               switch (Id.Map.find(map, id)) {
               | Some(t) => is_hole(t)
               | None => true
               }
             )
        };
      bad_kid ? Some("a kid parses as a hole") : None;
    }
  };
};

/* Rows that do not parse in isolation, by design or as tracked gaps.
   Keep this list exact: the test fails if it is stale either way. */
let known_failures: list((Form.family, Sort.t, bool, string)) = {
  let both = (fam: Form.family, sort: Sort.t, why: string) => [
    (fam, sort, false, why),
    (fam, sort, true, why),
  ];
  List.concat([
    both(Comma, TPat, "comma lists become tuples only inside a binder"),
    both(
      LogicalOrLegacy,
      Exp,
      "legacy disjunction only parses in derivations",
    ),
    /* Display-only rows: there is no DrvGrammar constructor for
       substitution or glb. ExpToSegment builds these tiles to print
       RuleFormula rule specs; they are not user syntax, so a typed
       instance is always a hole. */
    both(Form.Subst, Drv(Exp), "display-only (RuleFormula printer)"),
    both(Subst, Drv(Typ), "display-only (RuleFormula printer)"),
    both(Glb, Drv(Typ), "display-only (RuleFormula printer)"),
  ]);
};

let failures = (): list((Form.family, Sort.t, bool, string)) =>
  Form.forms
  |> List.concat_map(~f=((fam, def: Form.def)) =>
       [false, true]
       |> List.filter_map(~f=wrap =>
            check_row(~wrap, fam, def.mold)
            |> Option.map(~f=why => (fam, def.mold.out, wrap, why))
          )
     )
  /* Rows may share a family and result sort. */
  |> List.dedup_and_sort(~compare=Poly.compare);

let show_failure = ((fam, sort, wrap, why)) =>
  case_name(~wrap, fam, sort) ++ ": " ++ why;

let form_coverage_test =
  test_case(
    "every Form row parses (plain and through a projector)",
    `Quick,
    () => {
      let failed = failures();
      let actual =
        failed
        |> List.map(~f=((f, s, w, _)) => (f, s, w))
        |> List.sort(~compare=Poly.compare);
      let expected =
        known_failures
        |> List.map(~f=((f, s, w, _)) => (f, s, w))
        |> List.sort(~compare=Poly.compare);
      let show = l =>
        l
        |> List.map(~f=((f, s, w)) => case_name(~wrap=w, f, s))
        |> String.concat(~sep="\n");
      if (!Poly.equal(actual, expected)) {
        let unexpected =
          List.filter(
            ~f=x => !List.mem(expected, x, ~equal=Poly.equal),
            actual,
          );
        let fixed =
          List.filter(
            ~f=x => !List.mem(actual, x, ~equal=Poly.equal),
            expected,
          );
        Alcotest.failf(
          "Form/MakeTerm coverage mismatch.\nUnexpected failures:\n%s\n\nListed as known failures but now parse (remove from known_failures):\n%s\n\nAll failures with reasons:\n%s",
          show(unexpected),
          show(fixed),
          failed |> List.map(~f=show_failure) |> String.concat(~sep="\n"),
        );
      };
    },
  );

/* ---- Regression tests for specific MakeTerm / printer gaps ---- */

let parse_term = (s: string): Language.Exp.t =>
  switch (Parser.to_segment(s, ~root=Exp)) {
  | Some(seg) => MakeTerm.go(seg).term
  | None => Alcotest.fail("failed to parse: " ++ s)
  };

/* text -> segment -> term -> segment -> text, preserving secondary */
let reprint = (s: string): string =>
  parse_term(s)
  |> Test_ExpToSegment.exp_to_segment_roundtrip
  |> EditingPrelude.print_seg;

let reprint_test = (name, s) =>
  test_case(name, `Quick, () =>
    check(string, "term reprints its source", s, reprint(s))
  );

/* No static errors at all (the folded subterm must not be an error) */
let no_static_errors = (name, s) =>
  test_case(
    name,
    `Quick,
    () => {
      let e = Test_Statics_Prelude.parse_exp(s);
      let errs =
        Test_Statics_Prelude.statics(e)
        |> Test_Statics_Prelude.errors
        |> List.concat_map(~f=snd)
        |> List.map(~f=Language.Mark.show);
      check(list(string), "static errors", [], errs);
    },
  );

/* Folding a constructor in a sum-type definition keeps it a
   constructor (it used to become a BadEntry, so statics reported
   VariantExpected and the constructor was unbound). */
let folded_ctor_tests = [
  test_case(
    "comments before a constructor payload survive folding", `Quick, () =>
    List.iter(["^^fold(A #note# (Int))", "^^fold(A) #note# (Int)"], ~f=entry =>
      check(
        string,
        entry,
        "type T = A #note# (Int) + B in ?",
        reprint("type T = " ++ entry ++ " + B in ?"),
      )
    )
  ),
  no_static_errors(
    "folded ctor is bound and typechecks",
    "type T = ^^fold(A) + B in (A : T)",
  ),
  no_static_errors(
    "folded ctor-ap head typechecks",
    "type T = ^^fold(A)(Int) + B in (A(1) : T)",
  ),
  no_static_errors(
    "folded whole ctor application typechecks",
    "type T = ^^fold(A(Int)) + B in let a : T = A(1) in a",
  ),
  no_static_errors(
    "folded built-in type names as sum constructors typecheck",
    "type T = ^^fold(Int) + ^^fold(Void)(String) + ^^fold(Bool(Int)) in (Int : T, Void(\"a\") : T, Bool(1) : T)",
  ),
];

/* Folding the literal of a negative-literal pattern keeps it a literal
   (the minus used to be stranded, a hole). */
let folded_neg_literal_tests = [
  test_case(
    "folded int literal under a pattern minus is a literal", `Quick, () =>
    switch (parse_term("case 0 | -^^fold(1) => 1 | _ => 0 end").term) {
    | Match(_, [({ term: Atom(Int(n)), _ }, _), _]) =>
      check(string, "literal", "-1", Bigint.to_string(n))
    | _ => Alcotest.fail("expected the first rule's pattern to be -1")
    }
  ),
  test_case(
    "folded float literal under a pattern minus is a literal", `Quick, () =>
    switch (parse_term("case 0.0 | -^^fold(1.5) => 1 | _ => 0 end").term) {
    | Match(_, [({ term: Atom(Float(f)), _ }, _), _]) =>
      check(float(0.0), "literal", -1.5, f)
    | _ => Alcotest.fail("expected the first rule's pattern to be -1.5")
    }
  ),
  no_static_errors(
    "folded negative int literal pattern typechecks",
    "case 0 | -^^fold(1) => 1 | -^^fold(2) => 2 | _ => 0 end",
  ),
  no_static_errors(
    "folded negative float literal pattern typechecks",
    "case 0.0 | -^^fold(1.5) => 1 | -^^fold(2.5) => 2 | _ => 0 end",
  ),
];

/* Folding a tuple label keeps it a label (it used to become a
   MultiHole label, a label error). */
let tuple_label_names = (e: Language.Exp.t): list(string) =>
  switch (e.term) {
  | Parens({ term: Tuple(es), _ }) =>
    es
    |> List.map(
         ~f=
           fun
           | Language.Grammar.Labeled(_, { term: Label(l), _ }, _) => l
           | _ => "not a label",
       )
  | _ => Alcotest.fail("expected a parenthesized tuple")
  };

let folded_label_tests = [
  no_static_errors(
    "folding an empty expression projection preserves a hole",
    "let t = (x=1) in t.^^fold(?)",
  ),
  no_static_errors(
    "folding an empty type projection preserves a hole",
    "type T = (x=Bool)..^^fold(?) in ?",
  ),
  no_static_errors(
    "folded quoted type projection is a label",
    {|type T = (`Int`=Bool)..^^fold(`Int`) in ?|},
  ),
  test_case("folded exp tuple label is a label", `Quick, () =>
    check(
      list(string),
      "labels",
      ["x", "y"],
      tuple_label_names(parse_term("(^^fold(x) = 1, y = 2)")),
    )
  ),
  test_case("folded dot-projection label is a label", `Quick, () =>
    switch (parse_term("t.^^fold(x)").term) {
    | Dot(_, { term: Label("x"), _ }) => ()
    | _ => Alcotest.fail("expected Dot(_, Label(x))")
    }
  ),
  no_static_errors(
    "folded exp label typechecks",
    "let t = (^^fold(x) = 1, y = 2) in t.x",
  ),
  no_static_errors(
    "folded pat label typechecks",
    "let (^^fold(x) = a, y = b) = (x = 1, y = 2) in a",
  ),
  no_static_errors(
    "folded typ label typechecks",
    "let t : (^^fold(x) = Int, y = Int) = (x = 1, y = 2) in t.x",
  ),
];

/* Derivation `f()` / `L()`: ApEmpty had a Drv(Exp) row but no arm */
let drv_ap_empty_tests = [
  test_case("drv f() parses as an application", `Quick, () =>
    switch (parse_term("of_jdmt f() end").term) {
    | DrvQuote(Exp({ term: Ap(_, { term: Triv, _ }), _ }), _) => ()
    | _ => Alcotest.fail("expected DrvQuote(Ap(f, ()))")
    }
  ),
  test_case("drv L() parses as an injection", `Quick, () =>
    switch (parse_term("of_jdmt L() end").term) {
    | DrvQuote(Exp({ term: InjL({ term: Triv, _ }), _ }), _) => ()
    | _ => Alcotest.fail("expected DrvQuote(InjL(()))")
    }
  ),
  reprint_test("drv f() reprints as f()", "of_jdmt f() end"),
  test_case(
    "derivation calls keep comments on their side of the parenthesis",
    `Quick,
    () => {
      let keeps = (name, rest) => {
        let source = "of_jdmt " ++ name ++ rest;
        check(string, source, source, reprint(source));
        check(
          string,
          "folded: " ++ source,
          source,
          reprint("of_jdmt ^^fold(" ++ name ++ ")" ++ rest),
        );
      };
      List.iter(["L", "R", "roll", "unroll", "f"], ~f=name =>
        List.iter(["()", "(1)", "( #in# 1 #end# )"], ~f=arg =>
          keeps(name, " #note# " ++ arg ++ " #after# end")
        )
      );
      List.iter(["fst", "snd"], ~f=name =>
        reprint("of_jdmt x. #note# " ++ name ++ " #after# end")
        |> check(string, name, "of_jdmt x. #note# " ++ name ++ " #after# end")
      );
    },
  ),
  test_case(
    "derivation patterns keep comments on their side of the parenthesis",
    `Quick,
    () =>
    List.iter(["L", "R"], ~f=name =>
      List.iter(
        ["(x)", "( #in# x #end# )"],
        ~f=arg => {
          let pattern = head =>
            "of_jdmt fun " ++ head ++ " #note# " ++ arg ++ " #after# -> x end";
          let source = pattern(name);
          check(string, source, source, reprint(source));
          check(
            string,
            "folded: " ++ source,
            source,
            reprint(pattern("^^fold(" ++ name ++ ")")),
          );
        },
      )
    )
  ),
];

/* Reparse both the editor segment and its exported text. */
let preserves_grouping = (source, inspect) =>
  test_case(
    source,
    `Quick,
    () => {
      let term = parse_term(source);
      inspect(term);
      let seg = Test_ExpToSegment.exp_to_segment_roundtrip(term);
      inspect(MakeTerm.go(seg).term);
      inspect(parse_term(EditingPrelude.print_seg(seg)));
    },
  );

let error_sites = (e: Language.Exp.t) =>
  List.length(Test_Statics_Prelude.errors(Test_Statics_Prelude.statics(e)));

/* A parameter after a folded ascription must stay outside its type. */
let ascribed_parameters =
  List.map(
    ["()", "(x)", "@<a>", "(x)@<a>"],
    ~f=suffix => {
      let source = "module ^^fold(M : Int)" ++ suffix ++ " = 1 in M";
      reprint_test("ascribed module head before " ++ suffix, source);
    },
  );

let projected_syntax = [
  preserves_grouping("module ^^fold(M + N)@<a> = 1 in M", (e: Language.Exp.t) =>
    switch (e.term) {
    | ModuleExp(
        { term: TypeParams({ term: MultiHole(_), _ }, _), _ },
        _,
        _,
      ) =>
      check(int, "malformed binder diagnostics", 5, error_sites(e))
    /* Only this nesting keeps the parameter outside the broken name. */
    | _ => fail("the type parameter moved into the malformed name")
    }
  ),
  reprint_test(
    "a parameter follows the whole broken name",
    "module ^^fold(M + N)(x) = 1 in M",
  ),
  reprint_test(
    "an ascription follows the whole broken name",
    "module ^^fold(M + N) : Int = 1 in M",
  ),
  preserves_grouping(
    "module ^^fold(M : Int)(x) = 1 in M", (e: Language.Exp.t) =>
    switch (e.term) {
    | ModuleExp({ term: Arguments({ term: Asc(_), _ }, _), _ }, _, _) =>
      check(int, "ascribed binder diagnostics", 1, error_sites(e))
    /* This input requires the parameter directly on the ascribed name.
       Any other shape loses that grouping, even with the same error count. */
    | _ => fail("a module parameter became part of the type")
    }
  ),
  test_case("folded module ascription retains the colon", `Quick, () =>
    check(
      string,
      "ascription",
      "module M : S = {} in 1",
      reprint("module ^^fold(M : S) = {} in 1"),
    )
  ),
  preserves_grouping("module ^^fold(M(x)) = { let y = x } in M(2).y", e =>
    check(int, "module function binds x", 0, error_sites(e))
  ),
  preserves_grouping("let t = (x=4) in t.^^fold(^^fold(x+1))", e =>
    check(int, "one malformed field under nested folds", 2, error_sites(e))
  ),
  preserves_grouping("let x = (a=1) in x.^^fold(a+1)", (e: Language.Exp.t) =>
    switch (e.term) {
    | Let(_, _, { term: Dot(_, { term: MultiHole(_), _ }), _ }) =>
      check(
        bool,
        "bad label stays marked",
        true,
        !
          List.is_empty(
            Test_Statics_Prelude.errors(Test_Statics_Prelude.statics(e)),
          ),
      )
    | _ => fail("expected a projection with a malformed label")
    }
  ),
  preserves_grouping("of_jdmt ^^fold(1 + 2) * 3 end", (e: Language.Exp.t) =>
    switch (e.term) {
    | DrvQuote(Exp({ term: BinOp(Times, _, _), _ }), _) => ()
    | _ => fail("expected multiplication outside the sum")
    }
  ),
  preserves_grouping("of_jdmt R() end", (e: Language.Exp.t) =>
    switch (e.term) {
    | DrvQuote(Exp({ term: InjR({ term: Triv, _ }), _ }), _) => ()
    | _ => fail("expected the right injection")
    }
  ),
  test_case("folded label keeps optional quotes", `Quick, () =>
    check(string, "label spelling", "x.`a`", reprint("x.^^fold(`a`)"))
  ),
  test_case(
    "the folded constructor keeps its application tile",
    `Quick,
    () => {
      let seg =
        Option.value_exn(
          Parser.to_segment("type T = ^^fold(A(Int)) + B in A(1)", ~root=Exp),
        );
      let parsed = MakeTerm.go(seg);
      let pr =
        Id.Map.find_exn(
          parsed.projectors,
          List.hd_exn(parsed.projector_list),
        );
      let inner = Piece.unparenthesize(pr.syntax);
      switch (parsed.term.term) {
      | TyAlias(_, { term: Sum([Variant(_, ann, Some(_)), ..._]), _ }, _) =>
        check(
          list(string),
          "visible and inner ids",
          List.map([pr.id, ...kid_ids(inner)], ~f=Id.to_string),
          List.map(ann.ids, ~f=Id.to_string),
        )
      | _ => fail("expected a variant with payload")
      };
      let ap = List.nth_exn(Test_ExpToSegment.tile_ids(inner), 1);
      let printed = Test_ExpToSegment.exp_to_segment_roundtrip(parsed.term);
      check(
        bool,
        "original application id",
        true,
        List.mem(
          Test_ExpToSegment.tile_ids(printed),
          ap,
          ~equal=String.equal,
        ),
      );
    },
  ),
  no_static_errors("folded hypothesis", "theorem ^^fold(t) = true in 1"),
  test_case("folded theorem holes keep their spelling", `Quick, () =>
    List.iter(
      ["??", "?a"],
      ~f=hole => {
        let theorem = name => "theorem " ++ name ++ " = true in 1";
        let fold = name => "^^fold(" ++ name ++ ")";
        List.iter([fold(hole), fold(fold(hole))], ~f=name =>
          check(string, name, theorem(hole), reprint(theorem(name)))
        );
      },
    )
  ),
  no_static_errors("folded module name", "module ^^fold(M) = {} in M"),
  no_static_errors(
    "nested folded constructor",
    "type T = ^^fold(^^fold(A)) + B in A",
  ),
];

/* The two spellings of a child, with any parentheses needed in the bare one. */
let folded_children = {
  open QCheck.Gen;
  open MenhirParser.AST;
  let child = (~group=false, before, gen, after) => {
    let* s = gen;
    let+ n = int_range(1, 3);
    let fold = s => "^^fold(" ++ s ++ ")";
    let bare = group ? "(" ++ s ++ ")" : s;
    let put = s => before ++ s ++ after;
    (put(bare), put(Fn.apply_n_times(~n, fold, s)));
  };
  let var = gen_ident(~minimal_idents=false);
  let label =
    oneof([
      var,
      map(Token.label_quote, var),
      oneof_array(Test_PrintReadsBack.OfForms.atoms(Label)),
    ]);
  let ctor =
    bool >>= (minimal_idents => gen_constructor_ident(~minimal_idents));
  let sum_ctor = oneof([ctor, oneof_list(Language.BaseAtom.base_typs)]);
  let number = map(Int.to_string, nat_small);
  let decimal = map2((a, b) => a ++ "." ++ b, number, number);
  let op = oneof_list([" + ", " - ", " * "]);
  let bin = map3((a, op, b) => a ++ op ++ b, number, op, number);
  oneof([
    child("type T = ", sum_ctor, " + B in ?"),
    child("type T = ", sum_ctor, "(Int) + B in ?"),
    child("type T = ", map(c => c ++ "(Int)", sum_ctor), " + B in ?"),
    child("case 0 | -", oneof([number, decimal]), " => 1 | _ => 0 end"),
    child("t.", label, ""),
    child("(", label, " = 1, y = 2)"),
    child("let (", label, " = x) = t in x"),
    child("type T = (", label, " = Int) in ?"),
    child("type T = U..", label, " in ?"),
    child("theorem ", var, " = true in 1"),
    child("module ", map(x => "M(" ++ x ++ ")", var), " = {} in M"),
    child("module ", map(m => m ++ " : S", ctor), " = {} in 1"),
    child("of_jdmt ", bin, " * 3 end", ~group=true),
  ]);
};

/* Folding a child leaves the program unchanged, both here and on reading
   the printed pieces or their text back. */
let folding_preserves_reading = ((bare, folded)) => {
  let same = Test_Printed.Law.same_reading(parse_term(bare));
  let e = parse_term(folded);
  let seg = Test_ExpToSegment.exp_to_segment_roundtrip(e);
  same(e)
  && same(MakeTerm.go(seg).term)
  && same(parse_term(EditingPrelude.print_seg(seg)));
};

let fold_law =
  QuickAndSlow.law(
    ~quick=6,
    ~count=300,
    "folded children read like bare children before and after printing",
    QCheck.make(~print=snd, folded_children),
    folding_preserves_reading,
  );

let tests = (
  "MakeTerm.FormCoverage",
  [form_coverage_test]
  @ folded_ctor_tests
  @ folded_neg_literal_tests
  @ folded_label_tests
  @ drv_ap_empty_tests
  @ ascribed_parameters
  @ projected_syntax
  @ fold_law,
);
