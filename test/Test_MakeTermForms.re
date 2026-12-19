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

/* Parse a segment at a given sort, resetting MakeTerm's accumulators as
   go_impl does. Returns the root term and the id -> term map. */
let parse_at = (sort: Sort.t, seg: Segment.t): (Language.Any.t, TermMap.t) => {
  MakeTerm.map := TermMap.empty;
  MakeTerm.term_data := Id.Map.empty;
  MakeTerm.projectors := Id.Map.empty;
  MakeTerm.projector_list := [];
  MakeTerm.adopted_ids := [];
  MakeTerm.secondary_map := Segment.SecondaryCollection.collect(seg);
  MakeTerm.shard_masks := Id.Map.empty;
  MakeTerm.pending_lexeme := None;
  let any = MakeTerm.go_s(sort, Segment.skel(~sort, seg), seg);
  (any, MakeTerm.map^);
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
let is_hole = (any: Language.Any.t): bool =>
  switch (any) {
  | Exp(e) =>
    switch (e.term) {
    | EmptyHole
    | MultiHole(_)
    | Invalid(_) => true
    | Var(_)
    | Constructor(_)
    | Label(_)
    | Projector(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | ExplicitNonlabel
    | TupLabel(_)
    | Dot(_)
    | LivelitName(_)
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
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
    | EmptyHole
    | MultiHole(_)
    | Invalid(_) => true
    | Var(_)
    | Constructor(_)
    | Label(_)
    | Projector(_)
    | Wild
    | ExplicitNonlabel
    | Atom(_)
    | ListLit(_)
    | Cons(_)
    | Tuple(_)
    | TupLabel(_)
    | Parens(_)
    | Ap(_)
    | Asc(_) => false
    }
  | Typ(t) =>
    switch (t.term) {
    | Unknown(Hole(_)) => true
    | Sum(entries) =>
      List.exists(
        ~f=
          fun
          | Language.ConstructorMap.BadEntry(_) => true
          | Variant(_) => false,
        entries,
      )
    | Unknown(SynSwitch | Internal)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Prod(_)
    | ExplicitNonlabel
    | Label(_)
    | TupLabel(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => false
    }
  | TPat(tp) =>
    switch (tp.term) {
    | EmptyHole
    | MultiHole(_)
    | Invalid(_) => true
    | Var(_) => false
    }
  | Rul(r) =>
    switch (r.term) {
    | MultiHole(_)
    | Invalid(_) => true
    | Rules(_) => false
    }
  | Drv(Exp(e)) =>
    switch (e.term) {
    | Hole(_)
    | ExpHole => true
    | Quote(_)
    | Var(_)
    | Parens(_)
    | Tuple(_)
    | Val(_)
    | Eval(_)
    | Entail(_)
    | Consistent(_)
    | MatchedArrow(_)
    | MatchedProd(_)
    | MatchedSum(_)
    | Ctx(_)
    | Cons(_)
    | Concat(_)
    | Type(_)
    | HasType(_)
    | Syn(_)
    | Ana(_)
    | And(_)
    | Or(_)
    | Impl(_)
    | Truth
    | Falsity
    | NumLit(_)
    | Neg(_)
    | BinOp(_)
    | True
    | False
    | If(_)
    | Let(_)
    | Fix(_)
    | Fun(_)
    | Ap(_)
    | Pair(_)
    | Triv
    | PrjL(_)
    | PrjR(_)
    | InjL(_)
    | InjR(_)
    | Case(_)
    | Roll(_)
    | Unroll(_) => false
    }
  | Drv(Pat(p)) =>
    switch (p.term) {
    | Hole(_) => true
    | Quote(_)
    | Var(_)
    | Parens(_)
    | Cast(_)
    | InjL(_)
    | InjR(_)
    | Pair(_) => false
    }
  | Drv(Typ(t)) =>
    switch (t.term) {
    | Hole(_)
    | TypHole => true
    | Quote(_)
    | Var(_)
    | Parens(_)
    | Num
    | Bool
    | Arrow(_)
    | Prod(_)
    | Unit
    | Sum(_)
    | Rec(_) => false
    }
  | Drv(TPat(tp)) =>
    switch (tp.term) {
    | Hole(_) => true
    | Quote(_)
    | Var(_) => false
    }
  | Mod(m) =>
    switch (m.term) {
    | MultiHole(kids) =>
      List.length(kids) < 2 || !List.for_all(~f=is_mod_kid, kids)
    | EmptyHole
    | Invalid(_) => true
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
    | SigLet(_)
    | SigType(_) => false
    }
  | MPat(mp) =>
    switch (mp.term) {
    | EmptyHole
    | MultiHole(_)
    | Invalid(_) => true
    | Var(_)
    | Asc(_) => false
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
  switch (parse_at(mold.out, seg)) {
  | exception e => Some("raised " ++ Exn.to_string(e))
  | (root, map) =>
    if (is_hole(root)) {
      Some("root parses as a hole");
    } else {
      /* Sum entries are variants, not Typ terms: is_hole(root) already
         rejects a BadEntry, and a constructor application's Ap tile id
         maps to the MultiHole that parse_sum_term reads back. Check each
         variant's payload type directly instead of looking up kid_ids. */
      let bad_kid =
        switch (root) {
        | Typ({term: Sum(entries), _}) =>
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
               | None => false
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
    /* A bare `A(Int)` at Typ is not a type: constructor applications
       parse as a MultiHole that only parse_sum_term (a sum context)
       reads back. Covered by the sum-type tests below. */
    both(
      Form.Ap,
      Typ,
      "ctor application outside a sum is not a type (by design)",
    ),
    /* Parens at TPat is a hack row (#1913) with no TPat term to
       parse into. */
    both(Form.Parens, TPat, "hack row (#1913); TPat has no Parens term"),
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
  /* the duplicated Typ Dot row (see Form.rows_of) */
  |> List.dedup_and_sort(~compare=Poly.compare);

let show_failure = ((fam, sort, wrap, why)) =>
  case_name(~wrap, fam, sort) ++ ": " ++ why;

let form_coverage_test =
  test_case(
    "every Form row parses (plain and through a projector)",
    `Quick,
    () => {
      let actual =
        failures()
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
          failures() |> List.map(~f=show_failure) |> String.concat(~sep="\n"),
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

let sum_entries = (e: Language.Exp.t): list(string) =>
  switch (e.term) {
  | TyAlias(_, {term: Sum(entries), _}, _) =>
    entries
    |> List.map(
         ~f=
           fun
           | Language.ConstructorMap.Variant(c, _, None) => c
           | Variant(c, _, Some(_)) => c ++ "(_)"
           | BadEntry(_) => "BadEntry",
       )
  | _ => Alcotest.fail("expected a sum-type alias")
  };

/* Folding a constructor in a sum-type definition keeps it a
   constructor (it used to become a BadEntry, so statics reported
   VariantExpected and the constructor was unbound). */
let folded_ctor_tests = [
  test_case("folded nullary ctor is a variant", `Quick, () =>
    check(
      list(string),
      "entries",
      ["A", "B"],
      sum_entries(parse_term("type T = ^^fold(A) + B in ?")),
    )
  ),
  test_case("folded ctor-ap head is a variant", `Quick, () =>
    check(
      list(string),
      "entries",
      ["A(_)", "B"],
      sum_entries(parse_term("type T = ^^fold(A)(Int) + B in ?")),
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
  test_case("folded whole ctor application is a variant", `Quick, () =>
    check(
      list(string),
      "entries",
      ["A(_)", "B"],
      sum_entries(parse_term("type T = ^^fold(A(Int)) + B in ?")),
    )
  ),
  no_static_errors(
    "folded whole ctor application typechecks",
    "type T = ^^fold(A(Int)) + B in let a : T = A(1) in a",
  ),
];

/* Folding the literal of a negative-literal pattern keeps it a literal
   (the minus used to be stranded, a hole). */
let folded_neg_literal_tests = [
  test_case(
    "folded int literal under a pattern minus is a literal", `Quick, () =>
    switch (parse_term("case 0 | -^^fold(1) => 1 | _ => 0 end").term) {
    | Match(_, [({term: Atom(Int(n)), _}, _), _]) =>
      check(string, "literal", "-1", Bigint.to_string(n))
    | _ => Alcotest.fail("expected the first rule's pattern to be -1")
    }
  ),
  test_case(
    "folded float literal under a pattern minus is a literal", `Quick, () =>
    switch (parse_term("case 0.0 | -^^fold(1.5) => 1 | _ => 0 end").term) {
    | Match(_, [({term: Atom(Float(f)), _}, _), _]) =>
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
  | Parens({term: Tuple(es), _}) =>
    es
    |> List.map(~f=(e: Language.Exp.t) =>
         switch (e.term) {
         | TupLabel({term: Label(l), _}, _) => l
         | _ => "not a label"
         }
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
    "type T = (x=Bool).^^fold(?) in ?",
  ),
  no_static_errors(
    "folded quoted type projection is a label",
    {|type T = (`Int`=Bool).^^fold(`Int`) in ?|},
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
    | Dot(_, {term: Label("x"), _}) => ()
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

let malformed_module_test =
  test_case("parenthesized module name binds nothing", `Quick, () =>
    switch (parse_term("module (m) = 1 in m").term) {
    | ModuleExp({term: MultiHole(_), _} as mp, _, _) =>
      check(list(string), "bound names", [], Language.MPat.names(mp))
    | _ => Alcotest.fail("expected a malformed module pattern")
    }
  );

/* Derivation `f()` / `L()`: ApEmpty had a Drv(Exp) row but no arm */
let drv_ap_empty_tests = [
  test_case("drv f() parses as an application", `Quick, () =>
    switch (parse_term("of_jdmt f() end").term) {
    | DrvQuote(Exp({term: Ap(_, {term: Triv, _}), _}), _) => ()
    | _ => Alcotest.fail("expected DrvQuote(Ap(f, ()))")
    }
  ),
  test_case("drv L() parses as an injection", `Quick, () =>
    switch (parse_term("of_jdmt L() end").term) {
    | DrvQuote(Exp({term: InjL({term: Triv, _}), _}), _) => ()
    | _ => Alcotest.fail("expected DrvQuote(InjL(()))")
    }
  ),
  reprint_test("drv f() reprints as f()", "of_jdmt f() end"),
];

let tests = (
  "MakeTerm.FormCoverage",
  [form_coverage_test, malformed_module_test]
  @ folded_ctor_tests
  @ folded_neg_literal_tests
  @ folded_label_tests
  @ drv_ap_empty_tests,
);
