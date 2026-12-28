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

/* [e] with multiholes in it, most of them in parentheses, around some of its
   expressions, patterns and types: the Menhir generators draw neither. */
let with_multiholes = (e: Exp.t, seed: int): Exp.t => {
  module F = IdTagged.FreshGrammar;
  let rand = Stdlib.Random.State.make([|seed|]);
  let around = (~hole, ~parens, continue, x) => {
    let x = continue(x);
    switch (Stdlib.Random.State.int(rand, 12)) {
    | 0
    | 1 => parens(hole(x))
    | 2 => hole(x)
    | _ => x
    };
  };
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        around(
          ~hole=e => F.Exp.multi_hole([Exp(e), Exp(F.Exp.int(1))]),
          ~parens=F.Exp.parens(_),
          continue,
          e,
        ),
    ~f_pat=
      (continue, p) =>
        around(
          ~hole=p => F.Pat.multi_hole([Pat(p), Pat(F.Pat.var("x"))]),
          ~parens=F.Pat.parens(_),
          continue,
          p,
        ),
    ~f_typ=
      (continue, t) =>
        around(
          ~hole=
            t =>
              F.Typ.unknown(Hole(MultiHole([Typ(t), Typ(F.Typ.int())]))),
          ~parens=F.Typ.parens(_),
          continue,
          t,
        ),
    e,
  );
};

/* Whether the Menhir grammar is known to lack a form that `exp` prints as, or
   to group it another way than the editor:
   - a sum of several entries without the leading `+`;
   - a type extension in or beside another one or an arrow, which the editor
     nests to the right and binds looser than the arrow;
   - a function's or fixpoint's parameter with an ascription inside an
     ascription or a cons.
   Properties that compare the two parsers skip these and nothing else, so that
   any other form Menhir rejects fails them. */
let outside_menhir_grammar = (exp: Exp.t): bool => {
  let found = ref(false);
  let is_ext = (t: Typ.t) =>
    switch (t.term) {
    | ProdExtension(_) => true
    /* only this form is asked for */
    | _ => false
    };
  let is_ext_or_arrow = (t: Typ.t) =>
    switch (t.term) {
    | Arrow(_) => true
    /* only the two forms are asked for */
    | _ => is_ext(t)
    };
  let f_typ = (continue, t: Typ.t) => {
    switch (t.term) {
    | Sum([_, _, ..._]) => found := true
    | ProdExtension(t1, t2) when is_ext_or_arrow(t1) || is_ext_or_arrow(t2) =>
      found := true
    | Arrow(t1, t2) when is_ext(t1) || is_ext(t2) => found := true
    /* only the forms above are looked for */
    | _ => ()
    };
    continue(t);
  };
  let rec has_ascription = (p: Pat.t) =>
    switch (p.term) {
    | Asc(_) => true
    | Cons(p1, p2) => has_ascription(p1) || has_ascription(p2)
    /* any other form is atomic or has delimiters around its parts */
    | _ => false
    };
  let bad_parameter = (p: Pat.t) =>
    switch (p.term) {
    /* The outermost one is read. */
    | Asc(p, _) => has_ascription(p)
    | _ => has_ascription(p)
    };
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | Fun(p, _, _, _)
    | FixF(p, _, _) when bad_parameter(p) => found := true
    /* only the forms above are looked for */
    | _ => ()
    };
    continue(e);
  };
  let _: Exp.t = Exp.map_term(~f_exp, ~f_typ, exp);
  found^;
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

/* The core AST has no comments or projector wrappers. Generate those in
   source, where the editor can materialize them around the generated term. */
let arb_editor_source = size =>
  QCheck.(
    pair(arb_exp(~minimal_idents=true, size), int_range(0, 100))
    |> map(((exp, n)) => {
         let value = Int.to_string(n);
         let body = show_core_exp(exp);
         switch (n mod 4) {
         | 0 => body
         | 1 => "# " ++ value ++ " #\n^^fold(" ++ body ++ ")"
         | 2 => "let x = ^^fold(^^slider(" ++ value ++ ")) in\n# x # " ++ body
         | _ when n mod 8 == 3 =>
           "module M = { let x = " ++ value ++ "; let y = x } in\n" ++ body
         | _ => "let x = " ++ value ++ " in\nlet y = ^^probe(x) in\n" ++ body
         };
       })
    |> set_print(source => source)
  );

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
        sp("%s\n%s", Gen.oneof_list(forms, rs), rest(scope));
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
