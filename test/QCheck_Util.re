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

/* Like arb_exp, over every Menhir AST constructor; see AST.arb_exp_full for
 * size. */
let arb_exp_full = (~size=?, ()) => core_exps(AST.arb_exp_full(~size?, ()));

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

let arb_typ_full = (~size=?, ()) => core_typs(AST.arb_typ_full(~size?, ()));

/* What an expression of gen_program is: one of these */
type program_sort =
  | Int
  | Bool;

let sort_name =
  fun
  | Int => "Int"
  | Bool => "Bool";

/* The text of a program for the evaluator, over several lines: names are bound,
   and it ends, as no function calls itself. Definitions, also inside
   definitions, functions and modules, nested modules, casts to and from `?`,
   tests, `case`, and conditions that leave out a part. With `stuck` also what
   never gets a value: holes, unbound names, divisions by zero and annotations
   of the wrong type. arb_exp draws more forms, but its names seldom meet and
   its programs need not end. */
let gen_program = (~stuck: bool): Gen.t(string) => {
  let sp = Printf.sprintf;
  rs => {
    let names = ref(0);
    let fresh = prefix => {
      incr(names);
      sp("%s%d", prefix, names^);
    };
    let pick = weighted => Gen.oneof_list_weighted(weighted, rs, ());
    let sort = () => Gen.oneof_list([Int, Int, Bool], rs);
    /* `scope`: the texts of what is bound, with their sorts */
    let rec exp = (scope, fuel, sort) => {
      let part = (~scope=scope, sort) =>
        sp("(%s)", exp(scope, fuel / 2, sort));
      let rest = (scope, sort) => exp(scope, fuel - 1, sort);
      let infix = (op, sort) => {
        let left = part(sort);
        sp("%s %s %s", left, op, part(sort));
      };
      let literal = () =>
        switch (sort) {
        | Int => string_of_int(Gen.int_bound(3, rs))
        | Bool => string_of_bool(Gen.bool(rs))
        };
      let leaf = () =>
        switch (List.filter(scope, ~f=((_, s)) => Poly.equal(s, sort))) {
        | [] => literal()
        | bound =>
          pick([(1, literal), (3, () => fst(Gen.oneof_list(bound, rs)))])
        };
      let never = () =>
        Gen.oneof_list(["?", "nope", "(1 / 0; " ++ literal() ++ ")"], rs);
      let compound = () =>
        switch (sort) {
        | Int => infix(Gen.oneof_list(["+", "*"], rs), Int)
        | Bool =>
          pick([
            (2, () => infix("&&", Bool)),
            (2, () => infix("||", Bool)),
            (1, () => infix("<", Int)),
          ])
        };
      let if_ = () => {
        let condition = part(Bool);
        let yes = part(sort);
        sp("if %s then %s\nelse %s", condition, yes, part(sort));
      };
      let case = () => {
        let (scrutinee, x) = (part(Int), fresh("x"));
        let zero = part(sort);
        let other = part(~scope=[(x, Int), ...scope], sort);
        sp("case %s\n| 0 => %s\n| %s => %s end", scrutinee, zero, x, other);
      };
      let let_ = () => {
        let (binding, bound) = binding(scope, fuel);
        sp("%s in\n%s", binding, rest(bound @ scope, sort));
      };
      let seq = () => {
        let test = part(Bool);
        sp("test %s end;\n%s", test, rest(scope, sort));
      };
      let before = () => {
        let form =
          Gen.oneof_list(
            [
              sp("type %s = Int in", fresh("T")),
              "use Int in",
              "pause 1 in",
            ],
            rs,
          );
        sp("%s\n%s", form, rest(scope, sort));
      };
      fuel <= 1
        ? stuck ? pick([(9, leaf), (1, never)]) : leaf()
        : pick([
            (1, leaf),
            (2, compound),
            (1, if_),
            (1, case),
            (8, let_),
            (1, seq),
            (1, before),
          ]);
    }
    /* `let` or `module` up to its end, and what it binds */
    and binding = (scope, fuel) => {
      let value = () => {
        let (x, sort) = (fresh("v"), sort());
        let annotation =
          Gen.oneof_list(["", " : ?", " : " ++ sort_name(sort)], rs);
        let def = exp(scope, fuel / 2, sort);
        (sp("let %s%s = %s", x, annotation, def), [(x, sort)]);
      };
      /* A cast that fails, around what leaves out a part */
      let miscast = () => {
        let x = fresh("v");
        let op = Gen.oneof_list(["false &&", "true ||"], rs);
        let skipped = exp(scope, fuel / 2, Bool);
        (sp("let %s : Int = %s (%s)", x, op, skipped), [(x, Int)]);
      };
      let function_ = () => {
        let (f, x, sort) = (fresh("f"), fresh("x"), sort());
        let body = exp([(x, Int), ...scope], fuel / 2, sort);
        (
          sp("let %s = fun %s -> %s", f, x, body),
          [(sp("%s(%d)", f, Gen.int_bound(3, rs)), sort)],
        );
      };
      let module_ = () => {
        let m = fresh("M");
        let rec items = (scope, n) =>
          if (n == 0) {
            ([], []);
          } else {
            let (item, bound) =
              pick([
                (5, () => binding(scope, fuel / 2)),
                (1, () => ("test 1 == 1 end", [])),
                (1, () => (sp("type %s = Int", fresh("T")), [])),
              ]);
            let (items, bounds) = items(bound @ scope, n - 1);
            ([item, ...items], bound @ bounds);
          };
        let (items, bound) = items(scope, Gen.int_range(1, 3, rs));
        (
          sp("module %s = {\n%s\n}", m, String.concat(~sep=";\n", items)),
          List.map(bound, ~f=((x, sort)) => (m ++ "." ++ x, sort)),
        );
      };
      fuel <= 1
        ? value()
        : pick(
            [(4, value), (1, function_), (2, module_)]
            @ (stuck ? [(1, miscast)] : []),
          );
    };
    exp([], Gen.int_range(4, 12, rs), sort());
  };
};
