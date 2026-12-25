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
let core_of_menhir_exp = (menhir_exp: AST.exp): Exp.t =>
  Conversion.Exp.of_menhir_ast(menhir_exp)
  |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh());

let core_exps = (menhir_arb: arbitrary(AST.exp)): arbitrary(Exp.t) =>
  map(
    ~rev=
      (core_exp: Exp.t) =>
        core_exp
        |> Grammar.map_exp_annotation(_ => false)
        |> Conversion.Exp.of_core,
    core_of_menhir_exp,
    menhir_arb,
  )
  |> set_print(show_core_exp);

/* One draw in five from the first, which is of labels. */
let or_labeled = (labeled: Gen.t('a), arb: arbitrary('a)): arbitrary('a) =>
  set_gen(Gen.oneof_weighted([(4, arb.gen), (1, labeled)]), arb);

/**
 * An arbitrary generator for expressions of type `Exp.t`.
 * This uses the generator from the menhirParser AST to produce random instances of `Exp.t`
 * for property-based testing.
 */
let arb_exp = (~minimal_idents: bool, size: int) => {
  let arb = AST.arb_exp(~minimal_idents, size);
  let any = AST.gen_exp_sized(~minimal_idents);
  core_exps(or_labeled(LabeledPrograms.program(~any, size), arb));
};

/* Like arb_exp, over every Menhir AST constructor; see AST.arb_exp_full for
 * size. */
let arb_exp_full = (~size=?, ()) => {
  let arb = AST.arb_exp_full(~size?, ());
  let labeled = LabeledPrograms.program(~any=_ => arb.gen, 10);
  core_exps(or_labeled(labeled, arb));
};

/* Whether the Menhir grammar is known to lack a form that `exp` prints as, or
   to group it another way than the editor:
   - a sum of several entries without the leading `+`;
   - a type extension in or beside another one or an arrow, which the editor
     nests to the right and binds looser than the arrow;
   - a function's or fixpoint's parameter with an ascription inside an
     ascription or a cons;
   - an addition to an ascription that ends in `?` or a type's name, as in
     `x : ? + 1`, where Menhir takes the `+` for that of a sum type.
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
  let rec ends_as_sum_entry = (t: Typ.t) =>
    switch (t.term) {
    | Unknown(_)
    | Var(_) => true
    | Arrow(_, t) => ends_as_sum_entry(t)
    /* any other form is no entry of a sum or prints in delimiters */
    | _ => false
    };
  let rec ends_in_such_ascription = (e: Exp.t) =>
    switch (e.term) {
    | Asc(_, t) => ends_as_sum_entry(t)
    | BinOp(_, _, e)
    | UnOp(_, e) => ends_in_such_ascription(e)
    /* any other form prints in parentheses beside `+` or ends otherwise */
    | _ => false
    };
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | Fun(p, _, _, _)
    | FixF(p, _, _) when bad_parameter(p) => found := true
    | BinOp(Int(Plus) | Nat(Plus) | SInt(Plus), e1, _)
        when ends_in_such_ascription(e1) =>
      found := true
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
let core_of_menhir_typ = (menhir_typ: AST.typ): Typ.t =>
  Conversion.Typ.of_menhir_ast(menhir_typ)
  |> Grammar.map_typ_annotation(_ => IdTagged.IdTag.fresh());

let core_typs = (menhir_arb: arbitrary(AST.typ)): arbitrary(Typ.t) =>
  map(
    ~rev=
      (core_typ: Typ.t) =>
        core_typ
        |> Grammar.map_typ_annotation(_ => false)
        |> Conversion.Typ.of_core,
    core_of_menhir_typ,
    menhir_arb,
  )
  |> set_print(show_core_typ);

let labeled_typ =
  Gen.(LabeledPrograms.gen_ty(2) >>= LabeledPrograms.typ(~near=true));

let arb_typ = (~minimal_idents: bool, size: int) =>
  core_typs(or_labeled(labeled_typ, AST.arb_typ(~minimal_idents, size)));

let arb_typ_full = (~size=?, ()) =>
  core_typs(or_labeled(labeled_typ, AST.arb_typ_full(~size?, ())));

/* An expression and a type, which one time in five are a labeled tuple and a
   type near its own. */
let arb_exp_and_typ = (~minimal_idents: bool, ~exp: int, ~typ: int) => {
  let any = AST.gen_exp_sized(~minimal_idents);
  let e = AST.arb_exp(~minimal_idents, exp);
  let t = AST.arb_typ(~minimal_idents, typ);
  let gen =
    or_labeled(LabeledPrograms.exp_and_typ(~any, exp), pair(e, t)).gen;
  /* The pair gives the shrinker and the printer of both. */
  pair(core_exps(e), core_typs(t))
  |> set_gen(
       Gen.map(
         ((e, t)) => (core_of_menhir_exp(e), core_of_menhir_typ(t)),
         gen,
       ),
     );
};
