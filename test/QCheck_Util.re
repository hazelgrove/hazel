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

/* The same program written with the sugar for functions and with `fun`, as
   text. Few names, so that functions, their parameters, other binders and free
   variables often share one, and livelits too. Names are also called, in tail
   position and elsewhere. Some lets define two names together, functions or
   not. With ~modules, some functions are items of a module: only statics sees
   through the sugar there, and not substitution or equality. */
let gen_sugar_and_fun = (~modules=false, size: int): Gen.t((string, string)) => {
  open Gen;
  let sp = Printf.sprintf;
  let name = oneof_list(["f", "g", "x"]);
  let both = map(s => (s, s));
  /* The parts, both ways, with the text around and between them. */
  let form = (text, parts) => {
    let fill = parts =>
      List.map2_exn(text, parts @ [""], ~f=(++)) |> String.concat;
    map(
      parts =>
        (fill(List.map(~f=fst, parts)), fill(List.map(~f=snd, parts))),
      flatten_list(parts),
    );
  };
  /* A parameter: as an argument of the sugar, and of a `fun`. */
  let param =
    oneof([
      map(x => (sp("(%s)", x), x), name),
      map(x => (sp("(%s : Int)", x), sp("(%s : Int)", x)), name),
      map2(
        (x, y) => (sp("(%s, %s)", x, y), sp("(%s, %s)", x, y)),
        name,
        name,
      ),
      return(("()", "()")),
    ]);
  let pattern =
    both(
      oneof([
        name,
        oneof_list(["1", "_"]),
        map2(sp("(%s, %s)"), name, name),
      ]),
    );
  let define = def => {
    let* f = name;
    let* params = list_size(int_range(1, 3), param);
    let* returns = bool;
    let+ (def, def') = def;
    let args = String.concat(List.map(~f=fst, params));
    let funs =
      String.concat(List.map(~f=((_, p)) => sp("fun %s -> ", p), params));
    (
      sp("let %s%s%s = %s", f, args, returns ? " : Int" : "", def),
      sp("let %s = %s%s", f, funs, returns ? sp("(%s : Int)", def') : def'),
    );
  };
  let two_names = both(oneof_list(["f, g", "g, x", "x, f"]));
  let rec go = size =>
    if (size <= 0) {
      both(name);
    } else {
      let e = go(size - 1);
      let x = both(name);
      let func = form(["(fun ", " -> ", ")"], [x, e]);
      /* What is defined together: mostly functions, and other values. */
      let part =
        oneof_weighted([(3, func), (1, both(return("1"))), (1, e)]);
      let case = [" | ", " => ", " | ", " => ", " end)"];
      oneof_weighted([
        (1, x),
        (1, form(["(", ", ", ")"], [e, e])),
        (1, form(["(", "; ", ")"], [e, e])),
        (1, func),
        (2, form(["", "(", ")"], [x, e])),
        (1, form(["^", "(", ")"], [x, e])),
        (1, form(["(let ", " = ", " in ", ")"], [x, e, e])),
        (1, form(["(if ", " then ", " else ", ")"], [e, e, e])),
        (2, form(["(case ", ...case], [e, pattern, e, pattern, e])),
        (4, form(["(", " in ", ")"], [define(e), e])),
        (
          2,
          form(
            ["(let (", ") = (", ", ", ") in ", ")"],
            [two_names, part, part, e],
          ),
        ),
        (
          modules ? 1 : 0,
          form(["{ ", "; ", " }"], [define(e), define(e)]),
        ),
      ]);
    };
  go(size);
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

let arb_typ_full = (~size=?, ()) => core_typs(AST.arb_typ_full(~size?, ()));
