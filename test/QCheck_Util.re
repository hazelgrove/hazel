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
