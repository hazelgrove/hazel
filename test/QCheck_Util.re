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
       ~ctx=ExpToSegment.in_scope_everywhere,
       ~settings=ExpToSegment.Settings.editable(~inline=true),
       _,
     )
  |> Printer.of_segment(~holes="?", _);

/* A dynamic error hole is stripped before printing, but the parenthesizer,
   which strips it, does not go into modules, and the printer raises on one it
   finds there. So strip them here, everywhere. */
let rec strip_error_hole = (continue, e: Exp.t): Exp.t =>
  switch (e.term) {
  | DynamicErrorHole(inner, _) => strip_error_hole(continue, inner)
  /* Every other form is kept, with the stripping done inside it: also right
     for a form added later. */
  | _ => continue(e)
  };

let print_generated = (~settings, e: AST.exp): string =>
  Conversion.Exp.of_menhir_ast(e)
  |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh())
  |> Exp.map_term(~f_exp=strip_error_hole)
  |> ExpToSegment.exp_to_segment(
       ~ctx=ExpToSegment.in_scope_everywhere,
       ~settings,
     )
  |> Printer.of_segment(~holes="?", ~refractors=[]);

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
 * that neither print nor parse. */
let arb_exp_full = (~size=?, ~fuel=?, ~loose_rules=false, ()) => {
  let exps = core_exps(AST.arb_exp_full(~size?, ~fuel?, ()));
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

/**
 * Render a type as editable syntax, for QCheck counterexamples and Alcotest
 * failure output. The `Typ.show` deriver prints the whole IdTagged record,
 * which buries the type in annotation noise.
 */
let show_core_typ = typ =>
  typ
  |> TypToSegment.typ_to_segment(
       ~ctx=ExpToSegment.in_scope_everywhere,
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

/* Replace the i-th whitespace run according to choices[i mod len]:
   0 → single space, 1 → double space, 2 → newline, 3 → newline+indent,
   4 → space, newline, space, 5 → a comment. String literals and quoted labels are left
   untouched. */
let fuzz_whitespace = (choices: array(int), s: string): string => {
  let buf = Core.Buffer.create(String.length(s) + 32);
  let n = String.length(s);
  let n_choices = Array.length(choices);
  let is_quote = c => Char.equal(c, '"') || Char.equal(c, '`');
  let rec go = (i: int, run_idx: int, quote: option(char)) =>
    if (i >= n) {
      ();
    } else {
      let c = s.[i];
      if (Option.is_some(quote)) {
        Core.Buffer.add_char(buf, c);
        switch (c) {
        | c when Option.equal(Char.equal, quote, Some(c)) =>
          go(i + 1, run_idx, None)
        | _ => go(i + 1, run_idx, quote)
        };
      } else if (Char.equal(c, ' ')
                 || Char.equal(c, '\n')
                 || Char.equal(c, '\t')) {
        /* consume the whole run */
        let j = ref(i);
        while (j^ < n
               && (
                 Char.equal(s.[j^], ' ')
                 || Char.equal(s.[j^], '\n')
                 || Char.equal(s.[j^], '\t')
               )) {
          incr(j);
        };
        let replacement =
          switch (n_choices == 0 ? 0 : choices[run_idx mod n_choices]) {
          | 0 => " "
          | 1 => "  "
          | 2 => "\n"
          | 3 => "\n  "
          | 5 => " #comment# "
          | _ => " \n "
          };
        Core.Buffer.add_string(buf, replacement);
        go(j^, run_idx + 1, None);
      } else {
        Core.Buffer.add_char(buf, c);
        go(i + 1, run_idx, is_quote(c) ? Some(c) : None);
      };
    };
  go(0, 0, None);
  Core.Buffer.contents(buf);
};

/* Dynamic errors have no spelling in editable syntax. Parenthesizing
   normally discards them but does not visit every position, e.g. the
   hint of a test. Strip them everywhere before printing a program. */
let rec strip_error_hole = (continue, e: Exp.t): Exp.t =>
  switch (e.term) {
  | DynamicErrorHole(inner, _) => strip_error_hole(continue, inner)
  /* Every other form is kept, with the stripping done inside it: also right
     for a form added later. */
  | _ => continue(e)
  };

/* [arb_exp_full] draws every form, but rarely a long chain with members
   before and after a local binding. Put its expressions in those positions
   too, including statements in member position. Keep the unwrapped cases,
   and some behind a fold, where the enclosing item owns their errors. */
let arb_program = (~root=Sort.Exp, ()) => {
  let fold = e => {
    let model =
      FoldProj.M.init(Exp(e))
      |> Option.value_exn
      |> FoldProj.M.sexp_of_model
      |> Sexplib.Sexp.to_string;
    Exp.fresh(
      Projector(
        {
          kind: Fold,
          model,
        },
        e,
      ),
    );
  };
  let program = ((shape, e)) => {
    let e = Exp.map_term(~f_exp=strip_error_hole, e);
    let rec module_ = (depth, def) =>
      depth == 0
        ? def
        : Exp.fresh(
            Module([
              Mod.fresh(
                ModType(
                  TPat.fresh(Var(TyVar.of_written("T"))),
                  Typ.fresh_atom(Int),
                ),
              ),
              Mod.fresh(
                ModLet(Pat.fresh(Var("x")), module_(depth - 1, def)),
              ),
              Mod.fresh(ModExp(Exp.fresh(Test(Exp.fresh(Var("x")))))),
            ]),
          );
    let after =
      Exp.fresh(
        Theorem(
          Pat.fresh(Var("a")),
          Exp.fresh(Atom(Bool(true))),
          Exp.fresh(
            Let(
              Pat.fresh(Var("y")),
              Exp.fresh(Var("x")),
              Exp.fresh(Var("y")),
            ),
          ),
        ),
      );
    /* At Mod draw a real list of members, including chains read
       as a single member. A program can finish on a declaration. */
    let members = items => Exp.fresh(Module(items));
    let statement = e =>
      Sort.equal(root, Mod) ? members([Mod.of_exp(e)]) : e;
    switch (shape) {
    | `Plain => statement(e)
    | `Fold => statement(fold(module_(1, e)))
    | `Statements =>
      members([Mod.of_exp(e), Mod.of_exp(Exp.fresh(Var("last")))])
    | `Members(depth) when Sort.equal(root, Mod) =>
      let name = MPat.fresh(Var("M"));
      let mod_ = Mod.fresh(ModuleMod(name, module_(depth, e)));
      switch (depth) {
      | 1 => module_(depth, e)
      | 2 => members([mod_, Mod.of_exp(after)])
      | _ =>
        members([mod_, Mod.fresh(ModLet(Pat.fresh(Var("last")), after))])
      };
    | `Members(depth) =>
      Exp.fresh(ModuleExp(MPat.fresh(Var("M")), module_(depth, e), after))
    };
  };
  let shapes =
    oneof_list([
      `Plain,
      `Members(1),
      `Members(2),
      `Members(3),
      `Fold,
      `Statements,
    ]);
  map(program, pair(shapes, arb_exp_full(~size=10, ~fuel=2, ())))
  |> set_print(show_core_exp);
};

/* Programs, as text, in which many bindings share few names: a definition may
   read an outer variable of its own name, and a parameter, a `case` rule or a
   module's member may hide one. They have the forms that bind in different
   ways: plain, annotated, tuple, function (with `fun` or without) and recursive
   `let`s, modules (annotated, nested, and read by their labels), type aliases,
   recursive types with constructors named like modules, and quoted derivation
   terms. All end, as a recursive call is on a smaller number, and most are well
   typed. */
let gen_shadowing = (~quick): Gen.t(string) => {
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
            /* The parameter can take the field or the whole tuple. */
            let* label = oneof_list(["x", "y"]);
            oneof_list([
              (x, sp("fun %s -> %s", y, body)),
              (sp("%s : Int -> Int", x), sp("fun %s -> %s", y, body)),
              (
                sp("%s : (%s=Int) -> Int", x, label),
                sp("fun %s -> %s", y, body),
              ),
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
    /* A quick rename still enters a module and its signature. Keep
       just one member per level because each use runs the editor again. */
    let* n = quick ? return(1) : int_range(1, 3);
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
      (4, value(scope, quick ? 1 : 2)),
      (
        2,
        return((
          "module M = { let item = 1 } in let m : ? = M in let read = m.item",
          [(`Int, "read")],
        )),
      ),
      (1, return(("let unfinished = ?", [(`Int, "unfinished")]))),
      (
        1,
        return((
          "module Outer = { module Inner : { let item : Int } = { let item = ^^fold(1) } } in module Alias = Outer.Inner in let read = Alias.item",
          [(`Int, "read")],
        )),
      ),
      (
        1,
        return((
          "module Numbers = { type Count = Int } in let number : Numbers.Count = use Numbers.Count in 1",
          [(`Int, "number")],
        )),
      ),
      (3, modul(1, scope)),
      (1, alias(scope)),
      (1, sum),
      (2, hiding(scope)),
      (1, quoted(scope)),
    ]);
  let* n = quick ? return(1) : int_range(1, 4);
  let* (bindings, scope) = sequence(n, top, []);
  let* result = int(scope, quick ? 1 : 2);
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
/* The text of a program for the evaluator, over several lines: names are bound,
   and it ends, as no function calls itself. Definitions, also inside
   definitions, functions and modules, casts to and from `?`, and what leaves
   out a part (`if`, `case`, `&&`). With `stuck` also what never gets a value:
   holes, unbound names, divisions by zero and a cast that fails. Every
   expression is an Int. */
let gen_program =
    (
      ~stuck: bool,
      ~max_fuel,
      ~needs: [
         | `Any
         | `Function
         | `Literal
       ],
    )
    : Gen.t(string) => {
  let sp = Printf.sprintf;
  rs => {
    let body_present = ref(false);
    let literal_present = ref(false);
    let names = ref(0);
    let fresh = prefix => {
      incr(names);
      sp("%s%d", prefix, names^);
    };
    let pick = weighted => Gen.oneof_list_weighted(weighted, rs, ());
    let rec exp = (scope, fuel) => {
      let part = () => exp(scope, fuel / 2);
      let rest = scope => exp(scope, fuel - 1);
      let leaf = () => {
        let x = Gen.oneof_list(["1", "2", ...scope @ scope], rs);
        if (String.equal(x, "2") || String.is_suffix(x, ~suffix="(2)")) {
          literal_present := true;
        };
        x;
      };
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
        let body = rest(scope);
        let prefix = Gen.oneof_list(forms, rs);
        /* A bare semicolon in a module separates members. Keep the test
           and its continuation together even inside a member's body. */
        let text = sp("%s\n%s", prefix, body);
        String.equal(prefix, "test true end;") ? sp("(%s)", text) : text;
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
        if (!String.equal(body, "?")) {
          body_present := true;
        };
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
    /* Keep the draw. Supply only the missing edit target. Fresh names
       start at 1, so the new binder cannot change what the text reads. */
    let text = exp([], Gen.int_range(4, max_fuel, rs));
    switch (needs) {
    | `Function when ! body_present^ =>
      sp("let f0 = fun x0 -> x0 + (%s) in\nf0(2)", text)
    | `Literal when ! literal_present^ => sp("let v0 = 2 in\n%s", text)
    | `Any
    | `Function
    | `Literal => text
    };
  };
};
