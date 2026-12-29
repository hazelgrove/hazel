/* What binds a type name in the types statics records, so that a type shown
   to the user can point back at where its names were bound. */

open Alcotest;
open Language;
open Test_Statics_Prelude;

/* The (rec binder, alias binder) id pairs the alias [name] has in the
   contexts statics recorded for [code]. */
let rec_binder_ids = (name: string, code: string): list((Id.t, Id.t)) => {
  Id.Map.fold(
    statics(parse_exp(code)),
    ~init=[],
    ~f=(~key as _, ~data as info: Info.t, pairs) => {
      let ctx = Info.ctx_of(info);
      /* the binding the written name means in ctx */
      let x =
        Ctx.lookup_in_term(ctx, TyVar.of_written(name))
        |> Option.value(~default=TyVar.of_written(name));
      switch (Ctx.lookup_alias(ctx, x), Ctx.lookup_tvar_id(ctx, x)) {
      | (Some({ term: Rec(tp, _), _ }), Some(id)) => [
          (TPat.rep_id(tp), id),
          ...pairs,
        ]
      | _ => pairs
      };
    },
  );
};

/* The names statics marks as unbound in [code]. */
let unbound_names = (code: string): list(string) =>
  Id.Map.fold(
    statics(parse_exp(code)),
    ~init=[],
    ~f=(~key as _, ~data as info: Info.t, names) =>
    List.filter_map(Info.marks_of(info), ~f=mark =>
      switch (mark) {
      | Mark.TypFreeTypeVariable(name) => Some(name)
      | _ => None
      }
    )
    @ names
  );

/* [exp] below a declaration it does not mention, `type name = Int in`, its ids
   kept, as an edit above it leaves them. */
let below_alias = (name: string, exp: Exp.t): Exp.t =>
  TyAlias(
    Var(TyVar.of_written(name)) |> TPat.fresh,
    Atom(Int) |> Typ.fresh,
    exp,
  )
  |> Exp.fresh;

/* Where a declaration above [exp] that it does not mention changes a type that
   statics records for it, or the elaborated term, compared with the names their
   type variables have there and not up to renaming. */
let changed_below = (name: string, exp: Exp.t): list(string) => {
  let mk = Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)));
  let (before, elab) = mk(exp);
  let (after, elab') = mk(below_alias(name, exp));
  let types = (info: Info.t): list(Typ.t) =>
    switch (info) {
    | InfoExp({ ana, elab_syn_ty, syn_ty, _ }) => [ana, elab_syn_ty, syn_ty]
    | InfoPat({ ana, ty, _ }) => [ana, ty]
    | InfoTyp({ user_term, _ }) => [user_term]
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | InfoDrv(_)
    | Secondary(_) => []
    };
  let body =
    switch (elab'.term) {
    | TyAlias(_, _, body) => body
    /* Elaboration drops an alias. */
    | _ => elab'
    };
  Id.Map.fold(before, ~init=[], ~f=(~key as id, ~data as info, changed) =>
    switch (Id.Map.find(after, id)) {
    | Some(info') when !List.equal(Typ.equal, types(info), types(info')) => [
        "below type "
        ++ name
        ++ ": "
        ++ String.concat(~sep=", ", List.map(types(info), ~f=Typ.show))
        ++ " is now "
        ++ String.concat(~sep=", ", List.map(types(info'), ~f=Typ.show)),
        ...changed,
      ]
    | Some(_)
    /* The tuple that closes a module has another id each time. */
    | None => changed
    }
  )
  @ (
    Equality.syntactic.exp(elab, body)
      ? [] : ["below type " ++ name ++ ": the elaborated term"]
  );
};

let below_any_alias = [
  "let id = typfun a -> fun (x : a) -> x in id@<Int>(3)",
  "typfun a -> fun (x : a) -> typfun b -> fun (y : b) -> (x, y)",
  "let map : poly a, b -> (a -> b, [a]) -> [b] = typfun a, b -> fun (f, xs) -> case xs | [] => [] | h :: t => f(h) :: map@<a, b>(f, t) end in map",
  "typfun a -> type T = + N + C(a, T) in fun (x : T) -> C(?, x)",
  "type Tree(a) = + Leaf + Node(Tree(a), a, Tree(a)) in typfun b -> fun (t : Tree(b)) -> Node(t, ?, Leaf)",
];

let mk = exp =>
  fst(Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp));

let holds = (faults: list(string)): bool =>
  List.is_empty(faults)
  || QCheck.Test.fail_report(String.concat(~sep="\n", faults));

/* The name each type variable in [exp] has, by its id, and that each path of
   types starts at, which may be a module's. */
type names_found = {
  variables: list((Id.t, TyVar.t)),
  roots: list((Id.t, TyVar.t)),
};
let names_in = (exp: Exp.t): names_found => {
  let found = ref([]);
  let roots = ref([]);
  /* Typ.map_term goes to a constructor of a sum as to a type of its name. */
  let constructors = ref([]);
  let f_typ = (continue, ty: Typ.t) => {
    switch (ty.term) {
    | Path(Select(base, _, _)) =>
      let root = Typ.strip_wrappers(base);
      switch (root.term) {
      | Var(_) => roots := [Typ.rep_id(root), ...roots^]
      | _ => ()
      };
    | Var(x) => found := [(Typ.rep_id(ty), x), ...found^]
    | Sum(ctrs) =>
      constructors :=
        List.concat_map(
          ctrs,
          ~f=
            fun
            | ConstructorMap.Variant(_, { ids, _ }, _) => ids
            | BadEntry(_) => [],
        )
        @ constructors^
    /* The names of any other form are in a type inside. */
    | _ => ()
    };
    continue(ty);
  };
  ignore(Exp.map_term(~f_typ, exp): Exp.t);
  let is_in = (ids, (id, _)) => List.mem(ids, id, ~equal=Id.equal);
  let (roots, variables) = List.partition_tf(found^, ~f=is_in(roots^));
  {
    variables: List.filter(variables, ~f=one => !is_in(constructors^, one)),
    roots,
  };
};

/* [ty] without the parentheses a parsed proposition has around it. */
let rec unparenthesized = (ty: Typ.t): Typ.t =>
  switch (ty.term) {
  | Parens(ty) => unparenthesized(ty)
  /* Any other type is as it is. */
  | _ => ty
  };

/* A proposition in a type is resolved without statics, which goes through it
   too and finds what each name in it means. A name must stand for the binding
   that it has there, or be left as written if the proposition binds it. */
let misread_in_propositions = (map: Statics.Map.t): list(string) =>
  Id.Map.fold(map, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
    switch (info) {
    | InfoPat({
        user_term: { term: Asc(_, annotation), _ },
        ty,
        ctx: outside,
        _,
      }) =>
      switch (unparenthesized(annotation).term, unparenthesized(ty).term) {
      | (ProofOf(written), ProofOf(resolved)) =>
        let resolved = names_in(resolved);
        let misread = (~meant, written, resolved) =>
          List.filter_map(
            written,
            ~f=((id, x)) => {
              let x = TyVar.of_written(TyVar.written(x));
              let expected =
                switch (Id.Map.find(map, id)) {
                | Some(InfoTyp({ ctx, _ })) =>
                  meant(ctx, x)
                  |> Option.filter(~f=y =>
                       Option.is_some(Ctx.lookup_tvar(outside, y))
                       || Option.is_some(Ctx.lookup_var_named(outside, y))
                     )
                  |> Option.value(~default=x)
                /* Statics has an info for every type. */
                | _ => Alcotest.fail("no info for " ++ TyVar.show(x))
                };
              let is = List.Assoc.find_exn(resolved, id, ~equal=Id.equal);
              TyVar.equal(is, expected)
                ? None
                : Some(TyVar.show(is) ++ " for " ++ TyVar.show(expected));
            },
          );
        let written = names_in(written);
        misread(
          ~meant=Ctx.lookup_in_term,
          written.variables,
          resolved.variables,
        )
        @ misread(
            ~meant=
              (ctx, x) =>
                Ctx.lookup_module_root(ctx, TyVar.written(x))
                |> Option.map(~f=(v: Ctx.var_entry) => v.name),
            written.roots,
            resolved.roots,
          )
        @ acc;
      | _ => acc
      }
    /* Every proposition that is drawn is in the annotation of a `let`. */
    | _ => acc
    }
  );

/* The errors, each at its term. */
let marks_of = (exp: Exp.t): list(string) =>
  Id.Map.fold(mk(exp), ~init=[], ~f=(~key as id, ~data as info, acc) =>
    List.map(Info.marks_of(info), ~f=mark =>
      Id.to_string(id) ++ ": " ++ Mark.Variants.to_name(mark)
    )
    @ acc
  );

/* Each `typfun`'s binder with an id of its own. */
let with_own_binders = (exp: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (continue, e) => {
        let e: Exp.t = continue(e);
        switch (e.term) {
        | TypFun(tp, body, name) => {
            ...e,
            term: TypFun(TPat.fresh(tp.term), body, name),
          }
        /* No other binder is drawn twice. */
        | _ => e
        };
      },
    exp,
  );

let laws =
  List.concat([
    QuickAndSlow.law(
      ~quick=100,
      ~count=2000,
      "Types that shadow each other are resolved to the bindings they name",
      TypeScopes.arb_program(),
      exp =>
      holds(unresolved_types(mk(exp)))
    ),
    QuickAndSlow.law(
      ~quick=150,
      ~count=2000,
      "A name in a proposition means there what statics finds it to mean",
      TypeScopes.arb_program(),
      exp =>
      holds(misread_in_propositions(mk(exp)))
    ),
    QuickAndSlow.law(
      ~quick=50,
      ~count=2000,
      "A type declared above a program renames nothing in it",
      QCheck.pair(
        TypeScopes.arb_program(),
        QCheck.make(
          QCheck.Gen.oneof_list(["T", "Unrelated"] @ TypeScopes.names),
          ~print=Fn.id,
        ),
      ),
      ((exp, name)) =>
      holds(changed_below(name, exp))
    ),
    QuickAndSlow.law(
      ~quick=100,
      ~count=2000,
      "A `typfun` in a copy of itself binds a type of its own",
      TypeScopes.arb_program(~copies=true, ()),
      exp =>
      List.equal(
        String.equal,
        marks_of(exp),
        marks_of(with_own_binders(exp)),
      )
    ),
  ]);

/* Propositions whose definitions give no type, or do, by what the proposition
   itself declares. */
let declared_in_propositions = {
  let annotated = (declarations, annotation) =>
    "type M = Bool in let p : (proof_of "
    ++ declarations
    ++ " in module M : "
    ++ annotation
    ++ " = { type T = Int; let x = fun y -> y } in ?:M end) = ? in ?";
  [
    annotated("type a = poly q -> q -> q", "a"),
    annotated("type a = poly q -> q -> q in type b = a", "b"),
    "type N = Bool in module M = { type T = Int } in "
    ++ "let p : (proof_of type M = Int in module N = M in ?:N end) = ? in ?",
  ];
};

let tests = (
  "Statics.TypeBinders",
  [
    test_case(
      "a module in a discarded definition cannot bind a type in the body",
      `Quick,
      () => {
        let exp = parse_exp("let _ = (let y = { type T = Int } in 1) in 2");
        let m = mk(exp);
        check(list(string), "before", [], unresolved_types(m));
        let id =
          switch (exp.term) {
          | Let(_, _, body) => Exp.rep_id(body)
          /* Plant the error on 2, outside the module's scope. */
          | _ => fail("expected a let")
          };
        let info = Option.value_exn(Statics.Map.lookup_exp(id, m));
        let y = TyVar.of_written("y");
        check(
          bool,
          "outside y",
          true,
          Option.is_none(Ctx.lookup_tvar(info.ctx, y)),
        );
        let ana = Typ.fresh(Var(y));
        let wrong =
          Statics.Map.replace_exp(
            id,
            {
              ...info,
              ana,
            },
            m,
          );
        check(int, "unresolved y", 1, List.length(unresolved_types(wrong)));
      },
    ),
    test_case(
      "an unbound y in a proof stays free under the expression's alias y",
      `Quick,
      () => {
        let check_body = expr => {
          let src = "(type y = Int in " ++ expr ++ ") : proof_of 1 : y.x end";
          let exp = parse_exp(src);
          let m = mk(exp);
          check(list(string), src, [], unresolved_types(m));
          let body =
            switch (exp.term) {
            | Asc({ term: Parens({ term: TyAlias(_, _, body), _ }), _ }, _) => body
            /* The assertion must inspect the body under the alias. */
            | _ => fail("expected an ascribed type declaration")
            };
          let info =
            Option.value_exn(Statics.Map.lookup_exp(Exp.rep_id(body), m));
          switch (unparenthesized(info.ana).term) {
          | ProofOf(proof) =>
            let { variables, roots } = names_in(proof);
            check(
              list(option(string)),
              "free type name in the expected proof",
              [Some("y")],
              List.map(variables @ roots, ~f=((_, x)) =>
                TyVar.as_written(x)
              ),
            );
          /* A missing proposition would make the scope check vacuous. */
          | _ => fail("expected a proof type")
          };
          /* Only the occurrence in the proposition is excused. Plant
             another unresolved y under the local alias in the same type. */
          let local = Typ.fresh(Var(TyVar.of_written("y")));
          let ana = Typ.fresh(Arrow(info.ana, local));
          let wrong =
            Statics.Map.replace_exp(
              Exp.rep_id(body),
              {
                ...info,
                ana,
              },
              m,
            );
          check(
            bool,
            "missed a second free y",
            false,
            List.is_empty(unresolved_types(wrong)),
          );
        };
        /* Neither a value nor a module inside the body binds the y
           planted on the body itself. */
        List.iter(
          ["1", "let y = 1 in 1", "let y = { type T = Int } in 1"],
          ~f=check_body,
        );
      },
    ),
    test_case(
      "a proposition's own `type` says what an annotation and a module's name give",
      `Quick,
      () =>
      List.iter(declared_in_propositions, ~f=code =>
        check(
          list(string),
          code,
          [],
          misread_in_propositions(statics(parse_exp(code))),
        )
      )
    ),
    test_case(
      "an alias is in scope in its definition where its recursion is not seen",
      `Quick,
      () =>
      check(
        list(string),
        "unbound names",
        [],
        /* The second T's definition names it inside a hole, which
           recursive_def does not look into, so it is not recursive; the
           T there still means the alias being defined. */
        unbound_names("type T = Int in type T = T T in 1"),
      )
    ),
    test_case(
      "a recursive alias's rec type is bound by the alias's own pattern",
      `Quick,
      () => {
        let pairs =
          rec_binder_ids("E", "type E = Int -> E in fun (g : E) -> g");
        check(
          bool,
          "the alias is in some context",
          false,
          List.is_empty(pairs),
        );
        List.iter(pairs, ~f=((rec_binder, alias)) =>
          check(
            string,
            "the rec binder's id",
            Id.to_string(alias),
            Id.to_string(rec_binder),
          )
        );
      },
    ),
    test_case(
      "a parameterized recursive alias's rec type is bound by the alias's head pattern",
      `Quick,
      () => {
        let pairs =
          rec_binder_ids(
            "L",
            "type L(a) = + Nil + Cons(a, L(a)) in fun (xs : L(Int)) -> xs",
          );
        check(
          bool,
          "the parameterized alias is in some context",
          false,
          List.is_empty(pairs),
        );
        List.iter(pairs, ~f=((rec_binder, alias)) =>
          check(
            string,
            "the rec binder's id",
            Id.to_string(alias),
            Id.to_string(rec_binder),
          )
        );
      },
    ),
    /* Under the `typfun`, `f@<Int>` is a `rec T` with the id of the alias T's
       and another definition. Taken for the alias, its T would be the one that
       U stands for. */
    test_case(
      "a recursive type is not the alias of its name once its definition has changed",
      `Quick,
      () => {
        let errors = (first, second) =>
          Printf.sprintf(
            "let f = typfun a -> fun n : Int -> type T = + N + C(a, T) in type U = T in let l = [%s, %s] in (N : T) in f",
            first,
            second,
          )
          |> Test_Statics_FamilyMeet.errors
          |> List.length;
        let (at_int, written) = (
          "f@<Int>(n)",
          "(N : (rec X -> + N + C(Int, U)))",
        );
        check(int, "errors", 1, errors(at_int, written));
        check(int, "errors, swapped", 1, errors(written, at_int));
        check(
          int,
          "errors, without U",
          0,
          errors(at_int, "(N : (rec X -> + N + C(Int, X)))"),
        );
      },
    ),
    test_case(
      "a type declared above a program renames no type variable in it",
      `Quick,
      () =>
      List.iter(
        below_any_alias,
        ~f=src => {
          let exp = parse_exp(src);
          List.iter(["a", "b", "T", "Tree", "Unrelated"], ~f=name =>
            check(
              list(string),
              "type " ++ name ++ " above " ++ src,
              [],
              changed_below(name, exp),
            )
          );
        },
      )
    ),
    /* Checked again, as a step does, an elaborated term has the names statics
       gave its binders, and a proof type in it what was written. */
    test_case(
      "a proof type in an elaborated term still means the variable it names",
      `Quick,
      () => {
        let errors_of = exp =>
          Test_Statics_Prelude.errors(statics(exp))
          |> List.concat_map(~f=snd)
          |> List.map(~f=Mark.show);
        let exp =
          parse_exp(
            "typfun a -> fun (p : proof_of (fun (x : a) -> true)(?) end) -> p",
          );
        let (_, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        check(list(string), "as written", [], errors_of(exp));
        check(list(string), "elaborated", [], errors_of(elab));
      },
    ),
    /* [statics] fails on a type that is not resolved. */
    test_case(
      "the type of a theorem and of a proof names the types above it",
      `Quick,
      () =>
      List.iter(
        [
          "type T = Int in theorem p = (1 : T) == 1 in p",
          "type T = Int in proof_object (1 : T) == 1 end",
        ],
        ~f=src =>
        check(
          list(string),
          src,
          [],
          Test_Statics_Prelude.errors(statics(parse_exp(src)))
          |> List.concat_map(~f=snd)
          |> List.map(~f=Mark.show),
        )
      )
    ),
    test_case(
      "a module in a proof_of can share its name with an outer type",
      `Quick,
      () => {
        let errors_of = src =>
          Test_Statics_Prelude.errors(statics(parse_exp(src)))
          |> List.concat_map(~f=snd)
          |> List.map(~f=Mark.show);
        List.iter(
          [
            "type M = Int in let p : proof_of module M = { type T = Bool; let x = true } in (M.x : M.T) == true end = ? in p",
            "type M = Int in let p : proof_of { module M = { type T = Bool; let x = true }; let y : M.T = M.x }.y == true end = ? in p",
            "type m = Int in let p : proof_of let m = { type T = Bool; let x = true } in (m.x : m.T) == true end = ? in p",
            "type m = Int in let p : proof_of let (x=m) = (x={ type T = Bool; let x = true }) in (true : m.T) == true end = ? in p",
            "type m = Int in let p : proof_of let f(m) = { type T = Bool; let x = (m : Int) } in f(1).x == 1 end = ? in p",
            "type m = Int in let p : proof_of let m(x) = { type T = Bool; let y = x } in (1 : m) == 1 end = ? in p",
            "type M = Int in let p : proof_of module M = { let x = 1 } in (M.x : M) == 1 end = ? in p",
            "type M = Int in let p : proof_of module M = { type T = Bool } in module N = M in module M = N in (true : M.T) == true end = ? in p",
            "type M = Int in let p : proof_of module M = { module I = { type T = Bool } } in (true : M.I.T) == true end = ? in p",
            /* M is used as a value in the proof. Keep it in scope. */
            "module M = { type T = Bool } in type N = Int in let p : proof_of module N = M in (true : N.T) == true end = ? in 0",
          ],
          ~f=src =>
          check(list(string), src, [], errors_of(src))
        );
      },
    ),
    /* `z` has the type `n` that is declared above in each of these, and the two
       propositions differ. */
    test_case(
      "a value of a type's name in a proof_of is no type, be it a module",
      `Quick,
      () => {
        let mismatches = (~above, binding) => {
          let p = "proof_of " ++ binding ++ " in (fun (z : n) -> true)(?) end";
          above
          ++ "type n = Int in let p : "
          ++ p
          ++ " = ? in type n = Bool in (p : "
          ++ p
          ++ ")"
          |> parse_exp
          |> statics
          |> Test_Statics_Prelude.errors
          |> List.length;
        };
        List.iter(
          [
            ("", "let n = 1"),
            ("", "let n = { type T = Bool; let x = 1 }"),
            (
              "module M = { type T = Int } in type S = + M + B in ",
              "let n = M",
            ),
            (
              "type S = + M + B in ",
              "module M = { type T = Bool } in let n = M",
            ),
            (
              "",
              "let n : { type T = Bool; let x : a -> a } = { type T = Bool; let x = fun y -> y }",
            ),
            /* A proposition in the proposition */
            (
              "",
              "let q : proof_of let n = { type T = Bool; let x = 1 } in (fun (z : n) -> true)(?) end = ? in let n = { type T = Bool; let x = 1 }",
            ),
          ],
          ~f=((above, binding)) =>
          check(int, above ++ binding, 1, mismatches(~above, binding))
        );
      },
    ),
    /* The outer and sibling names both stand for Int in these propositions. */
    test_case(
      "A proof_of below a signature's type has the type's definition",
      `Quick,
      () =>
      check(
        list(string),
        "transparent names in a proposition",
        [],
        parse_exp(
          "let id = typfun a -> fun (x : a) -> x in type T = Int in theorem q = id@<T>(1) == 1 in let m : { type T = Int; let p : proof_of id@<T>(1) == 1 end } = { type T = Int; let p = q } in 1",
        )
        |> statics
        |> Test_Statics_Prelude.errors
        |> List.concat_map(~f=snd)
        |> List.map(~f=Mark.Variants.to_name),
      )
    ),
    /* The outer `x` is of the outer `a`, and the inner `a` is another. */
    test_case(
      "a typfun in a copy of itself does not capture the outer's type",
      `Quick,
      () => {
        let typfun = (tp, x, body) =>
          TypeScopes.(
            G.Exp.typ_fun(
              tp,
              G.Exp.fn(
                G.Pat.asc(G.Pat.var(x), var("a")),
                body,
                None,
                None,
              ),
              None,
            )
          );
        let errors = inner => {
          let outer = TypeScopes.G.TPat.var("a");
          let x_at_a = TypeScopes.(G.Exp.asc(G.Exp.var("x"), var("a")));
          typfun(outer, "x", typfun(inner(outer), "y", x_at_a))
          |> marks_of
          |> List.length;
        };
        check(
          int,
          "another binder",
          1,
          errors(_ => TypeScopes.G.TPat.var("a")),
        );
        check(int, "the same binder", 1, errors(Fn.id));
      },
    ),
  ]
  @ laws,
);
