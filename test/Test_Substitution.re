open Alcotest;
open Language;

let exp = testable(Fmt.using(Exp.show, Fmt.string), Equality.semantic.exp);

/* Binder names, list element types and what is in a type's hole compared
   exactly, everything else as in `exp`. */
let named =
  testable(
    Fmt.using(Test_Menhir.print_exp, Fmt.string),
    Equality.equality({
      ...Equality.semantic_settings,
      exp_alpha: false,
      ignore_list_types: false,
      ignore_unknown_provenance: false,
    }).
      exp,
  );

open IdTagged.FreshGrammar;

/* The rules at the top of FreeVars.re, checked on generated environments and
   terms over a few names (so binders often shadow), and over full Hazel
   syntax (QCheck_Util.arb_exp). */
module Rules = {
  module Names = FreeVars.Names;
  module StringMap = Stdlib.Map.Make(String);

  let free_names = (e: Language.Exp.t): Names.t =>
    FreeVars.all(FreeVars.exp(e));

  let show_names = (names: Names.t): string =>
    String.concat(~sep=", ", Names.elements(names));

  /* Whether `e` still contains any Closure or FixF carrying an environment. */
  let has_closure = (e: Language.Exp.t): bool => {
    let found = ref(false);
    let _ =
      Language.Exp.map_term(
        ~f_exp=
          (cont, e) => {
            switch (e.term) {
            | Closure(_)
            | FixF(_, _, Some(_)) => found := true
            | _ => ()
            };
            cont(e);
          },
        e,
      );
    found^;
  };

  /* Expected free names of `Substitution.in_exp(env, e)`: open names less
     those replaced, names free in inserted values, path roots (renamed when
     mapped to a variable), and sealed names. */
  let expected_names = (env, e: Language.Exp.t): Names.t => {
    let names = FreeVars.exp(e);
    let from_roots =
      Names.fold(
        (x, acc) =>
          switch (FreeVars.replacement(env, x)) {
          | Some({ term: Var(y), _ }) => Names.add(y, acc)
          | Some(_)
          | None => Names.add(x, acc)
          },
        names.roots,
        Names.union(names.fixed, names.sealed),
      );
    Names.fold(
      (x, acc) =>
        switch (FreeVars.replacement(env, x)) {
        | Some(value) => Names.union(free_names(value), acc)
        | None => Names.add(x, acc)
        },
      names.vars,
      from_roots,
    );
  };

  /* Walks `e` and its substituted result `r` together, recording any binder
     renamed when its name was neither sealed nor inserted beneath it, and
     returning whether any binder was renamed. */
  let check_renames =
      (env, e: Language.Exp.t, result: Language.Exp.t): (list(string), bool) => {
    let needless = ref([]);
    let any_renamed = ref(false);
    let inserts_of = env =>
      Environment.fold(
        ((x, _), acc) =>
          switch (FreeVars.replacement(env, x)) {
          | Some({ term: Var(z), _ } as value) =>
            StringMap.add(x, (free_names(value), Some(z)), acc)
          | Some(value) => StringMap.add(x, (free_names(value), None), acc)
          | None => acc
          },
        StringMap.empty,
        env,
      );
    let record_binders = (inserts, bound, bound', beneath: FreeVars.t) => {
      let inserted_roots =
        Names.fold(
          (y, acc) =>
            switch (StringMap.find_opt(y, inserts)) {
            | Some((_, Some(z)))
                when !List.mem(bound, y, ~equal=String.equal) =>
              Names.add(z, acc)
            | Some(_)
            | None => acc
            },
          beneath.roots,
          Names.empty,
        );
      let inserted =
        Names.fold(
          (y, acc) =>
            switch (StringMap.find_opt(y, inserts)) {
            | Some((names, _)) when !List.mem(bound, y, ~equal=String.equal) =>
              Names.union(names, acc)
            | Some(_)
            | None => acc
            },
          beneath.vars,
          inserted_roots,
        );
      List.fold2_exn(bound, bound', ~init=inserts, ~f=(acc, x, x') =>
        if (!String.equal(x, x')) {
          any_renamed := true;
          if (!Names.mem(x, inserted) && !Names.mem(x, beneath.sealed)) {
            needless := [x ++ " became " ++ x', ...needless^];
          };
          StringMap.add(x, (Names.singleton(x'), Some(x')), acc);
        } else {
          StringMap.remove(x, acc);
        }
      );
    };
    let rec unasc = (e: Language.Exp.t): Language.Exp.t =>
      switch (e.term) {
      | Asc(e, _)
      | Parens(e)
      | Projector(_, e) => unasc(e)
      /* Any other form is its own head for function-shape detection. */
      | _ => e
      };
    let with_rec_def =
        (
          inserts,
          p: Language.Pat.t,
          def: Language.Exp.t,
          def': Language.Exp.t,
          beneath: FreeVars.t,
        )
        : FreeVars.t =>
      switch (
        Language.Pat.get_num_of_vars(p),
        Language.Exp.get_num_of_functions(unasc(def')),
      ) {
      | (Some(nv), Some(nf)) when nv != 0 && nv == nf =>
        let def_names = FreeVars.exp(def);
        let inserted_roots =
          Names.fold(
            (y, acc) =>
              switch (StringMap.find_opt(y, inserts)) {
              | Some((_, Some(z))) => Names.add(z, acc)
              | Some((_, None))
              | None => acc
              },
            def_names.roots,
            def_names.sealed,
          );
        let inserted_in_def =
          Names.fold(
            (y, acc) =>
              switch (StringMap.find_opt(y, inserts)) {
              | Some((names, _)) => Names.union(names, acc)
              | None => acc
              },
            def_names.vars,
            inserted_roots,
          );
        {
          ...beneath,
          sealed: Names.union(beneath.sealed, inserted_in_def),
        };
      | (Some(_), Some(_) | None)
      | (None, Some(_) | None) => beneath
      };
    let rec walk = (inserts, e: Language.Exp.t, r: Language.Exp.t) =>
      switch (e.term, r.term) {
      | (Closure(env, body), _) => walk(inserts_of(env), body, r)
      | (FixF(p, body, Some(env)), FixF(p', body', None)) =>
        binder(inserts_of(env), p, body, p', body')
      | (Fun(p, body, _, _), Fun(p', body', _, _))
      | (Forall(p, body), Forall(p', body'))
      | (FixF(p, body, None), FixF(p', body', None)) =>
        binder(inserts, p, body, p', body')
      | (Let(p, def, body), Let(p', def', body')) =>
        let (p, def) = SugaredLet.desugar(p, def);
        let (p', def') = SugaredLet.desugar(p', def');
        walk(inserts, def, def');
        let b = Language.Pat.bound_vars(p);
        let b' = Language.Pat.bound_vars(p');
        if (List.length(b) == List.length(b')) {
          let beneath =
            with_rec_def(inserts, p, def, def', FreeVars.exp(body));
          let inserts' = record_binders(inserts, b, b', beneath);
          walk(inserts', body, body');
        };
      | (Theorem(_, def, body), Theorem(_, def', body')) =>
        walk(inserts, def, def');
        walk(inserts,body,body');
      | (ModuleExp(mp, def, body), ModuleExp(mp', def', body')) =>
        let (mp,def) = SugaredLet.desugar_module(mp,def);
        let (mp',def') = SugaredLet.desugar_module(mp',def');
        walk(inserts, def, def');
        switch (Language.MPat.name(mp), Language.MPat.name(mp')) {
        | (Some(x), Some(x')) =>
          let inserts' =
            record_binders(inserts, [x], [x'], FreeVars.exp(body));
          walk(inserts', body, body');
        | _ => walk(inserts, body, body')
        };
      | (Match(scrut, rules), Match(scrut', rules'))
          when List.length(rules) == List.length(rules') =>
        walk(inserts, scrut, scrut');
        List.iter2_exn(rules, rules', ~f=((p, b), (p', b')) =>
          binder(inserts, p, b, p', b')
        );
      | (Module(items), Module(items'))
          when List.length(items) == List.length(items') =>
        let (_, suffixes) = FreeVars.mod_items_suffixes(items);
        let rec walk_items =
                (
                  inserts,
                  items: list(Language.Mod.t),
                  items': list(Language.Mod.t),
                  suffixes,
                ) =>
          switch (items, items', suffixes) {
          | ([item, ...rest], [item', ...rest'], [after, ...rest_s]) =>
            let item = SugaredLet.desugar_item(item);
            let item' = SugaredLet.desugar_item(item');
            let inserts' =
              switch (item.term, item'.term) {
              | (
                  ModLet(p, def) | ModRenamed(_, p, def),
                  ModLet(p', def') | ModRenamed(_, p', def'),
                ) =>
                walk(inserts, def, def');
                let b = Language.Pat.bound_vars(p);
                let b' = Language.Pat.bound_vars(p');
                List.length(b) == List.length(b')
                  ? record_binders(
                      inserts,
                      b,
                      b',
                      with_rec_def(inserts, p, def, def', after),
                    )
                  : inserts;
              | (ModuleMod(mp, def), ModuleMod(mp', def')) =>
                walk(inserts, def, def');
                switch (Language.MPat.name(mp), Language.MPat.name(mp')) {
                | (Some(x), Some(x')) =>
                  record_binders(inserts, [x], [x'], after)
                | _ => inserts
                };
              | (ModuleMod(mp, def), ModRenamed(_, p', def')) =>
                walk(inserts, def, def');
                let b = Option.to_list(Language.MPat.name(mp));
                let b' = Language.Pat.bound_vars(p');
                List.length(b) == List.length(b')
                  ? record_binders(inserts, b, b', after) : inserts;
              | (ModVal(_, def), ModVal(_, def'))
              | (ModExp(def), ModExp(def')) =>
                walk(inserts, def, def');
                inserts;
              | _ => inserts
              };
            walk_items(inserts', rest, rest', rest_s);
          | _ => ()
          };
        walk_items(inserts, items, items', suffixes);
      | (Ap(_, f, a), Ap(_, f', a')) =>
        walk(inserts, f, f');
        walk(inserts, a, a');
      | (Parens(e1), Parens(e1'))
      | (Projector(_, e1), Projector(_, e1'))
      | (Asc(e1, _), Asc(e1', _))
      | (TypFun(_, e1, _), TypFun(_, e1', _))
      | (TypAp(e1, _), TypAp(e1', _))
      | (TyAlias(_, _, e1), TyAlias(_, _, e1'))
      | (Use(_, e1), Use(_, e1'))
      | (Test(e1), Test(e1'))
      | (UnOp(_, e1), UnOp(_, e1'))
      | (Dot(e1, _), Dot(e1', _)) => walk(inserts, e1, e1')
      | (Seq(a, b), Seq(a', b'))
      | (BinOp(_, a, b), BinOp(_, a', b'))
      | (Cons(a, b, _), Cons(a', b', _))
      | (ListConcat(a, b, _), ListConcat(a', b', _))
      | (TupleExtension(a, b), TupleExtension(a', b'))
      | (HintedTest(a, b), HintedTest(a', b')) =>
        walk(inserts, a, a');
        walk(inserts, b, b');
      | (If(c, t, f), If(c', t', f')) =>
        walk(inserts, c, c');
        walk(inserts, t, t');
        walk(inserts, f, f');
      | (ListLit((es, _)), ListLit((es', _)))
          when List.length(es) == List.length(es') =>
        List.iter2_exn(es, es', ~f=walk(inserts))
      | (Tuple(es), Tuple(es')) when List.length(es) == List.length(es') =>
        List.iter2_exn(es, es', ~f=(a, b) =>
          walk(inserts, TupleEntry.value(a), TupleEntry.value(b))
        )
      | _ => ()
      }
    and binder = (inserts, p: Language.Pat.t, body, p': Language.Pat.t, body') => {
      let b = Language.Pat.bound_vars(p);
      let b' = Language.Pat.bound_vars(p');
      if (List.length(b) == List.length(b')) {
        let inserts' = record_binders(inserts, b, b', FreeVars.exp(body));
        walk(inserts', body, body');
      };
    };
    walk(inserts_of(env), e, result);
    (needless^, any_renamed^);
  };

  /* Property: substituting any environment leaves no closures in the result. */
  let no_closures_remain = (show, result: Language.Exp.t): unit =>
    if (has_closure(result)) {
      QCheck.Test.fail_reportf(
        "[no_closures_remain] closure left in %s",
        show(result),
      );
    };

  /* Property: substitution preserves the exact set of free names (open names
     less those replaced, plus inserted values' free names and sealed names). */
  let preserves_free_names = (show, env, e, result: Language.Exp.t): unit => {
    let expected = expected_names(env, e);
    let actual = free_names(result);
    if (!Names.equal(expected, actual)) {
      QCheck.Test.fail_reportf(
        "[preserves_free_names] result %s has free names {%s}, expected {%s}",
        show(result),
        show_names(actual),
        show_names(expected),
      );
    };
  };

  /* Property: substitution renames a binder only when its name is sealed
     beneath it or free in a value inserted beneath it. */
  let renames_only_to_avoid_capture =
      (show, env, e, result: Language.Exp.t): bool => {
    let (needless, any_renamed) = check_renames(env, e, result);
    switch (needless) {
    | [] => any_renamed
    | renames =>
      QCheck.Test.fail_reportf(
        "[renames_only_to_avoid_capture] result %s renames without need: %s",
        show(result),
        String.concat(~sep=", ", renames),
      )
    };
  };

  /* --- Small-alphabet generator (Matt's generator, dense collisions) --- */

  let gen_name = QCheck.Gen.oneof_list(["a", "b", "x", "y"]);

  let rec gen_term = (depth: int): QCheck.Gen.t(Language.Exp.t) => {
    let leaf =
      QCheck.Gen.oneof([
        QCheck.Gen.map(Exp.var, gen_name),
        QCheck.Gen.return(Exp.int(1)),
        /* A builtin prints as its name, like a variable of that name. */
        QCheck.Gen.map(
          (x): Language.Exp.t => Language.Exp.fresh(BuiltinFun(x)),
          gen_name,
        ),
        QCheck.Gen.map(
          (x): Language.Exp.t => Exp.constructor(x, None),
          QCheck.Gen.oneof_list(["A", "B"]),
        ),
      ]);
    if (depth <= 0) {
      leaf;
    } else {
      let sub = gen_term(depth - 1);
      QCheck.Gen.oneof_weighted([
        (2, leaf),
        (
          2,
          QCheck.Gen.map2(
            (x, body) => Exp.fn(Pat.var(x), body, None, None),
            gen_name,
            sub,
          ),
        ),
        (
          2,
          QCheck.Gen.map3(
            (x, def, body) => Exp.let_(Pat.var(x), def, body),
            gen_name,
            sub,
            sub,
          ),
        ),
        (1, QCheck.Gen.map2((f, a) => Exp.ap(Forward, f, a), sub, sub)),
        (
          1,
          QCheck.Gen.map2(
            (env, body) => Exp.closure(Environment.of_list(env), body),
            gen_env(depth - 1),
            sub,
          ),
        ),
        (
          1,
          QCheck.Gen.map3(
            (x, body, env) =>
              Exp.fix_f(Pat.var(x), body, Some(Environment.of_list(env))),
            gen_name,
            sub,
            gen_env(depth - 1),
          ),
        ),
      ]);
    };
  }
  and gen_env = (depth: int): QCheck.Gen.t(list((Var.t, Language.Exp.t))) => {
    let entry =
      QCheck.Gen.(
        gen_name
        >>= (
          x =>
            oneof_weighted([
              (1, return((x, Exp.var(x)))),
              (3, map(value => (x, value), gen_term(depth))),
            ])
        )
      );
    QCheck.Gen.map(
      entries =>
        List.fold(
          ~f=
            (acc, (x, value)) =>
              List.Assoc.mem(acc, x, ~equal=String.equal)
                ? acc : acc @ [(x, value)],
          ~init=[],
          entries,
        ),
      QCheck.Gen.(list_size(int_bound(3), entry)),
    );
  };

  let rec show_term = (e: Language.Exp.t): string =>
    switch (e.term) {
    | Var(x) => x
    | BuiltinFun(x) => "builtin " ++ x
    | Constructor(x, _) => "ctor " ++ x
    | Atom(_) => "1"
    | Fun({ term: Var(x), _ }, body, _, _) =>
      "(fun " ++ x ++ " -> " ++ show_term(body) ++ ")"
    | Let({ term: Var(x), _ }, def, body) =>
      "(let "
      ++ x
      ++ " = "
      ++ show_term(def)
      ++ " in "
      ++ show_term(body)
      ++ ")"
    | Ap(_, f, a) => show_term(f) ++ "(" ++ show_term(a) ++ ")"
    | Closure(env, body) => "[" ++ show_env(env) ++ "]" ++ show_term(body)
    | FixF({ term: Var(x), _ }, body, env) =>
      "(fix "
      ++ x
      ++ " -> "
      ++ show_term(body)
      ++ ")"
      ++ Option.value_map(
           ~default="",
           ~f=env => "[" ++ show_env(env) ++ "]",
           env,
         )
    | _ => QCheck_Util.show_core_exp(e)
    }
  and show_env = env =>
    Environment.to_list(env)
    |> List.map(~f=((x, value)) => x ++ " ↦ " ++ show_term(value))
    |> String.concat(~sep=", ");

  let laws_small = {
    let renamed = QuickAndSlow.aim(~minimum=100, "renamed a binder");
    let closed = QuickAndSlow.aim(~minimum=400, "expanded a closure");
    QuickAndSlow.law(
      ~quick=200,
      ~count=2000,
      ~aims=[renamed, closed],
      "Substitution keeps every name and renames only to avoid capture",
      QCheck.make(
        ~print=
          ((env, e)) =>
            show_env(Environment.of_list(env)) ++ " into " ++ show_term(e),
        QCheck.Gen.pair(gen_env(2), gen_term(4)),
      ),
      ((entries, e)) => {
        let env = Environment.of_list(entries);
        if (has_closure(e)) {
          QuickAndSlow.reach(closed);
        };
        let result = Substitution.in_exp(env, e);
        no_closures_remain(show_term, result);
        preserves_free_names(show_term, env, e, result);
        if (renames_only_to_avoid_capture(show_term, env, e, result)) {
          QuickAndSlow.reach(renamed);
        };
        true;
      },
    );
  };

  /* --- Full-syntax generator over QCheck_Util.arb_exp --- */

  let bound_names_of = (e: Language.Exp.t): list(Var.t) => {
    let found = ref([]);
    let add = xs => found := xs @ found^;
    let _ =
      Language.Exp.map_term(
        ~f_exp=
          (cont, e) => {
            switch (e.term) {
            | Fun(p, _, _, _)
            | FixF(p, _, _)
            | Forall(p, _) => add(Language.Pat.bound_vars(p))
            | Let(p, def, _) =>
              let (p, _) = SugaredLet.desugar(p, def);
              add(Language.Pat.bound_vars(p));
            | Match(_, rules) =>
              List.iter(rules, ~f=((p, _)) =>
                add(Language.Pat.bound_vars(p))
              )
            | ModuleExp(mp, _, _) =>
              add(Option.to_list(Language.MPat.name(mp)))
            | Module(items) =>
              List.iter(items, ~f=item =>
                switch (item.term) {
                | ModVal(_, _) => ()
                | _ =>
                  add(
                    Language.Mod.bound_names(SugaredLet.desugar_item(item)),
                  )
                }
              )
            | _ => ()
            };
            cont(e);
          },
        e,
      );
    List.dedup_and_sort(found^, ~compare=String.compare);
  };

  let has_module = (e: Language.Exp.t): bool => {
    let found = ref(false);
    let _ =
      Language.Exp.map_term(
        ~f_exp=
          (cont, e) => {
            switch (e.term) {
            | Module(_)
            | ModuleExp(_) => found := true
            | _ => ()
            };
            cont(e);
          },
        e,
      );
    found^;
  };

  /* Build an environment targeting the free and bound names of a full-syntax
     expression so both capture-avoidance and non-capturing shadowing fire. */
  let env_for_exp =
      (e: Language.Exp.t): QCheck.Gen.t(list((Var.t, Language.Exp.t))) => {
    let fv = FreeVars.exp(e);
    let free = Names.elements(Names.union(fv.vars, fv.roots));
    let bound = bound_names_of(e);
    let targets = List.dedup_and_sort(free @ bound, ~compare=String.compare);
    let value_for = (x: Var.t): QCheck.Gen.t(Language.Exp.t) =>
      if (String.is_prefix(x, ~prefix="$")) {
        /* A `$`-name may be quoted in a DrvQuote, where Substitution.in_drv
           only keeps `$`-variables or DrvQuote terms. */
        let dollar_bound =
          List.filter(bound, ~f=String.is_prefix(~prefix="$"));
        switch (dollar_bound) {
        | [] => QCheck.Gen.return(Exp.var("$z"))
        | bs => QCheck.Gen.map(Exp.var, QCheck.Gen.oneof_list(bs))
        };
      } else {
        let non_dollar_bound =
          List.filter(bound, ~f=b => !String.is_prefix(b, ~prefix="$"));
        let colliding =
          switch (non_dollar_bound) {
          | [] => [QCheck.Gen.return(Exp.var("x"))]
          | bs => [
              QCheck.Gen.map(Exp.var, QCheck.Gen.oneof_list(bs)),
              QCheck.Gen.map(
                b => Language.Exp.fresh(BuiltinFun(b)),
                QCheck.Gen.oneof_list(bs),
              ),
              QCheck.Gen.map(
                b => Exp.constructor(b, None),
                QCheck.Gen.oneof_list(bs),
              ),
              QCheck.Gen.map(
                b =>
                  Exp.closure(
                    Environment.of_list([("c", Exp.var(b))]),
                    Exp.var("c"),
                  ),
                QCheck.Gen.oneof_list(bs),
              ),
            ]
          };
        QCheck.Gen.oneof([
          QCheck.Gen.return(Exp.int(1)),
          QCheck.Gen.return(Exp.var(x)),
          ...colliding,
        ]);
      };
    switch (targets) {
    | [] => QCheck.Gen.return([])
    | _ =>
      QCheck.Gen.(
        list_size(
          int_bound(min(4, List.length(targets))),
          oneof_list(targets) >>= (x => map(v => (x, v), value_for(x))),
        )
        |> map(entries =>
             List.fold(entries, ~init=[], ~f=(acc, (x, v)) =>
               List.Assoc.mem(acc, x, ~equal=String.equal)
                 ? acc : acc @ [(x, v)]
             )
           )
      )
    };
  };

  /* Optionally wrap one inner variable in a closure over an outer binder's
     name so sealed closures appear inside full-syntax terms too. */
  let maybe_seal = (e: Language.Exp.t, bound: list(Var.t)): Language.Exp.t =>
    switch (List.filter(bound, ~f=b => !String.is_prefix(b, ~prefix="$"))) {
    | [] => e
    | [b, ..._] =>
      let wrapped = ref(false);
      Language.Exp.map_term(
        ~f_exp=
          (cont, sub) =>
            if (! wrapped^ && !phys_equal(sub, e)) {
              switch (sub.term) {
              | Var(_)
              | Atom(_) =>
                wrapped := true;
                Exp.closure(
                  Environment.of_list([("sealed_k", Exp.var(b))]),
                  Exp.var("sealed_k"),
                );
              | _ => cont(sub)
              };
            } else {
              cont(sub);
            },
        e,
      );
    };

  let arb_full_case_of = (arb_exp: QCheck.arbitrary(Language.Exp.t)) =>
    QCheck.make(
      ~print=
        ((entries, e)) =>
          show_env(Environment.of_list(entries))
          ++ " into "
          ++ QCheck_Util.show_core_exp(e),
      QCheck.Gen.(
        arb_exp.gen
        >>= (
          e =>
            bool
            >>= (
              seal_it => {
                let e = seal_it ? maybe_seal(e, bound_names_of(e)) : e;
                map(entries => (entries, e), env_for_exp(e));
              }
            )
        )
      ),
    );

  let slow_full_exp_arb = () => {
    let full = QCheck_Util.arb_exp_full(~loose_rules=true, ());
    let sized = QCheck_Util.arb_exp(~minimal_idents=true, 50);
    let progs =
      Programs.arb({
        ...Programs.running,
        shadows: true,
        size: 2,
      });
    QCheck.make(
      ~print=QCheck_Util.show_core_exp,
      QCheck.Gen.oneof_weighted([
        (2, full.gen),
        (2, sized.gen),
        (1, progs.gen),
      ]),
    );
  };

  let laws_full = {
    let substituted =
      QuickAndSlow.aim(~minimum=150, "substituted a variable");
    let renamed = QuickAndSlow.aim(~minimum=50, "renamed a binder");
    let with_module =
      QuickAndSlow.aim(~minimum=150, "contained a module or module binding");
    let with_closure =
      QuickAndSlow.aim(~minimum=100, "expanded a sealed closure");
    let quick_cases =
      arb_full_case_of(QCheck_Util.arb_exp(~minimal_idents=true, 30));
    let slow_cases =
      QuickAndSlow.is_quick_run
        ? quick_cases : arb_full_case_of(slow_full_exp_arb());
    QuickAndSlow.law(
      ~quick=40,
      ~count=1000,
      ~slow_cases,
      ~aims=[substituted, renamed, with_module, with_closure],
      "Substitution on full syntax keeps every name and renames only to avoid capture",
      quick_cases,
      ((entries, e)) => {
        let env = Environment.of_list(entries);
        let free_before = FreeVars.exp(e).vars;
        if (Names.exists(
              x => Option.is_some(FreeVars.replacement(env, x)),
              free_before,
            )) {
          QuickAndSlow.reach(substituted);
        };
        if (has_module(e)) {
          QuickAndSlow.reach(with_module);
        };
        if (has_closure(e)) {
          QuickAndSlow.reach(with_closure);
        };
        let result = Substitution.in_exp(env, e);
        no_closures_remain(QCheck_Util.show_core_exp, result);
        preserves_free_names(QCheck_Util.show_core_exp, env, e, result);
        if (renames_only_to_avoid_capture(
              QCheck_Util.show_core_exp,
              env,
              e,
              result,
            )) {
          QuickAndSlow.reach(renamed);
        };
        true;
      },
    );
  };
};

/* A second property, whose oracle doesn't go through FreeVars: the scoping
   of the forms it checks is written out by hand below. A free target name is
   replaced by a marker `binder(7919)` no generated term contains. In the
   result no marker sits under a binder of `binder`, and no target name is
   left free. */
module Scoping = {
  let gen_name = QCheck.Gen.oneof_list(["a", "q", "x"]);

  let marker_tag = 7919;
  let marker = (name: string) =>
    Exp.ap(Forward, Exp.var(name), Exp.int(marker_tag));
  let is_marker = (name: string, e: Language.Exp.t): bool =>
    switch (e.term) {
    | Ap(_, { term: Var(n), _ }, { term: Atom(Int(k)), _ }) =>
      String.equal(n, name) && Bigint.equal(k, Bigint.of_int(marker_tag))
    | _ => false
    };

  /* The names a pattern binds: not an application's head, nor a label. */
  let rec binders = (p: Language.Pat.t): list(string) =>
    switch (p.term) {
    | Var(x) => [x]
    | Asc(p, _)
    | Parens(p)
    | Projector(_, p)
    | Ap(_, p) => binders(p)
    | Tuple(es) => List.concat_map(es, ~f=e => binders(TupleEntry.value(e)))
    | ListLit(ps) => List.concat_map(ps, ~f=binders)
    | Cons(p1, p2) => binders(p1) @ binders(p2)
    | Atom(_)
    | Wild
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | TypeParams(_)
    | Qualified(_)
    | Constructor(_)
    | LabelLit(_) => []
    };

  /* Collect every expression nested inside a non-expression sort (types,
     patterns, module patterns, labels) without going through FreeVars. */
  let exps_in_typ = (t: Language.Typ.t): list(Language.Exp.t) => {
    let found = ref([]);
    let _ =
      Language.Typ.map_term(
        ~f_exp=
          (_, e) => {
            found := [e, ...found^];
            e;
          },
        t,
      );
    found^;
  };
  let exps_in_pat = (p: Language.Pat.t): list(Language.Exp.t) => {
    let found = ref([]);
    let _ =
      Language.Pat.map_term(
        ~f_exp=
          (_, e) => {
            found := [e, ...found^];
            e;
          },
        p,
      );
    found^;
  };
  let exps_in_label = (lbl: Language.Label.t): list(Language.Exp.t) => {
    let found = ref([]);
    let _ =
      TermBase.Label.map_term(
        ~f_exp=
          (_, e) => {
            found := [e, ...found^];
            e;
          },
        lbl,
      );
    found^;
  };
  let exps_in_mpat = (mp: Language.MPat.t): list(Language.Exp.t) => {
    let found = ref([]);
    let _ =
      TermBase.MPat.map_term(
        ~f_exp=
          (_, e) => {
            found := [e, ...found^];
            e;
          },
        mp,
      );
    found^;
  };

  /* Every expression in `e` paired with the names bound around it. */
  let rec scoped =
          (bound: list(string), e: Language.Exp.t)
          : list((list(string), Language.Exp.t)) => {
    let under = (p: Language.Pat.t, body) =>
      List.concat_map(exps_in_pat(p), ~f=scoped(bound))
      @ scoped(binders(p) @ bound, body);
    let rec scoped_items = (bound, items: list(Language.Mod.t)) =>
      switch (items) {
      | [] => []
      | [item, ...rest] =>
        let item = SugaredLet.desugar_item(item);
        let (here, bound') =
          switch (item.term) {
          | ModLet(p, def)
          | ModRenamed(_, p, def) => (
              List.concat_map(exps_in_pat(p), ~f=scoped(bound))
              @ scoped(bound, def),
              binders(p) @ bound,
            )
          | ModuleMod(mp, def) => (
              List.concat_map(exps_in_mpat(mp), ~f=scoped(bound))
              @ scoped(bound, def),
              Option.to_list(Language.MPat.name(mp)) @ bound,
            )
          | ModVal(_, def)
          | ModExp(def) => (scoped(bound, def), bound)
          | ModType(_, ty) => (
              List.concat_map(exps_in_typ(ty), ~f=scoped(bound)),
              bound,
            )
          | MultiHole(things) => (scoped_anys(bound, things), bound)
          | Invalid(_)
          | EmptyHole => ([], bound)
          };
        here @ scoped_items(bound', rest);
      }
    and scoped_anys = (bound, things: list(Language.Any.t)) =>
      List.concat_map(
        things,
        ~f=
          fun
          | Exp(e) => scoped(bound, e)
          | Pat(p) => List.concat_map(exps_in_pat(p), ~f=scoped(bound))
          | Typ(t) => List.concat_map(exps_in_typ(t), ~f=scoped(bound))
          | Mod(m) => scoped_items(bound, [m])
          | MPat(mp) => List.concat_map(exps_in_mpat(mp), ~f=scoped(bound))
          | Rul({ term: Rules(s, rs), _ }) =>
            scoped(bound, s)
            @ List.concat_map(rs, ~f=((p, b)) => under(p, b))
          | Rul({ term: MultiHole(ts), _ }) => scoped_anys(bound, ts)
          | Rul({ term: Invalid(_), _ })
          | TPat(_)
          | Sig(_)
          | Hyp(_)
          | Drv(_)
          | Label(_)
          | Any(_) => [],
      );
    let inner =
      switch (e.term) {
      | Fun(p, body, t, _) =>
        Option.value_map(t, ~default=[], ~f=t =>
          List.concat_map(exps_in_typ(t), ~f=scoped(bound))
        )
        @ under(p, body)
      | FixF(p, body, _)
      | Forall(p, body) => under(p, body)
      | Let(p, def, body) =>
        let (p, def) = SugaredLet.desugar(p, def);
        scoped(bound, def) @ under(p, body);
      | Theorem(_, def, body) => scoped(bound, def) @ scoped(bound, body)
      | ModuleExp(mp, def, body) =>
        let (mp,def) = SugaredLet.desugar_module(mp,def);
        List.concat_map(exps_in_mpat(mp), ~f=scoped(bound))
        @ scoped(bound, def)
        @ scoped(Option.to_list(Language.MPat.name(mp)) @ bound, body)
      | Match(scrut, rules) =>
        scoped(bound, scrut)
        @ List.concat_map(rules, ~f=((p, body)) => under(p, body))
      | Module(items) => scoped_items(bound, items)
      | Ap(_, f, a)
      | Seq(f, a)
      | BinOp(_, f, a)
      | TupleExtension(f, a)
      | HintedTest(f, a) => scoped(bound, f) @ scoped(bound, a)
      | Cons(f, a, ty)
      | ListConcat(f, a, ty) =>
        scoped(bound, f)
        @ scoped(bound, a)
        @ List.concat_map(exps_in_typ(ty), ~f=scoped(bound))
      | If(c, t, f) =>
        scoped(bound, c) @ scoped(bound, t) @ scoped(bound, f)
      | ListLit((es, ty)) =>
        List.concat_map(es, ~f=scoped(bound))
        @ List.concat_map(exps_in_typ(ty), ~f=scoped(bound))
      | Tuple(es) =>
        List.concat_map(es, ~f=entry =>
          (
            switch (entry) {
            | Labeled(_, lbl, _) =>
              List.concat_map(exps_in_label(lbl), ~f=scoped(bound))
            | Unlabeled(_) => []
            }
          )
          @ scoped(bound, TupleEntry.value(entry))
        )
      | DeferredAp(f, es) =>
        scoped(bound, f)
        @ List.concat_map(es, ~f=entry =>
            (
              switch (entry) {
              | Labeled(_, lbl, _) =>
                List.concat_map(exps_in_label(lbl), ~f=scoped(bound))
              | Unlabeled(_) => []
              }
            )
            @ scoped(bound, TupleEntry.value(entry))
          )
      | Dot(e1, lbl) =>
        scoped(bound, e1)
        @ List.concat_map(exps_in_label(lbl), ~f=scoped(bound))
      | Asc(e1, ty)
      | TypAp(e1, ty)
      | TyAlias(_, ty, e1)
      | Use(ty, e1) =>
        scoped(bound, e1)
        @ List.concat_map(exps_in_typ(ty), ~f=scoped(bound))
      | DynamicErrorHole(e1, _)
      | TypFun(_, e1, _)
      | Test(e1)
      | Parens(e1)
      | Projector(_, e1)
      | UnOp(_, e1)
      | Closure(_, e1) => scoped(bound, e1)
      | Filter(Filter({ pat, _ }), e1) =>
        scoped(bound, pat) @ scoped(bound, e1)
      | Filter(Residue(_, _), e1) => scoped(bound, e1)
      | MultiHole(pieces) => scoped_anys(bound, pieces)
      | Var(_)
      | DrvQuote(_)
      | Constructor(_)
      | BuiltinFun(_)
      | Invalid(_)
      | EmptyHole
      | Deferral(_)
      | Undefined
      | Atom(_)
      | LabelLit(_)
      | LivelitName(_) => []
      };
    [(bound, e), ...inner];
  };

  let is_bound = (x: string, bound: list(string)): bool =>
    List.mem(bound, x, ~equal=String.equal);

  let is_free = (x: string, (bound, e: Language.Exp.t)): bool =>
    switch (e.term) {
    | Var(y) => String.equal(x, y) && !is_bound(x, bound)
    | _ => false
    };

  /* Property: substituting `target ↦ marker(inserted)` replaces every free
     occurrence of `target` with a marker (so no non-binder like a pattern
     head can swallow it by renaming it away). */
  let replaces_every_free_target =
      (
        target: string,
        inserted: string,
        e: Language.Exp.t,
        result: Language.Exp.t,
      )
      : unit => {
    let expected = List.count(scoped([], e), ~f=is_free(target));
    let actual =
      List.count(scoped([], result), ~f=((_, node)) =>
        is_marker(inserted, node)
      );
    if (actual != expected) {
      QCheck.Test.fail_reportf(
        "[replaces_every_free_target] expected %d inserted `%s` markers for `%s`, got %d in: %s",
        expected,
        inserted,
        target,
        actual,
        QCheck_Util.show_core_exp(result),
      );
    };
  };

  /* Property: substituting `target ↦ marker(inserted)` leaves no free
     occurrence of `target` anywhere in the term. */
  let leaves_no_free_target = (target: string, result: Language.Exp.t): unit => {
    let nodes = scoped([], result);
    if (List.exists(nodes, ~f=is_free(target))) {
      QCheck.Test.fail_reportf(
        "[leaves_no_free_target] a free `%s` is left in: %s",
        target,
        QCheck_Util.show_core_exp(result),
      );
    };
  };

  /* Property: substituting `target ↦ marker(inserted)` never puts the
     inserted marker under a binder of `inserted`. */
  let never_captures_inserted_name =
      (inserted: string, result: Language.Exp.t): unit => {
    let nodes = scoped([], result);
    if (List.exists(nodes, ~f=((bound, e)) =>
          is_marker(inserted, e) && is_bound(inserted, bound)
        )) {
      QCheck.Test.fail_reportf(
        "[never_captures_inserted_name] an inserted `%s` is bound in: %s",
        inserted,
        QCheck_Util.show_core_exp(result),
      );
    };
  };

  /* --- Small-alphabet generator (Matt's generator) --- */

  let rec gen_term = (depth: int): QCheck.Gen.t(Language.Exp.t) => {
    let leaf =
      QCheck.Gen.oneof([
        QCheck.Gen.map(Exp.var, gen_name),
        QCheck.Gen.return(Exp.int(1)),
      ]);
    if (depth <= 0) {
      leaf;
    } else {
      let sub = gen_term(depth - 1);
      let pat = gen_pat(depth - 1);
      QCheck.Gen.oneof_weighted([
        (2, leaf),
        (
          2,
          QCheck.Gen.map2(
            (p, body) => Exp.fn(p, body, None, None),
            pat,
            sub,
          ),
        ),
        (
          1,
          QCheck.Gen.map2((p, body) => Exp.fix_f(p, body, None), pat, sub),
        ),
        (2, QCheck.Gen.map3(Exp.let_, pat, sub, sub)),
        (
          1,
          QCheck.Gen.map3(
            (scrut, p, body) => Exp.match(scrut, [(p, body)]),
            sub,
            pat,
            sub,
          ),
        ),
        (1, QCheck.Gen.map2((f, a) => Exp.ap(Forward, f, a), sub, sub)),
        (
          2,
          QCheck.Gen.map2(
            (l, r) => Language.Exp.fresh(MultiHole([Exp(l), Exp(r)])),
            sub,
            sub,
          ),
        ),
      ]);
    };
  }
  and gen_pat = (depth: int): QCheck.Gen.t(Language.Pat.t) => {
    let var = QCheck.Gen.map(Pat.var, gen_name);
    QCheck.Gen.oneof_weighted([
      (3, var),
      (
        2,
        QCheck.Gen.map2(
          (p, e) => Pat.asc(p, Typ.unknown(Hole(MultiHole([Exp(e)])))),
          var,
          gen_term(depth),
        ),
      ),
      (1, QCheck.Gen.map2(Pat.ap, var, var)),
      (
        1,
        QCheck.Gen.map2(
          (l, p) => Language.Pat.fresh(Tuple([TupleEntry.labeled(l, p)])),
          gen_name,
          var,
        ),
      ),
    ]);
  };

  let must_rename =
      (target: string, inserted: string, e: Language.Exp.t): bool =>
    List.exists(scoped([], e), ~f=((bound, _) as at) =>
      is_free(target, at) && is_bound(inserted, bound)
    );

  let laws_small = {
    let needed_rename =
      QuickAndSlow.aim(~minimum=240, "needed a binder rename");
    QuickAndSlow.law(
      ~quick=200,
      ~count=2000,
      ~aims=[needed_rename],
      "Substitution captures no name it inserts and leaves none behind",
      QCheck.make(~print=QCheck_Util.show_core_exp, gen_term(4)),
      e => {
        if (must_rename("a", "q", e)) {
          QuickAndSlow.reach(needed_rename);
        };
        let result =
          Substitution.in_exp(
            Environment.of_list([("a", marker("q"))]),
            e,
          );
        replaces_every_free_target("a", "q", e, result);
        leaves_no_free_target("a", result);
        never_captures_inserted_name("q", result);
        true;
      },
    );
  };

  /* Full-syntax independent oracle: draw any expression from arb_exp, pick a
     free variable sitting under one of its binders (if any), and substitute
     a marker carrying that binder's name. */
  let laws_full = {
    let forced_capture =
      QuickAndSlow.aim(~minimum=100, "forced capture under a binder");
    let quick_cases = QCheck_Util.arb_exp(~minimal_idents=true, 50);
    let slow_cases =
      QuickAndSlow.is_quick_run ? quick_cases : Rules.slow_full_exp_arb();
    QuickAndSlow.law(
      ~quick=30,
      ~count=1000,
      ~slow_cases,
      ~aims=[forced_capture],
      "Substitution on full syntax captures no inserted name (independent oracle)",
      quick_cases,
      e => {
        let pairs =
          scoped([], e)
          |> List.filter_map(~f=((bound, node: Language.Exp.t)) =>
               switch (node.term) {
               | Var(v)
                   when
                     !String.is_prefix(v, ~prefix="$") && !is_bound(v, bound) =>
                 switch (
                   List.find(bound, ~f=b => !String.is_prefix(b, ~prefix="$"))
                 ) {
                 | Some(b) => Some((v, b))
                 | None => None
                 }
               | _ => None
               }
             );
        switch (pairs) {
        | [] =>
          let result =
            Substitution.in_exp(
              Environment.of_list([("a", marker("q"))]),
              e,
            );
          replaces_every_free_target("a", "q", e, result);
          leaves_no_free_target("a", result);
          never_captures_inserted_name("q", result);
          true;
        | [(target, binder), ..._] =>
          QuickAndSlow.reach(forced_capture);
          let result =
            Substitution.in_exp(
              Environment.of_list([(target, marker(binder))]),
              e,
            );
          replaces_every_free_target(target, binder, e, result);
          leaves_no_free_target(target, result);
          never_captures_inserted_name(binder, result);
          true;
        };
      },
    );
  };
};

/* Substitution reached through evaluation. */
module DuringEvaluation = {
  open Language;

  /* A Fun annotated with a Sig type, which only surface ascriptions desugar
     away, so substitution meets a SigLet pattern inside a type. */
  let sig_annotated_fun_evaluates =
    test_case(
      "Sig-annotated Fun substitution",
      `Quick,
      () => {
        let fn =
          IdTagged.FreshGrammar.(
            Exp.fn(
              Pat.var("x"),
              Exp.int(1),
              Some(
                Language.Typ.fresh(
                  Sig(Open([Sig.sig_let(Pat.var("y"))])),
                ),
              ),
              None,
            )
          );
        check(
          exp,
          "evaluates without raising",
          fn,
          Test_Evaluator_Prelude.evaluate(fn),
        );
      },
    );

  let tests = [sig_annotated_fun_evaluates];
};

let named_case = (name, bindings, into, expected) => {
  let parse = Test_Evaluator_Prelude.parse_exp;
  test_case(
    name,
    `Quick,
    () => {
      let env =
        Environment.of_bindings(
          List.map(~f=((x, v)) => (x, parse(v)), bindings),
        );
      check(
        named,
        into,
        parse(expected),
        Substitution.in_exp(env, parse(into)),
      );
    },
  );
};

let type_hole = x => Typ.unknown(Hole(MultiHole([Exp(x)])));

let tests = (
  "Substitution",
  [
    named_case(
      "renaming a module changes its type paths and leaves the type namespace alone",
      [("y", "m")],
      "module m={type T=Bool} in type m=(T=Int) in ((true:m.T),(1:m..T),y)",
      "module m'={type T=Bool} in type m=(T=Int) in ((true:m'.T),(1:m..T),m)",
    ),
    named_case(
      "a path free in an inserted term cannot be captured",
      [("y", "(1:m.T)")],
      "fun m -> ((true:m.T), y)",
      "fun m' -> ((true:m'.T), (1:m.T))",
    ),
    named_case(
      "freshening avoids a name used only as a path root",
      [("y", "m")],
      "fun m -> ((true:m'.T), y)",
      "fun m'' -> ((true:m'.T), m)",
    ),
    test_case(
      "a path inserted below a signature member stays free",
      `Quick,
      () => {
        let parse = Test_Evaluator_Prelude.parse_exp;
        let n = parse("n");
        let check_outer = source =>
          List.iter(
            [n, Language.Exp.fresh(Closure(Environment.empty, n))],
            ~f=definition => {
              let env = Environment.of_bindings([("m", definition)]);
              let taken = Substitution.in_exp(env, parse(source));
              check(
                list(string),
                Test_Menhir.print_exp(taken),
                ["n"],
                Language.Exp.free_vars(taken),
              );
            },
          );
        List.iter(
          [
            "let v:{module n:{type T=Int};let x:m.T;let y:n.T} = ? in v.y",
            "let v:{let n:Int;module P:{let x:m.T}} = ? in v.P.x",
            "let v:{module f:{} -> {type T=Int};module n:{};let x:f(m).T;let y:f(n).T} = ? in v.y",
          ],
          ~f=check_outer,
        );
      },
    ),
    test_case(
      "a free path in the rest of a module stays outside its signature",
      `Quick,
      () => {
        let parse = Test_Evaluator_Prelude.parse_exp;
        let env = Environment.of_bindings([("m", parse("n"))]);
        let before = value => [
          Language.Mod.fresh(ModVal("a", parse(value))),
        ];
        let check_free = (expected, taken) =>
          check(
            list(string),
            Test_Menhir.print_exp(taken),
            expected,
            Language.Exp.free_vars(taken),
          );
        List.iter(
          [
            "{let v:{module n:{type T=Int};let x:m.T}=?}",
            "{type S={module f:{} -> {type T=Int};module n:{};let x:f(m).T}}",
            "{module v:{module n:{};let x:m.T}=?}",
          ],
          ~f=source => {
            let d = parse(source);
            let items =
              switch (d.term) {
              | Module(items) => items
              | _ => fail(source)
              };
            let stuck = Language.Exp.fresh(Closure(env, d));
            let joined =
              Substitution.with_items_in_front(before("1"), stuck);
            check_free(["n"], joined);
            check_free(
              ["m'", "n"],
              Substitution.with_items_in_front(before("m'"), stuck),
            );
            check_free(["n"], Substitution.in_mod_items(env, items));
            check_free(
              ["m'", "n"],
              Substitution.in_mod_items(~prefix=before("m'"), env, items),
            );
          },
        );
      },
    ),
    named_case(
      "the new name is outside the signature, the call to its sibling stays inside",
      [("m", "n")],
      "fun (v:{module f:{} -> {type T=Int};module n:{};module m':{};let x:f(m).T;let y:f(n).T}) -> v.x",
      "module m''=n in fun (v:{module f:{} -> {type T=Int};module n:{};module m':{};let x:f(m'').T;let y:f(n).T}) -> v.x",
    ),
    named_case(
      "an internal renaming skips a public signature label",
      [("y", "m")],
      "fun m -> (y, (?:{module m':{};let x:m.T}))",
      "fun m'' -> (m, (?:{module m':{};let x:m''.T}))",
    ),
    test_case(
      "a signature member scopes over an expression in a later hole",
      `Quick,
      () => {
        let env = Environment.of_list([("x", Exp.int(42))]);
        let item = (x, t) =>
          Language.Sig.fresh(SigLet(Pat.asc(Pat.var(x), t)));
        let ty =
          Language.Typ.fresh(
            Sig(
              Open([
                item("x", Typ.int()),
                item("p", type_hole(Exp.var("x"))),
              ]),
            ),
          );
        let fn =
          Exp.fn(Pat.asc(Pat.var("v"), ty), Exp.var("v"), None, None);
        check(
          named,
          "x belongs to the signature",
          fn,
          Substitution.in_exp(env, fn),
        );
      },
    ),
    named_case(
      "a signature member shields the path after it",
      [("m", "n")],
      "let v : {let x:m.T;module m:{type T=Bool};let y:m.T} = ? in v.y",
      "let v : {let x:n.T;module m:{type T=Bool};let y:m.T} = ? in v.y",
    ),
    named_case(
      "a module binder avoids capturing an inserted name",
      [("y", "a")],
      "module a = { let x = 1 } in a.x + y",
      "module a' = { let x = 1 } in a'.x + a",
    ),
    test_case(
      "a module binding scopes only over the body",
      `Quick,
      () => {
        let free = s => Language.Exp.free_vars(AtOnce.exp(s));
        check(
          list(string),
          "local",
          [],
          free("module a = { let x = 1 } in a.x"),
        );
        check(
          list(string),
          "definition",
          ["a"],
          free("module a = { let x = a } in a.x"),
        );
      },
    ),
    // Basic variable substitution
    test_case(
      "substitute variable with integer",
      `Quick,
      () => {
        let env = Environment.of_list([("x", Exp.int(42))]);
        let expr = Exp.tuple([Exp.var("x"), Exp.var("x")]);
        let result = Substitution.in_exp(env, expr);
        check(
          exp,
          "x -> 42",
          Exp.tuple([Exp.int(42), Exp.int(42)]),
          result,
        );
      },
    ),
    // Capture avoidance
    test_case(
      "capture avoidance",
      `Quick,
      () => {
        let env =
          Environment.of_list([("x", Exp.var("x")), ("y", Exp.var("x"))]);
        let expr = Exp.fn(Pat.var("x"), Exp.var("y"), None, None);
        let result = Substitution.in_exp(env, expr);
        let expected = Exp.fn(Pat.var("x'"), Exp.var("x"), None, None);
        check(exp, "x -> x in fn x. x", expected, result);
      },
    ),
    named_case(
      "a name quoted in a derivation term is not captured",
      [("$x", "of_alfa_exp $y end")],
      "fun $y -> of_alfa_exp $x + $y end",
      "fun $y' -> of_alfa_exp $y + $y' end",
    ),
    // Shadowing
    test_case(
      "shadowing",
      `Quick,
      () => {
        let env =
          Environment.of_list([("x", Exp.int(1)), ("y", Exp.int(2))]);
        let expr =
          Exp.let_(
            Pat.var("x"),
            Exp.int(3),
            Exp.tuple([Exp.var("x"), Exp.var("y")]),
          );
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.let_(
            Pat.var("x"),
            Exp.int(3),
            Exp.tuple([Exp.var("x"), Exp.int(2)]),
          );
        check(exp, "x -> 1, y -> 2 in let x = 3 in (x, y)", expected, result);
      },
    ),
    // Fixpoints
    test_case(
      "substitute in fixpoint",
      `Quick,
      () => {
        let env =
          Environment.of_list([("f", Exp.var("g")), ("g", Exp.var("h"))]);
        let expr = Exp.fix_f(Pat.var("f"), Exp.var("f"), None);
        let result = Substitution.in_exp(env, expr);
        let expected = Exp.fix_f(Pat.var("f"), Exp.var("f"), None);
        check(exp, "f -> g, g -> h in fix f. f", expected, result);
      },
    ),
    /* A binder that would capture is renamed, and the member keeps its
       label. */
    test_case(
      "a module member's binder is renamed, its label is not",
      `Quick,
      () => {
        let env =
          Environment.of_list([("x", Exp.var("x")), ("y", Exp.var("x"))]);
        let expr =
          Exp.module_([
            Mod.mod_let(Pat.var("x"), Exp.int(1)),
            Mod.mod_let(Pat.var("z"), Exp.var("y")),
          ]);
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.module_([
            Language.Mod.fresh(
              ModRenamed([("x'", "x")], Pat.var("x'"), Exp.int(1)),
            ),
            Mod.mod_let(Pat.var("z"), Exp.var("x")),
          ]);
        check(exp, "the outer x is not captured", expected, result);
        check(
          list(string),
          "the member is still x",
          ["x", "z"],
          switch (result.term) {
          | Module(items) => List.concat_map(~f=Language.Mod.labels, items)
          /* Substitution keeps the form. */
          | _ => []
          },
        );
      },
    ),
    /* Renaming one binder of a pattern must not take a name another binder in
       the same pattern already uses. */
    test_case(
      "a renamed module binder avoids sibling binders in the same pattern",
      `Quick,
      () => {
        let env = Environment.of_list([("z", Exp.var("x"))]);
        let expr =
          Exp.module_([
            Mod.mod_let(
              Pat.tuple([Pat.var("x"), Pat.var("x'")]),
              Exp.tuple([Exp.int(1), Exp.int(2)]),
            ),
            Mod.mod_let(
              Pat.var("y"),
              Exp.tuple([Exp.var("x"), Exp.var("x'"), Exp.var("z")]),
            ),
          ]);
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.module_([
            Language.Mod.fresh(
              ModRenamed(
                [("x''", "x")],
                Pat.tuple([Pat.var("x''"), Pat.var("x'")]),
                Exp.tuple([Exp.int(1), Exp.int(2)]),
              ),
            ),
            Mod.mod_let(
              Pat.var("y"),
              Exp.tuple([Exp.var("x''"), Exp.var("x'"), Exp.var("x")]),
            ),
          ]);
        check(named, "x and x' stay distinct", expected, result);
      },
    ),
    /* And a later item sees the member, not the substitution. */
    test_case(
      "a later item sees the member it follows",
      `Quick,
      () => {
        let env = Environment.of_list([("x", Exp.int(9))]);
        let expr =
          Exp.module_([
            Mod.mod_let(Pat.var("x"), Exp.int(1)),
            Mod.mod_let(Pat.var("z"), Exp.var("x")),
          ]);
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.module_([
            Mod.mod_let(Pat.var("x"), Exp.int(1)),
            Mod.mod_let(Pat.var("z"), Exp.var("x")),
          ]);
        check(exp, "x is the member, not 9", expected, result);
      },
    ),
    /* An evaluated binding is not a binder: the step that made it already
       substituted its value into the items that follow, so shadowing here
       would swallow that substitution and leave them stuck. */
    test_case(
      "an evaluated binding does not shadow the items that follow",
      `Quick,
      () => {
        let env = Environment.of_list([("x", Exp.int(9))]);
        let expr =
          Exp.module_([
            Language.Mod.fresh(ModVal("x", Exp.int(9))),
            Mod.mod_let(Pat.var("z"), Exp.var("x")),
          ]);
        let expected =
          Exp.module_([
            Language.Mod.fresh(ModVal("x", Exp.int(9))),
            Mod.mod_let(Pat.var("z"), Exp.int(9)),
          ]);
        let result = Substitution.in_exp(env, expr);
        check(exp, "z sees the value x was bound to", expected, result);
      },
    ),
    /* A let's binder scopes over its body, not its definition: in
       `let x = (x, 2) in x` the definition's x is the OUTER x. The binder
       is renamed away from capture (x is in env), and the definition once
       got that renaming too, `let x' = (x', 2) in x'`, which left it
       unbound. */
    test_case(
      "a let's definition sees the outer binding",
      `Quick,
      () => {
        let env = Environment.of_list([("x", Exp.int(1))]);
        let expr =
          Exp.let_(
            Pat.var("x"),
            Exp.tuple([Exp.var("x"), Exp.int(2)]),
            Exp.var("x"),
          );
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.let_(
            Pat.var("x"),
            Exp.tuple([Exp.int(1), Exp.int(2)]),
            Exp.var("x"),
          );
        check(exp, "x -> 1 in let x = (x, 2) in x", expected, result);
      },
    ),
    named_case(
      "a theorem's name binds no variable",
      [("t", "5")],
      "theorem t = 1 == 1 in t + 1",
      "theorem t = 1 == 1 in 5 + 1",
    ),
    named_case(
      "an argument's free variable is not captured",
      [("x", "y")],
      "fun y -> x",
      "fun y' -> y",
    ),
    named_case(
      "a closed argument renames nothing",
      [("l", "[1, 2]")],
      "case l | [] => 0 | x :: xs => x + sum(xs) end",
      "case [1, 2] | [] => 0 | x :: xs => x + sum(xs) end",
    ),
    named_case(
      "a renamed binder avoids the body's own free variables",
      [("y", "x")],
      "fun x -> (x, x', y)",
      "fun x'' -> (x'', x', x)",
    ),
    named_case(
      "a binder under a renamed one doesn't take the renamed one's new name",
      [("a", "y"), ("b", "y'")],
      "fun y -> fun y' -> (a, b, y)",
      "fun y'' -> fun y''' -> (y, y', y'')",
    ),
    /* A renamed binder avoids the expression's free names whatever made
       it rename: an inserted name the environment already lists, a
       binding it shadows, or an enclosing binder of the same name. */
    named_case(
      "a binder renamed for an already-listed name avoids free names",
      [("a", "x"), ("x", "1")],
      "fun x -> (x, x', a)",
      "fun x'' -> (x'', x', x)",
    ),
    /* A binder shadowing a binding or enclosing binder keeps its name when
       nothing inserted beneath it captures that name. */
    named_case(
      "a binder shadowing a closed binding keeps its name",
      [("x", "1")],
      "fun x -> (x, x')",
      "fun x -> (x, x')",
    ),
    named_case(
      "a binder shadowing an enclosing binder keeps its name",
      [],
      "fun x -> fun x -> x'",
      "fun x -> fun x -> x'",
    ),
    /* The new name of a renamed binder must not be captured either, by a
       binder further in or by another binder of the same pattern: with
       f := x, `fun x -> fun x' -> (f, x)` must not become
       `fun x' -> fun x' -> (x, x')`. */
    test_case(
      "a renamed binder's new name is not captured",
      `Quick,
      () => {
        let env = Environment.of_list([("f", Exp.var("x"))]);
        let nested = (outer, inner, first) =>
          Exp.fn(
            Pat.var(outer),
            Exp.fn(
              Pat.var(inner),
              Exp.tuple([first, Exp.var(outer)]),
              None,
              None,
            ),
            None,
            None,
          );
        check(
          exp,
          "f -> x in fun x -> fun x' -> (f, x)",
          nested("y", "z", Exp.var("x")),
          Substitution.in_exp(env, nested("x", "x'", Exp.var("f"))),
        );
        let paired = (left, right, first) =>
          Exp.fn(
            Pat.tuple([Pat.var(left), Pat.var(right)]),
            Exp.tuple([first, Exp.var(left)]),
            None,
            None,
          );
        check(
          exp,
          "f -> x in fun (x, x') -> (f, x)",
          paired("y", "z", Exp.var("x")),
          Substitution.in_exp(env, paired("x", "x'", Exp.var("f"))),
        );
      },
    ),
    named_case(
      "a free name of the expression renames no binder",
      [("y", "x")],
      "(z, fun z -> (z, y))",
      "(z, fun z -> (z, x))",
    ),
    named_case(
      "every capturing binder of a pattern is renamed",
      [("z", "(x, y)")],
      "fun (x, y, w) -> (z, w)",
      "fun (x', y', w) -> ((x, y), w)",
    ),
    /* Through nested tuple and list patterns, a renamed binder avoids both
       sibling binders in the same pattern and the body's free names, leaving
       non-capturing sibling binders untouched. */
    named_case(
      "a nested pattern's binders avoid earlier renamings and free names",
      [("z", "x")],
      "fun (x, [x', y]) -> (x, x', y, x'', z)",
      "fun (x''', [x', y]) -> (x''', x', y, x'', x)",
    ),
    named_case(
      "a let's definition is outside its binder",
      [("y", "x")],
      "let x = y in (x, y)",
      "let x' = x in (x', x)",
    ),
    named_case(
      "function sugar's parameter is bound in the definition, not the body",
      [("x", "1")],
      "let g(x) = (x, g) in (x, g)",
      "let g = fun x -> (x, g) in (1, g)",
    ),
    named_case(
      "a forall's binder is renamed like a function's",
      [("y", "x")],
      "forall x -> (x, y)",
      "forall x' -> (x', x)",
    ),
    named_case(
      "a case's scrutinee is outside its binders",
      [("y", "x")],
      "case y | x => (x, y) end",
      "case x | x' => (x', x) end",
    ),
    /* A FixF's own environment is substituted in, and its binder is
       renamed away from a name free in a value from that environment. */
    test_case(
      "a fixpoint's binder avoids a name from its own environment",
      `Quick,
      () => {
        let fix_env = Environment.of_list([("a", Exp.var("f"))]);
        let expr =
          Exp.fix_f(
            Pat.var("f"),
            Exp.tuple([Exp.var("f"), Exp.var("a")]),
            Some(fix_env),
          );
        let expected =
          Exp.fix_f(
            Pat.var("f'"),
            Exp.tuple([Exp.var("f'"), Exp.var("f")]),
            None,
          );
        check(
          named,
          "fix f [a -> f]. (f, a)",
          expected,
          Substitution.in_exp(Environment.empty, expr),
        );
      },
    ),
    /* f0 = fun _ -> 0, and f(k+1) = fun _ -> fk as a closure over the
       environment that binds fk. Each inserted value is normalised once,
       so this takes time polynomial in the chain's length. Normalising
       each value twice, once to list its free names and again to insert
       it, took time exponential in the length (a regression hangs this
       test rather than failing it). */
    test_case(
      "a chain of closures is normalised without blowing up",
      `Quick,
      () => {
        let depth = 40;
        let name = k => "f" ++ Int.to_string(k);
        let fun_ = body => Exp.fn(Pat.wild(), body, None, None);
        let rec chain = k =>
          k == 0
            ? Environment.of_list([(name(0), fun_(Exp.int(0)))])
            : {
              let env = chain(k - 1);
              Environment.extend(
                env,
                (name(k), Exp.closure(env, fun_(Exp.var(name(k - 1))))),
              );
            };
        let rec expected = k =>
          k == 0 ? fun_(Exp.int(0)) : fun_(expected(k - 1));
        check(
          named,
          "f" ++ Int.to_string(depth),
          expected(depth),
          Substitution.in_exp(chain(depth), Exp.var(name(depth))),
        );
      },
    ),
    /* As above, but f1 = fun f0 -> f0 and f(k+2) = fun (f(k+1), fk) ->
       (f(k+1), fk): each body shadows the names its environment binds, so
       no value from the environment is inserted. Normalising the values of
       shadowed names anyway took time exponential in the chain's length. */
    test_case(
      "values of names a binder shadows are not normalised",
      `Quick,
      () => {
        let depth = 40;
        let name = k => "f" ++ Int.to_string(k);
        let names = k => k == 1 ? [name(0)] : [name(k - 1), name(k - 2)];
        let pat = (~prime, k) => {
          let p = x => Pat.var(prime ? x ++ "'" : x);
          k == 1 ? p(name(0)) : Pat.tuple(List.map(~f=p, names(k)));
        };
        let body = (~prime, k) => {
          let v = x => Exp.var(prime ? x ++ "'" : x);
          k == 1 ? v(name(0)) : Exp.tuple(List.map(~f=v, names(k)));
        };
        let fun_ = (~prime, k) =>
          Exp.fn(pat(~prime, k), body(~prime, k), None, None);
        let rec chain = k =>
          k == 0
            ? Environment.of_list([
                (name(0), Exp.fn(Pat.wild(), Exp.int(0), None, None)),
              ])
            : {
              let env = chain(k - 1);
              Environment.extend(
                env,
                (name(k), Exp.closure(env, fun_(~prime=false, k))),
              );
            };
        check(
          named,
          "f" ++ Int.to_string(depth),
          fun_(~prime=false, depth),
          Substitution.in_exp(chain(depth), Exp.var(name(depth))),
        );
      },
    ),
    /* An element type can be far larger than its list. */
    test_case(
      "a list's element type is not rebuilt",
      `Quick,
      () => {
        let ty = Typ.prod([Typ.int(), Typ.string()]);
        let list = Exp.list_lit(~ty, [Exp.var("x")]);
        let env = Environment.of_list([("x", Exp.int(1))]);
        check(
          bool,
          "one object",
          true,
          switch (Substitution.in_exp(env, list).term) {
          | ListLit(([_], ty')) => phys_equal(ty, ty')
          /* Intentionally a wildcard: it must give back the list, so any
             other form fails. */
          | _ => false
          },
        );
      },
    ),
    test_case(
      "an element type that holds an expression is substituted in",
      `Quick,
      () => {
        let list = x =>
          Exp.list_lit(~ty=Typ.list(type_hole(x)), [Exp.var("y")]);
        let env =
          Environment.of_list([("x", Exp.int(1)), ("y", Exp.int(2))]);
        check(
          testable(
            Fmt.using(Language.Exp.show, Fmt.string),
            Language.Exp.fast_equal,
          ),
          "[y] : [[a hole containing x]]",
          Exp.list_lit(
            ~ty=Typ.list(type_hole(Exp.int(1))),
            [Exp.int(2)],
          ),
          Substitution.in_exp(env, list(Exp.var("x"))),
        );
        /* A value put under the binder must not have its y captured. */
        let env = Environment.of_list([("x", Exp.var("y"))]);
        let under = (y, x) =>
          Exp.fn(
            Pat.var(y),
            Exp.list_lit(~ty=type_hole(x), []),
            None,
            None,
          );
        check(
          named,
          "fun y -> [] : [a hole containing x]",
          under("y'", Exp.var("y")),
          Substitution.in_exp(env, under("y", Exp.var("x"))),
        );
      },
    ),
    /* Stepping `let y = 1 in (fun x -> x + y)(x)` with x unbound: x is free
       in the term but nothing inserted mentions it, so `fun x` keeps its
       name. */
    test_case(
      "a binder that captures nothing inserted keeps its name",
      `Quick,
      () => {
        let env = Environment.of_list([("y", Exp.int(1))]);
        let expr =
          Exp.ap(
            Forward,
            Exp.fn(
              Pat.var("x"),
              Exp.bin_op(Int(Plus), Exp.var("x"), Exp.var("y")),
              None,
              None,
            ),
            Exp.var("x"),
          );
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Ap(_, { term: Fun({ term: Var(binder), _ }, _, _, _), _ }, _) =>
          check(string, "binder", "x", binder)
        | _ =>
          fail("expected an application, got " ++ Language.Exp.show(result))
        };
      },
    ),
    /* A closure brings in the names its environment's values mention:
       substituting f := (fun a -> b with b = n) into `fun n -> f` must
       rename the `n`. */
    test_case(
      "a name a nested closure brings in is avoided",
      `Quick,
      () => {
        let closure =
          Exp.closure(
            Environment.of_list([("b", Exp.var("n"))]),
            Exp.fn(Pat.var("a"), Exp.var("b"), None, None),
          );
        let env = Environment.of_list([("f", closure)]);
        let expr = Exp.fn(Pat.var("n"), Exp.var("f"), None, None);
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Fun({ term: Var(binder), _ }, _, _, _) =>
          check(
            bool,
            "binder " ++ binder ++ " is not n",
            true,
            !String.equal(binder, "n"),
          )
        | _ => fail("expected a function, got " ++ Language.Exp.show(result))
        };
      },
    ),
    /* Likewise a fixpoint the evaluator closed over its environment. */
    test_case(
      "a name a nested fixpoint brings in is avoided",
      `Quick,
      () => {
        let fixpoint =
          Exp.fix_f(
            Pat.var("g"),
            Exp.fn(Pat.var("a"), Exp.var("b"), None, None),
            Some(Environment.of_list([("b", Exp.var("n"))])),
          );
        let env = Environment.of_list([("f", fixpoint)]);
        let expr = Exp.fn(Pat.var("n"), Exp.var("f"), None, None);
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Fun({ term: Var(binder), _ }, _, _, _) =>
          check(
            bool,
            "binder " ++ binder ++ " is not n",
            true,
            !String.equal(binder, "n"),
          )
        | _ => fail("expected a function, got " ++ Language.Exp.show(result))
        };
      },
    ),
    /* A closure seals the names it mentions: substituting b' := 2 into
       `(fun b -> (v with v = b' + 0)) with b = 1` replaces nothing inside,
       and `fun b` must not become `fun b'`, capturing the b' the inner
       closure brings in. */
    test_case(
      "a name a nested closure brings in stays free",
      `Quick,
      () => {
        let env = Environment.of_list([("b'", Exp.int(2))]);
        let inner =
          Exp.closure(
            Environment.of_list([
              ("v", Exp.bin_op(Int(Plus), Exp.var("b'"), Exp.int(0))),
            ]),
            Exp.var("v"),
          );
        let expr =
          Exp.closure(
            Environment.of_list([("b", Exp.int(1))]),
            Exp.fn(Pat.var("b"), inner, None, None),
          );
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Fun({ term: Var(binder), _ }, _, _, _) =>
          check(
            bool,
            "binder " ++ binder ++ " is not b'",
            true,
            !String.equal(binder, "b'"),
          );
          check(
            bool,
            "b' is free in " ++ Language.Exp.show(result),
            true,
            FreeVars.Names.mem("b'", FreeVars.all(FreeVars.exp(result))),
          );
        | _ => fail("expected a function, got " ++ Language.Exp.show(result))
        };
      },
    ),
    /* A binder above an inner closure must not capture a name free in that
       closure's environment (#3019). */
    test_case(
      "a binder above a closure avoids names sealed in the closure",
      `Quick,
      () => {
        let inner =
          Exp.closure(
            Environment.of_list([("b", Exp.var("n"))]),
            Exp.var("b"),
          );
        let expr = Exp.fn(Pat.var("n"), inner, None, None);
        let result = Substitution.in_exp(Environment.empty, expr);
        switch (result.term) {
        | Fun({ term: Var(binder), _ }, _, _, _) =>
          check(
            bool,
            "binder " ++ binder ++ " is not n",
            true,
            !String.equal(binder, "n"),
          );
          check(
            bool,
            "n stays free in " ++ Language.Exp.show(result),
            true,
            FreeVars.Names.mem("n", FreeVars.all(FreeVars.exp(result))),
          );
        | _ => fail("expected a function, got " ++ Language.Exp.show(result))
        };
      },
    ),
    /* A shadowing binder must not rewrite free refs on the RHS. */
    test_case(
      "shadowing let RHS keeps outer var",
      `Quick,
      () => {
        let env = Environment.of_list([("y", Exp.var("y"))]);
        let expr = Exp.let_(Pat.var("y"), Exp.var("y"), Exp.var("y"));
        let result = Substitution.in_exp(env, expr);
        check(exp, "let y = y in y stays as it is", expr, result);
        check(
          bool,
          "the definition's y is still free",
          true,
          FreeVars.Names.mem("y", FreeVars.all(FreeVars.exp(result))),
        );
      },
    ),
    /* A `Sig` type carries patterns, so substituting through a function's
       annotation must reach under it. */
    test_case(
      "substitute through a Sig-annotated function",
      `Quick,
      () => {
        let sig_ty =
          Language.Typ.fresh(Sig(Open([Sig.sig_let(Pat.var("y"))])));
        let env = Environment.of_list([("x", Exp.int(1))]);
        let expr = Exp.fn(Pat.var("p"), Exp.var("x"), Some(sig_ty), None);
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.fn(Pat.var("p"), Exp.int(1), Some(sig_ty), None);
        check(
          exp,
          "substitution reaches under a Sig annotation",
          expected,
          result,
        );
      },
    ),
    test_case(
      "Retired proof syntax leaves the rest of the program runnable",
      `Quick,
      () => {
        let run = Test_Evaluator_Prelude.parse_and_evaluate;
        List.iter(
          [
            "let p : proof_of 1 == 1 end = ? in 7",
            "(fun (x : proof_of(1)) -> 7)(?)",
            "let proof_of = 3 in let proof_object = 4 in proof_of + proof_object",
          ],
          ~f=source =>
          check(exp, source, Exp.int(7), run(source))
        );
      },
    ),
    /* Patterns embedded inside a type (a signature item in an unnormalized
       Sig or a pattern in a malformed type's MultiHole) must not crash
       substitution, and expressions inside them are still substituted
       without renaming signature member names (#3264). */
    test_case(
      "substitution into a type containing a pattern or signature item",
      `Quick,
      () => {
        let env = Environment.of_list([("x", Exp.int(1))]);
        let sig_typ = value =>
          Language.Typ.fresh(
            Sig(
              Open([
                Language.Sig.fresh(
                  SigLet(Pat.asc(Pat.var("x"), type_hole(value))),
                ),
              ]),
            ),
          );
        let fn_with = ty =>
          Exp.fn(Pat.asc(Pat.var("m"), ty), Exp.var("m"), None, None);
        check(
          named,
          "SigLet inside a type substitutes its expression and keeps its member name",
          fn_with(sig_typ(Exp.int(1))),
          Substitution.in_exp(env, fn_with(sig_typ(Exp.var("x")))),
        );
        let hole_typ = value =>
          Typ.unknown(
            Hole(
              MultiHole([
                Language.Grammar.Pat(
                  Pat.asc(Pat.var("p"), type_hole(value)),
                ),
              ]),
            ),
          );
        check(
          named,
          "MultiHole holding a pattern in a type substitutes its expression",
          fn_with(hole_typ(Exp.int(1))),
          Substitution.in_exp(env, fn_with(hole_typ(Exp.var("x")))),
        );
        List.iter(
          [
            "fun (m : [{ let x : Int } 1]) -> m",
            "fun (m : ({ let x : Int } 1)) -> m",
            "fun (m : + A({ let x : Int } 1)) -> m",
          ],
          ~f=src =>
          ignore(Test_Evaluator_Prelude.parse_and_evaluate(src))
        );
        check(
          named,
          "evaluation substitutes into the pattern",
          Test_Evaluator_Prelude.parse_and_evaluate(
            "fun (m : + A({ let x : test 1 end } 1)) -> (m, 1)",
          ),
          Test_Evaluator_Prelude.parse_and_evaluate(
            "let a = 1 in fun (m : + A({ let x : test a end } 1)) -> (m, a)",
          ),
        );
      },
    ),
    /* A hole's pieces are substituted into, so a name put there is as
       free as one put anywhere else. */
    test_case(
      "a value put in a hole is not captured",
      `Quick,
      () => {
        let hole = (l, r) =>
          Language.Exp.fresh(MultiHole([Exp(l), Exp(r)]));
        let term = (param, piece) =>
          Exp.fn(Pat.var(param), hole(piece, Exp.int(1)), None, None);
        let result =
          Substitution.in_exp(
            Environment.of_list([("x", Exp.var("y"))]),
            term("y", Exp.var("x")),
          );
        check(
          exp,
          "x -> y in fun y -> x !!! 1",
          term("y'", Exp.var("y")),
          result,
        );
        check(
          bool,
          "the value's y is free in the result",
          true,
          FreeVars.Names.mem("y", FreeVars.all(FreeVars.exp(result))),
        );
      },
    ),
    /* The head of an application pattern binds nothing, so a use of that
       name in the body is still the outer one. */
    test_case(
      "a pattern's head binds nothing",
      `Quick,
      () => {
        let rule = (p, body) => Exp.match(Exp.var("e"), [(p, body)]);
        let env = Environment.of_list([("f", Exp.int(1))]);
        let head = Pat.ap(Pat.var("f"), Pat.var("x"));
        check(
          exp,
          "f -> 1 in case e | f(x) => f end",
          rule(head, Exp.int(1)),
          Substitution.in_exp(env, rule(head, Exp.var("f"))),
        );
      },
    ),
    /* Function sugar in a module let item binds its parameter in the
       definition alone, and the function name in later items. */
    named_case(
      "module function sugar binds its parameter in the definition alone",
      [("x", "1")],
      "{ let g(x) = (x, g); let z = (x, g) }",
      "{ let g = fun x -> (x, g); let z = (1, g) }",
    ),
    /* Substituting a constructor under a module/let binding of the same name:
       read back by name, `let A = 1 in A` would make `A` the binding. */
    test_case(
      "y -> A in let A = 1 in y renames the binder",
      `Quick,
      () => {
        let env = Environment.of_list([("y", Exp.constructor("A", None))]);
        let expr = Exp.let_(Pat.var("A"), Exp.int(1), Exp.var("y"));
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Let({ term: Var(binder), _ }, _, { term: Constructor(c, _), _ }) =>
          check(
            bool,
            "renamed binder " ++ binder ++ " is not A and is a valid name",
            true,
            !String.equal(binder, "A") && Token.is_ctr(binder),
          );
          check(string, "the constructor is unchanged", "A", c);
        | _ =>
          fail("expected let A' = 1 in A, got " ++ Language.Exp.show(result))
        };
      },
    ),
    /* A builtin prints as its bare name, so inserting one under a binder
       of that name renames the binder: `fun abs -> abs(abs)` would read
       as the parameter applied to itself. */
    test_case(
      "f -> abs in fun abs -> f(abs) renames the binder",
      `Quick,
      () => {
        let env =
          Environment.of_list([
            ("f", Language.Exp.fresh(BuiltinFun("abs"))),
          ]);
        let expr =
          Exp.fn(
            Pat.var("abs"),
            Exp.ap(Forward, Exp.var("f"), Exp.var("abs")),
            None,
            None,
          );
        let result = Substitution.in_exp(env, expr);
        switch (result.term) {
        | Fun(
            { term: Var(binder), _ },
            {
              term:
                Ap(_, { term: BuiltinFun(f), _ }, { term: Var(arg), _ }),
              _,
            },
            _,
            _,
          ) =>
          check(string, "the builtin is unchanged", "abs", f);
          check(
            bool,
            "the binder is renamed",
            false,
            String.equal(binder, "abs"),
          );
          check(string, "the argument follows the binder", binder, arg);
        | _ =>
          fail(
            "expected fun abs' -> abs(abs'), got "
            ++ Language.Exp.show(result),
          )
        };
      },
    ),
    /* A closure in the environment wrapping a derivation quotation must apply
       its own environment when inlined into an outer quotation; discarding the
       closure environment would leave inner quoted names free, contradicting
       FreeVars. */
    test_case(
      "DrvQuote inside a closure in env expands its inner bindings",
      `Quick,
      () => {
        let concrete =
          Language.Exp.fresh(
            DrvQuote(Exp(Test_Derivation.parse_drv_exp("[] |- A")), Jdmt),
          );
        let inner_quote =
          Language.Exp.fresh(
            DrvQuote(Exp(Test_Derivation.parse_drv_exp("[] |- $a")), Jdmt),
          );
        let outer_quote =
          Language.Exp.fresh(
            DrvQuote(Exp(Test_Derivation.parse_drv_exp("[] |- $b")), Jdmt),
          );
        let closed_b =
          Exp.closure(Environment.of_list([("$a", concrete)]), inner_quote);
        let env = Environment.of_list([("$b", closed_b)]);
        let result = Substitution.in_exp(env, outer_quote);
        let fv = FreeVars.all(FreeVars.exp(result));
        check(
          list(string),
          "no unexpanded $a or $b remains free",
          [],
          FreeVars.Names.elements(fv),
        );
      },
    ),
    /* Function-shaped `let` and `ModLet` bindings read back as recursive in
       Hazel's surface syntax, so inserting `x` into `fun () -> z` under
       `let x = ...` must rename `x` to avoid capturing the inserted `x` on
       read-back (while keeping the module member's label `x`). */
    test_case(
      "function-shaped Let and ModLet rename binder to avoid read-back capture",
      `Quick,
      () => {
        let env = Environment.of_list([("z", Exp.var("x"))]);
        let fn_z = Exp.fn(Pat.tuple([]), Exp.var("z"), None, None);
        let let_expr = Exp.let_(Pat.var("x"), fn_z, Exp.int(0));
        switch (Substitution.in_exp(env, let_expr).term) {
        | Let({ term: Var(binder), _ }, _, _) =>
          check(
            bool,
            "Let binder renamed away from x",
            false,
            String.equal(binder, "x"),
          )
        | _ => fail("expected Let with renamed binder")
        };
        let mod_expr =
          Language.Exp.fresh(
            Module([Language.Mod.fresh(ModLet(Pat.var("x"), fn_z))]),
          );
        switch (Substitution.in_exp(env, mod_expr).term) {
        | Module([{ term: ModRenamed([(binder, label)], _, _), _ }]) =>
          check(
            bool,
            "ModLet binder renamed away from x",
            false,
            String.equal(binder, "x"),
          );
          check(string, "ModLet keeps original label x", "x", label);
        | _ =>
          fail(
            "expected ModRenamed keeping label x, got "
            ++ Language.Exp.show(Substitution.in_exp(env, mod_expr)),
          )
        };
      },
    ),
  ]
  @ Rules.laws_small
  @ Rules.laws_full
  @ Scoping.laws_small
  @ Scoping.laws_full
  @ DuringEvaluation.tests,
);
