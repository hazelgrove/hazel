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

let type_hole = x => Typ.unknown(Hole(MultiHole([Exp(x)])));

/* Whether `p = def`, as printed, binds `p` in `def` too. */
let reads_as_recursive = (p, def): bool =>
  Option.is_some(
    Language.Exp.functions_bound(p, Language.Exp.strip_value_wrappers(def)),
  );

/* The rules at the top of FreeVars.re, checked on generated environments and
   terms over a few names (so binders often shadow), and over full Hazel
   syntax (QCheck_Util.arb_exp). */
module Rules = {
  module Names = FreeVars.Names;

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
            /* Only the listed forms contribute to this count. */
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
          /* Ask what the same name produces as a stand-alone expression.
             Even a closure can supply a name for a path. */
          switch (Substitution.in_exp(env, Exp.var(x)).term) {
          | Var(y) => Names.add(y, acc)
          /* A path cannot take an arbitrary expression as its root. */
          | _ => Names.add(x, acc)
          },
        names.roots,
        Names.union(names.fixed, names.sealed),
      );
    Names.fold(
      (x, acc) =>
        switch (Environment.lookup(env, x)) {
        | Some(value) => Names.union(free_names(value), acc)
        | None => Names.add(x, acc)
        },
      names.vars,
      from_roots,
    );
  };

  /* If we put the old binder back, which name would it capture?
     Look for it free in the result, including the definition of a
     function that can be read back as recursive. */
  let check_renames = (e: Language.Exp.t, result: Language.Exp.t) => {
    let needless = ref([]);
    let any_renamed = ref(false);
    let record = (before, after, free) =>
      List.iter2_exn(before, after, ~f=(x, y) =>
        if (!String.equal(x, y)) {
          any_renamed := true;
          if (!Names.mem(x, Lazy.force(free))) {
            needless := [x ++ " became " ++ y, ...needless^];
          };
        }
      );
    let pattern = (~def=?, p, q, body) =>
      record(
        Language.Pat.bound_vars(p),
        Language.Pat.bound_vars(q),
        lazy({
          let in_body = free_names(body);
          switch (def) {
          | Some(d) when reads_as_recursive(q, d) =>
            Names.union(in_body, free_names(d))
          | Some(_)
          | None => in_body
          };
        }),
      );
    /* Stop at immediate expression children. Their own binders are
       checked when we visit them, including those inside annotations. */
    let children = (e: Language.Exp.t) => {
      let found = ref([]);
      let _ =
        Language.Exp.map_term(
          ~f_exp=
            (cont, node) =>
              if (phys_equal(node, e)) {
                cont(node);
              } else {
                found := [node, ...found^];
                node;
              },
          e,
        );
      found^;
    };
    let rec walk = (e: Language.Exp.t, r: Language.Exp.t) => {
      let descend = () => List.iter2_exn(children(e), children(r), ~f=walk);
      switch (e.term, r.term) {
      /* Inserted syntax has no corresponding binder in the input. */
      | (Var(_) | DrvQuote(_), _) => ()
      | (Closure(_, body), _) => walk(body, r)
      | (Fun(p, _, _, _), Fun(q, body, _, _))
      | (Forall(p, _), Forall(q, body))
      | (FixF(p, _, _), FixF(q, body, None)) =>
        pattern(p, q, body);
        descend();
      | (Let(p, d, b), Let(q, d', b')) =>
        let (p, d) = SugaredLet.desugar(p, d);
        let (q, d') = SugaredLet.desugar(q, d');
        pattern(~def=d', p, q, b');
        walk(d, d');
        walk(b, b');
      | (ModuleExp(p, d, b), ModuleExp(q, d', b')) =>
        let (p, d) = SugaredLet.desugar_module(p, d);
        let (q, d') = SugaredLet.desugar_module(q, d');
        pattern(
          ~def=d',
          Language.MPat.to_pat(p),
          Language.MPat.to_pat(q),
          b',
        );
        walk(d, d');
        walk(b, b');
      | (Match(_, cases), Match(_, cases')) =>
        List.iter2_exn(cases, cases', ~f=((p, _), (q, b)) =>
          pattern(p, q, b)
        );
        descend();
      | (Module(items), Module(items')) =>
        let rec check_items = (items, items') =>
          switch (items, items') {
          | ([], []) => ()
          | ([item, ...rest], [item', ...rest']) =>
            let item = SugaredLet.desugar_item(item);
            let item' = SugaredLet.desugar_item(item');
            switch (Language.Mod.binder(item), Language.Mod.binder(item')) {
            | (Some(p), Some(q)) =>
              let def =
                switch (item'.term) {
                | ModLet(_, d)
                | ModRenamed(_, _, d)
                | ModuleMod(_, d) => Some(d)
                /* No other item has a binder and a definition. */
                | _ => None
                };
              pattern(~def?, p, q, Exp.module_(rest'));
            | (None, None) => ()
            | (None, Some(_))
            | (Some(_), None) =>
              QCheck.Test.fail_report(
                "[renames_only_to_avoid_capture] module binder changed shape",
              )
            };
            List.iter2_exn(
              children(Exp.module_([item])),
              children(Exp.module_([item'])),
              ~f=walk,
            );
            check_items(rest, rest');
          | ([], [_, ..._])
          | ([_, ..._], []) =>
            QCheck.Test.fail_report(
              "[renames_only_to_avoid_capture] module changed length",
            )
          };
        check_items(items, items');
      /* A path can require a protecting alias around the result. Its
         binder is new. Check the binders in its body as usual. */
      | (_, ModuleExp(_, _, body)) => walk(e, body)
      /* Other forms introduce no value binders of their own. */
      | _ => descend()
      };
    };
    walk(e, result);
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

  /* Property: in a term without closures, the open names FreeVars finds
     are those of Exp.free_vars, which statics and the stepper use. */
  let free_vars_agree = (show, result: Language.Exp.t): unit => {
    let names = FreeVars.exp(result);
    let expected = Names.of_list(Language.Exp.free_vars(result));
    let actual = Names.union(names.vars, names.roots);
    if (!Names.equal(expected, actual)) {
      QCheck.Test.fail_reportf(
        "[free_vars_agree] %s: FreeVars finds {%s}, Exp.free_vars {%s}",
        show(result),
        show_names(actual),
        show_names(expected),
      );
    };
  };

  /* Property: substitution renames a binder only when its name is sealed
     beneath it or free in a value inserted beneath it. */
  let renames_only_to_avoid_capture = (show, e, result: Language.Exp.t): bool => {
    let (needless, any_renamed) = check_renames(e, result);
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
    QCheck.Gen.(list_size(int_bound(3), entry));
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
    /* Surface forms outside the dense generator use the normal printer. */
    | _ => QCheck_Util.show_core_exp(e)
    }
  and show_env = env =>
    Environment.to_list(env)
    |> List.map(~f=((x, value)) => x ++ " ↦ " ++ show_term(value))
    |> String.concat(~sep=", ");

  let check_case = (show, renamed, env, e) => {
    let result = Substitution.in_exp(env, e);
    no_closures_remain(show, result);
    preserves_free_names(show, env, e, result);
    free_vars_agree(show, result);
    if (renames_only_to_avoid_capture(show, e, result)) {
      QuickAndSlow.reach(renamed);
    };
    true;
  };

  let laws_small = {
    let renamed = QuickAndSlow.aim(~minimum=100, "renamed a binder");
    let closed = QuickAndSlow.aim(~minimum=400, "expanded a closure");
    QuickAndSlow.law(
      ~quick=90,
      ~parts=2,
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
        check_case(show_term, renamed, env, e);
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
              add(Language.Pat.bound_vars(Language.MPat.to_pat(mp)))
            | Module(items) =>
              List.iter(items, ~f=item =>
                Option.iter(Language.Mod.binder(item), ~f=p =>
                  add(Language.Pat.bound_vars(p))
                )
              )
            /* Only the listed forms contribute to this count. */
            | _ => ()
            };
            cont(e);
          },
        e,
      );
    List.dedup_and_sort(found^, ~compare=String.compare);
  };

  let has_module = e =>
    Option.is_some(
      Language.Exp.find_subterm(
        ~f=
          node =>
            switch (node.term) {
            | Module(_)
            | ModuleExp(_) => true
            /* Keep looking through other forms. */
            | _ => false
            },
        e,
      ),
    );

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
        let colliding =
          switch (bound) {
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
    | [_, ..._] =>
      QCheck.Gen.(
        list_size(
          int_bound(min(4, List.length(targets))),
          oneof_list(targets) >>= (x => map(v => (x, v), value_for(x))),
        )
      )
    };
  };

  /* Optionally wrap one inner variable in a closure over an outer binder's
     name so sealed closures appear inside full-syntax terms too. */
  let maybe_seal = (e: Language.Exp.t, bound: list(Var.t)): Language.Exp.t =>
    switch (bound) {
    | [] => e
    | [b, ..._] =>
      let wrapped = ref(false);
      Language.Exp.map_term(
        ~f_exp=
          (cont, sub) =>
            if (! wrapped^) {
              switch (sub.term) {
              | Var(_)
              | Atom(_) =>
                wrapped := true;
                Exp.closure(
                  Environment.of_list([("sealed_k", Exp.var(b))]),
                  Exp.var("sealed_k"),
                );
              /* Leave the binding structure intact and seek a leaf. */
              | _ => cont(sub)
              };
            } else {
              cont(sub);
            },
        e,
      );
    };

  /* A written root or an expression in a later member, supplied by a
     closure over an earlier member's spelling. The surface generator
     cannot draw a closure environment. */
  let member_collision = {
    QCheck.Gen.(
      map3(
        (name, kind, primes) => {
          let value =
            Exp.closure(
              Environment.of_list([("c", Exp.var(name))]),
              Exp.var("c"),
            );
          let member = Language.Sig.module_item(name, Typ.sig_([]));
          let reserved =
            List.init(primes, ~f=i =>
              Language.Sig.module_item(
                "m" ++ String.make(i + 1, '\''),
                Typ.sig_([]),
              )
            );
          let (entries, use) =
            switch (kind) {
            | `Path => (
                [("m", value)],
                Language.Typ.fresh(
                  Path(Select(Typ.var("m"), ModuleStep, Label.label("T"))),
                ),
              )
            | `Hole => ([("m", value)], type_hole(Exp.var("m")))
            | `Application => (
                [("m", Exp.ap(Forward, value, Exp.int(0)))],
                type_hole(Exp.var("m")),
              )
            | `Sealed => ([], type_hole(value))
            };
          let ty =
            Typ.sig_([
              member,
              ...reserved @ [Language.Sig.val_item("v", use)],
            ]);
          (entries, Exp.asc(Exp.empty_hole(), ty));
        },
        gen_name,
        oneof_list([`Path, `Hole, `Application, `Sealed]),
        int_bound(4),
      )
    );
  };

  let arb_full_case_of = (arb_exp: QCheck.arbitrary(Language.Exp.t)) =>
    QCheck.make(
      ~print=
        ((entries, e)) =>
          show_env(Environment.of_list(entries))
          ++ " into "
          ++ QCheck_Util.show_core_exp(e),
      QCheck.Gen.oneof_weighted([
        (1, member_collision),
        (
          9,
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
        ),
      ]),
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
    let shadowed =
      QuickAndSlow.aim(~minimum=10, "environment repeats a name");
    let substituted =
      QuickAndSlow.aim(~minimum=150, "substituted a variable");
    let renamed = QuickAndSlow.aim(~minimum=50, "renamed a binder");
    let with_module =
      QuickAndSlow.aim(~minimum=150, "contained a module or module binding");
    let with_closure =
      QuickAndSlow.aim(~minimum=100, "expanded a sealed closure");
    let under_member =
      QuickAndSlow.aim(
        ~minimum=25,
        "replaced a name below a signature member",
      );
    let sealed_member =
      QuickAndSlow.aim(
        ~minimum=10,
        "opened a closure below a signature member",
      );
    let quick_cases =
      arb_full_case_of(QCheck_Util.arb_exp(~minimal_idents=true, 30));
    let slow_cases =
      QuickAndSlow.is_quick_run
        ? quick_cases : arb_full_case_of(slow_full_exp_arb());
    QuickAndSlow.law(
      ~quick=40,
      ~count=1000,
      ~slow_cases,
      ~aims=[
        shadowed,
        substituted,
        renamed,
        with_module,
        with_closure,
        under_member,
        sealed_member,
      ],
      "Substitution on full syntax keeps every name and renames only to avoid capture",
      quick_cases,
      ((entries, e)) => {
        let env = Environment.of_list(entries);
        if (List.contains_dup(
              List.map(entries, ~f=fst),
              ~compare=String.compare,
            )) {
          QuickAndSlow.reach(shadowed);
        };
        let names = FreeVars.exp(e);
        let seen = (~sealed) =>
          List.exists(names.guarded, ~f=occ =>
            switch (occ.source) {
            | Sealed => sealed
            | Variable
            | PathRoot =>
              !sealed && Option.is_some(FreeVars.replacement(env, occ.name))
            }
          );
        if (seen(~sealed=true)) {
          QuickAndSlow.reach(sealed_member);
        };
        if (seen(~sealed=false)) {
          QuickAndSlow.reach(under_member);
        };
        let free_before = names.vars;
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
        check_case(QCheck_Util.show_core_exp, renamed, env, e);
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
  /* q' is the first name that a renamed q would take. */
  let gen_name = QCheck.Gen.oneof_list(["a", "q", "q'", "x"]);

  let marker_tag = 7919;
  let marker = (name: string) =>
    Exp.ap(Forward, Exp.var(name), Exp.int(marker_tag));
  let is_marker = (name: string, e: Language.Exp.t): bool =>
    switch (e.term) {
    | Ap(_, { term: Var(n), _ }, { term: Atom(Int(k)), _ }) =>
      String.equal(n, name) && Bigint.equal(k, Bigint.of_int(marker_tag))
    /* Only this application is a marker. */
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

  /* Follow value scopes without consulting FreeVars. The marker tests
     draw surface expressions. Closures have their own law above. */
  let scoped = (bound, e) => {
    let found = ref([]);
    let rec visit = (bound, piece: Language.Any.t) => {
      let expr = e => visit(bound, Exp(e));
      let under = (p, body) => {
        visit(bound, Pat(p));
        visit(List.rev(binders(p)) @ bound, Exp(body));
      };
      let cases = (scrut, rules) => {
        expr(scrut);
        List.iter(rules, ~f=((p, b)) => under(p, b));
      };
      let item = (scope, item) => {
        let item = SugaredLet.desugar_item(item);
        visit(scope, Mod(item));
        switch (item.term) {
        | ModLet(p, _)
        | ModRenamed(_, p, _) => List.rev(binders(p)) @ scope
        | ModuleMod(mp, _) =>
          List.rev(binders(Language.MPat.to_pat(mp))) @ scope
        /* An evaluated item has already substituted its value. The
           remaining items introduce no value bindings. */
        | _ => scope
        };
      };
      let _ =
        TermBase.Any.map_term(
          ~f_rul=
            (cont, r) =>
              switch (r.term) {
              | Rules(scrut, rules) =>
                cases(scrut, rules);
                r;
              | Invalid(_)
              | MultiHole(_) => cont(r)
              },
          ~f_typ=
            (cont, t) =>
              switch (t.term) {
              | Sig(Open(items)) =>
                List.fold(
                  items,
                  ~init=bound,
                  ~f=(scope, item) => {
                    visit(scope, Sig(item));
                    switch (Language.Sig.declared_value(item)) {
                    | Some((x, _)) => [x, ...scope]
                    | None => scope
                    };
                  },
                )
                |> ignore;
                t;
              /* Only written signatures introduce sibling value names. */
              | _ => cont(t)
              },
          ~f_exp=
            (cont, e) => {
              found := [(bound, e), ...found^];
              switch (e.term) {
              | Fun(p, b, t, _) =>
                Option.iter(t, ~f=t => visit(bound, Typ(t)));
                under(p, b);
              | FixF(p, b, _)
              | Forall(p, b) => under(p, b)
              | Let(p, d, b) =>
                let (p, d) = SugaredLet.desugar(p, d);
                expr(d);
                under(p, b);
              | ModuleExp(mp, d, b) =>
                let (mp, d) = SugaredLet.desugar_module(mp, d);
                visit(bound, MPat(mp));
                expr(d);
                visit(
                  List.rev(binders(Language.MPat.to_pat(mp))) @ bound,
                  Exp(b),
                );
              | Match(scrut, rules) => cases(scrut, rules)
              | Module(items) =>
                List.fold(items, ~init=bound, ~f=item) |> ignore
              /* The other forms, including theorems and holes, do not
                 change the value scope around their immediate children. */
              | _ => ignore(cont(e))
              };
              e;
            },
          piece,
        );
      ();
    };
    visit(bound, Exp(e));
    List.rev(found^);
  };

  let is_bound = (x: string, bound: list(string)): bool =>
    List.mem(bound, x, ~equal=String.equal);

  let is_free = (x: string, (bound, e: Language.Exp.t)): bool =>
    switch (e.term) {
    | Var(y) => String.equal(x, y) && !is_bound(x, bound)
    /* Only variable expressions are marker targets. */
    | _ => false
    };

  /* The properties read the nodes that `scoped` finds, each with the names
     bound there: `before` in the input, `after` in the result. */

  /* Property: substituting `target ↦ marker(inserted)` replaces every free
     occurrence of `target` with a marker (so no non-binder like a pattern
     head can swallow it by renaming it away). */
  let replaces_every_free_target =
      (
        target: string,
        inserted: string,
        ~before,
        ~after,
        result: Language.Exp.t,
      )
      : unit => {
    let expected = List.count(before, ~f=is_free(target));
    let actual =
      List.count(after, ~f=((_, node)) => is_marker(inserted, node));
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
  let leaves_no_free_target =
      (target: string, ~after, result: Language.Exp.t): unit =>
    if (List.exists(after, ~f=is_free(target))) {
      QCheck.Test.fail_reportf(
        "[leaves_no_free_target] a free `%s` is left in: %s",
        target,
        QCheck_Util.show_core_exp(result),
      );
    };

  /* Property: substituting `target ↦ marker(inserted)` never puts the
     inserted marker under a binder of `inserted`. */
  let never_captures_inserted_name =
      (inserted: string, ~after, result: Language.Exp.t): unit =>
    if (List.exists(after, ~f=((bound, e)) =>
          is_marker(inserted, e) && is_bound(inserted, bound)
        )) {
      QCheck.Test.fail_reportf(
        "[never_captures_inserted_name] an inserted `%s` is bound in: %s",
        inserted,
        QCheck_Util.show_core_exp(result),
      );
    };

  /* Each definition among `nodes` with whether it reads back as recursive,
     its bound names, and its definition expression. */
  let definitions = nodes => {
    let of_binding = (p, def) => (
      reads_as_recursive(p, def),
      binders(p),
      def,
    );
    List.concat_map(nodes, ~f=((_, e: Language.Exp.t)) =>
      switch (e.term) {
      | Let(p, def, _) =>
        let (p, def) = SugaredLet.desugar(p, def);
        [of_binding(p, def)];
      | ModuleExp(mp, def, _) =>
        let (mp, def) = SugaredLet.desugar_module(mp, def);
        [of_binding(Language.MPat.to_pat(mp), def)];
      | Module(items) =>
        List.concat_map(items, ~f=item =>
          switch (SugaredLet.desugar_item(item).term) {
          | ModLet(p, def)
          | ModRenamed(_, p, def) => [of_binding(p, def)]
          | ModuleMod(mp, def) => [
              of_binding(Language.MPat.to_pat(mp), def),
            ]
          | ModVal(_)
          | ModExp(_)
          | ModType(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => []
          }
        )
      /* No other form has a definition that can read back as recursive. */
      | _ => []
      }
    );
  };

  /* The names that each definition among `nodes` also binds in itself when it
     is read back, with the definition. */
  let recursive_definitions = nodes =>
    List.filter_map(definitions(nodes), ~f=((is_rec, names, def)) =>
      is_rec ? Some((names, def)) : None
    );

  /* In order of occurrence, each variable keeps its binder or its free
     name, with a marker exactly where a free target used to be. */
  let keeps_every_binding =
      (
        target: string,
        inserted: string,
        ~before,
        ~after,
        result: Language.Exp.t,
      )
      : unit => {
    /* How many binders out its own is. Of two binders of one name in a
       pattern the last counts, as in Substitution.in_pat. */
    let binder_of = (bound, x) =>
      switch (List.findi(bound, ~f=(_, y) => String.equal(x, y))) {
      | Some((i, _)) => Either.First(i)
      | None => Second(x)
      };
    let uses = (~replaced, nodes) =>
      List.filter_map(nodes, ~f=((bound, e: Language.Exp.t) as at) =>
        switch (e.term) {
        | Var(x) =>
          Some(replaced(at) ? `Marker : `Use(binder_of(bound, x)))
        /* Only variables have a binder. */
        | _ => None
        }
      );
    let markers =
      List.filter_map(after, ~f=((_, e: Language.Exp.t)) =>
        switch (e.term) {
        | Ap(_, head, _) when is_marker(inserted, e) => Some(head)
        /* Only this application is a marker. */
        | _ => None
        }
      );
    let is_head = ((_, e)) => List.mem(markers, e, ~equal=phys_equal);
    if (!
          List.equal(
            Poly.equal,
            uses(~replaced=is_free(target), before),
            uses(~replaced=is_head, after),
          )) {
      QCheck.Test.fail_reportf(
        "[keeps_every_binding] a use moved or changed binding in: %s",
        QCheck_Util.show_core_exp(result),
      );
    };
  };

  /* Property: no definition that reads back as recursive holds an inserted
     marker that carries the name it defines. */
  let never_captures_on_read_back =
      (inserted: string, ~after, result: Language.Exp.t): unit =>
    if (List.exists(recursive_definitions(after), ~f=((names, def)) =>
          is_bound(inserted, names)
          && List.exists(scoped([], def), ~f=((_, e)) =>
               is_marker(inserted, e)
             )
        )) {
      QCheck.Test.fail_reportf(
        "[never_captures_on_read_back] an inserted `%s` reads as recursive in: %s",
        inserted,
        QCheck_Util.show_core_exp(result),
      );
    };

  /* Property: when substituting a closed function makes a previously
     non-recursive definition read back as recursive, no existing free use
     in that definition may be captured by its binders. Returns true when
     the definition had a free use matching one of its original binders. */
  let newly_recursive_never_captures =
      (target: string, ~before, e: Language.Exp.t): bool => {
    let closed_fn = Exp.fn(Pat.wild(), Exp.int(1), None, None);
    let result =
      Substitution.in_exp(Environment.of_list([(target, closed_fn)]), e);
    let risked_capture = ref(false);
    List.iter2_exn(
      definitions(before),
      definitions(scoped([], result)),
      ~f=((was_rec, was_names, _), (is_rec, names, def')) =>
      if (!was_rec && is_rec) {
        let def_nodes = scoped([], def');
        if (List.exists(was_names, ~f=name =>
              List.exists(def_nodes, ~f=is_free(name))
            )) {
          risked_capture := true;
        };
        List.iter(names, ~f=name =>
          if (List.exists(def_nodes, ~f=is_free(name))) {
            QCheck.Test.fail_reportf(
              "[newly_recursive_never_captures] `%s` became recursive and captures `%s` in: %s",
              name,
              name,
              QCheck_Util.show_core_exp(result),
            );
          }
        );
      }
    );
    risked_capture^;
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
        /* A tuple definition with one function and one variable: replacing
           the variable with a closed function can make it recursive. */
        (
          2,
          QCheck.Gen.map4(
            ((x, y), (p, fn_body), other, body) =>
              Exp.let_(
                Pat.tuple([Pat.var(x), Pat.var(y)]),
                Exp.tuple([Exp.fn(p, fn_body, None, None), Exp.var(other)]),
                body,
              ),
            QCheck.Gen.pair(gen_name, gen_name),
            QCheck.Gen.pair(pat, sub),
            gen_name,
            sub,
          ),
        ),
        (
          1,
          QCheck.Gen.map3(
            (x, def, body) => Exp.module_exp(MPat.var(x), def, body),
            gen_name,
            sub,
            sub,
          ),
        ),
        (
          1,
          QCheck.Gen.map2(
            (items, last) =>
              Exp.module_(items @ [Language.Mod.fresh(ModExp(last))]),
            QCheck.Gen.list_size(
              QCheck.Gen.int_range(1, 2),
              QCheck.Gen.map3(
                (is_module, x, def) =>
                  Language.Mod.fresh(
                    is_module
                      ? ModuleMod(MPat.var(x), def)
                      : ModLet(Pat.var(x), def),
                  ),
                QCheck.Gen.bool,
                gen_name,
                sub,
              ),
            ),
            sub,
          ),
        ),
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
        /* A member of a signature keeps its label. The marker's own name as a
           member would need an alias, which hides the marker:
           Rules.member_collision draws that. */
        (
          1,
          QCheck.Gen.map2(
            (member, e) =>
              Exp.asc(
                Exp.empty_hole(),
                Typ.sig_([
                  Language.Sig.val_item(member, Typ.int()),
                  Language.Sig.val_item("t", type_hole(e)),
                ]),
              ),
            QCheck.Gen.oneof_list(["a", "q'", "x"]),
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

  /* When there is no free occurrence, add one alongside the draw.
     Every case then tests a real substitution, including closed programs. */
  let check_case =
      (~recursive=?, ~became_recursive=?, needed, target, inserted, e) => {
    let before = scoped([], e);
    let (e, before) =
      if (List.exists(before, ~f=is_free(target))) {
        (e, before);
      } else {
        let e = Exp.tuple([e, Exp.var(target)]);
        (e, scoped([], e));
      };
    if (List.exists(before, ~f=((bound, _) as at) =>
          is_free(target, at) && is_bound(inserted, bound)
        )) {
      QuickAndSlow.reach(needed);
    };
    if (List.exists(recursive_definitions(before), ~f=((names, def)) =>
          is_bound(inserted, names)
          && List.exists(scoped([], def), ~f=is_free(target))
        )) {
      Option.iter(recursive, ~f=QuickAndSlow.reach);
    };
    let result =
      Substitution.in_exp(
        Environment.of_list([(target, marker(inserted))]),
        e,
      );
    let after = scoped([], result);
    replaces_every_free_target(target, inserted, ~before, ~after, result);
    leaves_no_free_target(target, ~after, result);
    never_captures_inserted_name(inserted, ~after, result);
    keeps_every_binding(target, inserted, ~before, ~after, result);
    never_captures_on_read_back(inserted, ~after, result);
    if (newly_recursive_never_captures(target, ~before, e)) {
      Option.iter(became_recursive, ~f=QuickAndSlow.reach);
    };
    true;
  };

  /* The marker replaces an expression variable, including a dollar name.
     Names inside derivation quotations belong to the free-name law. */
  let collision = e =>
    List.find_map(scoped([], e), ~f=((bound, node: Language.Exp.t)) =>
      switch (node.term, bound) {
      | (Var(v), [b, ..._]) when !is_bound(v, bound) => Some((v, b))
      /* A collision needs a free variable under a binder. */
      | _ => None
      }
    );

  let laws_small = {
    let needed_rename =
      QuickAndSlow.aim(~minimum=240, "needed a binder rename");
    let recursive =
      QuickAndSlow.aim(
        ~minimum=10,
        "put a name into the function that it names",
      );
    let became_recursive =
      QuickAndSlow.aim(
        ~minimum=10,
        "turned a definition recursive with a closed function",
      );
    QuickAndSlow.law(
      ~quick=90,
      ~parts=2,
      ~count=2000,
      ~aims=[needed_rename, recursive, became_recursive],
      "Substitution replaces free uses in order and captures no name",
      QCheck.make(~print=QCheck_Util.show_core_exp, gen_term(4)),
      check_case(~recursive, ~became_recursive, needed_rename, "a", "q"),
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
      "Substitution on full syntax preserves the order and binding of uses",
      quick_cases,
      e => {
        let (target, binder) =
          Option.value(collision(e), ~default=("a", "q"));
        check_case(forced_capture, target, binder, e);
      },
    );
  };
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

let tests = (
  "Substitution",
  [
    /* The same spelling names different things at different sites.
       Apply the surrounding type function to make a capture observable. */
    test_case(
      "inserted types and hidden module paths keep their sites",
      `Quick,
      () => {
        let at = () => TyVar.at("M", Binder(Util.Id.mk()));
        let outer = at();
        let inner = at();
        let tp = Language.TPat.fresh(Var(inner));
        let hidden =
          Language.Typ.fresh(
            Path(
              Hidden({
                name: outer,
                thing: One(outer),
                typ:
                  Language.Typ.fresh(
                    Sig(
                      Closed(
                        ClosedSig.of_items([
                          Language.Sig.fresh(SigType(TPat.var("T"), None)),
                        ]),
                      ),
                    ),
                  ),
                known: Known.nothing,
              }),
            ),
          );
        let selected =
          Language.Typ.fresh(
            Path(Select(hidden, ModuleStep, Label.label("T"))),
          );
        let annotated = ty => Exp.asc(Exp.empty_hole(), ty);
        let bind = body =>
          Exp.module_exp(MPat.var("M"), Exp.module_([]), body);
        let f =
          Exp.typ_fun(
            tp,
            bind(
              Exp.tuple([
                Exp.var("x"),
                annotated(Language.Typ.fresh(Var(inner))),
              ]),
            ),
            None,
          );
        List.iter(
          [Language.Typ.fresh(Var(outer)), selected],
          ~f=ty => {
            let value = annotated(ty);
            let env =
              Environment.of_list([
                ("x", Exp.closure(Environment.empty, value)),
              ]);
            switch (Substitution.in_exp(env, f).term) {
            | TypFun(tp, body, _) =>
              let result =
                DHExp.ty_subst(~into_closures=false, Typ.bool(), tp, body);
              check(
                named,
                "only the inner M becomes Bool",
                bind(Exp.tuple([value, annotated(Typ.bool())])),
                result,
              );
            /* No alias is needed for a name already resolved by site. */
            | _ => fail("expected the type function")
            };
          },
        );
      },
    ),
    test_case(
      "a signature member cannot capture a name put into a later hole",
      `Quick,
      () => {
        let inside = e =>
          Exp.asc(
            Exp.empty_hole(),
            Typ.sig_([
              Language.Sig.val_item("q", Typ.int()),
              Language.Sig.val_item("t", type_hole(e)),
            ]),
          );
        let call = x => Exp.ap(Forward, Exp.var(x), Exp.int(0));
        let env = Environment.of_list([("a", call("q"))]);
        let result = Substitution.in_exp(env, inside(Exp.var("a")));
        check(
          list(string),
          "q stays free",
          ["q"],
          Language.Exp.free_vars(result),
        );
        switch (result.term) {
        | ModuleExp({ term: Var(alias), _ }, { term: Var("q"), _ }, body) =>
          check(
            named,
            "the call uses the outer q",
            inside(call(alias)),
            body,
          )
        /* Only a fresh name outside the signature can refer to this q. */
        | _ => fail("expected a binding for the outer q")
        };
      },
    ),
    named_case(
      "renaming a module changes its type paths and leaves the type namespace alone",
      [("y", "m")],
      "module m={type T=Bool} in type m=(T=Int) in ((true:m.T),(1:m..T),y)",
      "module m'={type T=Bool} in type m=(T=Int) in ((true:m'.T),(1:m..T),m)",
    ),
    test_case(
      "a closure can supply a path root",
      `Quick,
      () => {
        let parse = Test_Evaluator_Prelude.parse_exp;
        let value =
          Exp.closure(
            Environment.of_list([("c", Exp.var("y"))]),
            Exp.var("c"),
          );
        let env = Environment.of_list([("m", value)]);
        check(
          named,
          "the path uses the name inside the closure",
          parse("fun y' -> (?:y.T)"),
          Substitution.in_exp(env, parse("fun y -> (?:m.T)")),
        );
      },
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
              /* Every input here is a module literal. */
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
    /* What a binder is renamed to can be captured further in. */
    test_case(
      "a block in a block does not capture what a binder is renamed to",
      `Quick,
      () => {
        let env = Environment.of_list([("y", Exp.var("x"))]);
        let block = (x, inner, used) =>
          Exp.module_([
            Mod.mod_let(Pat.var(x), Exp.int(1)),
            Mod.mod_let(
              Pat.var("m"),
              Exp.module_([
                inner,
                Mod.mod_let(Pat.var("z"), Exp.tuple(used)),
              ]),
            ),
          ]);
        let expr =
          block(
            "x",
            Mod.mod_let(Pat.var("x'"), Exp.int(2)),
            [Exp.var("x"), Exp.var("x'"), Exp.var("y")],
          );
        let result = Substitution.in_exp(env, expr);
        let free_below =
          switch (result.term) {
          | Module([
              _,
              { term: ModLet(_, { term: Module([_, z]), _ }), _ },
            ]) =>
            Language.Exp.free_vars({
              ...result,
              term: Module([z]),
            })
          /* Substitution keeps the form. */
          | _ => []
          };
        check(
          int,
          "the outer x, that of the block and x' are three",
          3,
          List.length(free_below),
        );
        check(
          list(string),
          "only the outer x is free",
          ["x"],
          Language.Exp.free_vars(result),
        );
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
        /* A function must remain a function with a variable binder. */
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
        /* A function must remain a function with a variable binder. */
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
        /* A function must remain a function with a variable binder. */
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
        let expr =
          Exp.fn(
            Pat.var("n"),
            Exp.tuple([Exp.var("n"), inner]),
            None,
            None,
          );
        let expected =
          Exp.fn(
            Pat.var("n'"),
            Exp.tuple([Exp.var("n'"), Exp.var("n")]),
            None,
            None,
          );
        check(
          named,
          "only the bound use follows the renamed parameter",
          expected,
          Substitution.in_exp(Environment.empty, expr),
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
        /* Any change of shape would also violate this example. */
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
        /* Any change of shape would also violate this example. */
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
    named_case(
      "a tuple that becomes recursive must keep its outer x",
      [("a", "fun z -> z")],
      "fun x -> let (x, y) = (fun z -> x, a) in x(0)",
      "fun x -> let (x', y) = (fun z -> x, fun z -> z) in x'(0)",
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
        /* The binder must still be a variable. */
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
        /* Any change of shape would also violate this example. */
        | _ =>
          fail(
            "expected ModRenamed keeping label x, got "
            ++ Language.Exp.show(Substitution.in_exp(env, mod_expr)),
          )
        };
      },
    ),
    /* Statics checks a module definition as a `let`, so a function under a
       module's name is recursive on read-back too. */
    test_case(
      "function-shaped module definitions avoid read-back capture",
      `Quick,
      () => {
        let env = Environment.of_list([("z", Exp.var("F"))]);
        let fn_z = Exp.fn(Pat.tuple([]), Exp.var("z"), None, None);
        let written = Exp.module_exp(MPat.var("F"), fn_z, Exp.int(0));
        switch (Substitution.in_exp(env, written).term) {
        | ModuleExp({ term: Var(binder), _ }, _, _) =>
          check(string, "module F = ... in", "F'", binder)
        /* The binder must still be a name. */
        | _ => fail("expected a module definition")
        };
        let item = Language.Mod.fresh(ModuleMod(MPat.var("F"), fn_z));
        switch (Substitution.in_exp(env, Exp.module_([item])).term) {
        | Module([{ term: ModRenamed(labels, p, _), _ }]) =>
          check(
            list(pair(string, string)),
            "the member keeps its label",
            [("F'", "F")],
            labels,
          );
          check(
            bool,
            "it is still a `module` item",
            true,
            Language.MPat.names_module(p),
          );
        /* Any other item still binds F. */
        | _ => fail("expected a renamed item")
        };
      },
    ),
    /* The closure below the signature gives q an alias. The q put into the
       definition is no closure's, so the binder q must still avoid it. */
    test_case(
      "an alias for a closure's name hides no read-back capture",
      `Quick,
      () => {
        let sealed =
          Exp.closure(
            Environment.of_list([("c", Exp.var("q"))]),
            Exp.var("c"),
          );
        let signature =
          Exp.asc(
            Exp.empty_hole(),
            Typ.sig_([
              Language.Sig.val_item("q", Typ.int()),
              Language.Sig.val_item("t", type_hole(sealed)),
            ]),
          );
        let fn_f = Exp.fn(Pat.tuple([]), Exp.var("f"), None, None);
        let e =
          Exp.tuple([Exp.let_(Pat.var("q"), fn_f, Exp.int(0)), signature]);
        let env = Environment.of_list([("f", Exp.var("q"))]);
        switch (Substitution.in_exp(env, e).term) {
        | ModuleExp(
            _,
            _,
            {
              term:
                Tuple([
                  Unlabeled({
                    term: Let({ term: Var(binder), _ }, _, _),
                    _,
                  }),
                  _,
                ]),
              _,
            },
          ) =>
          check(string, "let q = fun () -> f", "q'", binder)
        /* The signature needs one alias around the pair. */
        | _ => fail("expected an alias around the pair")
        };
      },
    ),
  ]
  @ [
    /* Statics checks `module ?(x) = 0 in x` as a `let`, whose pattern has a
       hole for a head and binds x. */
    test_case(
      "an argument of a module without a name is bound",
      `Quick,
      () => {
        let written = (x, first) =>
          Exp.module_exp(
            Language.MPat.fresh(
              Arguments(Language.MPat.fresh(EmptyHole), Pat.var(x)),
            ),
            Exp.int(0),
            Exp.tuple([first, Exp.var(x)]),
          );
        check(
          named,
          "x = 1 and y = x under x",
          written("x'", Exp.var("x")),
          Substitution.in_exp(
            Environment.of_list([("x", Exp.int(1)), ("y", Exp.var("x"))]),
            written("x", Exp.var("y")),
          ),
        );
      },
    ),
    /* The rules of a `case` in a hole bind as they do in a `case`. */
    test_case(
      "rules in a hole bind their names",
      `Quick,
      () => {
        let piece = (x, y) => {
          let rule = (Pat.var(x), Exp.tuple([Exp.var(x), Exp.var(y)]));
          let rules: Language.Rul.t =
            IdTagged.fresh(Rules(Exp.var("z"), [rule]): Language.Rul.term);
          Language.Grammar.Rul(rules);
        };
        let in_type = r =>
          Exp.asc(Exp.empty_hole(), Typ.unknown(Hole(MultiHole([r]))));
        let in_signature = r =>
          Exp.asc(
            Exp.empty_hole(),
            Typ.sig_([Language.Sig.fresh(MultiHole([r]))]),
          );
        let in_expression = r => Language.Exp.fresh(MultiHole([r]));
        let env =
          Environment.of_list([("x", Exp.int(42)), ("y", Exp.var("x"))]);
        List.iter(
          [in_expression, in_type, in_signature],
          ~f=wrap => {
            let hole = wrap(piece("x", "y"));
            check(
              list(string),
              "only x is bound",
              ["y", "z"],
              Language.Exp.free_vars(hole),
            );
            Rules.free_vars_agree(QCheck_Util.show_core_exp, hole);
            check(
              named,
              "the bound use follows the pattern and the inserted x stays free",
              wrap(piece("x'", "x")),
              Substitution.in_exp(env, hole),
            );
          },
        );
        let after_member = r =>
          Exp.asc(
            Exp.empty_hole(),
            Typ.sig_([
              Language.Sig.val_item("z", Typ.int()),
              Language.Sig.fresh(MultiHole([r])),
            ]),
          );
        let hole = after_member(piece("x", "y"));
        check(
          list(string),
          "both the signature member z and the rule pattern x are bound",
          ["y"],
          Language.Exp.free_vars(hole),
        );
        Rules.free_vars_agree(QCheck_Util.show_core_exp, hole);
        check(
          named,
          "earlier signature member shields z while the rule pattern binds x",
          after_member(piece("x'", "x")),
          Substitution.in_exp(
            Environment.extend(env, ("z", Exp.int(99))),
            hole,
          ),
        );
      },
    ),
  ]
  @ Rules.laws_small
  @ Rules.laws_full
  @ Scoping.laws_small
  @ Scoping.laws_full,
);
