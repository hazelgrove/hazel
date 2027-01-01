/* Info's getters and predicates, read off the info map statics builds for
   small programs: sort and class, ids and ancestors, marks and errors,
   typability, labels, binding sites and constructor expectations. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

/* Each info statics gives [code], once. */
let infos_of_term = (term): list(Info.t) =>
  Id.Map.fold(statics(term), ~init=[], ~f=(~key as id, ~data as info, infos) =>
    Id.equal(id, Info.id_of(info)) ? [info, ...infos] : infos
  );
let infos = (code: string): list(Info.t) => infos_of_term(parse_exp(code));

let find = (infos: list(Info.t), ~f: Info.t => bool): Info.t =>
  switch (List.filter(infos, ~f)) {
  | [info] => info
  | found =>
    failf("expected one matching info, found %d", List.length(found))
  };

/* The `| _ => false` arms below are intentional: each helper selects the
   infos of one sort, so every other sort simply doesn't match. */
let exp_where = (infos, f) =>
  find(
    infos,
    ~f=
      fun
      | InfoExp({ user_term, _ }) => f(Exp.term_of(user_term))
      | _ => false,
  );
let pat_where = (infos, f) =>
  find(
    infos,
    ~f=
      fun
      | InfoPat({ user_term, _ }) => f(IdTagged.term_of(user_term))
      | _ => false,
  );
let typ_where = (infos, f) =>
  find(
    infos,
    ~f=
      fun
      | InfoTyp({ user_term, _ }) =>
        f(IdTagged.term_of(Grammar.written(user_term)))
      | _ => false,
  );
let tpat_where = (infos, f) =>
  find(
    infos,
    ~f=
      fun
      | InfoTPat({ user_term, _ }) => f(IdTagged.term_of(user_term))
      | _ => false,
  );
let label_where = (infos, f) =>
  find(
    infos,
    ~f=
      fun
      | InfoLabel({ user_term, _ }) => f(IdTagged.term_of(user_term))
      | _ => false,
  );

/* The InfoTyp payload of the one type info [f] matches. */
let typ_info = (infos, f): Info.typ =>
  switch (typ_where(infos, f)) {
  | InfoTyp(t) => t
  /* Unreachable: [typ_where] only returns InfoTyp. */
  | _ => fail("expected an InfoTyp")
  };

let id = testable(Fmt.using(Id.to_string, Fmt.string), Id.equal);
let sort = testable(Fmt.using(Sort.show, Fmt.string), Sort.equal);

/* Term matchers. Each `| _ => false` is intentional: a matcher is true of
   exactly the one constructor it names. */
let is_int = (n: int, a: Atom.t) =>
  switch (a) {
  | Int(m) => Bigint.equal(m, Bigint.of_int(n))
  | _ => false
  };
let is_var = (x, t: Exp.term) =>
  switch (t) {
  | Var(y) => String.equal(x, y)
  | _ => false
  };
let is_atom = (t: Exp.term) =>
  switch (t) {
  | Atom(_) => true
  | _ => false
  };
let is_int_atom = (n, t: Exp.term) =>
  switch (t) {
  | Atom(a) => is_int(n, a)
  | _ => false
  };
let is_binop = (t: Exp.term) =>
  switch (t) {
  | BinOp(_) => true
  | _ => false
  };
let is_unop = (t: Exp.term) =>
  switch (t) {
  | UnOp(_) => true
  | _ => false
  };
let is_tyalias = (t: Exp.term) =>
  switch (t) {
  | TyAlias(_) => true
  | _ => false
  };
let is_label_name = (l, t: Label.term) =>
  switch (t) {
  | Label(m) => String.equal(l, m)
  | _ => false
  };
let is_explicit_nonlabel = (t: Label.term) =>
  switch (t) {
  | ExplicitNonlabel => true
  | _ => false
  };
let is_pat_var = (x, t: Pat.term) =>
  switch (t) {
  | Var(y) => String.equal(x, y)
  | _ => false
  };
let is_pat_any_var = (t: Pat.term) =>
  switch (t) {
  | Var(_) => true
  | _ => false
  };
let is_tpat_var = (t: TPat.term) =>
  switch (t) {
  | Var(_) => true
  | _ => false
  };
let is_tyvar = (x, t: Typ.term) =>
  switch (t) {
  | Var(v) => String.equal(TyVar.written(v), x)
  | _ => false
  };
let is_typ_atom = (t: Typ.term) =>
  switch (t) {
  | Atom(_) => true
  | _ => false
  };
let is_typ_sum = (t: Typ.term) =>
  switch (t) {
  | Sum(_) => true
  | _ => false
  };

let sort_tests = [
  test_case(
    "sort_of and class_of follow the info's kind",
    `Quick,
    () => {
      let is = infos("type T = Int in let x : T = 1 in x");
      let check_sort = (name, expected, info) => {
        check(sort, name ++ " sort", expected, Info.sort_of(info));
        check(
          string,
          name ++ " class",
          Sort.show(expected),
          Info.class_of(info),
        );
      };
      check_sort("exp", Exp, exp_where(is, is_var("x")));
      check_sort("pat", Pat, pat_where(is, is_pat_var("x")));
      check_sort("typ", Typ, typ_where(is, is_tyvar("T")));
      check_sort("tpat", TPat, tpat_where(is, is_tpat_var));
    },
  ),
  test_case(
    "refine_sort_from_mold keeps non-derivation molds",
    `Quick,
    () => {
      let info = exp_where(infos("1"), is_atom);
      let info_map = Id.Map.singleton(Info.id_of(info), info);
      List.iter([Sort.Exp, Sort.Pat, Sort.Typ, Sort.Any], ~f=s =>
        check(
          sort,
          Sort.show(s),
          s,
          Info.refine_sort_from_mold(~info_map, ~id=Info.id_of(info), s),
        )
      );
    },
  ),
  test_case(
    "refine_sort_from_mold defers to a Drv mold without InfoDrv",
    `Quick,
    () => {
      let info = exp_where(infos("1"), is_atom);
      let info_map = Id.Map.singleton(Info.id_of(info), info);
      let mold: Sort.t = Drv(Exp);
      check(
        sort,
        "non-Drv info",
        mold,
        Info.refine_sort_from_mold(~info_map, ~id=Info.id_of(info), mold),
      );
      check(
        sort,
        "missing id",
        mold,
        Info.refine_sort_from_mold(~info_map, ~id=Id.mk(), mold),
      );
    },
  ),
];

let drv_infos = (code: string): list(Info.t) => {
  let term =
    switch (Haz3lcore.Parser.to_zipper(~root=Drv(Exp), code)) {
    | None => failf("Parser.to_zipper failed for %S", code)
    | Some(z) => Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Drv(Exp)).term
    };
  infos_of_term(term);
};

/* The judgment info of a small entailment. */
let drv_info = () =>
  find(
    drv_infos("[] |- A /\\ B"),
    ~f=
      fun
      | InfoDrv({ sort: Jdmt, _ }) => true
      /* Intentional: every other info is not the judgment. */
      | _ => false,
  );

let drv_tests = [
  test_case(
    "sort_of and class_of of an InfoDrv follow its Drv sub-sort",
    `Quick,
    () => {
      let info = drv_info();
      switch (info) {
      | InfoDrv(d) =>
        check(sort, "sort", Drv(DrvInfo.sort_of(d)), Info.sort_of(info));
        check(
          string,
          "class",
          DrvSort.class_of(DrvInfo.sort_of(d)),
          Info.class_of(info),
        );
      /* Fails the test: [drv_info] only selects InfoDrv. */
      | _ => fail("expected an InfoDrv")
      };
    },
  ),
  test_case(
    "refine_sort_from_mold refines a Drv mold from InfoDrv",
    `Quick,
    () => {
      let info = drv_info();
      let info_map = Id.Map.singleton(Info.id_of(info), info);
      check(
        sort,
        "refined",
        Info.sort_of(info),
        Info.refine_sort_from_mold(
          ~info_map,
          ~id=Info.id_of(info),
          Sort.Drv(Exp),
        ),
      );
    },
  ),
  test_case(
    "sort_of is Mod for a module item's InfoMod",
    `Quick,
    () => {
      let info =
        find(
          infos("module M = { let a = 1 } in M.a"),
          ~f=
            fun
            | InfoMod(_) => true
            /* Intentional: only the module item qualifies. */
            | _ => false,
        );
      check(sort, "sort", Mod, Info.sort_of(info));
      check(string, "class", Sort.show(Mod), Info.class_of(info));
    },
  ),
];

let structure_tests = [
  test_case(
    "id_of is the term's representative id",
    `Quick,
    () => {
      let info = exp_where(infos("1 + 2"), is_binop);
      switch (info) {
      | InfoExp({ user_term, _ }) =>
        check(id, "rep id", Exp.rep_id(user_term), Info.id_of(info))
      /* Fails the test: [exp_where] only returns InfoExp. */
      | _ => fail("expected an InfoExp")
      };
    },
  ),
  test_case(
    "parent_id_of is the nearest ancestor",
    `Quick,
    () => {
      let is = infos("1 + 2");
      let sum = exp_where(is, is_binop);
      let one = exp_where(is, is_int_atom(1));
      check(
        option(id),
        "parent of 1",
        Some(Info.id_of(sum)),
        Info.parent_id_of(one),
      );
      check(
        id,
        "first ancestor",
        Info.id_of(sum),
        List.hd_exn(Info.ancestors_of(one)),
      );
      check(option(id), "root has no parent", None, Info.parent_id_of(sum));
    },
  ),
  test_case(
    "any_of wraps the user term in its sort",
    `Quick,
    () => {
      let is = infos("let x = 1 in x");
      let exp = exp_where(is, is_var("x"));
      switch (exp, Info.any_of(exp)) {
      | (InfoExp({ user_term, _ }), Some(Exp(wrapped))) =>
        check(bool, "same expression", true, phys_equal(wrapped, user_term))
      /* Fails the test: an expression must wrap as Exp. */
      | _ => fail("expected Some(Exp(_))")
      };
      let pat = pat_where(is, is_pat_any_var);
      switch (pat, Info.any_of(pat)) {
      | (InfoPat({ user_term, _ }), Some(Pat(wrapped))) =>
        check(bool, "same pattern", true, phys_equal(wrapped, user_term))
      /* Fails the test: a pattern must wrap as Pat. */
      | _ => fail("expected Some(Pat(_))")
      };
    },
  ),
  test_case(
    "ctx_of has the bindings in scope",
    `Quick,
    () => {
      let is = infos("let x = 1 in x");
      let body = exp_where(is, is_var("x"));
      check(
        bool,
        "x in scope",
        true,
        Option.is_some(Ctx.lookup_var(Info.ctx_of(body), "x")),
      );
      let def = exp_where(is, is_atom);
      check(
        bool,
        "x not in scope in its definition",
        false,
        Option.is_some(Ctx.lookup_var(Info.ctx_of(def), "x")),
      );
    },
  ),
];

let error_tests = [
  test_case(
    "A number in a malformed pattern of a derivation is a part of it",
    `Quick,
    () =>
    List.iter(
      [
        "of_alfa_exp fun x - 1 -> x end",
        "of_alfa_exp fun 1 - x -> x end",
        "of_alfa_exp fun x - y - 1 -> x end",
        "of_alfa_typ rec a - 1 -> Num end",
      ],
      ~f=code => {
        let is_number = (info: Info.t) =>
          switch (info) {
          | InfoDrv({ term: Exp({ term: NumLit(_), _ }), _ }) => true
          /* Intentional: only the number is of interest. */
          | _ => false
          };
        check(int, code, 1, List.count(infos(code), ~f=is_number));
      },
    )
  ),
  test_case(
    "A free variable is an error with a Free mark",
    `Quick,
    () => {
      let info = exp_where(infos("y"), is_var("y"));
      check(bool, "is_error", true, Info.is_error(info));
      check(
        list(string),
        "marks",
        [Mark.show(Free("y"))],
        List.map(~f=Mark.show, Info.marks_of(info)),
      );
      check(bool, "not a syntax error", false, Info.is_syntax_error(info));
    },
  ),
  test_case(
    "A bad token is a syntax error",
    `Quick,
    () => {
      let bad =
        find(
          infos("1 + $$"),
          ~f=
            fun
            | InfoExp(_) as info =>
              List.exists(Info.marks_of(info), ~f=m =>
                switch (m) {
                | Mark.BadToken(_) => true
                /* Intentional: only a BadToken mark qualifies. */
                | _ => false
                }
              )
            /* Intentional: only expression infos are searched. */
            | _ => false,
        );
      check(bool, "is_error", true, Info.is_error(bad));
      check(bool, "is_syntax_error", true, Info.is_syntax_error(bad));
    },
  ),
  test_case(
    "A well-typed term has no marks",
    `Quick,
    () => {
      let info = exp_where(infos("1 + 2"), is_binop);
      check(bool, "is_error", false, Info.is_error(info));
      check(int, "marks", 0, List.length(Info.marks_of(info)));
    },
  ),
  test_case(
    "An unused binding is a warning",
    `Quick,
    () => {
      let is = infos("let x = 1 in 2");
      let x = pat_where(is, is_pat_var("x"));
      check(bool, "is_warning", true, Info.is_warning(x));
      let body = exp_where(is, is_int_atom(2));
      check(bool, "body has no warning", false, Info.is_warning(body));
    },
  ),
  test_case(
    "A quoted name in a malformed type still uses its binding",
    `Quick,
    () => {
      let term =
        infos("let $a = of_alfa_tpat a end in of_alfa_typ rec $a is Num end");
      let binder = pat_where(term, is_pat_var("$a"));
      check(bool, "unused $a", false, Info.is_warning(binder));
    },
  ),
  test_case(
    "A part of a malformed derivation term has the sort of its place",
    `Quick,
    () => {
      let errors = code =>
        infos(code)
        |> List.filter_map(
             ~f=
               fun
               | Info.InfoDrv(info) => DrvInfo.error_of(info)
               /* Intentional: only the derivation terms are of interest. */
               | _ => None,
           )
        |> List.map(
             ~f=
               fun
               | DrvInfo.MultiHole => "malformed"
               | VarNoJoin(sort, _) => "no " ++ DrvSort.show(sort)
               | (BadToken(_) | FreeVar | NoJoin(_)) as error =>
                 DrvInfo.show_error(error),
           )
        |> List.sort(~compare=String.compare);
      List.iter(
        [
          ("let $p = of_prop Truth end in of_prop $p $p end", ["malformed"]),
          ("of_prop case Truth end end", ["malformed"]),
          (
            "let $c = of_ctx [] end in of_ctx case $c end end",
            ["malformed"],
          ),
          (
            "let $j = of_jdmt [] |- Truth end in of_jdmt case $j end end",
            ["malformed"],
          ),
          (
            "let $p = of_prop Truth end in of_jdmt [] |- case $p end end",
            ["malformed"],
          ),
          (
            "let $t = of_alfa_typ Num end in of_alfa_typ $t $t end",
            ["malformed"],
          ),
          (
            "let $e = of_alfa_exp 1 end in of_prop $e $e end",
            ["malformed", "no Prop", "no Prop"],
          ),
          /* No expression has the sort of a pattern: there it is one of ALFA. */
          ("of_alfa_exp fun x - 1 -> x end", ["malformed"]),
          (
            "let $e = of_alfa_exp 1 end in of_alfa_exp fun $e + $e -> x end",
            ["malformed"],
          ),
          /* What follows a `->` is still in the pattern of the rule, where the
             second `$e` is read as a pattern. */
          (
            "let $e = of_alfa_exp 1 end in of_alfa_exp case $e | L(x) -> $e end end",
            ["malformed", "malformed", "malformed", "no Pat"],
          ),
          /* So are type patterns in a binder, but not beside an operator that
             only expressions have. */
          (
            "let $a = of_alfa_tpat a end in of_alfa_typ rec $a is Num end",
            ["malformed"],
          ),
          ("of_alfa_typ rec a + b -> Num end", ["malformed"]),
          ("of_alfa_exp fun (x + y) -> x end", ["malformed"]),
          ("of_alfa_exp fun case 1 end -> 2 end", ["malformed"]),
        ],
        ~f=((code, expected)) =>
        check(list(string), code, expected, errors(code))
      );
    },
  ),
];

let typable_tests = [
  test_case(
    "is_typable_term: expressions and patterns",
    `Quick,
    () => {
      let is = infos("let x : Int = 1 in x");
      check(
        bool,
        "exp",
        true,
        Info.is_typable_term(Some(exp_where(is, is_var("x")))),
      );
      check(
        bool,
        "pat",
        true,
        Info.is_typable_term(Some(pat_where(is, is_pat_var("x")))),
      );
      check(
        bool,
        "typ",
        false,
        Info.is_typable_term(Some(typ_where(is, is_typ_atom))),
      );
      check(bool, "no info", false, Info.is_typable_term(None));
    },
  ),
  test_case(
    "is_typable_term: type aliases are not",
    `Quick,
    () => {
      let is = infos("type T = Int in 1");
      check(
        bool,
        "alias",
        false,
        Info.is_typable_term(Some(exp_where(is, is_tyalias))),
      );
      check(
        bool,
        "tpat",
        false,
        Info.is_typable_term(Some(tpat_where(is, _ => true))),
      );
    },
  ),
];

/* The pattern's ascribed type and the definition of [code]'s let. */
let ascribed_let = (code: string) =>
  switch (Exp.term_of(parse_exp(code))) {
  | Let({ term: Asc(_, ty), _ }, def, _) => (ty, def)
  /* Fails the test: the fixture must be an ascribed let. */
  | _ => fail("expected a let with an ascribed pattern")
  };

let label_tests = [
  test_case(
    "is_label holds of tuple labels, not their values",
    `Quick,
    () => {
      let is = infos("(a=1, b=2)");
      check(
        bool,
        "label a",
        true,
        Info.is_label(label_where(is, is_label_name("a"))),
      );
      check(
        bool,
        "value 1",
        false,
        Info.is_label(exp_where(is, is_int_atom(1))),
      );
    },
  ),
  test_case(
    "is_label holds of label literals in expressions and patterns",
    `Quick,
    () => {
      let is = infos("let `a` = `b` in 1");
      check(
        bool,
        "exp",
        true,
        Info.is_label(
          exp_where(
            is,
            fun
            | LabelLit("b") => true
            /* Intentional: matches only the `b` label literal. */
            | _ => false,
          ),
        ),
      );
      check(
        bool,
        "pat",
        true,
        Info.is_label(
          pat_where(
            is,
            fun
            | LabelLit("a") => true
            /* Intentional: matches only the `a` label literal. */
            | _ => false,
          ),
        ),
      );
    },
  ),
  test_case(
    "is_label holds of a tuple pattern's label, not its field",
    `Quick,
    () => {
      let is = infos("let (a=x, b=y) = (1, 2) in x");
      check(
        bool,
        "label a",
        true,
        Info.is_label(label_where(is, is_label_name("a"))),
      );
      check(
        bool,
        "var x",
        false,
        Info.is_label(pat_where(is, is_pat_var("x"))),
      );
    },
  ),
  test_case(
    "is_label holds of a tuple type's label, not its field type",
    `Quick,
    () => {
      let is = infos("type T = (a=Int) in 1");
      check(
        bool,
        "label a",
        true,
        Info.is_label(label_where(is, is_label_name("a"))),
      );
      check(bool, "Int", false, Info.is_label(typ_where(is, is_typ_atom)));
    },
  ),
  test_case("is_label holds of an explicit non-label", `Quick, () =>
    check(
      bool,
      "_",
      true,
      Info.is_label(
        label_where(infos("type T = (_=Int) in 1"), is_explicit_nonlabel),
      ),
    )
  ),
  test_case(
    "pre_labeled_info is the identity without label inference",
    `Quick,
    () => {
      let info = exp_where(infos("1 + 2"), is_binop);
      check(
        bool,
        "same info",
        true,
        phys_equal(Info.pre_labeled_info(info), info),
      );
    },
  ),
  test_case(
    "pre_labeled_info unwraps nested singleton labels in an expression",
    `Quick,
    () => {
      /* Analyzing `1` against `(a=(b=Int))` lifts it twice. The info map's
         entry for the source id is the inner info, which still carries the
         inner `b` inference but not the outer `a` one (Statics.re adds
         `inner_for_source` under the source ids). Only the value returned
         directly by statics has the outer `a` inference, so call statics
         directly to start the chain at `a`. */
      let (ascribed, def) = ascribed_let("let x : (a=(b=Int)) = 1 in x");
      let (lifted, _, _) =
        Statics.uexp_to_info_map(
          ~ctx=Builtins.ctx_init(Some(Int)),
          ~ana=ascribed,
          ~ancestors=[],
          def,
          Statics.Map.empty,
        );
      let core =
        switch (lifted.label_inference) {
        | Some(
            SingletonLabelInference({
              label: "a",
              pre_labeled_info:
                {
                  label_inference:
                    Some(
                      SingletonLabelInference({
                        label: "b",
                        pre_labeled_info: core,
                      }),
                    ),
                  _,
                },
            }),
          ) => core
        /* Fails the test: the fixture must lift once per label. */
        | _ => fail("expected `a` and then `b` to be inferred")
        };
      check(
        bool,
        "innermost info is the plain `1`",
        true,
        is_int_atom(1, Exp.term_of(core.user_term)),
      );
      switch (Info.pre_labeled_info(InfoExp(lifted))) {
      | InfoExp(e) =>
        check(bool, "unwrapped to it", true, phys_equal(e, core))
      /* Fails the test: unwrapping must preserve the sort. */
      | _ => fail("expected an InfoExp")
      };
    },
  ),
  test_case(
    "pre_labeled_info unwraps a singleton label in a pattern",
    `Quick,
    () => {
      let (ascribed, _) = ascribed_let("let x : (a=Int) = 1 in x");
      let pat =
        switch (Exp.term_of(parse_exp("let 1 = 1 in 1"))) {
        | Let(pat, _, _) => pat
        /* Fails the test: the fixture is a let. */
        | _ => fail("expected a let")
        };
      let (lifted, _, _) =
        Statics.upat_to_info_map(
          ~is_synswitch=false,
          ~ctx=Builtins.ctx_init(Some(Int)),
          ~co_ctx=CoCtx.empty,
          ~ancestors=[],
          ~ana=ascribed,
          pat,
          Statics.Map.empty,
        );
      let core =
        switch (lifted.label_inference) {
        | Some(
            SingletonLabelInference({ label: "a", pre_labeled_info: core }),
          ) => core
        /* Fails the test: the fixture must lift the pattern. */
        | _ => fail("expected `a` to be inferred")
        };
      switch (Info.pre_labeled_info(InfoPat(lifted))) {
      | InfoPat(p) => check(bool, "unwrapped", true, phys_equal(p, core))
      /* Fails the test: unwrapping must preserve the sort. */
      | _ => fail("expected an InfoPat")
      };
    },
  ),
];

let binding_tests = [
  test_case(
    "get_binding_site: a variable points at its binder",
    `Quick,
    () => {
      let is = infos("let x = 1 in x");
      let binder = pat_where(is, is_pat_var("x"));
      check(
        option(id),
        "x",
        Some(Info.id_of(binder)),
        Info.get_binding_site(exp_where(is, is_var("x"))),
      );
    },
  ),
  test_case(
    "get_binding_site: free and builtin variables have none",
    `Quick,
    () => {
      check(
        option(id),
        "free",
        None,
        Info.get_binding_site(exp_where(infos("y"), is_var("y"))),
      );
      check(
        option(id),
        "builtin",
        None,
        Info.get_binding_site(
          exp_where(infos("string_length"), is_var("string_length")),
        ),
      );
      check(
        option(id),
        "a filter's metavariable",
        None,
        Info.get_binding_site(
          exp_where(infos("let $v = 0 in pause $v in 1"), is_var("$v")),
        ),
      );
    },
  ),
  test_case(
    "get_binding_site: a type variable points at its alias",
    `Quick,
    () => {
      let is = infos("type T = Int in let x : T = 1 in x");
      check(
        option(id),
        "T",
        Some(Info.id_of(tpat_where(is, _ => true))),
        Info.get_binding_site(typ_where(is, is_tyvar("T"))),
      );
    },
  ),
  test_case(
    "get_binding_site: a sum constructor points at its definition",
    `Quick,
    () => {
      let is = infos("type T = A + B in A");
      let def = typ_where(is, is_tyvar("A"));
      check(
        option(id),
        "exp",
        Some(Info.id_of(def)),
        Info.get_binding_site(
          exp_where(
            is,
            fun
            | Constructor("A", _) => true
            /* Intentional: matches only the `A` constructor use. */
            | _ => false,
          ),
        ),
      );
      let is = infos("type T = A + B in let A = A in 1");
      let def = typ_where(is, is_tyvar("A"));
      check(
        option(id),
        "pat",
        Some(Info.id_of(def)),
        Info.get_binding_site(
          pat_where(
            is,
            fun
            | Constructor("A", _) => true
            /* Intentional: matches only the `A` constructor pattern. */
            | _ => false,
          ),
        ),
      );
    },
  ),
  test_case(
    "get_binding_site: a capitalized module name falls back to its var binding",
    `Quick,
    () => {
      let term = parse_exp("module M = { let a = 1 } in M.a");
      let binder =
        switch (Exp.term_of(term)) {
        | ModuleExp(mp, _, _) => MPat.rep_id(mp)
        /* Fails the test: the fixture is a module binding. */
        | _ => fail("expected a module binding")
        };
      let use =
        find(
          infos_of_term(term),
          ~f=
            fun
            | InfoExp({ user_term: { term: Constructor("M", _), _ }, _ }) =>
              true
            /* Intentional: matches only the `M` use. */
            | _ => false,
        );
      check(
        option(id),
        "module binder",
        Some(binder),
        Info.get_binding_site(use),
      );
    },
  ),
  test_case(
    "get_binding_site: a module hides C but not C~T",
    `Quick,
    () => {
      /* MakeTerm drops constructor annotations, so read these with Menhir. */
      let is =
        Haz3lcore.FastParse.parse_program(
          "type T = +C +D in module C = { let x = 1 } in (C, C~T, C/~, D/~)",
        )
        |> MenhirParser.Conversion.Exp.of_menhir_ast
        |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh())
        |> infos_of_term;
      let site = (name, written) =>
        exp_where(
          is,
          fun
          | Constructor(n, ty) => String.equal(n, name) && written(ty)
          /* Only constructor expressions. */
          | _ => false,
        )
        |> Info.get_binding_site;
      let m = Some(Info.id_of(pat_where(is, is_pat_var("C"))));
      let c = Some(Info.id_of(typ_where(is, is_tyvar("C"))));
      let free = ty => Option.exists(ty, ~f=Option.is_none);
      check(option(id), "C", m, site("C", Option.is_none));
      check(
        option(id),
        "C~T",
        c,
        site("C", ty => Option.is_some(Option.join(ty))),
      );
      check(option(id), "C/~", m, site("C", free));
      check(option(id), "D/~", None, site("D", free));
    },
  ),
  test_case("get_binding_site: non-binding forms have none", `Quick, () =>
    check(
      option(id),
      "literal",
      None,
      Info.get_binding_site(exp_where(infos("1"), is_atom)),
    )
  ),
];

let typ_expectation_tests = [
  test_case(
    "typ_is_constructor_expected inside a sum definition",
    `Quick,
    () => {
      let is = infos("type T = A + B in 1");
      let in_sum = typ_info(is);
      check(
        bool,
        "a variant",
        true,
        Info.typ_is_constructor_expected(in_sum(is_tyvar("A"))),
      );
      check(
        bool,
        "the sum",
        false,
        Info.typ_is_constructor_expected(in_sum(is_typ_sum)),
      );
      check(
        bool,
        "an ascription type",
        false,
        Info.typ_is_constructor_expected(
          typ_info(infos("let x : Int = 1 in x"), is_typ_atom),
        ),
      );
    },
  ),
];

let cls_label_tests = [
  test_case(
    "cls_label names float negation by its elaborated op",
    `Quick,
    () => {
      let neg = code => exp_where(infos(code), is_unop);
      check(
        string,
        "float",
        Operators.show_unop(Float(Minus)),
        Info.cls_label(neg("let y = 1. in -y")),
      );
      check(
        string,
        "int",
        Operators.show_unop(Int(Minus)),
        Info.cls_label(neg("let y = 1 in -y")),
      );
    },
  ),
  test_case(
    "cls_label of other forms is the cls name",
    `Quick,
    () => {
      let info = exp_where(infos("1 + 2"), is_binop);
      check(
        string,
        "binop",
        Cls.show(Info.cls_of(info)),
        Info.cls_label(info),
      );
    },
  ),
];

let name_of = (info: Info.t): option(string) =>
  switch (info) {
  | InfoExp({ user_term: { term: Var(x) | Constructor(x, _), _ }, _ })
  | InfoPat({ user_term: { term: Var(x) | Constructor(x, _), _ }, _ }) =>
    Some(x)
  | InfoTyp({ user_term, _ }) =>
    Option.map(Typ.var_of(user_term), ~f=TyVar.written)
  | InfoTPat({ user_term: { term: Var(x), _ }, _ }) =>
    Some(TyVar.written(x))
  /* Any other term has no name of its own. */
  | _ => None
  };

/* A constructor in a sum type is where it is declared, and leads nowhere, also if
   something else has its name. */
let is_declared_here = (info: Info.t) =>
  switch (info) {
  | InfoTyp(t) => Info.typ_is_constructor_expected(t)
  /* Only a type declares constructors. */
  | _ => false
  };

/* What a name leads to is a term of the program with the same name, of the sort
   that binds it. */
let leads_to_its_binder = (map, info: Info.t, site: Id.t) =>
  switch (Statics.Map.lookup(site, map)) {
  | None => false
  | Some(binder) =>
    Option.equal(String.equal, name_of(info), name_of(binder))
    && (
      switch (info, binder) {
      | (InfoExp({ user_term: { term: Var(_), _ }, _ }), InfoPat(_))
      | (InfoTyp(_), InfoTPat(_)) => true
      | (
          InfoExp({ user_term: { term: Constructor(_), _ }, _ }) |
          InfoPat({ user_term: { term: Constructor(_), _ }, _ }),
          _,
        ) =>
        is_declared_here(binder)
      /* Nothing else binds a name in these programs, which have no modules. */
      | _ => false
      }
    )
  };

/* Every reference in these closed programs has a declaration, except the
   built-in Int. A declaration itself has no outgoing link. */
let needs_link = (info: Info.t) =>
  switch (info) {
  | InfoExp({ user_term: { term: Var(_) | Constructor(_), _ }, _ })
  | InfoPat({ user_term: { term: Constructor(_), _ }, _ }) => true
  | InfoTyp(_) =>
    !is_declared_here(info)
    && Option.exists(name_of(info), ~f=x => !String.equal(x, "Int"))
  /* Other terms are binders or have no name. */
  | _ => false
  };

let each_name_leads_to_its_binder = (map: Statics.Map.t): bool =>
  List.for_all(
    Test_Statics_Prelude.infos_in(map),
    ~f=info => {
      let needed = needs_link(info);
      (
        switch (Info.get_binding_site(info)) {
        | Some(site) => needed && leads_to_its_binder(map, info, site)
        | None => !needed
        }
      )
      || QCheck.Test.fail_reportf(
           "%s, a %s, %s",
           Option.value(name_of(info), ~default="a term without a name"),
           Cls.show(Info.cls_of(info)),
           needed ? "does not lead to its binder" : "has an unexpected link",
         );
    },
  );

/* Programs mixing outer type aliases with sums whose constructors may share
   those alias names, plus variable and constructor references. */
let gen_binding_program: QCheck.Gen.t(string) =
  QCheck.Gen.(
    let* alias_name = oneof_list(["A", "B", "T"]);
    let* c1 = oneof_list(["A", "B", "C"]);
    let* c2 = oneof_list(["B", "C", "D"]);
    let* c1_payload = bool;
    let* c2_payload = bool;
    let* use_alias = bool;
    let* use_ctr = oneof_list([c1, c2]);
    let v1 = c1_payload ? Printf.sprintf("%s(%s)", c1, alias_name) : c1;
    let v2 = c2_payload ? Printf.sprintf("%s(Int)", c2) : c2;
    let val_expr =
      String.equal(use_ctr, c1)
      && c1_payload
      || String.equal(use_ctr, c2)
      && c2_payload
        ? Printf.sprintf("%s(1)", use_ctr) : use_ctr;
    let+ body =
      oneof_list([
        Printf.sprintf("let x : S = %s in x", val_expr),
        Printf.sprintf(
          "let x : %s = 1 in case (%s : S) | %s => x | _ => 0 end",
          use_alias ? alias_name : "Int",
          val_expr,
          c1_payload ? Printf.sprintf("%s(y)", c1) : c1,
        ),
        Printf.sprintf(
          "typfun %s -> fun (x : %s) -> (x, (%s : S))",
          alias_name,
          alias_name,
          val_expr,
        ),
      ]);
    Printf.sprintf(
      "type %s = Int in type S = + %s + %s in %s",
      alias_name,
      v1,
      v2,
      body,
    )
  );

let binding_site_law =
  QuickAndSlow.law(
    ~quick=15,
    ~parts=2,
    ~count=300,
    "a name leads to its binder, and the declaration of a constructor nowhere",
    QCheck.make(~print=Fn.id, gen_binding_program),
    src =>
    each_name_leads_to_its_binder(statics(AtOnce.exp(src)))
  );

let tests = (
  "Statics.Info",
  sort_tests
  @ drv_tests
  @ structure_tests
  @ error_tests
  @ typable_tests
  @ label_tests
  @ binding_tests
  @ binding_site_law
  @ typ_expectation_tests
  @ cls_label_tests,
);
