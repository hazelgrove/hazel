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
      | InfoTyp({ user_term, _ }) => f(IdTagged.term_of(user_term))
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
    "sort_of is Mod for an expanded module item's InfoExp",
    `Quick,
    () => {
      let info =
        find(
          infos("module M = { let a = 1 } in M.a"),
          ~f=
            fun
            | InfoExp({ cls: Mod(_), _ }) => true
            /* Intentional: only module-classed expressions qualify. */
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
  test_case("get_binding_site: non-binding forms have none", `Quick, () =>
    check(
      option(id),
      "literal",
      None,
      Info.get_binding_site(exp_where(infos("1"), is_atom)),
    )
  ),
  test_case(
    "get_binding_site: InfoLabel returns label_site only for Label",
    `Quick,
    () => {
      let site = Id.mk();
      let mk = (l: Label.t) =>
        Info.InfoLabel({
          user_term: l,
          cls: Label(Label.cls_of_term(l.term)),
          ctx: Ctx.empty,
          ancestors: [],
          marks: [],
          dot_labels: [],
          labels_to_apply: [],
          label_site: Some(site),
        });
      check(
        option(id),
        "named label",
        Some(site),
        Info.get_binding_site(mk(Label.temp(Label("x")))),
      );
      check(
        option(id),
        "empty hole label",
        None,
        Info.get_binding_site(mk(Label.temp(EmptyHole))),
      );
      List.iter(
        [
          Label.temp(Invalid("$")),
          Label.temp(MultiHole([])),
          Label.temp(ExplicitNonlabel),
        ],
        ~f=l =>
        check(
          option(id),
          Label.show(l),
          None,
          Info.get_binding_site(mk(l)),
        )
      );
    },
  ),
  test_case(
    "get_binding_site: constructor with invalid id falls back to var binding",
    `Quick,
    () => {
      let var_id = Id.mk();
      let ty = Typ.temp(Unknown(Internal));
      let ctx =
        Ctx.empty
        |> Ctx.extend(
             _,
             VarEntry({
               name: "M",
               id: var_id,
               typ: ty,
               custom_statics: None,
             }),
           )
        |> Ctx.extend(
             _,
             ConstructorEntry({
               name: "M",
               id: Id.invalid,
               typ: ty,
               custom_statics: None,
             }),
           );
      let base =
        switch (exp_where(infos("1"), is_atom)) {
        | InfoExp(e) => e
        | _ => fail("expected InfoExp")
        };
      let info =
        Info.InfoExp({
          ...base,
          ctx,
          user_term: Exp.temp(Constructor("M", None)),
        });
      check(
        option(id),
        "falls back to var entry",
        Some(var_id),
        Info.get_binding_site(info),
      );
    },
  ),
  test_case(
    "get_binding_site: every non-binding Exp, Typ, Pat, and Info sort returns None",
    `Quick,
    () => {
      let base_exp =
        switch (exp_where(infos("1"), is_atom)) {
        | InfoExp(e) => e
        | _ => fail("expected InfoExp")
        };
      let base_typ = typ_info(infos("let x : Int = 1 in x"), is_typ_atom);
      let base_pat =
        switch (pat_where(infos("let x = 1 in x"), is_pat_var("x"))) {
        | InfoPat(p) => p
        | _ => fail("expected InfoPat")
        };
      let e = Exp.temp(EmptyHole);
      let p = Pat.fresh(EmptyHole);
      let t = Typ.temp(Unknown(Internal));
      let tp = TPat.temp(EmptyHole);
      let l = Label.temp(EmptyHole);
      let mp = MPat.temp(EmptyHole);
      let proj: Grammar.projector_data = {
        kind: Fold,
        model: "",
      };
      let drv_any: DrvGrammar.any_t(IdTagged.IdTag.t) =
        DrvGrammar.Exp({
          term: ExpHole,
          annotation: IdTagged.IdTag.temp(),
        });
      let non_binding_exps: list(Exp.term) = [
        Invalid("$"),
        EmptyHole,
        MultiHole([]),
        DynamicErrorHole(e, DivideByZero),
        Deferral(OutsideAp),
        Undefined,
        Atom(Int(Bigint.of_int(1))),
        DrvQuote(drv_any, Exp),
        ListLit(([], t)),
        Fun(p, e, None, None),
        TypFun(tp, e, None),
        Tuple([]),
        LabelLit("a"),
        Dot(e, l),
        LivelitName("a"),
        Let(p, e, e),
        Theorem(p, e, e),
        ProofObject(e),
        Forall(p, e),
        FixF(p, e, None),
        TyAlias(tp, t, e),
        Use(t, e),
        Ap(Forward, e, e),
        TypAp(e, t),
        DeferredAp(e, []),
        If(e, e, e),
        Seq(e, e),
        Test(e),
        HintedTest(e, e),
        Filter(
          Filter({
            pat: e,
            act: (Step, One),
          }),
          e,
        ),
        Closure(Environment.empty, e),
        Parens(e),
        Projector(proj, e),
        Cons(e, e, t),
        ListConcat(e, e, t),
        UnOp(Bool(Not), e),
        BinOp(Int(Plus), e, e),
        BuiltinFun("f"),
        Match(e, []),
        TupleExtension(e, e),
        Asc(e, t),
        Module([]),
        ModuleExp(mp, e, e),
      ];
      List.iter(non_binding_exps, ~f=term =>
        check(
          option(id),
          Exp.show_term(term),
          None,
          Info.get_binding_site(
            Info.InfoExp({
              ...base_exp,
              user_term: Exp.temp(term),
            }),
          ),
        )
      );
      let non_binding_typs: list(Typ.term) = [
        Unknown(Internal),
        Atom(Int),
        DrvQuoteTy(Exp),
        List(t),
        Arrow(t, t),
        TypAbs(tp, t),
        TypParamAp(t, t),
        TypTuple([]),
        Deferral,
        Sum([]),
        Prod([]),
        Label("a"),
        Parens(t),
        Projector(proj, t),
        Rec(tp, t),
        Poly(tp, t),
        ProofOf(e),
        ProdProjection(t, l),
        ProdExtension(t, t),
        Sig([]),
      ];
      List.iter(non_binding_typs, ~f=term =>
        check(
          option(id),
          Typ.show_term(term),
          None,
          Info.get_binding_site(
            Info.InfoTyp({
              ...base_typ,
              user_term: Typ.temp(term),
            }),
          ),
        )
      );
      let non_binding_pats: list(Pat.term) = [
        Invalid("$"),
        EmptyHole,
        MultiHole([]),
        Wild,
        Atom(Int(Bigint.of_int(1))),
        ListLit([]),
        Cons(p, p),
        Var("x"),
        Tuple([]),
        LabelLit("a"),
        Parens(p),
        Projector(proj, p),
        Ap(p, p),
        Asc(p, t),
      ];
      List.iter(non_binding_pats, ~f=term =>
        check(
          option(id),
          Pat.show_term(term),
          None,
          Info.get_binding_site(
            Info.InfoPat({
              ...base_pat,
              user_term: Pat.fresh(term),
            }),
          ),
        )
      );
      let other_infos: list(Info.t) = [
        tpat_where(infos("type T = Int in 1"), is_tpat_var),
        Info.InfoMod({
          id: Id.mk(),
          user_term: Mod.temp(EmptyHole),
          cls: Mod(EmptyHole),
          sort: Mod,
          ctx: Ctx.empty,
          ancestors: [],
        }),
        Info.InfoSig({
          id: Id.mk(),
          user_term: Sig.temp(EmptyHole),
          cls: Sig(EmptyHole),
          sort: Sig,
          ctx: Ctx.empty,
          ancestors: [],
          marks: [],
        }),
        Info.InfoMPat({
          id: Id.mk(),
          user_term: mp,
          cls: MPat(EmptyHole),
          sort: MPat,
          ctx: Ctx.empty,
          ancestors: [],
          marks: [],
        }),
        drv_info(),
        Info.Secondary({
          id: Id.mk(),
          cls: Secondary(Comment),
          sort: Exp,
          ctx: Ctx.empty,
        }),
      ];
      List.iter(other_infos, ~f=info =>
        check(
          option(id),
          Sort.show(Info.sort_of(info)),
          None,
          Info.get_binding_site(info),
        )
      );
    },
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
  test_case("projector_kind_of is None for plain terms", `Quick, () =>
    check(
      bool,
      "literal",
      true,
      Option.is_none(
        Info.projector_kind_of(exp_where(infos("1"), is_atom)),
      ),
    )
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

let tests = (
  "Statics.Info",
  sort_tests
  @ drv_tests
  @ structure_tests
  @ error_tests
  @ typable_tests
  @ label_tests
  @ binding_tests
  @ typ_expectation_tests
  @ cls_label_tests,
);
