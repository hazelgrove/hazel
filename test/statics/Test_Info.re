/* Info's getters and predicates, read off the info map statics builds for
   small programs: sort and class, ids and ancestors, marks and errors,
   typability, labels, binding sites and constructor expectations. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

/* Each info statics gives [code], once. */
let infos = (code: string): list(Info.t) =>
  Id.Map.fold(
    statics(parse_exp(code)),
    ~init=[],
    ~f=(~key as id, ~data as info, infos) =>
    Id.equal(id, Info.id_of(info)) ? [info, ...infos] : infos
  );

let find = (infos: list(Info.t), ~f: Info.t => bool): Info.t =>
  switch (List.filter(infos, ~f)) {
  | [info] => info
  | found =>
    failf("expected one matching info, found %d", List.length(found))
  };

let exp_where = (infos, f) =>
  find(
    infos,
    ~f=
      fun
      | InfoExp({user_term, _}) => f(Exp.term_of(user_term))
      | _ => false,
  );
let pat_where = (infos, f) =>
  find(
    infos,
    ~f=
      fun
      | InfoPat({user_term, _}) => f(IdTagged.term_of(user_term))
      | _ => false,
  );
let typ_where = (infos, f) =>
  find(
    infos,
    ~f=
      fun
      | InfoTyp({user_term, _}) => f(IdTagged.term_of(user_term))
      | _ => false,
  );
let tpat_where = (infos, f) =>
  find(
    infos,
    ~f=
      fun
      | InfoTPat({user_term, _}) => f(IdTagged.term_of(user_term))
      | _ => false,
  );

let id = testable(Fmt.using(Id.to_string, Fmt.string), Id.equal);
let sort = testable(Fmt.using(Sort.show, Fmt.string), Sort.equal);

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
      check_sort(
        "pat",
        Pat,
        pat_where(
          is,
          fun
          | Var("x") => true
          | _ => false,
        ),
      );
      check_sort(
        "typ",
        Typ,
        typ_where(
          is,
          fun
          | Var(v) => String.equal(TyVar.written(v), "T")
          | _ => false,
        ),
      );
      check_sort(
        "tpat",
        TPat,
        tpat_where(
          is,
          fun
          | Var(_) => true
          | _ => false,
        ),
      );
    },
  ),
  test_case(
    "refine_sort_from_mold keeps non-derivation molds",
    `Quick,
    () => {
      let info =
        exp_where(
          infos("1"),
          fun
          | Atom(_) => true
          | _ => false,
        );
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
      let info =
        exp_where(
          infos("1"),
          fun
          | Atom(_) => true
          | _ => false,
        );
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

let structure_tests = [
  test_case(
    "id_of is the term's representative id",
    `Quick,
    () => {
      let info =
        exp_where(
          infos("1 + 2"),
          fun
          | BinOp(_) => true
          | _ => false,
        );
      switch (info) {
      | InfoExp({user_term, _}) =>
        check(id, "rep id", Exp.rep_id(user_term), Info.id_of(info))
      | _ => fail("expected an InfoExp")
      };
    },
  ),
  test_case(
    "parent_id_of is the nearest ancestor",
    `Quick,
    () => {
      let is = infos("1 + 2");
      let sum =
        exp_where(
          is,
          fun
          | BinOp(_) => true
          | _ => false,
        );
      let one =
        exp_where(
          is,
          fun
          | Atom(a) => is_int(1, a)
          | _ => false,
        );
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
      switch (Info.any_of(exp_where(is, is_var("x")))) {
      | Some(Exp(_)) => ()
      | _ => fail("expected Some(Exp(_))")
      };
      switch (
        Info.any_of(
          pat_where(
            is,
            fun
            | Var(_) => true
            | _ => false,
          ),
        )
      ) {
      | Some(Pat(_)) => ()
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
      let def =
        exp_where(
          is,
          fun
          | Atom(_) => true
          | _ => false,
        );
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
    "A well-typed term has no marks",
    `Quick,
    () => {
      let info =
        exp_where(
          infos("1 + 2"),
          fun
          | BinOp(_) => true
          | _ => false,
        );
      check(bool, "is_error", false, Info.is_error(info));
      check(int, "marks", 0, List.length(Info.marks_of(info)));
    },
  ),
  test_case(
    "An unused binding is a warning",
    `Quick,
    () => {
      let is = infos("let x = 1 in 2");
      let x =
        pat_where(
          is,
          fun
          | Var("x") => true
          | _ => false,
        );
      check(bool, "is_warning", true, Info.is_warning(x));
      let body =
        exp_where(
          is,
          fun
          | Atom(a) => is_int(2, a)
          | _ => false,
        );
      check(bool, "body has no warning", false, Info.is_warning(body));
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
        Info.is_typable_term(
          Some(
            pat_where(
              is,
              fun
              | Var("x") => true
              | _ => false,
            ),
          ),
        ),
      );
      check(
        bool,
        "typ",
        false,
        Info.is_typable_term(
          Some(
            typ_where(
              is,
              fun
              | Atom(_) => true
              | _ => false,
            ),
          ),
        ),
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
        Info.is_typable_term(
          Some(
            exp_where(
              is,
              fun
              | TyAlias(_) => true
              | _ => false,
            ),
          ),
        ),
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

let label_tests = [
  test_case(
    "is_label holds of tuple labels, not their values",
    `Quick,
    () => {
      let is = infos("(a=1, b=2)");
      let a =
        exp_where(
          is,
          fun
          | Label("a") => true
          | _ => false,
        );
      check(bool, "label a", true, Info.is_label(a));
      let one =
        exp_where(
          is,
          fun
          | Atom(a) => is_int(1, a)
          | _ => false,
        );
      check(bool, "value 1", false, Info.is_label(one));
    },
  ),
  test_case(
    "pre_labeled_info is the identity without label inference",
    `Quick,
    () => {
      let info =
        exp_where(
          infos("1 + 2"),
          fun
          | BinOp(_) => true
          | _ => false,
        );
      check(
        id,
        "same info",
        Info.id_of(info),
        Info.id_of(Info.pre_labeled_info(info)),
      );
    },
  ),
];

let binding_tests = [
  test_case(
    "get_binding_site: a variable points at its binder",
    `Quick,
    () => {
      let is = infos("let x = 1 in x");
      let binder =
        pat_where(
          is,
          fun
          | Var("x") => true
          | _ => false,
        );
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
        Info.get_binding_site(
          typ_where(
            is,
            fun
            | Var(v) => String.equal(TyVar.written(v), "T")
            | _ => false,
          ),
        ),
      );
    },
  ),
  test_case("get_binding_site: non-binding forms have none", `Quick, () =>
    check(
      option(id),
      "literal",
      None,
      Info.get_binding_site(
        exp_where(
          infos("1"),
          fun
          | Atom(_) => true
          | _ => false,
        ),
      ),
    )
  ),
];

let typ_expectation_tests = [
  test_case(
    "typ_is_constructor_expected inside a sum definition",
    `Quick,
    () => {
      let is = infos("type T = A + B in 1");
      let typ_info = (f: Typ.term => bool): Info.typ =>
        switch (typ_where(is, f)) {
        | InfoTyp(t) => t
        | _ => fail("expected an InfoTyp")
        };
      check(
        bool,
        "a variant",
        true,
        Info.typ_is_constructor_expected(
          typ_info(
            fun
            | Var(v) => String.equal(TyVar.written(v), "A")
            | _ => false,
          ),
        ),
      );
      check(
        bool,
        "the sum",
        false,
        Info.typ_is_constructor_expected(
          typ_info(
            fun
            | Sum(_) => true
            | _ => false,
          ),
        ),
      );
      check(
        bool,
        "an ascription type",
        false,
        Info.typ_is_constructor_expected(
          switch (
            typ_where(
              infos("let x : Int = 1 in x"),
              fun
              | Atom(_) => true
              | _ => false,
            )
          ) {
          | InfoTyp(t) => t
          | _ => fail("expected an InfoTyp")
          },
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
        Info.projector_kind_of(
          exp_where(
            infos("1"),
            fun
            | Atom(_) => true
            | _ => false,
          ),
        ),
      ),
    )
  ),
];

let cls_label_tests = [
  test_case(
    "cls_label names float negation by its elaborated op",
    `Quick,
    () => {
      let neg = code =>
        exp_where(
          infos(code),
          fun
          | UnOp(_) => true
          | _ => false,
        );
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
      let info =
        exp_where(
          infos("1 + 2"),
          fun
          | BinOp(_) => true
          | _ => false,
        );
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
  @ structure_tests
  @ error_tests
  @ typable_tests
  @ label_tests
  @ binding_tests
  @ typ_expectation_tests
  @ cls_label_tests,
);
