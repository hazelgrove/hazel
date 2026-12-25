open Alcotest;
open Language;
open Poly;

let statics = exp =>
  Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp) |> fst;

let parse_exp = (s: string) =>
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => fail("Failed to parse: " ++ s)
  };

/* The first reference found, failing the test (naming what was looked for)
   when there is none. */
let first = (what: string, refs: list('a)): 'a =>
  switch (refs) {
  | [] => fail("found no " ++ what)
  | [r, ..._] => r
  };

/* Build info_map and find all InfoExp Var entries with the given name */
let find_var_refs =
    (info_map: Statics.Map.t, name: string): list((Id.t, Info.t)) =>
  Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info: Info.t, acc) =>
    switch (info) {
    | InfoExp({ user_term: { term: Var(n), _ }, _ })
        when String.equal(n, name) => [
        (id, info),
        ...acc,
      ]
    | _ => acc
    }
  );

/* Find the InfoPat Var entry for a binding with the given name.
 * If multiple bindings exist, returns the first found. */
let find_var_binding =
    (info_map: Statics.Map.t, name: string): option((Id.t, Info.t)) =>
  Id.Map.fold(
    info_map, ~init=None, ~f=(~key as id, ~data as info: Info.t, acc) =>
    switch (acc) {
    | Some(_) => acc
    | None =>
      switch (info) {
      | InfoPat({ user_term: { term: Var(n), _ }, _ })
          when String.equal(n, name) =>
        Some((id, info))
      | _ => None
      }
    }
  );

/* Find InfoTPat Var entry for a type variable binding */
let find_tvar_binding =
    (info_map: Statics.Map.t, name: string): option((Id.t, Info.t)) =>
  Id.Map.fold(
    info_map, ~init=None, ~f=(~key as id, ~data as info: Info.t, acc) =>
    switch (acc) {
    | Some(_) => acc
    | None =>
      switch (info) {
      | InfoTPat({ user_term: { term: Var(n), _ }, _ })
          when TyVar.equal(n, TyVar.of_written(name)) =>
        Some((id, info))
      | _ => None
      }
    }
  );

/* Find InfoTyp Var entries for type variable references, as the payload */
let find_tvar_refs =
    (info_map: Statics.Map.t, name: string): list((Id.t, Info.typ)) =>
  Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info: Info.t, acc) =>
    switch (info) {
    | InfoTyp({ user_term: { term: Var(n), _ }, _ } as ti)
        when TyVar.equal(n, TyVar.of_written(name)) => [
        (id, ti),
        ...acc,
      ]
    | _ => acc
    }
  );

let highlight_ids = (info_map, info) =>
  Statics.Map.var_highlight_ids(info_map, info);

/* Helper: check that highlight_ids contains expected_id */
let has_id = (ids, expected_id) =>
  List.exists(~f=Id.equal(expected_id), ids);

let test_let_ref_to_binding =
  test_case(
    "Let: reference highlights binding + sibling uses",
    `Quick,
    () => {
      let exp = parse_exp("let x = 1 in x");
      let info_map = statics(exp);
      let refs = find_var_refs(info_map, "x");
      let (_, ref_info) = first("x reference", refs);
      let ids = highlight_ids(info_map, ref_info);
      /* Should include the binding site */
      let binding = find_var_binding(info_map, "x");
      check(bool, "found x binding", true, binding != None);
      let (binding_id, _) = Option.value_exn(binding);
      check(bool, "highlights binding", true, has_id(ids, binding_id));
    },
  );

let test_let_binding_to_refs =
  test_case(
    "Let: binding highlights all uses",
    `Quick,
    () => {
      let exp = parse_exp("let x = 1 in x + x");
      let info_map = statics(exp);
      let (_, binding_info) =
        Option.value_exn(find_var_binding(info_map, "x"));
      let ids = highlight_ids(info_map, binding_info);
      let refs = find_var_refs(info_map, "x");
      check(
        bool,
        "found multiple x references",
        true,
        List.length(refs) >= 2,
      );
      /* All references should be highlighted */
      List.iter(
        ~f=
          ((ref_id, _)) =>
            check(
              bool,
              "highlights ref " ++ Id.to_string(ref_id),
              true,
              has_id(ids, ref_id),
            ),
        refs,
      );
    },
  );

let test_fun_param =
  test_case(
    "Fun: parameter binding highlights body uses",
    `Quick,
    () => {
      let exp = parse_exp("let f = fun x -> x + x in f(1)");
      let info_map = statics(exp);
      let (_, binding_info) =
        Option.value_exn(find_var_binding(info_map, "x"));
      let ids = highlight_ids(info_map, binding_info);
      let refs = find_var_refs(info_map, "x");
      check(bool, "found x references", true, List.length(refs) >= 2);
      List.iter(
        ~f=
          ((ref_id, _)) =>
            check(
              bool,
              "highlights ref " ++ Id.to_string(ref_id),
              true,
              has_id(ids, ref_id),
            ),
        refs,
      );
    },
  );

let test_match_case =
  test_case(
    "Match: case binding highlights body uses",
    `Quick,
    () => {
      let exp = parse_exp("case 1 | x => x + x end");
      let info_map = statics(exp);
      let (_, binding_info) =
        Option.value_exn(find_var_binding(info_map, "x"));
      let ids = highlight_ids(info_map, binding_info);
      let refs = find_var_refs(info_map, "x");
      check(bool, "found x references", true, List.length(refs) >= 2);
      List.iter(
        ~f=
          ((ref_id, _)) =>
            check(
              bool,
              "highlights ref " ++ Id.to_string(ref_id),
              true,
              has_id(ids, ref_id),
            ),
        refs,
      );
    },
  );

let test_match_ref_to_binding =
  test_case(
    "Match: reference highlights case binding",
    `Quick,
    () => {
      let exp = parse_exp("case 1 | x => x end");
      let info_map = statics(exp);
      let refs = find_var_refs(info_map, "x");
      let (_, ref_info) = first("x reference", refs);
      let ids = highlight_ids(info_map, ref_info);
      let (binding_id, _) =
        Option.value_exn(find_var_binding(info_map, "x"));
      check(bool, "highlights binding", true, has_id(ids, binding_id));
    },
  );

let test_shadowing =
  test_case(
    "Shadowing: inner binding doesn't highlight outer",
    `Quick,
    () => {
      let exp = parse_exp("let x = 1 in let x = 2 in x");
      let info_map = statics(exp);
      /* The reference x should resolve to the inner binding */
      let refs = find_var_refs(info_map, "x");
      let (_, ref_info) = first("x reference", refs);
      let ids = highlight_ids(info_map, ref_info);
      /* Should highlight exactly 1 binding (the inner one) */
      let bindings =
        Id.Map.fold(
          info_map, ~init=[], ~f=(~key as id, ~data as info: Info.t, acc) =>
          switch (info) {
          | InfoPat({ user_term: { term: Var("x"), _ }, _ })
              when has_id(ids, id) => [
              id,
              ...acc,
            ]
          | _ => acc
          }
        );
      check(int, "highlights exactly one binding", 1, List.length(bindings));
    },
  );

let test_multiple_refs =
  test_case(
    "Multiple references all highlighted",
    `Quick,
    () => {
      let exp = parse_exp("let x = 1 in x + x + x");
      let info_map = statics(exp);
      let refs = find_var_refs(info_map, "x");
      check(bool, "found 3+ x references", true, List.length(refs) >= 3);
      /* From any one reference, all others should be highlighted */
      let (ref_id, ref_info) = List.hd_exn(refs);
      let ids = highlight_ids(info_map, ref_info);
      List.iter(
        ~f=
          ((other_id, _)) =>
            if (!Id.equal(other_id, ref_id)) {
              check(
                bool,
                "highlights sibling " ++ Id.to_string(other_id),
                true,
                has_id(ids, other_id),
              );
            },
        refs,
      );
    },
  );

let test_recursive_self_refs =
  test_case(
    "Recursive let: binding highlights self-references in definition",
    `Quick,
    () => {
      let exp = parse_exp("let f : Int -> Int = fun x -> f(x) in f(1)");
      let info_map = statics(exp);
      let (_, binding_info) =
        Option.value_exn(find_var_binding(info_map, "f"));
      let ids = highlight_ids(info_map, binding_info);
      let refs = find_var_refs(info_map, "f");
      /* Should find both the recursive call f(x) and the external call f(1) */
      check(bool, "found f references", true, List.length(refs) >= 2);
      List.iter(
        ~f=
          ((ref_id, _)) =>
            check(
              bool,
              "highlights ref " ++ Id.to_string(ref_id),
              true,
              has_id(ids, ref_id),
            ),
        refs,
      );
    },
  );

let test_tvar_ref_to_binding =
  test_case(
    "Type variable: reference highlights binding",
    `Quick,
    () => {
      let exp = parse_exp("type T = Int in let x : T = 1 in x");
      let info_map = statics(exp);
      let tvar_refs = find_tvar_refs(info_map, "T");
      let (_, ref_ti) = first("T reference", tvar_refs);
      let ids = highlight_ids(info_map, Info.InfoTyp(ref_ti));
      let binding = find_tvar_binding(info_map, "T");
      check(bool, "found T binding", true, binding != None);
      let (binding_id, _) = Option.value_exn(binding);
      check(bool, "highlights binding", true, has_id(ids, binding_id));
    },
  );

let test_tvar_binding_to_refs =
  test_case(
    "Type variable: binding highlights all uses",
    `Quick,
    () => {
      let exp =
        parse_exp("type T = Int in let x : T = 1 in let y : T = 2 in x + y");
      let info_map = statics(exp);
      let binding = find_tvar_binding(info_map, "T");
      check(bool, "found T binding", true, binding != None);
      let (_, binding_info) = Option.value_exn(binding);
      let ids = highlight_ids(info_map, binding_info);
      let tvar_refs = find_tvar_refs(info_map, "T");
      check(bool, "found T references", true, List.length(tvar_refs) >= 2);
      List.iter(
        ~f=
          ((ref_id, _)) =>
            check(
              bool,
              "highlights ref " ++ Id.to_string(ref_id),
              true,
              has_id(ids, ref_id),
            ),
        tvar_refs,
      );
    },
  );

/* Find InfoExp or InfoPat Constructor entries with the given name */
let find_ctr_refs =
    (info_map: Statics.Map.t, name: string): list((Id.t, Info.t)) =>
  Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info: Info.t, acc) =>
    switch (info) {
    | InfoExp({ user_term: { term: Constructor(n, _), _ }, _ })
        when String.equal(n, name) => [
        (id, info),
        ...acc,
      ]
    | InfoPat({ user_term: { term: Constructor(n, _), _ }, _ })
        when String.equal(n, name) => [
        (id, info),
        ...acc,
      ]
    | _ => acc
    }
  );

/* Find the InfoTyp entry for a constructor definition (Var with ConstructorExpected) */
let find_ctr_def =
    (info_map: Statics.Map.t, name: string): option((Id.t, Info.t)) =>
  Id.Map.fold(
    info_map, ~init=None, ~f=(~key as id, ~data as info: Info.t, acc) =>
    switch (acc) {
    | Some(_) => acc
    | None =>
      switch (info) {
      | InfoTyp({
          user_term: { term: Var(n), _ },
          expects: ConstructorExpected(_, _),
          _,
        })
          when TyVar.equal(n, TyVar.of_written(name)) =>
        Some((id, info))
      | _ => None
      }
    }
  );

let test_ctr_ref_to_def =
  test_case(
    "Constructor: reference highlights definition",
    `Quick,
    () => {
      let exp = parse_exp("type T = A + B in let x : T = A in x");
      let info_map = statics(exp);
      let refs = find_ctr_refs(info_map, "A");
      let (_, ref_info) = first("A reference", refs);
      let ids = highlight_ids(info_map, ref_info);
      /* Should highlight the constructor definition site */
      let def = find_ctr_def(info_map, "A");
      check(bool, "found A definition", true, def != None);
      let (def_id, _) = Option.value_exn(def);
      check(bool, "highlights definition", true, has_id(ids, def_id));
    },
  );

let test_ctr_distinct_defs =
  test_case(
    "Constructor: different constructors highlight different definitions",
    `Quick,
    () => {
      let exp =
        parse_exp("type T = A + B in let x : T = A in let y : T = B in x");
      let info_map = statics(exp);
      let a_refs = find_ctr_refs(info_map, "A");
      let b_refs = find_ctr_refs(info_map, "B");
      let (_, a_info) = first("A ref", a_refs);
      let (_, b_info) = first("B ref", b_refs);
      let a_ids = highlight_ids(info_map, a_info);
      let b_ids = highlight_ids(info_map, b_info);
      let a_def = find_ctr_def(info_map, "A");
      let b_def = find_ctr_def(info_map, "B");
      check(bool, "found A def", true, a_def != None);
      check(bool, "found B def", true, b_def != None);
      let (a_def_id, _) = Option.value_exn(a_def);
      let (b_def_id, _) = Option.value_exn(b_def);
      /* A highlights A's def, not B's */
      check(bool, "A highlights A def", true, has_id(a_ids, a_def_id));
      check(
        bool,
        "A doesn't highlight B def",
        false,
        has_id(a_ids, b_def_id),
      );
      /* B highlights B's def, not A's */
      check(bool, "B highlights B def", true, has_id(b_ids, b_def_id));
      check(
        bool,
        "B doesn't highlight A def",
        false,
        has_id(b_ids, a_def_id),
      );
    },
  );

let test_ctr_def_to_uses =
  test_case(
    "Constructor: definition highlights all uses",
    `Quick,
    () => {
      let exp =
        parse_exp("type T = A + B in let x : T = A in let y : T = A in x");
      let info_map = statics(exp);
      let def = find_ctr_def(info_map, "A");
      check(bool, "found A definition", true, def != None);
      let (_, def_info) = Option.value_exn(def);
      let ids = highlight_ids(info_map, def_info);
      let refs = find_ctr_refs(info_map, "A");
      check(bool, "found A references", true, List.length(refs) >= 2);
      List.iter(
        ~f=
          ((ref_id, _)) =>
            check(
              bool,
              "highlights ref " ++ Id.to_string(ref_id),
              true,
              has_id(ids, ref_id),
            ),
        refs,
      );
    },
  );

let test_ctr_ref_to_siblings =
  test_case(
    "Constructor: reference highlights sibling uses",
    `Quick,
    () => {
      let exp =
        parse_exp("type T = A + B in let x : T = A in let y : T = A in x");
      let info_map = statics(exp);
      let refs = find_ctr_refs(info_map, "A");
      check(bool, "found A references", true, List.length(refs) >= 2);
      let (ref_id, ref_info) = List.hd_exn(refs);
      let ids = highlight_ids(info_map, ref_info);
      /* Other references should be highlighted */
      List.iter(
        ~f=
          ((other_id, _)) =>
            if (!Id.equal(other_id, ref_id)) {
              check(
                bool,
                "highlights sibling " ++ Id.to_string(other_id),
                true,
                has_id(ids, other_id),
              );
            },
        refs,
      );
    },
  );

let test_ctr_pat_in_case =
  test_case(
    "Constructor: pattern use highlighted from def and expr uses",
    `Quick,
    () => {
      let exp = parse_exp("type T = A + B in case A | A => A end");
      let info_map = statics(exp);
      let def = find_ctr_def(info_map, "A");
      check(bool, "found A definition", true, def != None);
      let (_, def_info) = Option.value_exn(def);
      let def_ids = highlight_ids(info_map, def_info);
      /* All constructor refs (expr + pat) should be highlighted from def */
      let all_refs = find_ctr_refs(info_map, "A");
      check(
        bool,
        "found expr+pat A references",
        true,
        List.length(all_refs) >= 3,
      );
      List.iter(
        ~f=
          ((ref_id, _)) =>
            check(
              bool,
              "def highlights ref " ++ Id.to_string(ref_id),
              true,
              has_id(def_ids, ref_id),
            ),
        all_refs,
      );
      /* From an expr ref, all siblings (including pat) should be highlighted */
      let expr_refs =
        List.filter(
          ~f=
            ((_, info: Info.t)) =>
              switch (info) {
              | InfoExp(_) => true
              | _ => false
              },
          all_refs,
        );
      let (expr_ref_id, expr_ref_info) = first("expr A ref", expr_refs);
      let expr_ids = highlight_ids(info_map, expr_ref_info);
      List.iter(
        ~f=
          ((other_id, _)) =>
            if (!Id.equal(other_id, expr_ref_id)) {
              check(
                bool,
                "expr ref highlights sibling " ++ Id.to_string(other_id),
                true,
                has_id(expr_ids, other_id),
              );
            },
        all_refs,
      );
    },
  );

let read_repo = (rel: string): string =>
  In_channel.read_all(Test_BrowserCheck.repo_path(rel));

/* The classes sorts.css binds all of its roles for, each to a color the theme
   defines: read from the two stylesheets themselves. */
let sort_classes_bound: Lazy.t(list(string)) =
  lazy({
    let theme = read_repo("src/web/www/style/theme-generated.css");
    let defined = (value: string) =>
      switch (
        Option.bind(
          String.chop_prefix(value, ~prefix="var("),
          ~f=String.chop_suffix(~suffix=")"),
        )
      ) {
      | Some(name) =>
        String.is_substring(theme, ~substring=" " ++ name ++ ": ")
      | None => false
      };
    let binds_every_role = (body: string) => {
      let props =
        String.split(body, ~on=';')
        |> List.filter_map(~f=String.lsplit2(~on=':'))
        |> List.map(~f=((name, value)) =>
             (String.strip(name), String.strip(value))
           );
      List.for_all(["--sort-token", "--sort-shard", "--sort-line"], ~f=role =>
        List.Assoc.find(props, role, ~equal=String.equal)
        |> Option.exists(~f=defined)
      );
    };
    read_repo("src/web/www/style/sorts.css")
    |> Str.global_replace(
         Str.regexp("/\\*\\([^*]\\|\\*+[^*/]\\)*\\*+/"),
         "",
       )
    |> String.split(~on='}')
    |> List.filter_map(~f=String.lsplit2(~on='{'))
    |> List.filter_map(~f=((selector, body)) =>
         binds_every_role(body)
           ? String.chop_prefix(String.strip(selector), ~prefix=".") : None
       );
  });

let is_bound = (cls: string): bool =>
  List.mem(Lazy.force(sort_classes_bound), cls, ~equal=String.equal);

let test_every_sort_is_bound =
  test_case("sorts.css binds every role of every sort", `Quick, () =>
    check(
      list(string),
      "classes without all their colors",
      [],
      List.map(Sort.all, ~f=Sort.class_of)
      |> List.filter(~f=cls => !is_bound(cls)),
    )
  );

/* The info a comment or whitespace gets from its neighbour, of sort [sort]. */
let secondary_of_sort = (sort: Sort.t): Info.t =>
  Secondary({
    id: Id.mk(),
    cls: Secondary(Comment),
    sort,
    ctx: Ctx.empty,
  });

/* Regression: the highlight's class came from Sort.to_string, which names Drv
   sorts ALFAExp, DrvPat, ..., classes sorts.css doesn't bind. Info.class_of,
   for its part, used Sort.show on a comment's borrowed Drv sort (Drv(Exp)). */
let test_sort_class_is_bound =
  test_case("Highlight's sort class is one sorts.css binds", `Quick, () =>
    List.iter(
      ~f=
        sort => {
          check(
            bool,
            "highlight of " ++ Sort.show(sort) ++ " has a bound sort class",
            true,
            List.exists(
              ~f=is_bound,
              Web.VarHighlight.sort_classes(Some(secondary_of_sort(sort))),
            ),
          )
        },
      Sort.all,
    )
  );

/* Regression: a projector wrapper's sort class came from Sort.show, which
   names Drv sorts Drv(Exp), ..., classes no stylesheet can match. */
let test_projector_sort_class_is_bound =
  test_case("Projector's sort class is one sorts.css binds", `Quick, () =>
    List.iter(
      ~f=
        sort => {
          let classes =
            Web.ProjectorView.projector_clss(
              ~id=Id.mk(),
              {
                kind: Fold,
                sort,
                indication: None,
                selected: false,
                error: false,
                warning: false,
                editor_active: false,
              },
            );
          check(
            bool,
            "projector of " ++ Sort.show(sort) ++ " has a bound sort class",
            true,
            List.exists(~f=is_bound, classes),
          );
        },
      Sort.all,
    )
  );

/* Regression: an id statics doesn't know was classed Any, which sorts.css
   colors as an error. It should get no sort color. */
let test_unknown_id_has_no_sort_class =
  test_case("Highlight of an unknown id has no sort class", `Quick, () =>
    check(list(string), "no class", [], Web.VarHighlight.sort_classes(None))
  );

let test_ctr_def_named_like_its_type =
  test_case(
    "Constructor: definition sharing its type's name is not a type reference",
    `Quick,
    () => {
      let exp =
        parse_exp("type Foo = Foo(Int) + Bar in let v : Foo = Foo(3) in v");
      let info_map = statics(exp);
      let (_, ctr_def_info) =
        Option.value_exn(find_ctr_def(info_map, "Foo"));
      let (tpat_id, _) =
        Option.value_exn(find_tvar_binding(info_map, "Foo"));
      check(
        option(string),
        "constructor definition has no binding site",
        None,
        Info.get_binding_site(ctr_def_info) |> Option.map(~f=Id.to_string),
      );
      let ctr_ids = highlight_ids(info_map, ctr_def_info);
      let (ctr_ref_id, _) = List.hd_exn(find_ctr_refs(info_map, "Foo"));
      check(bool, "def highlights use", true, has_id(ctr_ids, ctr_ref_id));
      check(
        bool,
        "def doesn't highlight alias",
        false,
        has_id(ctr_ids, tpat_id),
      );
      /* The annotation `Foo` refers to the alias, not the constructor.
       * `Foo(Int)` has several ids, each with its own entry for the
       * definition, and map order varies with how many ids earlier tests
       * minted: tell definition from annotation by the info, not the id. */
      let (ctr_defs, anns) =
        List.partition_tf(
          ~f=((_, ti)) => Info.typ_is_constructor_expected(ti),
          find_tvar_refs(info_map, "Foo"),
        );
      let (_, ann_ti) = first("Foo annotation", anns);
      let ann_ids = highlight_ids(info_map, Info.InfoTyp(ann_ti));
      check(
        bool,
        "alias use highlights alias",
        true,
        has_id(ann_ids, tpat_id),
      );
      check(
        bool,
        "alias use doesn't highlight constructor",
        false,
        List.exists(~f=((id, _)) => has_id(ann_ids, id), ctr_defs),
      );
    },
  );

let test_bare_ctr_def_named_like_its_type =
  test_case(
    "Constructor: bare definition sharing its type's name is not a type reference",
    `Quick,
    () => {
      let exp = parse_exp("type Foo = Foo + Bar in let v : Foo = Foo in v");
      let info_map = statics(exp);
      let defs =
        List.filter(
          ~f=((_, ti)) => Info.typ_is_constructor_expected(ti),
          find_tvar_refs(info_map, "Foo"),
        );
      check(bool, "found bare constructor definition", true, defs != []);
      List.iter(
        ~f=
          ((_, ti)) =>
            check(
              option(string),
              "bare constructor definition has no binding site",
              None,
              Info.get_binding_site(Info.InfoTyp(ti))
              |> Option.map(~f=Id.to_string),
            ),
        defs,
      );
    },
  );

let tests = (
  "VarHighlight",
  [
    test_every_sort_is_bound,
    test_sort_class_is_bound,
    test_projector_sort_class_is_bound,
    test_unknown_id_has_no_sort_class,
    test_let_ref_to_binding,
    test_let_binding_to_refs,
    test_fun_param,
    test_match_case,
    test_match_ref_to_binding,
    test_shadowing,
    test_multiple_refs,
    test_recursive_self_refs,
    test_tvar_ref_to_binding,
    test_tvar_binding_to_refs,
    test_ctr_ref_to_def,
    test_ctr_distinct_defs,
    test_ctr_def_to_uses,
    test_ctr_ref_to_siblings,
    test_ctr_pat_in_case,
    test_ctr_def_named_like_its_type,
    test_bare_ctr_def_named_like_its_type,
  ],
);
