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

/* The infos of a program, each once. A node with several ids, as `B(Int)` in a
   sum has, is in the map under each, and which comes first there depends on how
   many ids were made before: they are numbered, and sorted by their bytes. */
let nodes = (info_map: Statics.Map.t): Statics.Map.t =>
  Id.Map.filteri(info_map, ~f=(~key, ~data) =>
    Id.equal(key, Info.id_of(data))
  );

/* Build info_map and find all InfoExp Var entries with the given name */
let find_var_refs =
    (info_map: Statics.Map.t, name: string): list((Id.t, Info.t)) =>
  Id.Map.fold(
    nodes(info_map), ~init=[], ~f=(~key as id, ~data as info: Info.t, acc) =>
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
    nodes(info_map), ~init=None, ~f=(~key as id, ~data as info: Info.t, acc) =>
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
    nodes(info_map), ~init=None, ~f=(~key as id, ~data as info: Info.t, acc) =>
    switch (acc) {
    | Some(_) => acc
    | None =>
      switch (info) {
      | InfoTPat({ user_term: { term: Var(n), _ }, _ })
          when String.equal(TyVar.written(n), name) =>
        Some((id, info))
      | _ => None
      }
    }
  );

/* Find InfoTyp Var entries for type variable references, as the payload */
let find_tvar_refs =
    (info_map: Statics.Map.t, name: string): list((Id.t, Info.typ)) =>
  Id.Map.fold(
    nodes(info_map), ~init=[], ~f=(~key as id, ~data as info: Info.t, acc) =>
    switch (info) {
    | InfoTyp({ user_term, _ } as ti)
        when
          Option.exists(Typ.var_of(user_term), ~f=n =>
            String.equal(TyVar.written(n), name)
          ) => [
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
      check(bool, "found x binding", true, Option.is_some(binding));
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

/* With the caret on any of the binder, the quoted use and the other use, all
   three are highlighted. */
let test_quoted_use = sort =>
  test_case(
    "Derivation: highlight the binding and both uses for of_alfa_" ++ sort,
    `Quick,
    () => {
      let prefix = "let $f = 1 in of_alfa_" ++ sort ++ " ";
      let editor =
        Test_ProblemCollection.editor_of_src(prefix ++ "$f end + $f");
      let info_map =
        Test_ProblemCollection.statics_of_editor(editor).info_map;
      let at = column =>
        Test_Indication.(
          perform(
            editor.state.zipper,
            [Haz3lcore.Action.Move(Start)] @ mv_r(column),
          )
        )
        |> Haz3lcore.Indicated.ci_of(_, info_map)
        |> Option.value_exn;
      let quote = String.length(prefix) + 1;
      let sites = [at(5), at(quote), at(quote + 9)];
      let sorted = ids =>
        List.map(ids, ~f=Id.to_string) |> List.sort(~compare=String.compare);
      let expected = sorted(List.map(sites, ~f=Info.id_of));
      check(
        int,
        "distinct sites",
        3,
        List.length(List.dedup_and_sort(expected, ~compare=String.compare)),
      );
      List.iter(sites, ~f=site =>
        check(
          list(string),
          "highlighted sites",
          expected,
          sorted(highlight_ids(info_map, site)),
        )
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
      check(bool, "found T binding", true, Option.is_some(binding));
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
      check(bool, "found T binding", true, Option.is_some(binding));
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
  Id.Map.fold(
    nodes(info_map), ~init=[], ~f=(~key as id, ~data as info: Info.t, acc) =>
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

/* Find the InfoTyp entry for a constructor definition (Var with
   ConstructorExpected or VariantExpected) */
let find_ctr_def =
    (info_map: Statics.Map.t, name: string): option((Id.t, Info.t)) =>
  Id.Map.fold(
    nodes(info_map), ~init=None, ~f=(~key as id, ~data as info: Info.t, acc) =>
    switch (acc) {
    | Some(_) => acc
    | None =>
      switch (info) {
      | InfoTyp({
          user_term,
          expects: ConstructorExpected(_, _) | VariantExpected(_),
          _,
        })
          when
            Option.exists(Typ.var_of(user_term), ~f=n =>
              String.equal(TyVar.written(n), name)
            ) =>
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
      check(bool, "found A definition", true, Option.is_some(def));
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
      check(bool, "found A def", true, Option.is_some(a_def));
      check(bool, "found B def", true, Option.is_some(b_def));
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
      check(bool, "found A definition", true, Option.is_some(def));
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
      check(bool, "found A definition", true, Option.is_some(def));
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

/* Regression: a constructor declared inside a module is referenced
   from outside the module via the analysis target's qualified type.
   `lookup_ctr` returns nothing (modules don't export constructors as
   `ConstructorEntry` in the outer ctx) so the binding-site logic
   used to give up and produce no highlights. The fix walks the
   analysis target's `get_sum_constructors` to locate the variant's
   declaration id. */
let test_ctr_use_from_outside_module =
  test_case(
    "Constructor: use outside module highlights ctr defined inside",
    `Quick,
    () => {
      let exp =
        parse_exp(
          "let m = { type T = + Nil + Cons(Int) } in let x : m.T = Cons(0) in x",
        );
      let info_map = statics(exp);
      let cons_uses = find_ctr_refs(info_map, "Cons");
      check(bool, "found Cons use", true, List.length(cons_uses) >= 1);
      let (_, use_info) = List.hd_exn(cons_uses);
      let (def_id, _) = Option.value_exn(find_ctr_def(info_map, "Cons"));
      check(
        bool,
        "outside use highlights the definition inside the module",
        true,
        has_id(highlight_ids(info_map, use_info), def_id),
      );
    },
  );

let test_ctr_at_result_type = (name, program) =>
  test_case(
    name,
    `Quick,
    () => {
      let info_map = statics(parse_exp(program));
      let (def_id, _) = Option.value_exn(find_ctr_def(info_map, "Other"));
      let uses = find_ctr_refs(info_map, "Other");
      check(int, "Other is used twice", 2, List.length(uses));
      List.iter(uses, ~f=((_, use)) =>
        check(
          option(string),
          "binding site of Other",
          Some(Id.to_string(def_id)),
          Info.get_binding_site(use) |> Option.map(~f=Id.to_string),
        )
      );
    },
  );

let read_repo = (rel: string): string =>
  In_channel.read_all(Test_BrowserCheck.repo_path(rel));

/* Read the simple class rules used for sort colors, including shared selectors. */
let css = file =>
  read_repo("src/web/www/" ++ file)
  |> Str.global_replace(Str.regexp("/\\*\\([^*]\\|\\*+[^*/]\\)*\\*+/"), "");

let css_rules = file =>
  css(file)
  |> String.split(~on='}')
  |> List.filter_map(~f=String.lsplit2(~on='{'))
  |> List.concat_map(~f=((selector, body)) => {
       let props =
         String.split(body, ~on=';')
         |> List.filter_map(~f=String.lsplit2(~on=':'))
         |> List.map(~f=((name, value)) =>
              (String.strip(name), String.strip(value))
            );
       String.split(selector, ~on=',')
       |> List.map(~f=s => (String.strip(s), props));
     });

let lookup = (entries, name) =>
  List.Assoc.find_exn(entries, name, ~equal=String.equal);

/* Every sort uses its own token color, except hypotheses which share Pat's. */
let check_sort_colors = (rules, theme, sort) => {
  let cls = Sort.class_of(sort);
  let props = lookup(rules, "." ++ cls);
  let token = cls == "Hyp" ? "pat" : String.lowercase(cls);
  check(
    string,
    cls ++ " token",
    "var(--token-" ++ token ++ ")",
    lookup(props, "--sort-token"),
  );
  List.iter(
    ["--sort-token", "--sort-shard", "--sort-line"],
    ~f=role => {
      let value = lookup(props, role);
      let name =
        String.chop_prefix_exn(value, ~prefix="var(")
        |> String.chop_suffix_exn(~suffix=")");
      check(
        bool,
        cls ++ " " ++ role ++ " uses " ++ name,
        true,
        String.is_substring(theme, ~substring=" " ++ name ++ ": "),
      );
    },
  );
};

/* Follow the highlight border from the imported editor rule to the theme. */
let test_every_sort_is_bound =
  test_case(
    "Highlight borders use each sort's token color",
    `Quick,
    () => {
      let imports =
        css("style.css")
        |> String.split(~on=';')
        |> List.map(~f=String.strip);
      List.iter(["style/sorts.css", "style/editor.css"], ~f=file =>
        check(
          bool,
          "imports " ++ file,
          true,
          List.mem(
            imports,
            "@import \"" ++ file ++ "\"",
            ~equal=String.equal,
          ),
        )
      );
      let highlight =
        lookup(css_rules("style/editor.css"), ".var-highlight");
      check(
        string,
        "highlight border",
        "var(--sort-token)",
        lookup(highlight, "border-bottom-color"),
      );
      List.iter(
        Sort.all,
        ~f=
          check_sort_colors(
            css_rules("style/sorts.css"),
            css("style/theme-generated.css"),
          ),
      );
    },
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
              ~f=String.equal(Sort.class_of(sort)),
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
            List.exists(~f=String.equal(Sort.class_of(sort)), classes),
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

/* For a parameterized alias `type PList(a) = …`, the binding-site
   id must be the *head* tpat's id (the `PList` tile), not the
   `Param` node's rep_id — that points at the postfix `(a)`
   application tile. */
let test_qualified_type_label_highlight_parameterized =
  test_case(
    "Type: qualified-access label for parameterized alias picks head",
    `Quick,
    () => {
      let exp =
        parse_exp(
          "let m = { type PList(a) = +PNil + PCons(a) } in let x : m.PList(Int) = PNil in x",
        );
      let info_map = statics(exp);
      let label_use =
        Id.Map.fold(
          info_map, ~init=None, ~f=(~key as id, ~data as info: Info.t, acc) =>
          switch (acc) {
          | Some(_) => acc
          | None =>
            switch (info) {
            | InfoLabel({ user_term: { term: Label("PList"), _ }, _ }) =>
              Some((id, info))
            /* Only the projected label `PList` is sought. */
            | _ => None
            }
          }
        );
      check(
        bool,
        "found m.PList label use",
        true,
        Option.is_some(label_use),
      );
      let (use_id, use_info) = Option.value_exn(label_use);
      let ids = highlight_ids(info_map, use_info);
      let other_ids = List.filter(~f=id => !Id.equal(id, use_id), ids);
      /* The binding-site id must point at the `PList` head tpat (an
         InfoTPat with term `Var("PList")`), not the parent `Param`'s
         postfix tile. */
      check(
        bool,
        "label use highlights at least one other id",
        true,
        List.length(other_ids) > 0,
      );
      let head_targets =
        List.filter(
          ~f=
            id =>
              switch (Id.Map.find(info_map, id)) {
              | Some(InfoTPat({ user_term: { term: Var(v), _ }, _ }))
                  when String.equal(TyVar.written(v), "PList") =>
                true
              /* Only the other binder named `PList` is wanted. */
              | _ => false
              },
          other_ids,
        );
      check(
        bool,
        "highlight set contains PList head tpat",
        true,
        List.length(head_targets) > 0,
      );
    },
  );

/* Regression: hovering on the `T` part of a qualified type access
   `M.T` must highlight the corresponding `type T = …` definition
   inside the module. The `T` is a label (it isn't a tvar reference in
   the outer ctx — the binding lives inside the module). The module's
   signature keeps the id of the alias's binder, and `var_highlight_ids`
   walks up to the parent `Path` to find it. */
let test_qualified_type_label_highlight =
  test_case(
    "Type: qualified-access label highlights inside-module definition",
    `Quick,
    () => {
      let exp = parse_exp("let m = { type T = Int } in let x : m.T = 5 in x");
      let info_map = statics(exp);
      /* Find the `T` of `m.T` — the only label */
      let label_use =
        Id.Map.fold(
          info_map, ~init=None, ~f=(~key as id, ~data as info: Info.t, acc) =>
          switch (acc) {
          | Some(_) => acc
          | None =>
            switch (info) {
            | InfoLabel({ user_term: { term: Label("T"), _ }, _ }) =>
              Some((id, info))
            /* Only the projected label `T` is sought. */
            | _ => None
            }
          }
        );
      check(bool, "found m.T label use", true, Option.is_some(label_use));
      let (_, use_info) = Option.value_exn(label_use);
      let (def_id, _) = Option.value_exn(find_tvar_binding(info_map, "T"));
      check(
        bool,
        "label use highlights the alias definition",
        true,
        has_id(highlight_ids(info_map, use_info), def_id),
      );
    },
  );

/* The analysis type may name the owner directly or through an alias.
   In both cases a later declaration of B must not steal the highlight. */
let test_ctr_type_directed_disambiguation =
  test_case(
    "Constructor: disambiguate direct and aliased uses",
    `Quick,
    () => {
      let info_map =
        statics(
          parse_exp(
            "type OneOfThree(a, b, c) = + A(a) + B(b) + C(c) in
         type Target = OneOfThree(Int, Bool, String) in
         type Either(a, b) = + A(a) + B(b) in
         let x : OneOfThree(Int, Bool, String) = B(true) in
         let y : Target = B(false) in (x, y)",
          ),
        );
      let uses = find_ctr_refs(info_map, "B");
      check(int, "both uses", 2, List.length(uses));
      List.iter(
        uses,
        ~f=((_, info)) => {
          let ctx =
            switch (info) {
            | InfoExp({ ctx, _ }) => ctx
            /* Every use of `B` is an expression, so any other info means the
               wrong reference was collected. */
            | _ => fail("missing expression")
            };
          let ids = highlight_ids(info_map, info);
          switch (Ctx.lookup_ctrs(ctx, "B")) {
          | [other, owner, ..._] =>
            check(
              bool,
              "highlights OneOfThree.B",
              true,
              has_id(ids, owner.id),
            );
            check(bool, "skips Either.B", false, has_id(ids, other.id));
          /* The check compares the two declarations of `B`, so finding fewer is
             a failure. */
          | _ => fail("missing constructor declarations")
          };
        },
      );
    },
  );

/* Regression: a type alias and a constructor sharing the lexical
   name `B` are *different* bindings. Hovering on the type alias
   declaration must not light up constructor declarations or uses.
   The bug was that `Info.get_binding_site` for an `InfoTyp(Var(_))`
   in a constructor-declaration position (`+ B(b)`) was falling
   through to `Ctx.lookup_tvar_id` and matching the unrelated type
   alias `B = Int`, conflating their binding sites. */
let test_tvar_does_not_conflate_with_ctr =
  test_case(
    "Type alias `B` doesn't share binding with constructor `B(b)`",
    `Quick,
    () => {
      let exp =
        parse_exp(
          "type B = Int in type S = + A(B) + B(B) in let x : S = A(0) in x",
        );
      let info_map = statics(exp);
      /* `B` type-alias binding (the `type B =` head). */
      let alias_binding = find_tvar_binding(info_map, "B");
      check(
        bool,
        "found B alias binding",
        true,
        Option.is_some(alias_binding),
      );
      let (alias_binding_id, alias_info) = Option.value_exn(alias_binding);
      let alias_ids = highlight_ids(info_map, alias_info);
      /* Find the constructor declaration `+ B(B)` in `S`. */
      let b_ctr_def = find_ctr_def(info_map, "B");
      check(
        bool,
        "found B constructor def",
        true,
        Option.is_some(b_ctr_def),
      );
      let (b_ctr_def_id, _) = Option.value_exn(b_ctr_def);
      /* Sanity: the two binding ids are NOT the same id (the bug
         would otherwise be impossible to observe). */
      check(
        bool,
        "alias and ctr have distinct ids",
        false,
        Id.equal(alias_binding_id, b_ctr_def_id),
      );
      /* The alias's highlight set must not include the constructor
         declaration. */
      check(
        bool,
        "alias does not highlight ctr def",
        false,
        has_id(alias_ids, b_ctr_def_id),
      );
      /* Conversely, the constructor's highlight set must not
         include the alias's binding. */
      let (_, ctr_info) = Option.value_exn(b_ctr_def);
      let ctr_ids = highlight_ids(info_map, ctr_info);
      check(
        bool,
        "ctr def does not highlight alias binding",
        false,
        has_id(ctr_ids, alias_binding_id),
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

/* 2254/F152: a constructor and a module of one name, bound in either order.
   The name refers to the later one, as in statics. */
let test_ctr_and_module_of_one_name =
  test_case(
    "Module: a later module named like a constructor is what the name refers to",
    `Quick,
    () => {
      let site_is_module = src => {
        let info_map = statics(parse_exp(src));
        let use =
          Id.Map.fold(
            info_map, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
            switch (info) {
            | InfoExp({ user_term: { term: Constructor("M", _), _ }, _ }) => [
                info,
                ...acc,
              ]
            /* Only the uses of `M` are sought. */
            | _ => acc
            }
          )
          |> first("use of M");
        switch (
          Info.get_binding_site(use)
          |> Option.bind(~f=id => Statics.Map.lookup(id, info_map))
        ) {
        | Some(InfoPat(_) | InfoMPat(_)) => true
        | Some(InfoTyp(_)) => false
        /* `M` binds nowhere else, so any other site is a failure. */
        | _ =>
          fail("M is bound at neither a module nor a constructor: " ++ src)
        };
      };
      let site = (expected, src) =>
        check(bool, src, expected, site_is_module(src));
      site(true, "type T = + M in module M = { let x = 1 } in M.x");
      site(false, "module M = { let x = 1 } in type T = + M in M");
    },
  );

let test_sig_literal_projection_label_highlight =
  test_case(
    "Type: projected label of a signature literal highlights its type member",
    `Quick,
    () => {
      let info_map =
        statics(parse_exp("let x : { type T = Int }..T = 1 in x"));
      let label_info =
        Id.Map.fold(
          info_map, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
          switch (info) {
          | InfoLabel({ user_term: { term: Label("T"), _ }, _ }) => [
              info,
              ...acc,
            ]
          | _ => acc
          }
        )
        |> first("label T");
      let (tpat_id, _) = Option.value_exn(find_tvar_binding(info_map, "T"));
      let ids = highlight_ids(info_map, label_info);
      check(bool, "highlights type member T", true, has_id(ids, tpat_id));
    },
  );

let test_projection_label_disambiguates_module_and_type =
  test_case(
    "Type: projected label highlights module or type according to path position",
    `Quick,
    () => {
      let label_T = info_map =>
        Id.Map.fold(
          info_map, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
          switch (info) {
          | InfoLabel({ user_term: { term: Label("T"), _ }, _ }) => [
              info,
              ...acc,
            ]
          | _ => acc
          }
        )
        |> first("label T");
      let mod_T_id = info_map =>
        Id.Map.fold(
          info_map, ~init=None, ~f=(~key as id, ~data as info: Info.t, acc) =>
          switch (acc) {
          | Some(_) => acc
          | None =>
            switch (info) {
            | InfoMPat({ user_term: { term: Var("T"), _ }, _ })
            | InfoPat({ user_term: { term: Var("T"), _ }, _ }) => Some(id)
            | _ => None
            }
          }
        )
        |> Option.value_exn;
      /* End of path `Q.T`: must highlight `type T`, not `module T`. */
      let info_end =
        statics(
          parse_exp(
            "module Q = { module T = { type U = Int }; type T = Bool } in let x : Q.T = true in x",
          ),
        );
      let (type_id, _) = Option.value_exn(find_tvar_binding(info_end, "T"));
      let mod_id = mod_T_id(info_end);
      let end_ids = highlight_ids(info_end, label_T(info_end));
      check(bool, "Q.T highlights type T", true, has_id(end_ids, type_id));
      check(
        bool,
        "Q.T does not highlight module T",
        false,
        has_id(end_ids, mod_id),
      );
      /* Middle of path `Q.T.U`: must highlight `module T`, not `type T`. */
      let info_mid =
        statics(
          parse_exp(
            "module Q = { type T = { type U = Bool }; module T = { type U = Int } } in let x : Q.T.U = 1 in x",
          ),
        );
      let (type_id, _) = Option.value_exn(find_tvar_binding(info_mid, "T"));
      let mod_id = mod_T_id(info_mid);
      let mid_ids = highlight_ids(info_mid, label_T(info_mid));
      check(
        bool,
        "Q.T.U highlights module T",
        true,
        has_id(mid_ids, mod_id),
      );
      check(
        bool,
        "Q.T.U does not highlight type T",
        false,
        has_id(mid_ids, type_id),
      );
      /* Middle of path `Q.p.U` where `p` is bound with `let`: must highlight
         `let p`, not `type p`. */
      let info_let =
        statics(
          parse_exp(
            "module Q = { type p = { type U = Bool }; let p = { type U = Int } } in let x : Q.p.U = 1 in x",
          ),
        );
      let label_p =
        Id.Map.fold(
          info_let, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
          switch (info) {
          | InfoLabel({ user_term: { term: Label("p"), _ }, _ }) => [
              info,
              ...acc,
            ]
          | _ => acc
          }
        )
        |> first("label p");
      let (type_p_id, _) =
        Option.value_exn(find_tvar_binding(info_let, "p"));
      let let_p_id =
        Id.Map.fold(
          info_let, ~init=None, ~f=(~key as id, ~data as info: Info.t, acc) =>
          switch (acc) {
          | Some(_) => acc
          | None =>
            switch (info) {
            | InfoPat({ user_term: { term: Var("p"), _ }, _ }) => Some(id)
            | _ => None
            }
          }
        )
        |> Option.value_exn;
      let let_ids = highlight_ids(info_let, label_p);
      check(bool, "Q.p.U highlights let p", true, has_id(let_ids, let_p_id));
      check(
        bool,
        "Q.p.U does not highlight type p",
        false,
        has_id(let_ids, type_p_id),
      );
    },
  );

let test_sig_module_binder_highlights_projection_label =
  test_case(
    "Sig: module declaration binder highlights qualified projection uses",
    `Quick,
    () => {
      let info_map =
        statics(
          parse_exp(
            "type S = { module M : { type T = Int } } in fun (x : S..M..T) -> x",
          ),
        );
      let (mpat_id, mpat_info) =
        Id.Map.fold(
          info_map, ~init=None, ~f=(~key as id, ~data as info: Info.t, acc) =>
          switch (acc) {
          | Some(_) => acc
          | None =>
            switch (info) {
            | InfoMPat({ user_term: { term: Var("M"), _ }, _ }) =>
              Some((id, info))
            | _ => None
            }
          }
        )
        |> Option.value_exn;
      let label_id =
        Id.Map.fold(
          info_map, ~init=None, ~f=(~key as id, ~data as info: Info.t, acc) =>
          switch (acc) {
          | Some(_) => acc
          | None =>
            switch (info) {
            | InfoLabel({ user_term: { term: Label("M"), _ }, _ }) =>
              Some(id)
            | _ => None
            }
          }
        )
        |> Option.value_exn;
      let ids = highlight_ids(info_map, mpat_info);
      check(bool, "highlights module M binder", true, has_id(ids, mpat_id));
      check(bool, "highlights S..M..T label M", true, has_id(ids, label_id));
    },
  );

/* A value member goes with its name in the module, or in the signature the
   module was given: from the use, and from the name. */
let test_value_member_highlight = {
  let label = (info_map, name) =>
    Id.Map.fold(
      nodes(info_map), ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
      switch (info) {
      | InfoLabel({ user_term: { term: Label(l), _ }, _ })
          when String.equal(l, name) => [
          info,
          ...acc,
        ]
      | _ => acc
      }
    )
    |> first("label " ++ name);
  let check_member = (~name="x", src) => {
    let info_map = statics(parse_exp(src));
    let use = label(info_map, name);
    let (site, binder) =
      switch (find_var_binding(info_map, name)) {
      | Some(found) => found
      | None => fail("no binding of " ++ name ++ " in " ++ src)
      };
    check(
      option(string),
      "the use names the binder: " ++ src,
      Some(Id.to_string(site)),
      Statics.Map.binding_site_of(info_map, use)
      |> Option.map(~f=Id.to_string),
    );
    /* At the label the caret indicates the whole projection. */
    let indicated =
      Info.parent_id_of(use) |> Option.value_exn |> Id.Map.find_exn(info_map);
    check(
      bool,
      "the projection goes to the binder in " ++ src,
      true,
      Option.exists(
        Statics.Map.binding_site_of(info_map, indicated),
        ~f=Id.equal(site),
      ),
    );
    check(
      bool,
      "the projection highlights the binder in " ++ src,
      true,
      has_id(highlight_ids(info_map, indicated), site),
    );
    check(
      bool,
      "the binder highlights the use: " ++ src,
      true,
      has_id(highlight_ids(info_map, binder), Info.id_of(use)),
    );
  };
  test_case(
    "Module: a value member and its name",
    `Quick,
    () => {
      List.iter(
        [
          "let f = fun (a : { let x; let y : Int }) -> fun (b : { let x : Int; let y }) -> ((if true then a else b).x, (if true then a else b).y) in f",
          "let f = fun (a : { module x; module y : Int }) -> fun (b : { module x : Int; module y }) -> ((if true then a else b).x, (if true then a else b).y) in f",
        ],
        ~f=src => {
          let map = statics(parse_exp(src));
          List.iter(
            ["x", "y"],
            ~f=name => {
              let site = Statics.Map.binding_site_of(map, label(map, name));
              check(
                bool,
                "a refined member keeps its site in " ++ src,
                true,
                Option.exists(site, ~f=Id.Map.mem(map)),
              );
            },
          );
        },
      );
      let members = "module M={type T(a)= + Box(a);module Box={let code=1}} in module N=M in ";
      List.iter(
        [
          "N.Box@<Int>(1)",
          "let x:M.T(Int)=Box(1) in case x | N.Box(v)=>v end",
        ],
        ~f=use => {
          let map = statics(parse_exp(members ++ use));
          let (id, _) = Option.value_exn(find_ctr_def(map, "Box"));
          let selected = label(map, "Box");
          let parent =
            Info.parent_id_of(selected)
            |> Option.value_exn
            |> Id.Map.find_exn(map);
          List.iter([selected, parent], ~f=info =>
            check(
              bool,
              "the selected constructor in " ++ use,
              true,
              Option.exists(
                Statics.Map.binding_site_of(map, info),
                ~f=Id.equal(id),
              ),
            )
          );
        },
      );
      check_member(~name="Box", members ++ "N.Box.code");
      check_member("module M = { let x = 1 } in M.x");
      check_member("let m = { let (x, y) = (1, 2) } in (m).x");
      check_member("let m : { let x : Int } = ? in m.x");
      check_member("type S = { let x : Int } in fun m : S -> m.x");
      check_member("module M = { let x = 1 } in module N = M in N.x");
      /* The names of what is kept stay those of the signature, or the module's
         own, beside members that are left out. */
      check_member(
        "let f = fun (m : { let x : Int }) -> m.x in f({ let h = 1 })",
      );
      check_member("module M : { let x : Int } = { let h = 1 } in M.x");
      check_member("module M = ({ let h = 1 } : { let x : Int }) in M.x");
      check_member(
        "module M = { let h = 1; let x = 2 } in module N = M in let n = N in n.x",
      );
      check_member("module M = { module I = { let x = 1 } } in M.I.x");
      check_member(
        ~name="i",
        "module M = { module i = { let x = 1 } } in M.i.x",
      );
    },
  );
};

/* A module that a signature declares, and the root of a path in an item after it. */
let test_sig_module_highlight =
  test_case(
    "Module: a signature's module and the path after it",
    `Quick,
    () => {
      let info_map =
        nodes(
          statics(
            parse_exp(
              "(undefined : { module B : { type T = Int }; let y : B.T })",
            ),
          ),
        );
      let having = (what, f) =>
        first(what, List.filter(Id.Map.data(info_map), ~f));
      let binder =
        having("module B", info =>
          switch (info) {
          | InfoMPat({ user_term: { term: Var("B"), _ }, _ }) => true
          | _ => false
          }
        );
      let root =
        having("path from B", info =>
          switch (info) {
          | InfoTyp({ user_term, _ }) =>
            Option.exists(Typ.var_of(user_term), ~f=x =>
              String.equal(TyVar.written(x), "B")
            )
          | _ => false
          }
        );
      let both = [Info.id_of(binder), Info.id_of(root)];
      List.iter([binder, root], ~f=at =>
        check(
          bool,
          "each highlights both",
          true,
          List.for_all(both, ~f=has_id(highlight_ids(info_map, at))),
        )
      );
    },
  );

let recursive_label =
  test_case(
    "A projection points to the same field through a recursive type and an alias",
    `Quick,
    () => {
      let use_sites = (same, program) => {
        let m = statics(parse_exp(program));
        let uses =
          Id.Map.fold(
            nodes(m), ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
            switch (info) {
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | ProdProjection(_, { term: Label("item"), _ }) => [
                  Statics.Map.binding_site_of(m, info),
                  ...acc,
                ]
              | _ => acc
              }
            /* Only the two uses of item, not the declaring label. */
            | _ => acc
            }
          );
        switch (uses) {
        | [Some(a), Some(b)] =>
          check(bool, program, same, Id.equal(a, b));
          List.iter([a, b], ~f=id =>
            switch (Id.Map.find(m, id)) {
            | Some(InfoLabel({ user_term: { term: Label("item"), _ }, _ })) =>
              ()
            /* Only the label item in the record declares the field. */
            | _ => fail("missing declaring label")
            }
          );
        /* Both uses must have a binding site. */
        | _ => fail("missing field")
        };
      };
      use_sites(
        true,
        "type T(a) = (item=a, more=[T(a)]) in type A = T(Int) in let u : T(Int)..item = 1 in let v : A..item = u in v",
      );
      /* These applications offer the same labels, each declared at its own site. */
      use_sites(
        false,
        "type Id(a) = a in let v : (Id((item=Int))..item, Id((item=Int))..item) = (1,2) in v",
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
    test_sig_module_highlight,
    test_value_member_highlight,
    test_let_ref_to_binding,
    test_let_binding_to_refs,
    test_quoted_use("exp"),
    test_quoted_use("pat"),
    test_quoted_use("typ"),
    test_quoted_use("tpat"),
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
    test_tvar_does_not_conflate_with_ctr,
    test_ctr_type_directed_disambiguation,
    test_ctr_use_from_outside_module,
    test_ctr_at_result_type(
      "Constructor: a sum given a local name keeps its constructors' definitions",
      "module M = { type T = + A + Other(Int) } in type T = M.T in case Other(0) | Other(_) => 1 | A => 2 end",
    ),
    test_ctr_at_result_type(
      "Constructor: explicit and implicit uses select the same module declaration",
      "module M = { type T(a) = + Other(a) } in let x : M.T(Int) = Other@<Int>(1) in case x | Other(_) => 2 end",
    ),
    test_ctr_at_result_type(
      "Constructor: an extra argument keeps the declaration in the result type",
      "module M = { type T = + Other } in let x : M.T = Other(1) in case x | Other(_) => 2 end",
    ),
    recursive_label,
    test_qualified_type_label_highlight,
    test_qualified_type_label_highlight_parameterized,
    test_ctr_def_named_like_its_type,
    test_bare_ctr_def_named_like_its_type,
    test_ctr_and_module_of_one_name,
    test_case(
      "Projected type label at caret is excluded from var-highlight overlays",
      `Quick,
      () => {
        module H = Virtual_dom_test_helpers.Node_helpers;
        let code = "module M = { type L(a) = (a, a) } in let x : M.L(Int) = (1, 2) in x";
        let z0 =
          Option.value_exn(Haz3lcore.Parser.to_zipper(~root=Exp, code));
        let syntax = Haz3lcore.CachedSyntax.init(z0);
        let (info_map, _) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            Haz3lcore.MakeTerm.from_zip_for_sem(z0, ~root=Exp).term,
          );
        let l_use_id =
          Id.Map.fold(
            info_map, ~init=None, ~f=(~key as _, ~data as info, acc) =>
            switch (acc, info) {
            | (Some(_), _) => acc
            | (None, InfoLabel({ user_term: { term: Label("L"), _ }, _ })) =>
              Some(Info.id_of(info))
            | (
                None,
                InfoLabel(_) | InfoExp(_) | InfoPat(_) | InfoTyp(_) |
                InfoTPat(_) |
                InfoMod(_) |
                InfoSig(_) |
                InfoHyp(_) |
                InfoMPat(_) |
                InfoDrv(_) |
                Secondary(_),
              ) =>
              None
            }
          )
          |> Option.value_exn;
        let z_on_l =
          Option.value_exn(Haz3lcore.Move.jump_to_tile(z0, l_use_id));
        let overlay_count =
          switch (
            Web.VarHighlight.view(
              ~measured=syntax.measured,
              ~font_metrics=Web.FontMetrics.init,
              ~info_map,
              z_on_l,
            )
            |> H.unsafe_convert_exn
          ) {
          | Element({ children, _ }) => List.length(children)
          | Text(_)
          | Widget => fail("expected var-highlights container div")
          };
        /* Only the binding of L in module M should be highlighted, not L at the caret. */
        check(int, "highlight count at M.L", 1, overlay_count);
      },
    ),
    test_sig_literal_projection_label_highlight,
    test_projection_label_disambiguates_module_and_type,
    test_sig_module_binder_highlights_projection_label,
  ],
);
