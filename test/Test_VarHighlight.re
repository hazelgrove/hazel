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

/* Build info_map and find all InfoExp Var entries with the given name */
let find_var_refs =
    (info_map: Statics.Map.t, name: string): list((Id.t, Info.t)) =>
  Id.Map.fold(
    (id, info: Info.t, acc) =>
      switch (info) {
      | InfoExp({user_term: {term: Var(n), _}, _})
          when String.equal(n, name) => [
          (id, info),
          ...acc,
        ]
      | _ => acc
      },
    info_map,
    [],
  );

/* Find the InfoPat Var entry for a binding with the given name.
 * If multiple bindings exist, returns the first found. */
let find_var_binding =
    (info_map: Statics.Map.t, name: string): option((Id.t, Info.t)) =>
  Id.Map.fold(
    (id, info: Info.t, acc) =>
      switch (acc) {
      | Some(_) => acc
      | None =>
        switch (info) {
        | InfoPat({user_term: {term: Var(n), _}, _})
            when String.equal(n, name) =>
          Some((id, info))
        | _ => None
        }
      },
    info_map,
    None,
  );

/* Find InfoTPat Var entry for a type variable binding */
let find_tvar_binding =
    (info_map: Statics.Map.t, name: string): option((Id.t, Info.t)) =>
  Id.Map.fold(
    (id, info: Info.t, acc) =>
      switch (acc) {
      | Some(_) => acc
      | None =>
        switch (info) {
        | InfoTPat({user_term: {term: Var(n), _}, _})
            when TyVar.equal(n, TyVar.of_written(name)) =>
          Some((id, info))
        | _ => None
        }
      },
    info_map,
    None,
  );

/* Find InfoTyp Var entries for type variable references */
let find_tvar_refs =
    (info_map: Statics.Map.t, name: string): list((Id.t, Info.t)) =>
  Id.Map.fold(
    (id, info: Info.t, acc) =>
      switch (info) {
      | InfoTyp({user_term: {term: Var(n), _}, _})
          when TyVar.equal(n, TyVar.of_written(name)) => [
          (id, info),
          ...acc,
        ]
      | _ => acc
      },
    info_map,
    [],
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
      check(bool, "found x reference", true, List.length(refs) >= 1);
      let (_, ref_info) = List.hd_exn(refs);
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
      check(bool, "found x reference", true, List.length(refs) >= 1);
      let (_, ref_info) = List.hd_exn(refs);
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
      check(bool, "found x reference", true, List.length(refs) >= 1);
      let (_, ref_info) = List.hd_exn(refs);
      let ids = highlight_ids(info_map, ref_info);
      /* Should highlight exactly 1 binding (the inner one) */
      let bindings =
        Id.Map.fold(
          (id, info: Info.t, acc) =>
            switch (info) {
            | InfoPat({user_term: {term: Var("x"), _}, _})
                when has_id(ids, id) => [
                id,
                ...acc,
              ]
            | _ => acc
            },
          info_map,
          [],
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
      check(bool, "found T reference", true, List.length(tvar_refs) >= 1);
      let (_, ref_info) = List.hd_exn(tvar_refs);
      let ids = highlight_ids(info_map, ref_info);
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
    (id, info: Info.t, acc) =>
      switch (info) {
      | InfoExp({user_term: {term: Constructor(n, _), _}, _})
          when String.equal(n, name) => [
          (id, info),
          ...acc,
        ]
      | InfoPat({user_term: {term: Constructor(n, _), _}, _})
          when String.equal(n, name) => [
          (id, info),
          ...acc,
        ]
      | _ => acc
      },
    info_map,
    [],
  );

/* Find the InfoTyp entry for a constructor definition (Var with
   ConstructorExpected or VariantExpected) */
let find_ctr_def =
    (info_map: Statics.Map.t, name: string): option((Id.t, Info.t)) =>
  Id.Map.fold(
    (id, info: Info.t, acc) =>
      switch (acc) {
      | Some(_) => acc
      | None =>
        switch (info) {
        | InfoTyp({
            user_term: {term: Var(n), _},
            expects: ConstructorExpected(_, _) | VariantExpected(_),
            _,
          })
            when TyVar.equal(n, TyVar.of_written(name)) =>
          Some((id, info))
        | _ => None
        }
      },
    info_map,
    None,
  );

let test_ctr_ref_to_def =
  test_case(
    "Constructor: reference highlights definition",
    `Quick,
    () => {
      let exp = parse_exp("type T = A + B in let x : T = A in x");
      let info_map = statics(exp);
      let refs = find_ctr_refs(info_map, "A");
      check(bool, "found A reference", true, List.length(refs) >= 1);
      let (_, ref_info) = List.hd_exn(refs);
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
      check(bool, "found A ref", true, List.length(a_refs) >= 1);
      check(bool, "found B ref", true, List.length(b_refs) >= 1);
      let (_, a_info) = List.hd_exn(a_refs);
      let (_, b_info) = List.hd_exn(b_refs);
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
      check(bool, "found expr A ref", true, List.length(expr_refs) >= 1);
      let (expr_ref_id, expr_ref_info) = List.hd_exn(expr_refs);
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
      /* From the outside use, the highlight set must be non-empty —
         it should at least include the constructor's binding site
         inside the module. */
      let (use_id, use_info) = List.hd_exn(cons_uses);
      let ids = highlight_ids(info_map, use_info);
      let other_ids = List.filter(~f=id => !Id.equal(id, use_id), ids);
      check(
        bool,
        "outside use produces highlights",
        true,
        List.length(other_ids) > 0,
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
          (id, info: Info.t, acc) =>
            switch (acc) {
            | Some(_) => acc
            | None =>
              switch (info) {
              | InfoTyp({
                  user_term: {term: Label("PList"), _},
                  expects: LabelProjectionExpected(_),
                  _,
                }) =>
                Some((id, info))
              | _ => None
              }
            },
          info_map,
          None,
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
              switch (Id.Map.find_opt(id, info_map)) {
              | Some(InfoTPat({user_term: {term: Var(v), _}, _}))
                  when String.equal(TyVar.written(v), "PList") =>
                true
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
   `M.T` must highlight the corresponding `type T = …` declaration
   inside the module. The `T` is parsed as a `Label` term in
   `LabelProjectionExpected` position (it isn't a tvar reference in
   the outer ctx — the binding lives inside the module's exports).
   The fix records the alias's tile id on the synthesized `Label` in
   the module's exports tuple, and `var_highlight_ids` walks up to
   the parent `ProdProjection` to recover it. */
let test_qualified_type_label_highlight =
  test_case(
    "Type: qualified-access label highlights inside-module declaration",
    `Quick,
    () => {
      let exp = parse_exp("let m = { type T = Int } in let x : m.T = 5 in x");
      let info_map = statics(exp);
      /* Find the `T` of `m.T` — a Label in LabelProjectionExpected */
      let label_use =
        Id.Map.fold(
          (id, info: Info.t, acc) =>
            switch (acc) {
            | Some(_) => acc
            | None =>
              switch (info) {
              | InfoTyp({
                  user_term: {term: Label("T"), _},
                  expects: LabelProjectionExpected(_),
                  _,
                }) =>
                Some((id, info))
              | _ => None
              }
            },
          info_map,
          None,
        );
      check(bool, "found m.T label use", true, Option.is_some(label_use));
      let (use_id, use_info) = Option.value_exn(label_use);
      let ids = highlight_ids(info_map, use_info);
      let other_ids = List.filter(~f=id => !Id.equal(id, use_id), ids);
      check(
        bool,
        "label use highlights the alias declaration",
        true,
        List.length(other_ids) > 0,
      );
    },
  );

/* Regression: when two sum types in scope declare a constructor of
   the same name, hovering on a use of that constructor must
   highlight the binding selected by *type-directed disambiguation*
   (i.e. matching the analysis target's type-alias head), not just
   the innermost lexical match. */
let test_ctr_type_directed_disambiguation =
  test_case(
    "Constructor: type-directed disambiguation picks the right def",
    `Quick,
    () => {
      let exp =
        parse_exp(
          "type OneOfThree(a, b, c) = + A(a) + B(b) + C(c) in
           type Either(a, b) = + A(a) + B(b) in
           let x : OneOfThree(Int, Bool, String) = B(true) in x",
        );
      let info_map = statics(exp);
      /* Locate the constructor declarations for `B` in OneOfThree
         and in Either by scanning info entries whose ancestor chain
         passes through a `TyAlias` whose head names that alias. We
         go simpler: just collect every InfoTyp B-with-VariantExpected
         and rely on definition order to map them to the user's
         declarations. */
      let b_defs =
        Id.Map.fold(
          (id, info: Info.t, acc) =>
            switch (info) {
            | InfoTyp({
                user_term: {term: Var(v), _},
                expects: ConstructorExpected(_, _) | VariantExpected(_),
                _,
              })
                when String.equal(TyVar.written(v), "B") => [
                id,
                ...acc,
              ]
            | _ => acc
            },
          info_map,
          [],
        );
      check(
        bool,
        "found two B constructor definitions",
        true,
        List.length(b_defs) >= 2,
      );
      /* Find the use site `B(true)` — the InfoExp Constructor("B"). */
      let b_uses = find_ctr_refs(info_map, "B");
      check(bool, "found B use", true, List.length(b_uses) >= 1);
      let (_, use_info) = List.hd_exn(b_uses);
      let use_ana =
        switch (use_info) {
        | InfoExp({ana, _}) => Some(ana)
        | _ => None
        };
      check(bool, "B use has an ana", true, Option.is_some(use_ana));
      /* Pick the def whose ancestors lead to a `OneOfThree`-headed
         alias. We approximate by checking the schema head of the
         entry returned by Ctx.lookup_ctr_for_ana on the use's ana. */
      let use_ctx =
        switch (use_info) {
        | InfoExp({ctx, _}) => ctx
        | _ => Ctx.empty
        };
      let resolved = Ctx.lookup_ctr_for_ana(use_ctx, "B", use_ana);
      check(
        bool,
        "ctr_for_ana resolves to some entry",
        true,
        Option.is_some(resolved),
      );
      let resolved_id =
        switch (resolved) {
        | Some({id, _}) => id
        | None => Id.invalid
        };
      /* The expected behavior: highlighting the use highlights this
         resolved entry (the OneOfThree.B), and does NOT highlight the
         other B (Either.B). */
      let ids = highlight_ids(info_map, use_info);
      check(
        bool,
        "highlights resolved (OneOfThree) B def",
        true,
        has_id(ids, resolved_id),
      );
      /* Verify the OTHER B def is NOT in the highlight set. */
      let other_def_id =
        List.find(~f=id => !Id.equal(id, resolved_id), b_defs);
      switch (other_def_id) {
      | Some(other_id) =>
        check(
          bool,
          "does not highlight unrelated B def",
          false,
          has_id(ids, other_id),
        )
      | None => ()
      };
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

let tests = (
  "VarHighlight",
  [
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
    test_tvar_does_not_conflate_with_ctr,
    test_ctr_type_directed_disambiguation,
    test_ctr_use_from_outside_module,
    test_qualified_type_label_highlight,
    test_qualified_type_label_highlight_parameterized,
  ],
);
