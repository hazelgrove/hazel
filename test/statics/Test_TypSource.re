open Alcotest;
open Language;
open Poly;

let check_exp = (s: string): (Exp.t, Statics.Map.t) => {
  let e = Test_Statics_Prelude.parse_exp(s);
  (e, Test_Statics_Prelude.statics(e));
};

let rec strip = (ty: Typ.t): Typ.t =>
  switch (ty.term) {
  | Parens(ty)
  | Projector(_, ty) => strip(ty)
  | _ => ty
  };

let children = (ty: Typ.t): list(Typ.t) =>
  List.map(TypSource.parts(strip(ty)), ~f=strip);

let rec positions = (ty: Typ.t): list((list(int), Typ.t)) => {
  let ty = strip(ty);
  [
    ([], ty),
    ...List.concat_mapi(children(ty), ~f=(i, child) =>
         List.map(positions(child), ~f=((path, node)) =>
           ([i, ...path], node)
         )
       ),
  ];
};

let rec node_at = (ty: Typ.t, path: list(int)): option(Typ.t) =>
  switch (path) {
  | [] => Some(strip(ty))
  | [i, ...path] =>
    switch (List.nth(children(ty), i)) {
    | Some(child) => node_at(child, path)
    | None => None
    }
  };

let sources_of = (map, node: Typ.t): list(Id.t) =>
  TypSource.sources(map, IdTagged.ids(node));

let same_set = (a: list(Id.t), b: list(Id.t)): bool =>
  List.for_all(a, ~f=x => List.mem(b, x, ~equal=Id.equal))
  && List.for_all(b, ~f=x => List.mem(a, x, ~equal=Id.equal));

let rep_infos = (map: Statics.Map.t): list((Id.t, Info.t)) =>
  Id.Map.to_alist(map)
  |> List.filter(~f=((k, i)) => Id.equal(k, Info.id_of(i)));

let ty_of_info: Info.t => option(Typ.t) =
  fun
  | InfoExp({syn_ty, _}) => Some(syn_ty)
  | InfoPat({ty, _}) => Some(ty)
  | _ => None;

let ty_at = (map, id) => Id.Map.find(map, id) |> Option.bind(~f=ty_of_info);

let literals = map =>
  rep_infos(map)
  |> List.filter_map(~f=((k, i): (Id.t, Info.t)) =>
       switch (i) {
       | InfoExp({user_term: {term: Atom(_), _}, _}) => Some(k)
       | _ => None
       }
     );

let atom_tiles = map =>
  rep_infos(map)
  |> List.filter_map(~f=((k, i): (Id.t, Info.t)) =>
       switch (i) {
       | InfoTyp({user_term: {term: Atom(_), _}, _}) => Some(k)
       | _ => None
       }
     );

let var_uses = (x, map) =>
  rep_infos(map)
  |> List.filter_map(~f=((k, i): (Id.t, Info.t)) =>
       switch (i) {
       | InfoExp({user_term: {term: Var(y), _}, _}) when x == y => Some(k)
       | _ => None
       }
     );

let binders_named = (x, map) =>
  rep_infos(map)
  |> List.filter_map(~f=((k, i): (Id.t, Info.t)) =>
       switch (i) {
       | InfoPat({user_term: {term: Var(y), _}, _}) when x == y => Some(k)
       | _ => None
       }
     );

let sources_at = (map, id, path) =>
  switch (Option.bind(ty_at(map, id), ~f=ty => node_at(ty, path))) {
  | Some(node) => sources_of(map, node)
  | None => Alcotest.fail("no type position at the focus")
  };

let ids = testable(Fmt.list(Fmt.using(Id.to_string, Fmt.string)), same_set);

let chain =
  list(Alcotest.testable(Fmt.using(Id.to_string, Fmt.string), Id.equal));

let exps_where = (map, keep: Exp.t => bool) =>
  rep_infos(map)
  |> List.filter_map(~f=((k, i): (Id.t, Info.t)) =>
       switch (i) {
       | InfoExp({user_term, _}) when keep(user_term) => Some(k)
       | _ => None
       }
     );

let exp_where = (map, keep) => List.hd_exn(exps_where(map, keep));

let typ_label = (map, name) =>
  rep_infos(map)
  |> List.find_map(~f=((k, i): (Id.t, Info.t)) =>
       switch (i) {
       | InfoTyp({user_term: {term: Label(l), _}, _}) when l == name =>
         Some(k)
       | _ => None
       }
     )
  |> Option.value_exn;

let tpat_named = (map, name) =>
  rep_infos(map)
  |> List.find_map(~f=((k, i): (Id.t, Info.t)) =>
       switch (i) {
       | InfoTPat({user_term: {term: Var(v), _}, _})
           when TyVar.equal(v, TyVar.of_written(name)) =>
         Some(k)
       | _ => None
       }
     )
  |> Option.value_exn;

let ana_sources_at = (map, id, path) =>
  switch (Id.Map.find(map, id)) {
  | Some(Info.InfoExp({ana, _})) =>
    switch (node_at(ana, path)) {
    | Some(node) => sources_of(map, node)
    | None => Alcotest.fail("no expected type position at the focus")
    }
  | _ => Alcotest.fail("no expression at the focus")
  };

let is_label = (name, e: Exp.t) =>
  switch (e.term) {
  | Label(l) => l == name
  | _ => false
  };

let unit_tests = [
  test_case(
    "the editor menu deselects a held nullary sugar argument",
    `Quick,
    () => {
      let (_, map) = check_exp("let f() = 1 in f");
      let unit_pat =
        rep_infos(map)
        |> List.find_map(~f=((k, i): (Id.t, Info.t)) =>
             switch (i) {
             | InfoPat({user_term: {term: Tuple([]), _}, _}) => Some(k)
             | _ => None
             }
           )
        |> Option.value_exn;
      let label =
        Web.ContextMenu.type_source_data(
          ~held_sources=TypSource.sources(map, [unit_pat]),
          ~info_map=map,
          Id.Map.find(map, unit_pat),
        )
        |> List.map(
             ~f=
               fun
               | Util.Menu.Action({label, _})
               | Util.Menu.Submenu({label, _}) => label
               | Util.Menu.Divider => "",
           );
      check(list(string), "held", ["Deselect type source"], label);
    },
  ),
  test_case("a constructor's type comes from its declaration", `Quick, () =>
    List.iter(
      ["type T = + A + B(Int) in A", "type T = + A + B(Int) in B(1)"],
      ~f=s => {
        let (_, map) = check_exp(s);
        rep_infos(map)
        |> List.iter(~f=((id, info): (Id.t, Info.t)) =>
             switch (info) {
             | InfoExp({user_term: {term: Constructor(name, _), _}, ctx, _}) =>
               let declared =
                 Option.map(Ctx.lookup_ctr(ctx, name), ~f=entry => entry.id);
               check(
                 ids,
                 s,
                 Option.to_list(declared),
                 sources_at(map, id, []),
               );
             | _ => ()
             }
           );
      },
    )
  ),
  test_case(
    "an analysed constructor's arrow comes from its declaration",
    `Quick,
    () => {
      let s = "type Shape = + Circle(Float) + Sq(Float) in let s : Shape = Circle(1.) in s";
      let (_, map) = check_exp(s);
      let ctr =
        exp_where(map, e =>
          switch (e.term) {
          | Constructor("Circle", _) => true
          | _ => false
          }
        );
      let declared =
        switch (Id.Map.find(map, ctr)) {
        | Some(Info.InfoExp({ctx, _})) =>
          Option.map(Ctx.lookup_ctr(ctx, "Circle"), ~f=entry => entry.id)
          |> Option.to_list
        | _ => Alcotest.fail("no constructor info")
        };
      check(ids, "expected arrow", declared, ana_sources_at(map, ctr, []));
      check(ids, "arrow", declared, sources_at(map, ctr, []));
    },
  ),
  test_case(
    "an unbound type name's hole comes from the name written",
    `Quick,
    () => {
      let (_, map) = check_exp("let x : Foo = 1 in x");
      let foo =
        rep_infos(map)
        |> List.find_map(~f=((k, i): (Id.t, Info.t)) =>
             switch (i) {
             | InfoTyp({user_term: {term: Var(v), _}, _})
                 when TyVar.equal(v, TyVar.of_written("Foo")) =>
               Some(k)
             | _ => None
             }
           )
        |> Option.value_exn;
      check(
        ids,
        "hole",
        [foo],
        ana_sources_at(map, List.hd_exn(literals(map)), []),
      );
    },
  ),
  test_case(
    "a duplicated label keeps its first entry",
    `Quick,
    () => {
      let (e, map) = check_exp("(a=1, a=2)");
      switch (Exp.strip_wrappers(e).term) {
      | Tuple([first, ..._]) =>
        let (entry, label) = Option.value_exn(Exp.tup_label_ids(first));
        check(ids, "entry", [entry], sources_at(map, Exp.rep_id(e), [0]));
        check(
          ids,
          "label",
          [label],
          sources_at(map, Exp.rep_id(e), [0, 0]),
        );
      | _ => Alcotest.fail("not a tuple")
      };
    },
  ),
  test_case(
    "a signature field comes from its binder",
    `Quick,
    () => {
      let (e, map) =
        check_exp("let s1 : { let x : Int } = { let x = 42 } in s1");
      let sig_binder =
        switch (e.term) {
        | Let(
            {term: Asc(_, {term: Sig([{term: SigLet(pat), _}]), _}), _},
            _,
            _,
          ) =>
          switch (Pat.strip_wrappers(pat).term) {
          | Asc(p, _) => Pat.rep_id(Pat.strip_wrappers(p))
          | _ => Pat.rep_id(Pat.strip_wrappers(pat))
          }
        | _ => Alcotest.fail("not an annotated let of a signature")
        };
      let use = List.hd_exn(var_uses("s1", map));
      check(ids, "entry", [sig_binder], sources_at(map, use, [0]));
      check(ids, "label", [sig_binder], sources_at(map, use, [0, 0]));
    },
  ),
  test_case(
    "an extended product's entries come from the entries written",
    `Quick,
    () => {
      let (_, map) =
        check_exp("let u : (a=Int) ... (b=Bool) = (a=1, b=true) in u");
      let typ_entry = name =>
        rep_infos(map)
        |> List.find_map(~f=((k, i): (Id.t, Info.t)) =>
             switch (i) {
             | InfoTyp({
                 user_term: {term: TupLabel({term: Label(l), _}, _), _},
                 _,
               })
                 when l == name =>
               Some(k)
             | _ => None
             }
           )
        |> Option.value_exn;
      let exp_entry = name =>
        exp_where(map, e =>
          switch (e.term) {
          | TupLabel({term: Label(l), _}, _) => l == name
          | _ => false
          }
        );
      List.iter(
        ["a", "b"],
        ~f=name => {
          check(
            ids,
            name ++ " entry",
            [typ_entry(name)],
            ana_sources_at(map, exp_entry(name), []),
          );
          check(
            ids,
            name ++ " label",
            [typ_label(map, name)],
            ana_sources_at(map, exp_entry(name), [0]),
          );
        },
      );
    },
  ),
  test_case(
    "a recursive tuple of functions is expected as its pattern",
    `Quick,
    () => {
      let (e, map) =
        check_exp("let (f, g) = (fun x -> g(x), fun y -> f(y)) in f");
      let (pattern, def) =
        switch (e.term) {
        | Let(p, def, _) => (
            Pat.rep_id(Pat.strip_wrappers(p)),
            Exp.rep_id(def),
          )
        | _ => Alcotest.fail("not a let")
        };
      check(ids, "product", [pattern], ana_sources_at(map, def, []));
    },
  ),
  test_case(
    "a binder renamed apart keeps the variables written",
    `Quick,
    () => {
      let (_, map) =
        check_exp(
          "let f : poly B -> poly A -> B -> A = typfun B -> typfun A -> fun x -> fun y -> y in typfun A -> f@<A>",
        );
      let ap =
        exp_where(map, e =>
          switch (e.term) {
          | TypAp(_) => true
          | _ => false
          }
        );
      let written_a =
        rep_infos(map)
        |> List.filter_map(~f=((k, i): (Id.t, Info.t)) =>
             switch (i) {
             | InfoTyp({user_term: {term: Var(v), _}, _} as info)
                 when
                   TyVar.equal(v, TyVar.of_written("A"))
                   && !List.exists(info.ancestors, ~f=a => Id.equal(a, ap)) =>
               Some(k)
             | _ => None
             }
           );
      check(ids, "renamed", written_a, sources_at(map, ap, [0, 1]));
    },
  ),
  test_case(
    "a synthesised label comes from the label written",
    `Quick,
    () => {
      let (_, map) = check_exp("let f = fun (a=x, b=y) -> (c=x, d=y) in f");
      let labels =
        rep_infos(map)
        |> List.filter_map(~f=((id, info): (Id.t, Info.t)) =>
             switch (info) {
             | InfoExp({user_term: {term: TupLabel(label, _), _}, _}) =>
               Some((id, Exp.rep_id(label)))
             | InfoPat({user_term: {term: TupLabel(label, _), _}, _}) =>
               Some((id, Pat.rep_id(label)))
             | _ => None
             }
           );
      check(int, "labelled entries", 4, List.length(labels));
      List.iter(labels, ~f=((id, label)) =>
        check(ids, "label source", [label], sources_at(map, id, [0]))
      );
    },
  ),
  test_case(
    "a module member's entry comes from its binder",
    `Quick,
    () => {
      let (_, map) = check_exp("module M = { let v = 1 } in M");
      let module_ =
        rep_infos(map)
        |> List.find_map(~f=((id, info): (Id.t, Info.t)) =>
             switch (info) {
             | InfoExp({user_term: {term: Module(_), _}, _}) => Some(id)
             | _ => None
             }
           )
        |> Option.value_exn;
      let v = binders_named("v", map);
      check(ids, "entry", v, sources_at(map, module_, [0]));
      check(ids, "label", v, sources_at(map, module_, [0, 0]));
      let use =
        exp_where(map, e =>
          switch (e.term) {
          | Constructor("M", _) => true
          | _ => false
          }
        );
      check(ids, "product", [module_], sources_at(map, use, []));
    },
  ),
  test_case(
    "an expected label comes from the annotation's label",
    `Quick,
    () => {
      let (_, map) =
        check_exp("let u : (a=Int, b=Bool) = (a=1, b=true) in u");
      let written = exp_where(map, is_label("a"));
      check(
        ids,
        "label",
        [typ_label(map, "a")],
        ana_sources_at(map, written, []),
      );
    },
  ),
  test_case(
    "an unexpected label keeps the label written",
    `Quick,
    () => {
      let (_, map) = check_exp("let u : (Int, Int) = (a=1, 2) in u");
      let entry =
        exp_where(map, e =>
          switch (e.term) {
          | TupLabel(_) => true
          | _ => false
          }
        );
      let label = exp_where(map, is_label("a"));
      check(ids, "entry", [entry], ana_sources_at(map, entry, []));
      check(ids, "label", [label], ana_sources_at(map, entry, [0]));
    },
  ),
  test_case(
    "a projection from an unknown comes from the projection",
    `Quick,
    () => {
      let (_, map) = check_exp("fun t -> t.a");
      let dot =
        exp_where(map, e =>
          switch (e.term) {
          | Dot(_) => true
          | _ => false
          }
        );
      let t = List.hd_exn(var_uses("t", map));
      let label = exp_where(map, is_label("a"));
      check(ids, "product", [dot], ana_sources_at(map, t, []));
      check(ids, "entry", [dot], ana_sources_at(map, t, [0]));
      check(ids, "label", [label], ana_sources_at(map, t, [0, 0]));
    },
  ),
  test_case(
    "a selected entry comes from its input entry and the label asked for",
    `Quick,
    () => {
      let (_, map) =
        check_exp("select_labels((a=1, b=true, c=3), `a`, `b`)");
      let call =
        exp_where(map, e =>
          switch (e.term) {
          | Ap(_) => true
          | _ => false
          }
        );
      let input_a =
        exp_where(map, e =>
          switch (e.term) {
          | TupLabel(l, _) => is_label("a", l)
          | _ => false
          }
        );
      let input_label =
        switch (Id.Map.find(map, input_a)) {
        | Some(Info.InfoExp({user_term: {term: TupLabel(l, _), _}, _})) =>
          Exp.rep_id(l)
        | _ => Id.invalid
        };
      let asked =
        exps_where(map, is_label("a"))
        |> List.filter(~f=id => !Id.equal(id, input_label));
      check(ids, "entry", [input_a], sources_at(map, call, [0]));
      check(ids, "label", asked, sources_at(map, call, [0, 0]));
    },
  ),
  test_case(
    "a module type member comes from its binder",
    `Quick,
    () => {
      let (_, map) =
        check_exp("module N = { type U = Int; let u : U = 1 } in N");
      let n =
        exp_where(map, e =>
          switch (e.term) {
          | Constructor("N", _) => true
          | _ => false
          }
        );
      let exports =
        switch (Id.Map.find(map, n)) {
        | Some(Info.InfoExp({ctx, _})) =>
          switch (Ctx.lookup_tvar(ctx, TyVar.of_written("N"))) {
          | Some(Singleton(ty)) => ty
          | _ => Alcotest.fail("no module alias")
          }
        | _ => Alcotest.fail("no module use")
        };
      let binder = [tpat_named(map, "U")];
      let at = path =>
        switch (node_at(exports, path)) {
        | Some(node) => sources_of(map, node)
        | None => Alcotest.fail("no member")
        };
      check(ids, "entry", binder, at([0]));
      check(ids, "label", binder, at([0, 0]));
    },
  ),
  test_case(
    "a typfun's variable comes from its binder",
    `Quick,
    () => {
      let (_, map) =
        check_exp("let f : poly B -> B -> B = typfun A -> fun x -> x in f");
      let inner =
        exp_where(map, e =>
          switch (e.term) {
          | Fun(_) => true
          | _ => false
          }
        );
      check(
        ids,
        "variable",
        [tpat_named(map, "A")],
        ana_sources_at(map, inner, [0]),
      );
    },
  ),
  test_case(
    "an unrolled recursive type comes from its alias",
    `Quick,
    () => {
      let (e, map) =
        check_exp(
          "type L = + N + C(Int, L) in case (? : L) | C(_, t) => t | N => ? end",
        );
      let alias =
        switch (e.term) {
        | TyAlias(tp, _, _) => TPat.rep_id(tp)
        | _ => Id.invalid
        };
      let t = List.hd_exn(binders_named("t", map));
      check(ids, "source", [alias], sources_at(map, t, []));
    },
  ),
  test_case("builtin context types carry no ids", `Quick, () =>
    List.iter(Builtins.ctx_entries, ~f=entry =>
      switch (entry) {
      | Ctx.VarEntry({typ, _})
      | ConstructorEntry({typ, _})
      | TVarEntry({kind: Singleton(typ), _}) =>
        List.iter(positions(typ), ~f=((_, node)) =>
          check(ids, Typ.show(typ), [], Typ.valid_ids(IdTagged.ids(node)))
        )
      | _ => ()
      }
    )
  ),
  test_case(
    "a literal is its own source",
    `Quick,
    () => {
      let (e, map) = check_exp("1");
      check(
        ids,
        "source",
        [Exp.rep_id(e)],
        sources_at(map, Exp.rep_id(e), []),
      );
    },
  ),
  test_case(
    "an equality is the source of its boolean",
    `Quick,
    () => {
      let (e, map) = check_exp("let b = 1 == 2 in b");
      let eq =
        switch (e.term) {
        | Let(_, def, _) => Exp.rep_id(def)
        | _ => Id.invalid
        };
      check(ids, "source", [eq], sources_at(map, Exp.rep_id(e), []));
    },
  ),
  test_case(
    "a builtin variable is the source of its type",
    `Quick,
    () => {
      let (e, map) = check_exp("string_length(\"a\")");
      let f =
        switch (e.term) {
        | Ap(_, f, _) => Exp.rep_id(f)
        | _ => Id.invalid
        };
      check(ids, "source", [f], sources_at(map, Exp.rep_id(e), []));
      check(bool, "builtin", true, TypSource.is_source(map, f));
    },
  ),
  test_case(
    "an introduction form is a source and a variable is not",
    `Quick,
    () => {
      let (e, map) = check_exp("let x = 1 in x");
      let (def, body) =
        switch (e.term) {
        | Let(_, def, body) => (Exp.rep_id(def), Exp.rep_id(body))
        | _ => (Id.invalid, Id.invalid)
        };
      check(bool, "literal", true, TypSource.is_source(map, def));
      check(bool, "variable", false, TypSource.is_source(map, body));
    },
  ),
  test_case(
    "if branches are alternative sources",
    `Quick,
    () => {
      let (e, map) = check_exp("if true then 1 else 2");
      check(
        ids,
        "sources",
        List.filter(literals(map), ~f=id =>
          ty_at(map, id)
          |> Option.map(~f=ty => Typ.fast_equal(ty, Typ.temp(Atom(Int))))
          == Some(true)
        ),
        sources_at(map, Exp.rep_id(e), []),
      );
    },
  ),
  test_case(
    "a hole branch is not a source",
    `Quick,
    () => {
      let (e, map) = check_exp("if true then 1 else ?");
      check(
        int,
        "one source",
        1,
        List.length(sources_at(map, Exp.rep_id(e), [])),
      );
    },
  ),
  test_case(
    "a variable takes its definition's source",
    `Quick,
    () => {
      let (_, map) = check_exp("let x = 1 in x");
      let use = List.hd_exn(var_uses("x", map));
      check(ids, "source", literals(map), sources_at(map, use, []));
      check(
        ids,
        "binder",
        binders_named("x", map),
        TypSource.binders(map, use),
      );
    },
  ),
  test_case(
    "the binding chain follows let aliases",
    `Quick,
    () => {
      let (_, map) = check_exp("let x = 1 in let y = x in y");
      let use = List.hd_exn(var_uses("y", map));
      check(ids, "source", literals(map), sources_at(map, use, []));
      check(
        list(
          Alcotest.testable(Fmt.using(Id.to_string, Fmt.string), Id.equal),
        ),
        "chain",
        binders_named("y", map) @ binders_named("x", map),
        TypSource.binders(map, use),
      );
    },
  ),
  test_case(
    "the binding chain enters a module member",
    `Quick,
    () => {
      let (_, map) = check_exp("module M = { let v = 1 } in M.v");
      let dot =
        exp_where(map, e =>
          switch (e.term) {
          | Dot(_) => true
          | _ => false
          }
        );
      check(
        chain,
        "chain",
        binders_named("v", map) @ binders_named("M", map),
        TypSource.binders(map, dot),
      );
    },
  ),
  test_case(
    "the binding chain enters a module type member",
    `Quick,
    () => {
      let (_, map) =
        check_exp(
          "module N = { type U = Int; let u : U = 1 } in let x : N.U = N.u in x",
        );
      let projection =
        rep_infos(map)
        |> List.find_map_exn(~f=((k, i): (Id.t, Info.t)) =>
             switch (i) {
             | InfoTyp({user_term: {term: ProdProjection(_), _}, _}) =>
               Some(k)
             | _ => None
             }
           );
      check(
        chain,
        "chain",
        [tpat_named(map, "U")] @ binders_named("N", map),
        TypSource.binders(map, projection),
      );
    },
  ),
  test_case(
    "the binding chain enters a type function's variable",
    `Quick,
    () => {
      let (_, map) =
        check_exp("let id = typfun a -> fun (x : a) -> x in id@<Int>");
      let ap =
        exp_where(map, e =>
          switch (e.term) {
          | TypAp(_) => true
          | _ => false
          }
        );
      check(
        chain,
        "chain",
        [tpat_named(map, "a")] @ binders_named("id", map),
        TypSource.binders(map, ap),
      );
    },
  ),
  test_case(
    "the binding chain enters a constructor's type declaration",
    `Quick,
    () => {
      let (_, map) = check_exp("type T = + A + B(Int) in B(1)");
      let ctr =
        exp_where(map, e =>
          switch (e.term) {
          | Constructor("B", _) => true
          | _ => false
          }
        );
      check(
        chain,
        "chain",
        [tpat_named(map, "T")],
        TypSource.binders(map, ctr),
      );
    },
  ),
  test_case(
    "the binding chain enters a type alias",
    `Quick,
    () => {
      let (_, map) = check_exp("type T = Int in let x : T = 1 in x");
      let use =
        rep_infos(map)
        |> List.find_map_exn(~f=((k, i): (Id.t, Info.t)) =>
             switch (i) {
             | InfoTyp({user_term: {term: Var(v), _}, _})
                 when TyVar.equal(v, TyVar.of_written("T")) =>
               Some(k)
             | _ => None
             }
           );
      check(
        chain,
        "chain",
        [tpat_named(map, "T")],
        TypSource.binders(map, use),
      );
    },
  ),
  test_case(
    "the binding chain follows a destructured component",
    `Quick,
    () => {
      let (_, map) = check_exp("let x = 1 in let (a, b) = (x, true) in a");
      let use = List.hd_exn(var_uses("a", map));
      check(
        chain,
        "chain",
        binders_named("a", map) @ binders_named("x", map),
        TypSource.binders(map, use),
      );
    },
  ),
  test_case(
    "the binding chain looks through annotated and parenthesised binders",
    `Quick,
    () =>
    List.iter(
      [
        "let x = 1 in let y : Int = x in y",
        "let x = 1 in let (y) = (x) in y",
      ],
      ~f=s => {
        let (_, map) = check_exp(s);
        let use = List.hd_exn(var_uses("y", map));
        check(
          list(
            Alcotest.testable(Fmt.using(Id.to_string, Fmt.string), Id.equal),
          ),
          s,
          binders_named("y", map) @ binders_named("x", map),
          TypSource.binders(map, use),
        );
        check(
          list(
            Alcotest.testable(Fmt.using(Id.to_string, Fmt.string), Id.equal),
          ),
          s ++ " from its binder",
          binders_named("y", map) @ binders_named("x", map),
          TypSource.binders_from(map, List.hd_exn(binders_named("y", map))),
        );
      },
    )
  ),
  test_case(
    "the editor menu selects and deselects a source",
    `Quick,
    () => {
      let (e, map) = check_exp("let x = 1 in x");
      let def =
        switch (e.term) {
        | Let(_, def, _) => Exp.rep_id(def)
        | _ => Id.invalid
        };
      let labels = held_sources =>
        Web.ContextMenu.type_source_data(
          ~held_sources,
          ~info_map=map,
          Id.Map.find(map, def),
        )
        |> List.map(
             ~f=
               fun
               | Util.Menu.Action({label, _})
               | Util.Menu.Submenu({label, _}) => label
               | Util.Menu.Divider => "",
           );
      check(list(string), "unheld", ["Select type source"], labels([]));
      check(list(string), "held", ["Deselect type source"], labels([def]));
      check(
        list(string),
        "secondary",
        [],
        Web.ContextMenu.type_source_data(
          ~held_sources=[],
          ~info_map=map,
          Option.map(Id.Map.find(map, def), ~f=info =>
            Info.Secondary({
              id: def,
              cls: Info.cls_of(info),
              sort: Info.sort_of(info),
              ctx: Info.ctx_of(info),
            })
          ),
        )
        |> List.map(~f=_ => ""),
      );
    },
  ),
  test_case(
    "a mismatched pattern and an analysing form are sources",
    `Quick,
    () => {
      let (e, map) = check_exp("case 1 | true => 2 end");
      let pat =
        switch (e.term) {
        | Match(_, [(p, _)]) => Pat.rep_id(p)
        | _ => Id.invalid
        };
      check(bool, "pattern", true, TypSource.is_source(map, pat));
      let (e, map) = check_exp("if ? then 1 else 2");
      check(bool, "if", true, TypSource.is_source(map, Exp.rep_id(e)));
    },
  ),
  test_case(
    "a type wrapper is not a source",
    `Quick,
    () => {
      let (e, map) = check_exp("let x : (Int) = 1 in x");
      let (parens, inner) =
        switch (e.term) {
        | Let({term: Asc(_, {term: Parens(t), _} as p), _}, _, _) => (
            Typ.rep_id(p),
            Typ.rep_id(t),
          )
        | _ => (Id.invalid, Id.invalid)
        };
      check(bool, "parens", false, TypSource.is_source(map, parens));
      check(bool, "inner", true, TypSource.is_source(map, inner));
      let (e, map) = check_exp("type T = Int in ?");
      let body =
        switch (e.term) {
        | TyAlias(_, t, _) => Typ.rep_id(t)
        | _ => Id.invalid
        };
      check(bool, "unused alias body", true, TypSource.is_source(map, body));
    },
  ),
  test_case(
    "an annotation is the source of a parameter",
    `Quick,
    () => {
      let (e, map) = check_exp("fun (x : Int) -> x");
      check(
        ids,
        "source",
        atom_tiles(map),
        sources_at(map, Exp.rep_id(e), [1]),
      );
    },
  ),
  test_case(
    "an unannotated parameter is sourced at its binder",
    `Quick,
    () => {
      let (e, map) = check_exp("fun x -> x");
      check(
        ids,
        "source",
        binders_named("x", map),
        sources_at(map, Exp.rep_id(e), [0]),
      );
    },
  ),
  test_case(
    "analysis reaches the outer annotation",
    `Quick,
    () => {
      let (_, map) = check_exp("(fun (f : Int -> Int) -> f)(fun x -> x)");
      let use = List.hd_exn(var_uses("x", map));
      let sources = sources_at(map, use, []);
      check(bool, "some source", true, sources != []);
      check(
        bool,
        "from the annotation",
        true,
        List.for_all(sources, ~f=id =>
          List.mem(atom_tiles(map), id, ~equal=Id.equal)
        ),
      );
    },
  ),
  test_case(
    "type application takes the argument's source",
    `Quick,
    () => {
      let (e, map) =
        check_exp("let id = typfun a -> fun (x : a) -> x in id@<Int>");
      check(
        ids,
        "source",
        atom_tiles(map),
        sources_at(map, Exp.rep_id(e), [0]),
      );
    },
  ),
  test_case(
    "an alias is sourced at its definition",
    `Quick,
    () => {
      let (_, map) = check_exp("type T = Int in let x : T = 1 in x");
      let use = List.hd_exn(var_uses("x", map));
      let sources = sources_at(map, use, []);
      check(
        bool,
        "the definition or the literal",
        true,
        sources != []
        && List.for_all(sources, ~f=id =>
             List.mem(atom_tiles(map) @ literals(map), id, ~equal=Id.equal)
             || (
               switch (Id.Map.find(map, id)) {
               | Some(InfoTyp(_)) => true
               | _ => false
               }
             )
           ),
      );
    },
  ),
  test_case(
    "a builtin variable is its own source",
    `Quick,
    () => {
      let (e, map) = check_exp("string_length");
      check(
        ids,
        "source",
        [Exp.rep_id(e)],
        sources_at(map, Exp.rep_id(e), []),
      );
    },
  ),
];

let tint_tests = {
  open Web.Globals.TypeSources;
  let a = Id.mk();
  let b = Id.mk();
  let c = Id.mk();
  let tints = held => List.map(held, ~f=h => h.tint);
  [
    test_case("the first held source takes the first tint", `Quick, () => {
      check(list(int), "tints", [0], tints(toggle([a], [])))
    }),
    test_case("a second source takes the next tint", `Quick, () => {
      check(
        list(int),
        "tints",
        [0, 1],
        tints(toggle([a], []) |> toggle([b])),
      )
    }),
    test_case(
      "the cycle restarts once nothing is held",
      `Quick,
      () => {
        let held =
          toggle([a], []) |> toggle([b]) |> toggle([a]) |> toggle([b]);
        check(int, "empty", 0, List.length(held));
        check(list(int), "tints", [0], tints(toggle([c], held)));
      },
    ),
    test_case(
      "a freed tint is reused first",
      `Quick,
      () => {
        let held =
          toggle([a], []) |> toggle([b]) |> toggle([a]) |> toggle([c]);
        check(list(int), "tints", [1, 0], tints(held));
      },
    ),
    test_case("sources picked together share a tint", `Quick, () => {
      check(list(int), "tints", [0, 0], tints(toggle([a, b], [])))
    }),
    test_case("holding sources keeps a held one and adds the rest", `Quick, () => {
      check(int, "held", 2, List.length(hold([a, b], toggle([a], []))))
    }),
  ];
};

let corpus = [
  "1",
  "true",
  "(1, true)",
  "[1, 2]",
  "fun x -> x",
  "fun (x : Int) -> x + 1",
  "let x = 1 in x",
  "let x = 1 in let y = x in (y, x)",
  "if true then 1 else 2",
  "if true then 1 else ?",
  "(fun (f : Int -> Int) -> f)(fun x -> x)",
  "let f = fun x -> x + 1 in f(2)",
  "let id = typfun a -> fun (x : a) -> x in id@<Int>(1)",
  "let (a, b) = (1, true) in a",
  "let x = 1 in let (a, b) = (x, true) in a",
  "module M = { let v = 1 } in M.v",
  "type T = + A + B(Int) in B(1)",
  "case 1 | 0 => true | _ => false end",
  "type T = Int in let x : T = 1 in x",
  "1 :: [2]",
  "let x : (Int, Bool) = (1, true) in x",
  "let f : Int -> Int = fun x -> x in f",
  "fun (x : [Int]) -> x",
  "[1, true]",
  "case 1 | 0 => 1 | _ => true end",
  "[case 1 end]",
  "Some(1)",
  "type T = + A + B(Int) in A",
  "type T = + A + B(Int) in B(1)",
  "type T = + A + B(Int) in B",
  "let f(x : Int) = x + 1 in f",
  "let f() = 1 in f",
  "let f(x)(y : Bool) = x in f",
  "let x = 1 in let y : Int = x in y",
  "let x = 1 in let (y) = x in y",
  "case 1 | true => 2 end",
  "if ? then 1 else 2",
  "module M = { type T = (Int, Bool); let v : T = (1, false); let inc = fun z -> z + 1 } in let w : M.T = M.v in M.inc(1)",
  "module N = { type U = Int; let u : U = 1 } in let x : N.U = N.u in N",
  "module M : { let x : Int } = { let x = 1 } in M.x",
  "module M : { type T = Int; let x : T } = { type T = Int; let x = 1 } in M.x",
  "let s1 : { let x : Int } = { let x = 42 } in s1",
  "let u : (a=Int, b=Bool) = (a=1, b=true) in u",
  "let u : (Int, Int) = (a=1, 2) in u",
  "fun t -> t.a",
  "select_labels((a=1, b=true, c=3), `a`, `b`)",
  "let f : poly B -> B -> B = typfun A -> fun x : A -> x in f",
  "type Shape = + Circle(Float) + Sq(Float) in let s : Shape = Circle(1.) in s",
  "let x : Foo = 1 in x",
];

let exp_positions = map =>
  rep_infos(map)
  |> List.concat_map(~f=((id, info): (Id.t, Info.t)) =>
       switch (info) {
       | InfoExp({syn_ty, _}) =>
         List.map(positions(syn_ty), ~f=((path, node)) => (id, path, node))
       | _ => []
       }
     );

let from_outside = (map, node: Typ.t) =>
  switch (Typ.valid_ids(IdTagged.ids(node))) {
  | [] => false
  | ids => List.for_all(ids, ~f=id => !Id.Map.mem(map, id))
  };

let all_positions = map =>
  rep_infos(map)
  |> List.concat_map(~f=((id, info): (Id.t, Info.t)) =>
       switch (info) {
       | InfoExp({syn_ty, ana, _}) =>
         List.map(positions(syn_ty) @ positions(ana), ~f=((path, node)) =>
           (id, path, node)
         )
       | InfoPat({ty, _}) =>
         List.map(positions(ty), ~f=((path, node)) => (id, path, node))
       | _ => []
       }
     );

let is_synswitch = (node: Typ.t) =>
  switch (node.term) {
  | Unknown(SynSwitch) => true
  | _ => false
  };

let head_tag = (ty: Typ.t): string =>
  switch (strip(ty).term) {
  | Unknown(_) => "unknown"
  | Atom(_) => "atom"
  | Arrow(_) => "arrow"
  | Prod(ts) => "prod" ++ string_of_int(List.length(ts))
  | List(_) => "list"
  | Poly(_) => "poly"
  | Sum(_) => "sum"
  | Rec(_) => "rec"
  | Var(_) => "var"
  | _ => "other"
  };

let part_tag = (ty: Typ.t): string =>
  switch (strip(ty).term) {
  | Label(name) => "label " ++ name
  | TupLabel(label, _) =>
    switch (strip(label).term) {
    | Label(name) => "entry " ++ name
    | _ => head_tag(ty)
    }
  | _ => head_tag(ty)
  };

let introduces = (map, source: Id.t): option(string) =>
  switch (Id.Map.find(map, source)) {
  | Some(Info.InfoExp({user_term: {term, _}, _})) =>
    switch (term) {
    | Atom(_) => Some("atom")
    | Tuple(es) => Some("prod" ++ string_of_int(List.length(es)))
    | Fun(_) => Some("arrow")
    | TypFun(_) => Some("poly")
    | ListLit(_) => Some("list")
    | _ => None
    }
  | Some(InfoTyp({user_term: {term: Sig(_), _}, _})) => None
  | Some(InfoTyp({user_term, _})) =>
    switch (head_tag(user_term)) {
    | "var"
    | "unknown" => None
    | tag => Some(tag)
    }
  | _ => None
  };

let holed = (sources: list(Id.t), e: Exp.t): Exp.t => {
  let hit = ids =>
    List.exists(ids, ~f=id => List.mem(sources, id, ~equal=Id.equal));
  let f_exp = (continue, e: Exp.t) =>
    hit(IdTagged.ids(e))
      ? {
        ...e,
        term: (EmptyHole: Exp.term),
      }
      : continue(e);
  let f_pat = (continue, p: Pat.t) =>
    hit(IdTagged.ids(p))
      ? {
        ...p,
        term: (EmptyHole: Pat.term),
      }
      : continue(p);
  let f_typ = (continue, t: Typ.t) =>
    hit(IdTagged.ids(t))
      ? {
        ...t,
        term: (Unknown(Hole(EmptyHole)): Typ.term),
      }
      : continue(t);
  let f_tpat = (continue, tp: TPat.t) =>
    hit(IdTagged.ids(tp))
      ? {
        ...tp,
        term: (EmptyHole: TPat.term),
      }
      : continue(tp);
  Exp.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, e);
};

let written = (e: Exp.t): list(Id.t) => {
  let seen = ref([]);
  let note:
    'a.
    (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) => IdTagged.t('a)
   =
    (continue, x) => {
      seen := IdTagged.ids(x) @ seen^;
      continue(x);
    };
  ignore(
    Exp.map_term(
      ~f_exp=note,
      ~f_pat=note,
      ~f_typ=note,
      ~f_tpat=note,
      ~f_mod=note,
      ~f_sig=note,
      ~f_mpat=note,
      e,
    ): Exp.t,
  );
  seen^;
};

let annotated = (map, binder: Id.t): bool =>
  switch (Id.Map.find(map, binder)) {
  | Some(Info.InfoPat({ancestors, _})) =>
    switch (
      List.find(ancestors, ~f=id => !Id.equal(id, binder))
      |> Option.bind(~f=Id.Map.find(map))
    ) {
    | Some(Info.InfoPat({user_term: {term: Asc(_), _}, _})) => true
    | _ => false
    }
  | _ => false
  };

let recovers_free_constructor = map =>
  Id.Map.exists(map, ~f=info =>
    List.exists(
      Info.marks_of(info),
      ~f=
        fun
        | Mark.FreeConstructor(_) => true
        | _ => false,
    )
  );

let recheck = (e: Exp.t) => Test_Statics_Prelude.statics(e);

let property = (name, check_program) =>
  test_case(name, `Quick, () =>
    List.iter(
      corpus,
      ~f=s => {
        let (e, map) = check_exp(s);
        check_program(s, e, map);
      },
    )
  );

let describe = (s, id, path) =>
  Printf.sprintf(
    "%s at %s/[%s]",
    s,
    Id.str8(id),
    String.concat(~sep=",", List.map(path, ~f=string_of_int)),
  );

let lineage = (map, id) =>
  switch (Id.Map.find(map, id)) {
  | Some(info) => [id, ...Info.ancestors_of(info)]
  | None => [id]
  };

let jump_point = (map, id) =>
  switch (Id.Map.find(map, id)) {
  | Some(
      Info.InfoExp({
        user_term: {term: Var(_) | Constructor(_) | Dot(_) | TypAp(_), _},
        _,
      }),
    ) =>
    true
  | _ => false
  };

let binding_site = (map, binder) =>
  switch (Id.Map.find(map, binder)) {
  | Some(Info.InfoPat({ancestors, _}))
  | Some(Info.InfoTPat({ancestors, _})) => TypSource.owner(map, ancestors)
  | _ => None
  };

let covers = (map, binder, source) => {
  let under = id => List.mem(lineage(map, source), id, ~equal=Id.equal);
  let expected =
    switch (Id.Map.find(map, binder)) {
    | Some(Info.InfoPat({ana, _})) =>
      List.concat_map(positions(ana), ~f=((_, node)) =>
        sources_of(map, node)
      )
    | _ => []
    };
  under(binder)
  || List.mem(expected, source, ~equal=Id.equal)
  || (
    switch (binding_site(map, binder)) {
    | Some({
        user_term: {term: Let(_, _, body) | TyAlias(_, _, body), _} as e,
        _,
      }) =>
      under(Exp.rep_id(e)) && !under(Exp.rep_id(body))
    | Some({user_term, _}) => under(Exp.rep_id(user_term))
    | None => false
    }
  );
};

let property_tests = [
  property("a jump point reaches its sources through its trail", (s, _, map) =>
    List.iter(exp_positions(map), ~f=((id, path, node)) =>
      if (jump_point(map, id)) {
        let trail = TypSource.binders(map, id);
        let expected =
          switch (Id.Map.find(map, id)) {
          | Some(Info.InfoExp({ana, _})) =>
            Option.value_map(node_at(ana, path), ~default=[], ~f=node =>
              sources_of(map, node)
            )
          | _ => []
          };
        List.iter(sources_of(map, node), ~f=source =>
          check(
            bool,
            describe(s, id, path) ++ " " ++ Id.str8(source),
            true,
            List.mem(lineage(map, source), id, ~equal=Id.equal)
            || List.mem(expected, source, ~equal=Id.equal)
            || List.exists(trail, ~f=binder => covers(map, binder, source)),
          )
        );
      }
    )
  ),
  property("every source is written syntax", (s, e, map) =>
    check(
      list(string),
      s,
      [],
      List.concat_map(all_positions(map), ~f=((id, path, node)) =>
        List.filter_map(sources_of(map, node), ~f=source =>
          List.mem(written(e), source, ~equal=Id.equal)
            ? None : Some(describe(s, id, path) ++ " " ++ head_tag(node))
        )
      ),
    )
  ),
  property("every type position has a source", (s, _, map) =>
    check(
      list(string),
      s,
      [],
      List.filter_map(all_positions(map), ~f=((id, path, node)) =>
        is_synswitch(node)
        || sources_of(map, node) != []
        || from_outside(map, node)
          ? None : Some(describe(s, id, path) ++ " " ++ head_tag(node))
      ),
    )
  ),
  property("every source introduces the constructor it sources", (s, _, map) =>
    List.iter(exp_positions(map), ~f=((id, path, node)) =>
      List.iter(sources_of(map, node), ~f=source =>
        switch (introduces(map, source)) {
        | Some(tag) when head_tag(node) != "unknown" =>
          check(string, describe(s, id, path), tag, head_tag(node))
        | _ => ()
        }
      )
    )
  ),
  property("a use carries its definition's sources", (s, _, map) =>
    rep_infos(map)
    |> List.iter(~f=((id, info): (Id.t, Info.t)) =>
         switch (info) {
         | InfoExp({user_term: {term: Var(_), _}, elab_syn_ty, _}) =>
           switch (
             Option.bind(
               TypSource.binder_of(map, id)
               |> Option.filter(~f=binder => !annotated(map, binder)),
               ~f=TypSource.definition_of(map),
             )
           ) {
           | Some(def) =>
             switch (ty_at(map, def)) {
             | Some(def_ty) =>
               List.iter(positions(elab_syn_ty), ~f=((path, node)) =>
                 switch (node_at(def_ty, path)) {
                 | Some(def_node) =>
                   check(
                     ids,
                     describe(s, id, path),
                     sources_of(map, def_node),
                     sources_of(map, node),
                   )
                 | None => ()
                 }
               )
             | None => ()
             }
           | None => ()
           }
         | _ => ()
         }
       )
  ),
  property("removing every source removes the part", (s, e, map) =>
    List.iter(exp_positions(map), ~f=((id, path, node)) =>
      switch (part_tag(node), sources_of(map, node)) {
      | ("unknown", _)
      | (_, []) => ()
      | (tag, sources) =>
        let map' = recheck(holed(sources, e));
        switch (ty_at(map', id)) {
        | Some(_) when recovers_free_constructor(map') => ()
        | Some(ty') =>
          check(
            bool,
            describe(s, id, path),
            true,
            switch (node_at(ty', path)) {
            | Some(node') =>
              part_tag(node') != tag
              || List.exists(sources_of(map', node'), ~f=source =>
                   !List.mem(sources, source, ~equal=Id.equal)
                 )
            | None => true
            },
          )
        | None => ()
        };
      }
    )
  ),
  property("each source suffices alone", (s, e, map) =>
    List.iter(exp_positions(map), ~f=((id, path, node)) =>
      switch (head_tag(node), sources_of(map, node)) {
      | ("unknown", _)
      | (_, [] | [_]) => ()
      | (tag, sources) =>
        List.iter(
          sources,
          ~f=kept => {
            let others = List.filter(sources, ~f=x => !Id.equal(x, kept));
            let map' = recheck(holed(others, e));
            switch (Option.bind(ty_at(map', id), ~f=ty => node_at(ty, path))) {
            | Some(node') =>
              check(string, describe(s, id, path), tag, head_tag(node'))
            | None => ()
            };
          },
        )
      }
    )
  ),
];

let tests = ("TypSource", unit_tests @ tint_tests @ property_tests);
