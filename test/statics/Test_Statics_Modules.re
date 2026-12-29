open Test_Statics_Prelude;
open FTemp;
open Typ;

/* As in Test_Statics_Prelude, but read at once: the tests are of types, and
   have many programs. */
let parse_exp = AtOnce.exp;

/* Signature-type builders. Items must be listed in synthesized (source)
   order: Typ.fast_equal compares signature items positionally. */
let val_ = (x, ty) => Sig.sig_let(Pat.asc(Pat.var(x), ty));
let type_ = (t, ty) => Sig.sig_type(TPat.var(t), ty);
let mod_ = (x, ty) => Sig.sig_module(MPat.asc(MPat.var(x), ty));
/* A signature already closed: its items' names mean what they do outside
   it, which written source cannot always say. */
let closed_sig_ = items =>
  Language.Typ.temp(Sig(Closed(Language.ClosedSig.of_items(items))));

let marks_of = (source): list(Language.Mark.t) =>
  statics(parse_exp(source)) |> errors |> List.concat_map(~f=snd);

/* The marks on the nodes satisfying [pred]; fails if no node does. */
let marks_at = (source, pred: Language.Info.t => bool): list(Language.Mark.t) =>
  switch (
    Language.Id.Map.to_alist(statics(parse_exp(source)))
    |> List.filter(~f=((_, info)) => pred(info))
  ) {
  | [] => Alcotest.fail("No node matches the predicate in " ++ source)
  | matches =>
    List.concat_map(
      ~f=((_, info)) => Language.Info.marks_of(info),
      matches,
    )
  };

/* The expression infos on the nodes satisfying [pred]; fails if no node
   does. */
let exp_infos_at =
    (source, pred: Language.Info.t => bool): list(Language.Info.exp) =>
  switch (
    Language.Id.Map.to_alist(statics(parse_exp(source)))
    |> List.filter_map(~f=((_, info: Language.Info.t)) =>
         switch (info) {
         | InfoExp(e) when pred(info) => Some(e)
         | _ => None
         }
       )
  ) {
  | [] => Alcotest.fail("No node matches the predicate in " ++ source)
  | infos => infos
  };

/* The infos on the labels written [name]; fails if there is none. */
let label_infos_at = (source, name: string): list(Language.Info.label) =>
  switch (
    Language.Id.Map.data(statics(parse_exp(source)))
    |> List.filter_map(~f=(info: Language.Info.t) =>
         switch (info) {
         | InfoLabel({ user_term: { term: Label(l), _ }, _ } as label)
             when String.equal(l, name) =>
           Some(label)
         | _ => None
         }
       )
  ) {
  | [] => Alcotest.fail("No label " ++ name ++ " in " ++ source)
  | infos => infos
  };

/* Assert that some mark in the program satisfies [pred]. */
let has_mark_test = (name, source, pred: Language.Mark.t => bool) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.(check(bool))(
      name,
      true,
      List.exists(~f=pred, marks_of(source)),
    )
  );

/* Exactly one mark in the whole program, and it satisfies [pred]. */
let single_mark_test = (name, source, pred: Language.Mark.t => bool) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.(check(bool))(
      name,
      true,
      switch (marks_of(source)) {
      | [m] => pred(m)
      | _ => false
      },
    )
  );

/* No marks at all in the program. */
let no_marks_test = (name, source) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.(check(int))(name, 0, List.length(marks_of(source)))
  );

/* ===== PROJECTION ERROR ATTRIBUTION ===== */

/* `m.y` with no member y: the label carries the error, the dot only a
   message. */
let is_dot: Language.Info.t => bool =
  fun
  | InfoExp({ user_term: { term: Dot(_), _ }, _ }) => true
  | _ => false;
let is_label = (l: string): (Language.Info.t => bool) =>
  fun
  | InfoLabel({ user_term: { term: Label(name), _ }, _ }) =>
    String.equal(name, l)
  | _ => false;
let is_module: Language.Info.t => bool =
  fun
  | InfoExp({ user_term: { term: Module(_), _ }, _ }) => true
  | _ => false;

let test_member_not_found_on_label =
  Alcotest.test_case(
    "A missing member is reported on the label, not on the dot",
    `Quick,
    () => {
      let src = {|let m = { let x = 1 } in m.y|};
      Alcotest.(check(bool))(
        "label marked",
        true,
        List.exists(
          ~f=
            fun
            | Language.Mark.ModuleMemberNotFound({
                name: "y",
                members: ["x"],
              }) =>
              true
            | _ => false,
          marks_at(src, is_label("y")),
        ),
      );
      Alcotest.(check(bool))(
        "dot unmarked",
        true,
        List.is_empty(marks_at(src, is_dot)),
      );
    },
  );

let test_member_label_is_the_member =
  Alcotest.test_case(
    "The label of `m.x` is a module member, under a module projection of the member's type",
    `Quick,
    () => {
      let src = {|let m = { let x = 1 } in m.x|};
      let label =
        label_infos_at(src, "x")
        |> List.for_all(~f=(info: Language.Info.label) =>
             Language.Cls.equal(info.cls, Exp(ModuleMember))
           );
      let projection =
        exp_infos_at(src, is_dot)
        |> List.for_all(~f=(info: Language.Info.exp) =>
             switch (info.cls, Language.Typ.term_of(info.elab_syn_ty)) {
             | (Exp(ModuleProjection), Atom(Int)) => true
             | _ => false
             }
           );
      Alcotest.(check(bool))("label is a member", true, label);
      Alcotest.(check(bool))("dot is a module projection", true, projection);
    },
  );

let test_tuple_projection_class =
  Alcotest.test_case(
    "A dot on a labeled tuple is a labeled tuple projection; on an Int, a dot",
    `Quick,
    () => {
      let class_of_dot = src =>
        exp_infos_at(src, is_dot)
        |> List.map(~f=(info: Language.Info.exp) => info.cls);
      Alcotest.(check(bool))(
        "tuple",
        true,
        Poly.equal(
          class_of_dot({|let t = (x = 1) in t.x|}),
          [Language.Cls.Exp(TupleProjection)],
        ),
      );
      Alcotest.(check(bool))(
        "int",
        true,
        Poly.equal(
          class_of_dot({|let n = 1 in n.x|}),
          [Language.Cls.Exp(Dot)],
        ),
      );
    },
  );

let test_tuple_label_not_found_on_label =
  Alcotest.test_case(
    "A missing tuple label is reported on the label, not on the dot",
    `Quick,
    () => {
      let check_source = src => {
        Alcotest.(check(bool))(
          "label marked: " ++ src,
          true,
          List.exists(
            ~f=
              fun
              | Language.Mark.LabelNotFound("y", ["x"]) => true
              | _ => false,
            marks_at(src, is_label("y")),
          ),
        );
        Alcotest.(check(bool))(
          "dot unmarked: " ++ src,
          true,
          exp_infos_at(src, is_dot)
          |> List.for_all(~f=(info: Language.Info.exp) =>
               List.is_empty(info.marks)
             ),
        );
      };
      check_source({|let t = (x = 1) in t.y|});
      check_source({|let ts = [(x = 1)] in ts.y|});
    },
  );

let test_type_member_as_value_dot_message =
  Alcotest.test_case(
    "Accessing a type member as a value: the dot says what the label says",
    `Quick,
    () => {
      let src = {|let m = { type T = Int } in m.T|};
      let agrees =
        exp_infos_at(src, is_dot)
        |> List.for_all(~f=(info: Language.Info.exp) =>
             switch (info.message) {
             | Exp(ModuleMemberIsType("T")) => true
             | _ => false
             }
           );
      Alcotest.(check(bool))("dot message", true, agrees);
    },
  );

let test_type_member_as_value_mark =
  has_mark_test(
    "Accessing a type member as a value says so",
    {|let m = { type T = Int } in m.T|},
    fun
    | Language.Mark.ModuleMemberIsType("T") => true
    | _ => false,
  );

let test_type_member_as_value_dot_not_missing =
  Alcotest.test_case(
    "Accessing a type member as a value does not say it is missing on the dot",
    `Quick,
    () => {
      let messages =
        Language.Id.Map.to_alist(
          statics(parse_exp({|let m = { type T = Int } in m.T|})),
        )
        |> List.filter_map(~f=((_, info: Language.Info.t)) =>
             switch (info) {
             | InfoExp({ user_term: { term: Dot(_), _ }, message, _ }) =>
               Some(message)
             | _ => None
             }
           );
      Alcotest.(check(bool))(
        "one dot, not saying the member is missing",
        true,
        switch (messages) {
        | [Language.Message.Exp(ModuleMemberNotFound(_))] => false
        | [_] => true
        | _ => false
        },
      );
    },
  );

let test_dot_on_non_module_mark =
  has_mark_test(
    "Projecting from a non-module value is a dot error",
    {|let n = 1 in n.x|},
    fun
    | Language.Mark.DotOperatorRequiresTuple => true
    | _ => false,
  );

let test_dot_awaiting_label_on_unknown =
  no_marks_test(
    "A dot still waiting for its label is no error on an unknown value",
    {|fun x -> x.|},
  );

let test_dot_on_unknown_alias =
  no_marks_test(
    "Projecting from a value whose alias is unknown is no error",
    {|type T = ? in let x : T = (a=1) in x.a|},
  );

let test_type_member_not_found_mark =
  has_mark_test(
    "A missing type member names the module's type members",
    {|module M = { type Real = Int } in let bad : M.Fake = 1 in bad|},
    fun
    | Language.Mark.ModuleTypeMemberNotFound(
        TypeMember,
        { name: "Fake", members: ["Real"] },
      ) =>
      true
    | _ => false,
  );

let test_no_type_members_mark =
  has_mark_test(
    "A module without type members says so",
    {|module E = {} in let bad : E.T = 1 in bad|},
    fun
    | Language.Mark.ModuleTypeMemberNotFound(_, { name: "T", members: [] }) =>
      true
    | _ => false,
  );

let test_submodule_not_found_mark =
  has_mark_test(
    "A missing sub-module in a type path says so",
    {|module M = { module P = { type S = Int } } in let bad : M.Q.S = 1 in bad|},
    fun
    | Language.Mark.ModuleTypeMemberNotFound(
        SubModule,
        { name: "Q", members: ["P"] },
      ) =>
      true
    | _ => false,
  );

let test_value_used_as_module_path_mark =
  has_mark_test(
    "A value that is not a module cannot root a type path",
    {|let n = 1 in let y : n.T = 2 in y|},
    fun
    | Language.Mark.TypWantModule({ name: "n", _ }) => true
    | _ => false,
  );

/* The two spellings can have different meanings in the same scope. */
let test_value_and_type_of_one_name_root_paths =
  Alcotest.test_case(
    "Neither a value nor a type hides the other from a path", `Quick, () =>
    List.iter(
      [
        (
          {|type pt = (x = Int, y = Int) in let pt = 5 in let a : pt..x = 1 in a|},
          0,
        ),
        (
          {|type pt = (x = Int, y = Int) in let pt = 5 in let a : pt..x = true in a|},
          1,
        ),
        (
          {|type m = { type T = Int } in let m = 1 in let a : m..T = m in a|},
          0,
        ),
        (
          {|let m = { type T = Int } in type m = Bool in let a : m.T = 1 in let b : m = true in a|},
          0,
        ),
        /* Where both have it, the spelling decides even if the order changes. */
        (
          {|let m = { type T = Int } in type m = { type T = Bool } in let a : m..T = 1 in a|},
          1,
        ),
        (
          {|type m = { type T = Bool } in let m = { type T = Int } in let a : m.T = 1 in a|},
          0,
        ),
        (
          {|let m = { type T = Int } in type m = { type T = Bool } in let b : m.T = 1 in b|},
          0,
        ),
        (
          {|type m = { type T = Bool } in let m = { type T = Int } in let a : m..T = 1 in a|},
          1,
        ),
        /* A value does hide another. */
        (
          {|let m = { type T = Int } in let m = 1 in let a : m.T = 1 in a|},
          1,
        ),
      ],
      ~f=((program, n)) =>
      Alcotest.(check(int))(program, n, List.length(marks_of(program)))
    )
  );

/* M..T keeps the signature as its receiver when the item is read outside. */
let test_module_and_type_member_of_one_name =
  Alcotest.test_case(
    "A module and a type of one name are two members", `Quick, () =>
    List.iter(
      [
        (
          {|module X = { module M = { type T = Bool }; type M = { type T = Int }; let y : M..T = 42 } in if X.y then 1 else 2|},
          1,
        ),
        (
          {|module X = { module M = { type T = Bool }; type M = { type T = Int }; let y : M..T = 42 } in X.y + 1|},
          0,
        ),
        /* Of a member of the module that has the type's name, or before it. */
        (
          {|module Q = { type T = { type T = Bool }; module T = { let s : T..T = true; type T = { type T = Int } } } in let r : Bool = Q.T.s in r|},
          0,
        ),
        (
          {|module Q = { type T = { type T = Bool }; let s : T..T = true; module T = { type T = Int } } in let r : Bool = Q.s in r|},
          0,
        ),
        (
          {|let b : Bool = ({ let m = 1; type m = { type T = Int }; let y : m..T = 42 }).y in b|},
          1,
        ),
        (
          {|let b : Int = ({ let m = 1; type m = { type T = Int }; let y : m..T = 42 }).y in b|},
          0,
        ),
        (
          {|let b : Int = ({ type m = { type T = Int }; let m = 1; let y : m..T = 42 }).y in b|},
          0,
        ),
        (
          {|type S = { module M : { type T = Bool }; type M = { type T = Int }; let y : M..T } in let x : S = { module M = { type T = Bool }; type M = { type T = Int }; let y = 42 } in x.y + 1|},
          0,
        ),
        (
          {|type S = { type M = { type T = Int }; module M : { type T = Bool }; let y : M.T } in let x : S = { module M = { type T = Bool }; type M = { type T = Int }; let y = true } in x.y && true|},
          0,
        ),
      ],
      ~f=((program, n)) =>
      Alcotest.(check(int))(program, n, List.length(marks_of(program)))
    )
  );

/* Each place in an expression where a type stands, or a pattern with one,
   holding the type [t]. */
let expressions_holding = (t: string): list((string, string)) => [
  ("ascription", "(x : " ++ t ++ ")"),
  ("type argument", "(typfun a -> fun (y : a) -> y)@<" ++ t ++ ">(x)"),
  ("type argument of no type function", "x@<" ++ t ++ ">"),
  ("function parameter", "fun (y : " ++ t ++ ") -> y"),
  ("constructor argument pattern", "fun Some(y : " ++ t ++ ") -> y"),
  ("case rule", "case x | (y : " ++ t ++ ") => y end"),
  ("later case rule", "case x | 0 => 0 | (y : " ++ t ++ ") => y end"),
  ("forall", "forall (y : " ++ t ++ ") -> true"),
  ("fix", "fix (y : " ++ t ++ ") -> y"),
  ("theorem", "theorem (y : " ++ t ++ ") = true in 1"),
  ("use", "use " ++ t ++ " in 1"),
  ("let", "let y : " ++ t ++ " = x in y"),
  ("alias", "type A = " ++ t ++ " in x"),
  ("alias of no name", "type = " ++ t ++ " in x"),
  ("module", "module N : " ++ t ++ " = {} in x"),
  ("module let item", "{ let y : " ++ t ++ " = x }"),
  ("module type item", "{ type A = " ++ t ++ " }"),
  ("module type item of no name", "{ type = " ++ t ++ " }"),
  ("sub-module item", "{ module N : " ++ t ++ " = {} }"),
  ("signature item", "(x : { let y : " ++ t ++ " })"),
  ("signature type item", "(x : { type A = " ++ t ++ " })"),
  ("recursive type", "(x : rec a -> " ++ t ++ ")"),
  ("polymorphic type", "(x : poly a -> " ++ t ++ ")"),
  ("sum type", "(x : (+A(" ++ t ++ ") + B))"),
  ("sum type of one constructor", "(x : (+A(" ++ t ++ ")))"),
  ("tuple type", "(x : (Int, l = " ++ t ++ "))"),
  ("types side by side", "(x : (Int " ++ t ++ "))"),
  ("proof type", "(x : proof_of (x : " ++ t ++ ") == x end)"),
  ("proof", "proof_object (x : " ++ t ++ ") == x end"),
  ("label", "((x : " ++ t ++ ") = 1)"),
  ("label in a tuple", "((x : " ++ t ++ ") = 1, 2)"),
];

/* A function-shaped let is checked once, with its name bound to an unknown
   type, when its definition does not use the name (Statics' let_binding).
   A path is such a use wherever it is written: here `m.T`, where m is the
   function itself, is marked, and where m is the module outside a let that
   is not recursive, it is not. */
let wants_module: Language.Mark.t => bool =
  fun
  | TypWantModule({ name: "m", _ }) => true
  | _ => false;

let test_paths_in_a_function_at_its_own_name =
  expressions_holding("m.T")
  |> List.map(~f=((place, e)) =>
       has_mark_test(
         "A path at the function it is in is marked: " ++ place,
         "let m = fun (x : Int) -> " ++ e ++ " in 0",
         wants_module,
       )
     );

/* A proof type is resolved where it is written, before statics reads the
   expression in it. A module bound in that expression is the root of the paths
   in its scope there, and not an outer one of its name. */
let test_paths_in_a_proof_type =
  [
    ("let", t => "let m = { type T = " ++ t ++ " } in (1 : m.T)"),
    ("module", t => "module m = { type T = " ++ t ++ " } in (1 : m.T)"),
    ("fun", t => "(fun (m : { type T = " ++ t ++ " }) -> (1 : m.T))(?)"),
    (
      "the sugar for functions",
      t => "let f(m : { type T = " ++ t ++ " }) : m.T = 1 in f(?)",
    ),
    ("case", t => "case ? | (m : { type T = " ++ t ++ " }) => (1 : m.T) end"),
    (
      "let in a module",
      t => "{ let m = { type T = " ++ t ++ " }; let x : m.T = 1 }.x",
    ),
    (
      "module in a module",
      t => "{ module m = { type T = " ++ t ++ " }; let x : m.T = 1 }.x",
    ),
  ]
  |> List.concat_map(~f=((binder, e)) => {
       let in_proof = (~outer, ~inner) =>
         "let m = { type T = "
         ++ outer
         ++ " } in fun (p : proof_of ("
         ++ e(inner)
         ++ "; true) end) -> p";
       [
         reports_errors(
           0,
           "A proof type's path reads the module bound inside it by " ++ binder,
           in_proof(~outer="Bool", ~inner="Int"),
         ),
         reports_errors(
           1,
           "and not the outer one: " ++ binder,
           in_proof(~outer="Int", ~inner="Bool"),
         ),
       ];
     })
  |> List.append([
       reports_errors(
         1,
         "A recursive function's name in a proof type is not an outer module",
         "let f = { type T = Int } in fun (p : proof_of (let f = fun x -> (1 : f.T) in true) end) -> p",
       ),
       reports_errors(
         1,
         "nor is one of two such functions",
         "let f = { type T = Int } in fun (p : proof_of (let (f, g) = (fun x -> (1 : f.T), fun x -> 1) in true) end) -> p",
       ),
     ]);

let test_paths_in_a_function_at_an_outer_module =
  expressions_holding("m.T")
  |> List.map(~f=((place, e)) => {
       let name =
         "A path at the module a value shadows outside is not marked: "
         ++ place;
       Alcotest.test_case(name, `Quick, () =>
         Alcotest.(check(bool))(
           name,
           false,
           List.exists(
             ~f=wants_module,
             marks_of(
               "let m = { type T = Int } in let m : Int = fun (x : Int) -> "
               ++ e
               ++ " in 0",
             ),
           ),
         )
       );
     });

/* The names the body of the function [source] uses, from its co-context. */
let used_in_body = (source): list(string) => {
  let e = parse_exp(source);
  switch (e.term) {
  | Fun(_, body, _, _) =>
    switch (Language.Id.Map.find(statics(e), Language.Exp.rep_id(body))) {
    | Some(InfoExp({ co_ctx, _ })) =>
      co_ctx
      |> List.map(~f=fst)
      |> List.dedup_and_sort(~compare=String.compare)
    | _ => Alcotest.fail("no expression info for the body of " ++ source)
    }
  | _ => Alcotest.fail("not a function: " ++ source)
  };
};

let test_paths_at_a_parameter_are_not_free =
  Alcotest.test_case(
    "A path at a module bound in the expression uses nothing outside it",
    `Quick,
    () => {
      let check = (e, expected) => {
        let source = "fun m -> " ++ e;
        Alcotest.(check(list(string)))(
          source,
          expected,
          used_in_body(source),
        );
      };
      check("fun (y : m.T) -> 0", ["m"]);
      check("fun m -> fun (y : m.T) -> 0", []);
      check("fun (y : { let z : m.T }) -> 0", ["m"]);
      check(
        "fun (y : { module m : { type T = Int }; let z : m.T }) -> 0",
        [],
      );
      check("fun (y : +A(m.T)) -> 0", ["m"]);
      check("type m = (T = Int) in fun (y : m..T) -> 0", []);
    },
  );

/* Go to definition on a path's root (`N` in `N.T`) finds the module it
   names, a value, as statics reads the root. */
let path_root_binding_site = (program: string, root: string): option(string) => {
  let map = statics(parse_exp(program));
  let root_infos =
    Language.Id.Map.fold(
      map, ~init=[], ~f=(~key as _, ~data as info: Language.Info.t, acc) =>
      switch (info) {
      | InfoTyp({
          user_term: { term: Var(x), _ },
          expects: ProjectionExpected,
          _,
        })
          when String.equal(Language.TyVar.written(x), root) => [
          info,
          ...acc,
        ]
      | _ => acc
      }
    );
  switch (root_infos) {
  | [info] =>
    Language.Info.get_binding_site(info)
    |> Option.bind(~f=id => Language.Statics.Map.lookup_pat(id, map))
    |> Option.bind(~f=(p: Language.Info.pat) =>
         switch (p.user_term.term) {
         | Var(x)
         | Constructor(x, _) => Some(x)
         | _ => None
         }
       )
  | _ => Alcotest.fail("expected one root " ++ root)
  };
};

let test_path_root_goes_to_its_module =
  Alcotest.test_case(
    "Go to definition on a path's root finds its module", `Quick, () =>
    Alcotest.(check(option(string)))(
      "the binding site is the pattern binding `N`",
      path_root_binding_site(
        {|module M = {type T = Bool} in module N = M in (true : N.T)|},
        "N",
      ),
      Some("N"),
    )
  );

/* A member read through a module variable's path is rooted at the
   variable's binding: here a parameter renamed apart from an outer module
   of its name, whose x would be a Bool. */
let test_member_path_of_shadowing_parameter =
  fully_consistent_typecheck(
    "A member's path roots at the parameter, not the outer module of its name",
    {|module s = { type T = Bool; let x : T = true } in
let g = fun (s : { type T = Int; let x : T }) -> (s.x : Int) in
"ok"|},
    Some(string()),
  );

let test_unknown_typed_root_is_not_an_error =
  no_marks_test(
    "A root of unknown type may be a module: its type path is not an error",
    {|let n : ? = 1 in let y : n.T = 2 in y|},
  );

/* A type path binds tighter than `->` and `,`, so a function between
   module types needs no parentheses (#2493/F51). */
let test_type_paths_in_function_type =
  no_marks_test(
    "A function type between type paths needs no parentheses",
    {|let a = { type T = Int } in let f : a.T -> a.T = fun x -> x in f(1)|},
  );

let test_type_paths_in_tuple_type =
  no_marks_test(
    "A tuple of type paths, and a path through a sub-module, need no parentheses",
    {|let a = { type T = Int; module b = { type U = Int } } in let f : (a.T, a.b.U) -> a.b.U = fun (x, y) -> y in f(1, 2)|},
  );

let test_signature_literal_in_use_path =
  no_marks_test(
    "A signature literal's type member names a `use` mode",
    {|use {type T = Int}..T in 1|},
  );

/* ===== HOLE BINDERS ===== */

/* A hole among the items could still become the members the signature
   declares and the module lacks, so they are assumed rather than reported;
   a wildcard binds nothing and assumes nothing. */
let test_holes_assume_missing_members =
  Alcotest.test_case(
    "A hole binder or item stands in for the missing members", `Quick, () =>
    List.iter(
      ~f=source => check_fully_consistent(source, Some(int())),
      [
        {|module M : { let x : Int; let y : Int } = { let x = 1; let ? = 2 } in M.y|},
        {|module M : { let x : Int; let y : Int } = { let x = 1; ? } in M.y|},
        {|module M : { let x : Int; let y : Int } = { let (x, ?) = (1, 2) } in M.y|},
        {|module M : { type T = Int; let x : Int } = { let x = 1; ? } in let y : M.T = 3 in y + 1|},
        {|module M : { let x : Int; module P : { let y : Int } } = { let x = 1; module ? = { let y = 2 } } in M.x|},
      ],
    )
  );

let test_hole_binder_namespace =
  Alcotest.test_case(
    "A hole for a name covers only missing members of its kind",
    `Quick,
    () => {
      List.iter(
        [
          ("x", {|let m : { let x : Int } = { type ? = Int } in m.x|}),
          ("T", {|let m : { type T = Int } = { let ? = 1 } in m|}),
          (
            "x",
            {|let m : { let x : Int; type T = Int } = { type (?) = Int } in m|},
          ),
          (
            "T",
            {|let m : { let x : Int; type T = Int } = { let (a, ?) = (1, 2) } in m|},
          ),
          ("T", {|let m : { type T = Int } = { module ? = {} } in m|}),
          ("P", {|module M : { module P : {} } = { type ? = Int } in M|}),
        ],
        ~f=((name, program)) =>
        Alcotest.check(
          Alcotest.bool,
          program,
          true,
          switch (marks_of(program)) {
          | [ModuleMissingMembers([missing])] => String.equal(name, missing)
          | _ => false
          },
        )
      );
      List.iter(
        [
          {|let m : { type T = Int; let x : Int } = { type ? = Int; let ? = 1 } in m|},
          {|let m : { type T = Int; let x : Int } = { ? } in m|},
        ],
        ~f=program =>
        Alcotest.check(
          Alcotest.int,
          program,
          0,
          List.length(marks_of(program)),
        )
      );
    },
  );

/* The mirror of a hole binder: a hole item in the signature may declare
   the members the module adds. */
let test_signature_hole_declares_extra_members =
  no_marks_test(
    "A hole item in the signature stands in for the module's extra members",
    {|let m : { let x : Int; ? } = { let x = 1; let y = 2 } in m|},
  );

/* Such an entry is an error, and its type is read like any other in the sum. */
let test_type_member_in_an_entry_that_is_no_constructor =
  Alcotest.test_case(
    "A type member, in a sum's entry that is no constructor, is what it stands for",
    `Quick,
    () =>
    List.iter(
      ~f=
        source => {
          let exp = parse_exp(source);
          Alcotest.check(
            Alcotest.option(testable_typ),
            source,
            Some(parse_typ("+ [Int] + B")),
            synthesized_type(~normalize=true, statics(exp), exp),
          );
        },
      [
        {|let m : { type T = Int; let a : + [T] + B } = { type T = Int; let a : + [T] + B = B } in m.a|},
        {|module M = { type T = Int; let a : + [T] + B = B } in M.a|},
        {|module M = { type T = Int } in let b : + [M.T] + B = B in b|},
      ],
    )
  );

let test_signature_hole_member_is_unknown =
  Alcotest.test_case(
    "A member a hole item in the signature could declare is unknown",
    `Quick,
    () =>
    List.iter(
      ~f=((source, ty)) => check_fully_consistent(source, Some(ty)),
      [
        (
          {|let m : { let x : Int; ? } = { let x = 1; let y = 2 } in m.y + 1|},
          int(),
        ),
        (
          {|let m : { let x : Int; ? } = { let x = 1; let y = 2 } in m.y && true|},
          bool(),
        ),
      ],
    )
  );

let test_signature_hole_type_member_in_path =
  no_marks_test(
    "A hole item in the signature stands in for a type member a path names",
    {|let f = fun (m : { let x : Int; ? }) -> fun (y : m.T) -> y in f|},
  );

let test_hole_signature_declares_type_member =
  no_marks_test(
    "A signature of only a hole stands in for a type member a path names",
    {|fun (m : { ? }) -> (1 : m.T)|},
  );

let test_hole_signature_declares_module_members =
  no_marks_test(
    "A signature of only a hole stands in for the module's members",
    {|let m : { ? } = { let x = 1 } in m|},
  );

/* A signature hole can supply the members the expected type declares. */
let test_type_member_with_hole_is_consistent =
  no_marks_test(
    "A type member defined with a hole item is consistent with its signature",
    {|let m : { type S = { let x : Int; let y : Int } } = { type S = { let x : Int; ? } } in m|},
  );

/* Reading what the signature has of the missing member comes to an end. */
let test_error_missing_member_of_recursive_signature =
  Alcotest.test_case(
    "A missing member of a recursive signature is the only error", `Quick, () =>
    List.iter(
      ~f=
        ((src, name)) =>
          switch (marks_of(src)) {
          | [ModuleMissingMembers([missing])] =>
            Alcotest.(check(string, src, name, missing))
          /* Any other marks, or none. */
          | marks =>
            Alcotest.fail(
              src
              ++ ": "
              ++ String.concat(
                   ~sep="; ",
                   List.map(marks, ~f=Language.Mark.show),
                 ),
            )
          },
      [
        (
          {|type A = { let x : A } in module M : { let x : A } = {} in M|},
          "x",
        ),
        ({|type A = { let x : A } in module M : A = {} in M|}, "x"),
        (
          {|type A = { type T = Int; module Inner : A } in module M : A = { type T = Int } in M|},
          "Inner",
        ),
      ],
    )
  );

let test_error_wildcard_binder_does_not_assume =
  has_mark_test(
    "A wildcard binder does not stand in for missing members",
    {|module M : { let x : Int; let y : Int } = { let x = 1; let _ = 2 } in M|},
    fun
    | Language.Mark.ModuleMissingMembers(["y"]) => true
    | _ => false,
  );

let test_error_non_binder_holes_do_not_assume =
  Alcotest.test_case(
    "Holes in a definition or an annotation do not stand in for members",
    `Quick,
    () => {
      let missing_y = src =>
        List.exists(
          ~f=
            fun
            | Language.Mark.ModuleMissingMembers(["y"]) => true
            | _ => false,
          marks_of(src),
        );
      Alcotest.(check(bool))(
        "definition hole",
        true,
        missing_y(
          {|module M : { let x : Int; let y : Int } = { let x = ? } in M|},
        ),
      );
      Alcotest.(check(bool))(
        "annotation hole",
        true,
        missing_y(
          {|module M : { let x : Int; let y : Int } = { let x : ? = 1 } in M|},
        ),
      );
    },
  );

let test_error_shorthand_parameter_hole_does_not_assume =
  has_mark_test(
    "A hole parameter of the function shorthand does not stand in for members",
    {|module M : { let x : Int; let f : Int -> Int } = { let f(?) = 1 } in M.x|},
    fun
    | Language.Mark.ModuleMissingMembers(["x"]) => true
    | _ => false,
  );

/* ===== NESTED EXPECTATIONS ===== */

/* The signature's expectations reach sub-modules and the variables inside
   destructuring patterns, so a problem is reported where it is. */
let is_atom_vs = (ana_cls, syn_cls, m: Language.Mark.t) =>
  switch (m) {
  | ExpectationMismatch({ ana, syn, _ }) =>
    switch (Language.Typ.term_of(ana), Language.Typ.term_of(syn)) {
    | (Atom(a), Atom(s)) =>
      Language.Atom.equal_cls(a, ana_cls)
      && Language.Atom.equal_cls(s, syn_cls)
    | _ => false
    }
  | _ => false
  };
let is_int_vs = is_atom_vs(Int);

let test_nested_missing_member_localized =
  single_mark_test(
    "A sub-module lacking a member is reported once, inside it",
    {|module M : { module Inner : { let x : Int; let y : Int } } = { module Inner = { let x = 1 } } in M|},
    fun
    | Language.Mark.ModuleMissingMembers(["y"]) => true
    | _ => false,
  );

let test_nested_type_member_mismatch_localized =
  single_mark_test(
    "A sub-module's differing type member is reported once, on its item",
    {|module M : { module Inner : { type T = Int } } = { module Inner = { type T = Bool } } in M|},
    fun
    | Language.Mark.ModuleTypeMemberMismatch({ name: "T", _ }) => true
    | _ => false,
  );

let test_nested_definition_mismatch_localized =
  single_mark_test(
    "A sub-module's wrong definition is reported once, on the definition",
    {|module M : { module Inner : { let x : Int } } = { module Inner = { let x = true } } in M|},
    is_int_vs(Bool),
  );

let test_nested_user_annotation_kept =
  Alcotest.test_case(
    "A sub-module's own annotation is kept: its definition is checked against it",
    `Quick,
    () => {
      /* Inner's own annotation disagrees with the outer expectation. Were it
         replaced by the expectation, `true` would be marked against Int. */
      let marks =
        marks_of(
          {|module M : { module Inner : { let x : Int } } = { module Inner : { let x : Bool } = { let x = true } } in M|},
        );
      Alcotest.(check(bool))(
        "the disagreement is marked",
        false,
        List.is_empty(marks),
      );
      Alcotest.(check(bool))(
        "the definition is not marked against Int",
        false,
        List.exists(~f=is_int_vs(Bool), marks),
      );
    },
  );

let test_error_nested_module_sealed =
  inconsistent_typecheck(
    "A sub-module is sealed by the outer signature",
    {|module M : { module Inner : { let x : Int } } = { module Inner = { let x = 1; let y = 2 } } in M.Inner.y|},
  );

/* The tuple literal is also marked: #2561. */
let component_mismatch_test = (name, source, syn_cls) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      Alcotest.(check(bool))(
        "component marked",
        true,
        List.exists(~f=is_int_vs(syn_cls), marks_of(source)),
      );
      Alcotest.(check(bool))(
        "module unmarked",
        true,
        List.is_empty(marks_at(source, is_module)),
      );
    },
  );

let test_tuple_binder_mismatch_localized =
  component_mismatch_test(
    "A destructured member with the wrong type is reported on the component",
    {|module M : { let a : Int; let b : Int } = { let (a, b) = (1, "s") } in M|},
    String,
  );

let test_tuple_binder_ok =
  fully_consistent_typecheck(
    "A destructured definition matching its signature",
    {|module M : { let a : Int; let b : Int } = { let (a, b) = (1, 2) } in M.a + M.b|},
    Some(int()),
  );

let test_labeled_tuple_binder_ok =
  fully_consistent_typecheck(
    "A labeled destructured definition matching its signature",
    {|module M : { let a : Int; let b : Int } = { let (x=a, y=b) = (x=1, y=2) } in M.a + M.b|},
    Some(int()),
  );

let test_nested_tuple_binder_mismatch_localized =
  component_mismatch_test(
    "A nested destructured member with the wrong type is reported on the component",
    {|module M : { let a : Int; let b : Int; let c : Int } = { let ((a, b), c) = ((1, 2), "s") } in M|},
    String,
  );

/* A cons pattern is also inexhaustive, as at top level. */
let test_cons_binder_mismatch_localized =
  component_mismatch_test(
    "A cons-destructured member with the wrong type is reported on the element",
    {|module M : { let h : Int; let t : [Int] } = { let h :: t = ["s"] } in M|},
    String,
  );

/* Expectations on one component that cannot be met together still
   apply to its names separately. */
let test_list_binder_every_component_checked =
  inconsistent_typecheck(
    "A list-destructured member the signature types differently is reported",
    {|module M : { let a : Int; let b : Bool } = { let [a, b] = [1, 2] } in M.b|},
  );

let test_cons_binder_tail_checked =
  inconsistent_typecheck(
    "A cons-destructured tail the signature types differently is reported",
    {|module M : { let a : Int; let rest : [Bool] } = { let a :: rest = [1, 2] } in M|},
  );

let is_item: Language.Info.t => bool =
  fun
  | InfoMod(_) => true
  | _ => false;

let test_refutable_item_pattern_reported_on_item =
  Alcotest.test_case(
    "A refutable item pattern is reported on the item",
    `Quick,
    () => {
      let src = {|{ let 1 = 2; let y = 3 }|};
      Alcotest.(check(int))("one mark", 1, List.length(marks_of(src)));
      Alcotest.(check(bool))(
        "inexhaustive, on the item",
        true,
        List.exists(
          ~f=
            fun
            | Language.Mark.InexhaustiveMatch(_) => true
            | _ => false,
          marks_at(src, is_item),
        ),
      );
    },
  );

let test_bare_item_parent_is_the_module =
  Alcotest.test_case(
    "A bare expression item's parent is the module",
    `Quick,
    () => {
      let exp = parse_exp({|{ let y = 1; y + 1 }|});
      let s = statics(exp);
      let parent_of_sum =
        Language.Id.Map.to_alist(s)
        |> List.find_map(~f=((id, info: Language.Info.t)) =>
             switch (info) {
             | InfoExp({ user_term: { term: BinOp(_), _ }, _ }) =>
               Some(Language.Statics.Map.parent_term_of(s, id))
             | _ => None
             }
           );
      Alcotest.(check(bool))(
        "the module",
        true,
        switch (parent_of_sum) {
        | Some(Some(Exp({ term: Module(_), _ }))) => true
        | _ => false
        },
      );
    },
  );

let test_bare_item_in_a_hole_is_its_expression =
  Alcotest.test_case(
    "A bare expression item in a hole keeps its expression's info",
    `Quick,
    () => {
      let e = parse_exp({|1 + true|});
      let s =
        statics(
          Language.Exp.fresh(MultiHole([Mod(Language.Mod.of_exp(e))])),
        );
      Alcotest.(check(bool))(
        "an expression info at the expression's id",
        true,
        switch (Language.Id.Map.find(s, Language.Exp.rep_id(e))) {
        | Some(InfoExp(_)) => true
        | _ => false
        },
      );
    },
  );

let test_probed_module_hole =
  Alcotest.test_case(
    "a module hole keeps the probes of its expressions",
    `Quick,
    () => {
      open Language;
      let e = parse_exp("1 + 2");
      let exp = Exp.fresh(Module([Mod.fresh(MultiHole([Exp(e)]))]));
      let (infos, _) =
        Statics.mk(
          ~probe_ids=Id.Map.singleton(Exp.rep_id(e), ()),
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          exp,
        );
      switch (Id.Map.find_exn(infos, Exp.rep_id(exp))) {
      | InfoExp(info) =>
        Alcotest.(check(bool))(
          "probe retained",
          false,
          SubexpProbeTargets.equal(
            info.probe_targets,
            SubexpProbeTargets.empty,
          ),
        )
      | _ => Alcotest.fail("expected a module expression")
      };
    },
  );

let test_item_scope_references_are_variables =
  Alcotest.test_case(
    "A module item's scope co-context holds only variable references",
    `Quick,
    () => {
      let s = statics(parse_exp({|{ let x = 1; let y = x }|}));
      let is_var_ref = (entry: Language.CoCtx.entry) =>
        switch (Language.Id.Map.find(s, entry.id)) {
        | Some(InfoExp({ user_term: { term: Var(_), _ }, _ })) => true
        | _ => false
        };
      let refs =
        Language.Id.Map.to_alist(s)
        |> List.concat_map(~f=((_, info: Language.Info.t)) =>
             switch (info) {
             | InfoMod({ scope_co_ctx, _ }) =>
               List.concat_map(~f=snd, scope_co_ctx)
             | _ => []
             }
           );
      Alcotest.(check(bool))("some reference", false, List.is_empty(refs));
      Alcotest.(check(bool))(
        "every reference is a variable",
        true,
        List.for_all(~f=is_var_ref, refs),
      );
    },
  );

let test_type_member_compared_outside_the_body =
  has_mark_test(
    "A type member is compared against the signature's definition read outside the body",
    {|type A = Int in module M : { type T = A } = { type A = Bool; type T = A } in M|},
    fun
    | Language.Mark.ModuleTypeMemberMismatch({ name: "T", _ }) => true
    | _ => false,
  );

/* ===== WELL-TYPED MODULE TESTS ===== */

/* Test empty module */
let test_empty_module =
  fully_consistent_typecheck("Empty module", {|{}|}, Some(sig_([])));

/* Test single binding module */
let test_single_binding =
  fully_consistent_typecheck(
    "Single let binding",
    {|{ let x = 1 }|},
    Some(sig_([val_("x", int())])),
  );

/* Test multiple bindings */
let test_multiple_bindings =
  fully_consistent_typecheck(
    "Multiple let bindings",
    {|{ let x = 1; let y = "hello" }|},
    Some(sig_([val_("x", int()), val_("y", string())])),
  );

/* Test shadowing - only last binding should be exported */
let test_shadowing =
  fully_consistent_typecheck(
    "Shadowed binding exports last value",
    {|{ let x = 1; let x = "hello" }|},
    Some(sig_([val_("x", string())])),
  );

/* The signature exports each name once, from its last binding.
   Even in a duplicate pattern the value comes from the last occurrence. */
let last_bindings = {
  /* Draw each item with the type of every binding, including occurrences
     of the same name with different types. */
  let integer = int();
  let boolean = bool();
  let arg = unknown(Internal);
  let fn = arrow(arg, integer);
  let nested = sig_([val_("a", integer)]);
  let item =
    QCheck.Gen.(
      let name = oneof_list(Test_Statics_TypeEquality.labels);
      let single = (ty, text) => map(x => (text(x), [(x, ty)]), name);
      oneof([
        map(
          ((x, y)) =>
            (
              Printf.sprintf("let (%s: Int, %s: Bool) = (1, true)", x, y),
              String.equal(x, y)
                ? [(x, boolean)] : [(x, integer), (y, boolean)],
            ),
          pair(name, name),
        ),
        single(nested, x => "module " ++ x ++ " = { let a = 1 }"),
        single(fn, f => "let " ++ f ++ "(a) = a + 1"),
        single(arrow(arg, fn), f =>
          Printf.sprintf("let %s(a)(%s) = %s + 1", f, f, f)
        ),
        /* The head of an application pattern binds nothing. */
        single(integer, x => Printf.sprintf("let (%s(%s: Int)) = 1", x, x)),
      ])
    );
  let program = items =>
    "{ " ++ String.concat(~sep="; ", List.map(items, ~f=fst)) ++ " }";
  QuickAndSlow.law(
    ~quick=24,
    ~count=100,
    "exports keep their types and order until a later item shadows them",
    QCheck.make(~print=program, QCheck.Gen.(list_size(1 -- 5, item))),
    items => {
      let bindings = List.map(items, ~f=snd);
      let expected =
        List.concat_mapi(
          bindings,
          ~f=(i, fields) => {
            let later = List.concat(List.drop(bindings, i + 1));
            List.filter(fields, ~f=((name, _)) =>
              !List.Assoc.mem(later, name, ~equal=String.equal)
            );
          },
        );
      let expected =
        expected_typ(
          sig_(
            List.map(expected, ~f=((name, ty: Language.Typ.t)) =>
              switch (ty.term) {
              | Sig(_) => mod_(name, ty)
              | _ => val_(name, ty)
              }
            ),
          ),
        );
      switch (type_of(parse_exp(program(items)))) {
      | Some(actual) when typ_equal(expected, actual) => true
      | (Some(_) | None) as actual =>
        QCheck.Test.fail_report(
          "expected "
          ++ Language.Typ.pretty_print(expected)
          ++ ", got "
          ++ Option.value_map(
               actual,
               ~default="no type",
               ~f=Language.Typ.pretty_print,
             ),
        )
      };
    },
  );
};

/* Test type alias in module: the member keeps referring to the exported
   type member, which the signature binds. */
let test_type_alias =
  fully_consistent_typecheck(
    "Type alias in module: a later member names the type member",
    {|{ type T = Int; let x = 1 : T }|},
    Some(sig_([type_("T", int()), val_("x", var("T"))])),
  );

/* Test bare expression in module */
let test_bare_expression =
  fully_consistent_typecheck(
    "Bare expression in module",
    {|{ 1 + 1; let x = 2 }|},
    Some(sig_([val_("x", int())])),
  );

/* Test accessing module binding */
let test_module_access =
  fully_consistent_typecheck(
    "Access module binding",
    {|{ let x = 1 }.x|},
    Some(int()),
  );

/* Test module as let binding definition */
let test_module_in_let_def =
  fully_consistent_typecheck(
    "Module as let definition",
    {|let m = { let y = 1 } in m|},
    Some(sig_([val_("y", int())])),
  );

/* Test module with two bindings in let */
let test_module_two_bindings_in_let =
  fully_consistent_typecheck(
    "Module with two bindings as let def",
    {|let m = { let x = 1; let y = 2 } in m|},
    Some(sig_([val_("x", int()), val_("y", int())])),
  );

/* Labeled tuples are unaffected by modules */
let test_expansion_directly =
  fully_consistent_typecheck(
    "Labeled tuple built from a let",
    {|let y = 1 in (y=y)|},
    Some(prod_entries([labeled("y", int())])),
  );

let test_expansion_in_let =
  fully_consistent_typecheck(
    "Labeled tuple built from a let, bound",
    {|let m = (let y = 1 in (y=y)) in m|},
    Some(prod_entries([labeled("y", int())])),
  );

/* Test nested module */
let test_nested_module =
  fully_consistent_typecheck(
    "Nested modules",
    {|{ let m = { let y = 1 } }|},
    Some(sig_([val_("m", sig_([val_("y", int())]))])),
  );

/* Test module with complex expression */
let test_module_complex_expression =
  fully_consistent_typecheck(
    "Module with complex expression",
    {|{ let f = fun x : Int -> x + 1; let result = f(10) }|},
    Some(sig_([val_("f", arrow(int(), int())), val_("result", int())])),
  );

let test_bound_module_member_access =
  fully_consistent_typecheck(
    "Member access on a bound module",
    {|let point = { let x = 1; let y = 2 } in point.x + point.y|},
    Some(int()),
  );

/* Test nested field access */
let test_nested_field_access =
  fully_consistent_typecheck(
    "Nested module field access",
    {|let m = { let inner = { let x = 1 } } in m.inner.x|},
    Some(int()),
  );

/* Test module with boolean binding */
let test_module_bool =
  fully_consistent_typecheck(
    "Module with boolean binding",
    {|{ let flag = true }|},
    Some(sig_([val_("flag", bool())])),
  );

/* Test module with float binding */
let test_module_float =
  fully_consistent_typecheck(
    "Module with float binding",
    {|{ let pi = 3.14 }|},
    Some(sig_([val_("pi", float())])),
  );

/* Test module with list binding */
let test_module_list =
  fully_consistent_typecheck(
    "Module with list binding",
    {|{ let xs = [1, 2, 3] }|},
    Some(sig_([val_("xs", list(int()))])),
  );

/* Test module with tuple binding: the member's type stays a tuple */
let test_module_tuple =
  fully_consistent_typecheck(
    "Module with tuple binding",
    {|{ let pair = (1, true) }|},
    Some(sig_([val_("pair", prod([int(), bool()]))])),
  );

/* Test sequential binding reference */
let test_sequential_binding_ref =
  fully_consistent_typecheck(
    "Later bindings can reference earlier ones",
    {|{ let x = 1; let y = x + 1 }|},
    Some(sig_([val_("x", int()), val_("y", int())])),
  );

/* ===== SIGNATURE SYNTHESIS ===== */

let test_interleaved_members =
  fully_consistent_typecheck(
    "Interleaved members in source order",
    {|{ let x = 1; type T = Bool; let y = true }|},
    Some(sig_([val_("x", int()), type_("T", bool()), val_("y", bool())])),
  );

let test_type_only_module =
  fully_consistent_typecheck(
    "Type-only module is a signature",
    {|{ type T = Int }|},
    Some(sig_([type_("T", int())])),
  );

/* A shadowed type member is not exported; its uses are inlined. */
let test_shadowed_type_member =
  fully_consistent_typecheck(
    "A member before a shadowed type member's last declaration has it inlined",
    {|{ type T = Int; let x : T = 1; type T = Bool; let y : T = true }|},
    Some(
      sig_([val_("x", int()), type_("T", bool()), val_("y", var("T"))]),
    ),
  );

let test_nested_type_member_through_variable =
  fully_consistent_typecheck(
    "Nested module type members through variable",
    {|module M = { module P = { type S = Int } } in M|},
    Some(sig_([mod_("P", sig_([type_("S", int())]))])),
  );

let test_sig_alias_stays_sig =
  fully_consistent_typecheck(
    "Signature alias stays a signature",
    {|type MT = { let x : Int } in let m : MT = { let x = 4 } in m.x|},
    Some(int()),
  );

/* A binder takes its annotation as written; the unannotated member is `?`. */
let test_unannotated_sig_member =
  fully_consistent_typecheck(
    "Unannotated signature member accepts any definition",
    {|let m : { let x } = { let x = 1 } in m|},
    Some(sig_([Sig.sig_let(Pat.var("x"))])),
  );

let test_dot_on_sig_with_type_member =
  fully_consistent_typecheck(
    "Member access substitutes the module's manifest type member",
    {|let m = { type T = Int; let x : T = 1 } in m.x + 1|},
    Some(int()),
  );

/* Module items report the member they declare, not the rest of the body. */
let test_item_types =
  Alcotest.test_case(
    "Module items are typed as their member",
    `Quick,
    () => {
      let exp =
        parse_exp(
          {|{ module Db = { type Id = Int }; let x = 1; type T = Bool }|},
        );
      let s = statics(exp);
      let item_types =
        switch (exp.term) {
        | Module(items) =>
          List.map(
            ~f=
              (item: Language.Mod.t) =>
                Language.Statics.Map.ty_of(Language.Mod.rep_id(item), s),
            items,
          )
        | _ => []
        };
      Alcotest.check(
        Alcotest.list(Alcotest.option(testable_typ)),
        "item types",
        [
          Some(expected_typ(sig_([type_("Id", int())]))),
          Some(int()),
          Some(bool()),
        ],
        item_types,
      );
    },
  );

/* An item's info is a module item's, classified as the item it is. */
let test_item_infos_are_module_items =
  Alcotest.test_case(
    "Module items have module item infos",
    `Quick,
    () => {
      let exp = parse_exp({|{ let x = 1; type T = Bool }|});
      let s = statics(exp);
      let classes =
        switch (exp.term) {
        | Module(items) =>
          List.filter_map(
            ~f=
              (item: Language.Mod.t) =>
                switch (Language.Id.Map.find(s, Language.Mod.rep_id(item))) {
                | Some(InfoMod({ cls, _ })) => Some(cls)
                | _ => None
                },
            items,
          )
        | _ => []
        };
      Alcotest.(check(bool))(
        "a let item and a type item",
        true,
        switch (classes) {
        | [Mod(ModLet), Mod(ModType)] => true
        | _ => false
        },
      );
    },
  );

/* ===== SIGNATURE ANNOTATION TESTS (well-typed) ===== */

/* Empty module with matching empty sig annotation */
let test_empty_sig_annotation =
  fully_consistent_typecheck(
    "Empty module with empty sig annotation",
    {|let s1 : {} = {} in s1|},
    Some(sig_([])),
  );

/* Module with matching sig annotation */
let test_matching_sig_annotation =
  fully_consistent_typecheck(
    "Module with matching sig annotation",
    {|let s1 : { let x : Int } = { let x = 42 } in s1|},
    Some(sig_([val_("x", int())])),
  );

/* Multi-member matching sig annotation */
let test_matching_sig_multi =
  fully_consistent_typecheck(
    "Module with multi-member matching sig annotation",
    {|let m : { let x : Int; let y : Bool } = { let x = 1; let y = true } in m|},
    Some(sig_([val_("x", int()), val_("y", bool())])),
  );

/* A manifest type member in the signature is checked and substituted into
   the expected member types; the binder keeps the annotation as written. */
let test_sig_type_member_matches =
  fully_consistent_typecheck(
    "Signature manifest type member matches the module's",
    {|let m : { type T = Int; let x : T } = { type T = Int; let x = 1 } in m|},
    Some(sig_([type_("T", int()), val_("x", var("T"))])),
  );

/* Sec 13c: A signature as a type argument stands for what it does as an
   annotation, so a module ascribed it is an argument of that type */
let test_sig_type_argument =
  fully_consistent_typecheck(
    "Signature as a type argument matches it as an annotation",
    {|let f = typfun A -> fun x : A -> x in
let m : { let y : Int } = { let y = 1 } in
f@<{ let y : Int }>(m)|},
    Some(sig_([val_("y", int())])),
  );

/* Where the module's own definition of a type member is not yet in scope,
   its value members expect the signature's definition. */
let test_sig_type_member_defined_later =
  no_marks_test(
    "Value member before the type member its declared type names",
    {|let m : { type T = Int; let x : T } = { let x = 1; type T = Int } in m|},
  );

let test_sig_type_member_defined_later_mismatch =
  single_mark_test(
    "Value member before its type member is checked against the definition",
    {|let m : { type T = Int; let x : T } = { let x = true; type T = Int } in m|},
    is_int_vs(Bool),
  );

let test_sig_type_member_redefined_later =
  no_marks_test(
    "Value member between two definitions of its type member",
    {|let m : { type T = Int; let x : T } = { type T = Bool; let x = 1; type T = Int } in m|},
  );

/* A capitalized sub-module is declared with `module M : S` in a signature */
let test_sig_module_member =
  fully_consistent_typecheck(
    "Sub-module declared in a signature",
    {|module M : { module Inner : { let x : Int }; let y : Int } = { module Inner = { let x = 1 }; let y = 2 } in M.Inner.x + M.y|},
    Some(int()),
  );

let test_sig_module_member_binder_type =
  fully_consistent_typecheck(
    "Sub-module signature member is kept as written on the binder",
    {|module M : { module Inner : { let x : Int } } = { module Inner = { let x = 1 } } in M|},
    Some(sig_([mod_("Inner", sig_([val_("x", int())]))])),
  );

let test_sig_lowercase_nested =
  fully_consistent_typecheck(
    "Lowercase sub-module declared with let in a signature",
    {|let m : { let inner : { let x : Int } } = { let inner = { let x = 1 } } in m.inner.x|},
    Some(int()),
  );

/* ===== SIGNATURE MISMATCH MARKS ===== */

let test_missing_member_mark =
  has_mark_test(
    "Missing member is reported as a missing member",
    {|let m : { let x : Int; let y : Bool } = { let x = 1 } in m|},
    fun
    | Language.Mark.ModuleMissingMembers(["y"]) => true
    | _ => false,
  );

/* A member whose pattern takes no type from the signature, like a
   constructor pattern's, is checked only by the module as a whole: its
   mismatch is reported there beside any missing members. */
let mismatch_beside_test = (name, source, other: Language.Mark.t => bool) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let marks = marks_of(source);
      Alcotest.(check(bool))(
        "other mark",
        true,
        List.exists(~f=other, marks),
      );
      Alcotest.(check(bool))(
        "mismatch mark",
        true,
        List.exists(
          ~f=
            fun
            | Language.Mark.ExpectationMismatch(_) => true
            | _ => false,
          marks,
        ),
      );
    },
  );

let test_unchecked_member_mismatch_beside_extra =
  has_mark_test(
    "A constructor-pattern member that does not fit is reported though an extra member is left out",
    {|type T = + A(Int) in let m : { let x : Bool } = { let A(x) = A(1); let z = 2 } in m.x && true|},
    fun
    | Language.Mark.ExpectationMismatch(_) => true
    | _ => false,
  );

let test_unchecked_member_mismatch_beside_missing =
  mismatch_beside_test(
    "A constructor-pattern member that does not fit is reported beside a missing member",
    {|type T = + A(Int) in let m : { let x : Bool; let y : Int } = { let A(x) = A(1) } in m.x && true|},
    fun
    | Language.Mark.ModuleMissingMembers(["y"]) => true
    | _ => false,
  );

let test_conflicting_list_member_mismatch_beside_extra =
  has_mark_test(
    "A list-pattern member the signature types differently is reported though an extra member is left out",
    {|let m : { let a : Int; let b : Bool } = { let [a, b] = [1, 2]; let z = 3 } in m.b && true|},
    fun
    | Language.Mark.ExpectationMismatch(_) => true
    | _ => false,
  );

let test_unchecked_member_fits_beside_extra =
  fully_consistent_typecheck(
    "A constructor-pattern member that fits beside an extra member leaves nothing marked",
    {|type T = + A(Bool) in let m : { let x : Bool } = { let A(x) = A(true); let z = 2 } in m.x|},
    Some(bool()),
  );

let test_type_member_mismatch_mark =
  has_mark_test(
    "Differing type member is reported on the type item",
    {|let m : { type T = Int; let x : T } = { type T = Bool; let x = true } in m|},
    fun
    | Language.Mark.ModuleTypeMemberMismatch({ name: "T", _ }) => true
    | _ => false,
  );

/* What T is comes from the signature or from the module, and only the
   difference is an error: `true` fits the module's T. */
let test_type_member_mismatch_on_the_definition =
  Alcotest.test_case(
    "A differing type member is marked on its definition type alone",
    `Quick,
    () => {
      let src = {|module M : { type T = Int; let x : T } = { type T = Bool; let x = true } in M|};
      Alcotest.(check(int))("one mark", 1, List.length(marks_of(src)));
      Alcotest.(check(bool))(
        "Bool marked",
        true,
        List.exists(
          ~f=
            fun
            | Language.Mark.ModuleTypeMemberMismatch({ name: "T", _ }) => true
            | _ => false,
          marks_at(
            src,
            fun
            | InfoTyp({ user_term: { term: Atom(Bool), _ }, _ }) => true
            | _ => false,
          ),
        ),
      );
    },
  );

let test_type_member_mismatch_with_right_definition =
  Alcotest.test_case(
    "A differing type member is the only error when the member fits the signature's definition",
    `Quick,
    () => {
      let marks =
        marks_of(
          {|module M : { type T = Int; let x : T } = { type T = Bool; let x = 1 } in M|},
        );
      Alcotest.(check(int))("one error", 1, List.length(marks));
      Alcotest.(check(bool))(
        "the type member",
        true,
        List.exists(
          ~f=
            fun
            | Language.Mark.ModuleTypeMemberMismatch(_) => true
            | _ => false,
          marks,
        ),
      );
    },
  );

/* ===== TYPE ERROR TESTS ===== */

/* Module member type doesn't match sig annotation */
let test_error_sig_type_mismatch =
  inconsistent_typecheck(
    "Module member type mismatch with sig annotation",
    {|let annotated : { let x : Int } = { let x = true } in annotated|},
  );

/* Module with matching and non-matching members */
let test_error_sig_partial_mismatch =
  inconsistent_typecheck(
    "Sig annotation with one matching and one mismatched member",
    {|let annotated : { let x : Int; let y : Bool } = { let x = 1; let y = 2 } in annotated|},
  );

/* Module missing members (sig wider than module) */
let test_error_sig_too_wide =
  inconsistent_typecheck(
    "Module missing members required by sig",
    {|let annotated : { let x : Int; let y : Bool; let z : String } = { let x = 1; let y = true } in annotated|},
  );

/* Empty module missing all members */
let test_error_sig_too_wide_empty =
  inconsistent_typecheck(
    "Empty module missing all members required by sig",
    {|let annotated : { let x : Int; let y : Bool } = {} in annotated|},
  );

/* Wrong type used in module body */
let test_error_wrong_type_in_body =
  inconsistent_typecheck(
    "Wrong type in annotated module body",
    {|{ let x = 1 + true }|},
  );

/* Free variable in module */
let test_error_free_variable =
  inconsistent_typecheck(
    "Free variable in module",
    {|{ let x = unbound_var }|},
  );

/* Type error in nested module */
let test_error_nested_type_mismatch =
  inconsistent_typecheck(
    "Type error in nested module",
    {|{ let inner = { let x = 1 + true } }|},
  );

/* Dot access on non-existent field */
let test_error_bad_field_access =
  inconsistent_typecheck(
    "Access non-existent module field",
    {|{ let x = 1 }.y|},
  );

/* Dot access on non-existent field via variable */
let test_error_bad_field_via_var =
  inconsistent_typecheck(
    "Access non-existent field via module variable",
    {|let m = { let x = 1 } in m.y|},
  );

/* Type error from using module field with wrong type */
let test_error_field_type_mismatch =
  inconsistent_typecheck(
    "Using module field where wrong type expected",
    {|let m = { let x = "hello" } in m.x + 1|},
  );

/* Type annotation with wrong type on binding inside module */
let test_error_binding_annotation_mismatch =
  inconsistent_typecheck(
    "Annotated binding type mismatch inside module",
    {|{ let x : Int = "hello" }|},
  );

/* Type error in sequential binding reference */
let test_error_sequential_type =
  inconsistent_typecheck(
    "Type error from sequential binding",
    {|{ let x = "hello"; let y = x + 1 }|},
  );

/* ===== SIGNATURES ARE DISTINCT FROM LABELED TUPLE TYPES ===== */

let test_modules_and_labeled_tuples_are_distinct =
  Alcotest.test_case(
    "Labeled tuple types and signatures do not accept each other's values",
    `Quick,
    () =>
    List.iter(
      ~f=
        source =>
          Alcotest.(check(bool))(
            source,
            false,
            List.is_empty(marks_of(source)),
          ),
      [
        {|let m : (x=Int) = { let x = "hello" } in m|},
        {|let m : (x=Int, y=Bool) = { let x = 1; let y = "oops" } in m|},
        {|let tm : (x=Int) = { let x = 1 } in tm|},
        {|let tm : (x=Int) = { let x = true } in tm|},
        {|module M : (x=Int) = { let x = 1 } in M.x|},
        {|module M : (x=Int, y=Bool) = { let x = 1; let y = true } in M|},
        {|module M : (x=Int) = { let x = "hello" } in M|},
        {|let mt : { let x : Int } = (x=1) in mt|},
        {|let mt : { let x : Int } = (x=true) in mt|},
        {|let u : () = {} in u|},
        {|let e : {} = () in e|},
        {|test (x=1) == { let x = 1 } end|},
      ],
    )
  );

/* ===== MEMBERS THAT A SIGNATURE DOES NOT LIST ===== */
let test_width_empty_sig =
  fully_consistent_typecheck(
    "An empty signature leaves out all members",
    {|let annotated : {} = { let x = 1 } in annotated|},
    Some(sig_([])),
  );

let test_width_narrower_sig =
  fully_consistent_typecheck(
    "A signature with fewer members than the module leaves out the rest",
    {|let annotated : { let x : Int; let y : Bool } = { let x = 1; let y = true; let z = "hello" } in annotated|},
    Some(sig_([val_("x", int()), val_("y", bool())])),
  );

let test_signature_name_holes =
  Alcotest.test_case(
    "A signature name hole can declare only members of its kind",
    `Quick,
    () => {
      List.iter(
        [
          {|let m : { let ? : ? } = { let y = 1 } in m.y|},
          {|type T = Int in let m : { let ? : T } = { let x = 1 } in m.x|},
          {|module M : { type ? = Int } = { type T = Int } in let z : M.T = 1 in z|},
          {|fun (m : { let (?) : Bool }) -> m.x|},
          {|fun (m : { type (?) = Bool }) -> (0 : m.T)|},
          {|let m : { module ? : { let a : Int } } = { module X = { let a = 1 } } in m.X.a|},
          {|let m : { let ? : Int } = { module X = { type T = Int } } in let x : m.X.T = 1 in x|},
          {|let m : { let ? : Int; type ? = Int } = { type T = Int; let x = 1 } in (m.x : m.T)|},
          {|fun (m : { let ? : Int }) -> (m : { let x : Int })|},
          {|fun (m : { type ? = Int }) -> (m : { type T = Int })|},
          {|fun (a : { let ? : Int }) -> fun (b : { let ? : Bool }) -> (if true then a else b).x|},
          {|fun (a : { type ? = Int }) -> fun (b : { type ? = Bool }) -> let m = if true then a else b in (0 : m.T)|},
          {|let f = fun (m : { let x : Int }) -> m.x in fun (n : { let ? : Int }) -> f(n)|},
        ],
        ~f=source =>
        Alcotest.(check(int))(source, 0, List.length(marks_of(source)))
      );
      List.iter(
        [
          {|let m : { type ? = Int } = { let x = 1 } in m.x|},
          {|let m : { let ? : Int } = { type T = Int } in let z : m.T = 1 in z|},
          {|fun (m : { module ? : {} }) -> (0 : m.T)|},
          {|fun (m : { let x : ? }) -> m.y|},
          {|fun (m : { type T = ? }) -> (1 : m.U)|},
          {|fun (a : { let ? : Int }) -> fun (b : { type ? = Int }) -> (if true then a else b).x|},
          {|fun (a : { let ? : Int }) -> fun (b : { let ? : Bool }) -> let m = if true then a else b in (0 : m.T)|},
          {|fun (a : { type ? = Int }) -> fun (b : { type ? = Bool }) -> (if true then a else b).x|},
        ],
        ~f=source =>
        Alcotest.(check(bool))(
          source,
          true,
          switch (marks_of(source)) {
          | [ModuleMemberNotFound(_)]
          | [ModuleTypeMemberNotFound(TypeMember, _)] => true
          | _ => false
          },
        )
      );
      List.iter(
        [
          {|fun (m : { let ? : Int }) -> (m : { type T = Int })|},
          {|fun (m : { type ? = Int }) -> (m : { let x : Int })|},
          {|let f = fun (m : { let x : Int }) -> m.x in fun (n : { type ? = Int }) -> f(n)|},
          {|let f = fun (m : { type T = Int }) -> m in fun (n : { let ? : Int }) -> f(n)|},
        ],
        ~f=source =>
        Alcotest.(check(int))(source, 1, List.length(marks_of(source)))
      );
    },
  );

/* A hole-typed member is still a required member */
let test_label_mismatch_hole =
  inconsistent_typecheck(
    "Label mismatch with hole type is a missing member",
    {|let m : { let x : ? } = { let y = 1 } in m|},
  );

/* ===== MODULE KEYWORD TESTS ===== */

/* Test module keyword with lowercase name */
let test_module_keyword_lowercase =
  fully_consistent_typecheck(
    "Module keyword with lowercase name",
    {|module m = { let x = 1 } in m.x|},
    Some(int()),
  );

/* Test module keyword with capitalized name */
let test_module_keyword_capitalized =
  fully_consistent_typecheck(
    "Module keyword with capitalized name",
    {|module M = { let x = 1; let y = 2 } in M.x + M.y|},
    Some(int()),
  );

/* Test module keyword inside module body */
let test_module_keyword_in_mod =
  fully_consistent_typecheck(
    "Module keyword inside module body",
    {|{ module Inner = { let z = 42 }; let r = Inner.z }|},
    Some(
      sig_([mod_("Inner", sig_([val_("z", int())])), val_("r", int())]),
    ),
  );

/* Test module keyword returning the module itself */
let test_module_keyword_returns_module =
  fully_consistent_typecheck(
    "Module keyword returns module value",
    {|module M = { let a = 1; let b = true } in M|},
    Some(sig_([val_("a", int()), val_("b", bool())])),
  );

/* Test capitalized name in dot position (chained access) */
let test_capitalized_dot_access =
  fully_consistent_typecheck(
    "Capitalized name in dot position",
    {|module Outer = { module Inner = { let x = 10 } } in Outer.Inner.x|},
    Some(int()),
  );

/* A malformed module name is marked as the same malformed name in a let
   pattern would be (#2966); an empty one is a hole, as in a let pattern. */
let module_name_marks = (name, serialized, expected) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.check(
      Alcotest.list(testable_issue),
      "Static Errors",
      List.map(~f=ms => Marks(ms), expected),
      serialized
      |> parse_exp
      |> statics
      |> errors
      |> List.map(~f=((_, ms)) => Marks(ms)),
    )
  );

let test_error_module_name_invalid =
  module_name_marks(
    "Invalid module name is a bad token",
    {|module 1 = { let x = 1 } in 2|},
    [[BadToken("1")]],
  );

let test_error_module_name_multihole =
  module_name_marks(
    "Broken module name is a multi-hole",
    {|module A B = { let x = 1 } in 2|},
    [[IsMulti]],
  );

let test_error_module_item_name_invalid =
  module_name_marks(
    "Invalid module item name is a bad token",
    {|{ module 1 = { let x = 1 } }|},
    [[BadToken("1")]],
  );

let test_error_module_name_invalid_ascribed =
  module_name_marks(
    "Invalid module name under an ascription is a bad token",
    {|module 1 : { let x : Int } = { let x = 1 } in 2|},
    [[BadToken("1")]],
  );

let test_error_module_name_multihole_ascribed =
  module_name_marks(
    "Broken module name under an ascription is a multi-hole",
    {|module A B : { let x : Int } = { let x = 1 } in 2|},
    [[IsMulti]],
  );

let test_error_module_item_name_invalid_ascribed =
  module_name_marks(
    "Invalid module item name under an ascription is a bad token",
    {|{ module 1 : { let x : Int } = { let x = 1 } }|},
    [[BadToken("1")]],
  );

let test_module_name_empty_hole =
  fully_consistent_typecheck(
    "Empty module name is a hole, not an error",
    {|module = { let x = 1 } in 2|},
    Some(int()),
  );

/* A capitalized name resolves to its newest binding: a module bound after
   the JSON type's `List` constructor shadows it, as any later binding
   shadows an earlier one. */
let test_module_shadowing_a_constructor =
  fully_consistent_typecheck(
    "A module named like a constructor is still a module when projected",
    {|module List = { let second = 2 } in List.second|},
    Some(int()),
  );

/* Test module keyword with sig annotation */
let test_module_keyword_sig_annotation =
  fully_consistent_typecheck(
    "Module keyword with sig annotation",
    {|module M : { let x : Int } = { let x = 42 } in M.x|},
    Some(int()),
  );

/* Test module keyword sig annotation mismatch */
let test_error_module_keyword_sig_mismatch =
  inconsistent_typecheck(
    "Module keyword sig annotation mismatch",
    {|module M : { let x : Int } = { let x = true } in M|},
  );

/* ===== QUALIFIED TYPE ACCESS TESTS ===== */
/* Use `x + 0` etc. to force the result to a concrete type, since
   the annotation M.T stores as a checked path in the info map. */

/* Basic M.T access */
let test_qualified_type_basic =
  fully_consistent_typecheck(
    "Qualified type access: M.T",
    {|module M = { type T = Int } in let x : M.T = 6 in x + 0|},
    Some(int()),
  );

/* Multiple type exports */
let test_qualified_type_multiple =
  fully_consistent_typecheck(
    "Qualified type access: multiple exports",
    {|module M = { type T = Int; type U = Bool } in let x : M.T = 1 in let y : M.U = true in x + 0|},
    Some(int()),
  );

/* Internal type reference resolution */
let test_qualified_type_internal_ref =
  fully_consistent_typecheck(
    "Qualified type access: internal reference",
    {|module M = { type A = Int -> Bool; type B = A } in let f : M.B = fun x -> x > 0 in f(1)|},
    Some(bool()),
  );

/* Nested module type access */
let test_qualified_type_nested =
  fully_consistent_typecheck(
    "Qualified type access: nested M.P.S",
    {|module M = { module P = { type S = Int } } in let x : M.P.S = 5 in x + 0|},
    Some(int()),
  );

/* Lowercase let binding with type access */
let test_qualified_type_lowercase =
  fully_consistent_typecheck(
    "Qualified type access: lowercase let",
    {|let m = { type T = Int } in let y : m.T = 6 in y + 0|},
    Some(int()),
  );

/* Parameterized type alias inside a module — `M.T(Int)` resolves
   through the module's type exports to the underlying parameterized
   form. */
let test_qualified_type_parameterized =
  fully_consistent_typecheck(
    "Qualified type access: parameterized type applied",
    {|module M = { type T(a) = +A(a) +B } in let x : M.T(Int) = A(0) in 0|},
    Some(int()),
  );

let test_qualified_type_parameterized_recursive =
  fully_consistent_typecheck(
    "Qualified type access: recursive parameterized type",
    {|module M = { type L(a) = +Nil + Cons(a, L(a)) } in let x : M.L(Int) = Cons(0, Nil) in 0|},
    Some(int()),
  );

let test_qualified_type_parameterized_recursive_local_alias =
  fully_consistent_typecheck(
    "Qualified type access: recursive parameterized type using module-local alias",
    {|module M = { type A = Int; type L(a) = + Nil + Cons(A, a, L(a)) } in let x : M.L(Bool) = Cons(1, true, Nil) in 0|},
    Some(int()),
  );

let test_error_qualified_type_parameterized_recursive_local_alias =
  inconsistent_typecheck(
    "Qualified type access: recursive parameterized type rejects wrong type for module-local alias",
    {|module M = { type A = Int; type L(a) = + Nil + Cons(A, a, L(a)) } in let x : M.L(Bool) = Cons("WRONG", true, Nil) in x|},
  );

let test_error_qualified_type_parameterized_recursive_shadowing_local_alias =
  inconsistent_typecheck(
    "Qualified type access: recursive parameterized type expands shadowing module-local alias",
    {|type A = String in module M = { type A = Int; type L(a) = + Nil + Cons(A, a, L(a)) } in let x : M.L(Bool) = Cons("WRONG", true, Nil) in x|},
  );

let test_error_qualified_type_recursive_local_alias =
  inconsistent_typecheck(
    "Qualified type access: recursive type expands module-local alias",
    {|module M = { type A = Int; type L = + Nil + Cons(A, L) } in let x : M.L = Cons("WRONG", Nil) in x|},
  );

let test_qualified_type_parameterized_shadowed_outer =
  fully_consistent_typecheck(
    "Qualified type access: parameterized export preserves shadowed outer alias",
    {|type T = Int in module M = { type Box(a) = (T, a) } in type T = Bool in let x : M.Box(String) = (1, "ok") in let (n, _) = x in n + 0|},
    Some(int()),
  );

/* Module-internal recursive (non-parameterized) type used outside the
   module — constructors declared inside the module must resolve
   through the analysis target. */
let test_qualified_recursive_type =
  fully_consistent_typecheck(
    "Qualified type access: recursive type with constructors used outside",
    {|module M = { type List = + Nil + Cons(Int, List) } in let y : M.List = Cons(0, Nil) in 0|},
    Some(int()),
  );

let test_qualified_type_also_used_inside =
  fully_consistent_typecheck(
    "Qualified type access: a type member also used inside its module",
    {|module M = { type T = Int; let x : T = 1 } in let y : M.T = 2 in y + 0|},
    Some(int()),
  );

/* Unknown type member (error) */
let test_error_qualified_type_unknown =
  inconsistent_typecheck(
    "Qualified type access: unknown member M.U",
    {|module M = { type T = Int } in let x : M.U = 5 in x|},
  );

/* Signature alias type member */
let test_signature_literal_in_a_type_path =
  fully_consistent_typecheck(
    ~normalize=true,
    "A signature literal is a module path",
    {|let f = fun (x : { type T = Int }..T) -> x in f|},
    Some(arrow(int(), int())),
  );

let test_parenthesized_signature_literal_in_a_type_path =
  fully_consistent_typecheck(
    ~normalize=true,
    "A parenthesized signature literal is a module path",
    {|let y : ({ type T = Int })..T = 1 in y|},
    Some(int()),
  );

/* The type walk builds each annotation's type from its children's. */
let test_annotation_types_are_the_annotations_closed =
  Alcotest.test_case(
    "An annotation's type is the annotation closed",
    `Quick,
    () => {
      let src = {|let m : { module P : { type T = Int }; let x : (P.T, [P.T]) -> { let y : P.T }; let s : + A(P.T) + B } = ? in
let f : poly a -> (a, { type U = a; let u : U }) -> a = ? in f|};
      let s = statics(parse_exp(src));
      let not_closed =
        Language.Id.Map.to_alist(s)
        |> List.filter_map(~f=((_, info: Language.Info.t)) =>
             switch (info) {
             | InfoTyp({ user_term, ty, ctx, _ })
                 when
                   !
                     Language.Typ.fast_equal(
                       ty,
                       Language.TypeDecl.close(ctx, user_term),
                     ) =>
               Some(Language.Typ.pretty_print(user_term))
             | _ => None
             }
           );
      Alcotest.(check(list(string)))("annotations", [], not_closed);
    },
  );

let test_qualified_type_sig_alias =
  fully_consistent_typecheck(
    "Qualified type access: signature alias",
    {|type MS = { type T = Int; let x : T } in let y : MS..T = 3 in y + 0|},
    Some(int()),
  );

/* ===== QUALIFIED TYPE ACCESS: ALIASING TESTS ===== */

/* Variable aliasing */
let test_qualified_type_var_alias =
  fully_consistent_typecheck(
    "Qualified type access: variable aliasing",
    {|module M = { type T = Int } in let n = M in let x : n.T = 5 in x + 0|},
    Some(int()),
  );

/* Module aliasing */
let test_qualified_type_module_alias =
  fully_consistent_typecheck(
    "Qualified type access: module aliasing",
    {|module M = { type T = Int } in module N = M in let x : N.T = 5 in x + 0|},
    Some(int()),
  );

/* Chained aliasing */
let test_qualified_type_chained_alias =
  fully_consistent_typecheck(
    "Qualified type access: chained aliasing",
    {|module M = { type T = Int } in let n = M in let p = n in let x : p.T = 5 in x + 0|},
    Some(int()),
  );

/* Nested module with values alongside type exports (Shapes.Geo.Point scenario) */
let test_qualified_type_nested_with_values =
  fully_consistent_typecheck(
    "Qualified type access: nested with sibling value bindings",
    {|module Shapes = { let radius = 5; module Geo = { type Point = (x=Int, y=Int) } } in let home : Shapes.Geo.Point = (x=0, y=0) in home.x + 0|},
    Some(int()),
  );

/* Module aliasing inside module: module Geo = Geometry propagates type exports */
let test_qualified_type_nested_alias =
  fully_consistent_typecheck(
    "Qualified type access: nested module alias",
    {|module Geometry = { type Point = (Int, Int) } in module Shapes = { module Geo = Geometry } in let (a, _) : Shapes.Geo.Point = (0, 1) in a + 0|},
    Some(int()),
  );

/* Module aliasing with sibling type exports */
let test_qualified_type_nested_alias_with_sibling =
  fully_consistent_typecheck(
    "Qualified type access: nested module alias with sibling type",
    {|module Geometry = { type Point = (Int, Int) } in module Shapes = { module Geo = Geometry; type Radius = Int } in let (a, _) : Shapes.Geo.Point = (0, 1) in a + 0|},
    Some(int()),
  );

/* Type alias shadowing: nested modules should be able to shadow outer type aliases */
let test_type_alias_shadowing_in_nested_module =
  fully_consistent_typecheck(
    "Type alias shadowing in nested module",
    {|type T = Int in module M = { type T = Bool; let x : T = true } in M.x|},
    Some(bool()),
  );

let test_type_alias_shadowing_sequential =
  fully_consistent_typecheck(
    "Type alias shadowing sequential",
    {|type T = Int in type T = Bool in true : T|},
    Some(bool()),
  );

let test_type_alias_shadowing_nested_module =
  fully_consistent_typecheck(
    "Type alias shadowing in nested module within same body",
    {|module M = { type T = Int; module Q = { type T = String; let x : T = "abc" } } in M.Q.x|},
    Some(string()),
  );

/* Module definitions wrapped in Parens or a projector */
let test_qualified_type_parenthesized_module =
  fully_consistent_typecheck(
    "Qualified type access: parenthesized module definition",
    {|module M = ({ type T = Int }) in let y : M.T = 2 in y + 0|},
    Some(int()),
  );

let test_qualified_type_folded_module =
  fully_consistent_typecheck(
    "Qualified type access: folded module definition",
    {|module M = ^^fold({ type T = Int }) in let y : M.T = 2 in y + 0|},
    Some(int()),
  );

let test_qualified_type_parenthesized_alias =
  fully_consistent_typecheck(
    "Qualified type access: parenthesized module alias",
    {|module M = { type T = Int } in module N = (M) in let y : N.T = 2 in y + 0|},
    Some(int()),
  );

let test_qualified_type_parenthesized_nested_module =
  fully_consistent_typecheck(
    "Qualified type access: parenthesized nested module definition",
    {|module M = { module Inner = ({ type T = Int }) } in let y : M.Inner.T = 2 in y + 0|},
    Some(int()),
  );

let test_qualified_type_parenthesized_nested_alias =
  fully_consistent_typecheck(
    "Qualified type access: parenthesized nested module alias",
    {|module G = { type P = Int } in module S = { module H = (G) } in let y : S.H.P = 2 in y + 0|},
    Some(int()),
  );

/* Signature items whose bound variable is wrapped in Parens or a projector */
let test_sig_parenthesized_var =
  fully_consistent_typecheck(
    "Sig item with parenthesized variable",
    {|let s1 : { let (x) : Int } = { let x = 42 } in s1.x|},
    Some(int()),
  );

let test_sig_folded_var =
  fully_consistent_typecheck(
    "Sig item with folded variable",
    {|let s1 : { let ^^fold(x) : Int } = { let x = 42 } in s1.x|},
    Some(int()),
  );

let test_sig_parenthesized_ascription =
  fully_consistent_typecheck(
    "Sig item with parenthesized ascription",
    {|let s1 : { let (x : Int) } = { let x = 42 } in s1.x|},
    Some(int()),
  );

/* ===== FUNCTION SHORTHAND MEMBERS =====
   `let f(x) = ...` in a module body binds `f` through the same desugaring
   as a top-level shorthand (see Test_Statics_FunctionSugar); its parameters
   are not members. */

let test_shorthand_member_exported =
  fully_consistent_typecheck(
    "Shorthand member is exported with its function type",
    {|{ let f(x: Int): Int = x + 1 }|},
    Some(sig_([val_("f", arrow(int(), int()))])),
  );

let test_shorthand_member_forms =
  fully_consistent_typecheck(
    "Shorthand members: unannotated, nullary, and recursive",
    {|module M = { let f(x) = x + 1; let g() = 2; let fact(n: Int): Int = if n == 0 then 1 else n * fact(n - 1) } in M.f(1) + M.g() + M.fact(4)|},
    Some(int()),
  );

let test_shorthand_member_signature =
  fully_consistent_typecheck(
    "Shorthand member checked against its signature",
    {|module M : { let f : Int -> Int } = { let f(x) = x + 1 } in M.f(1)|},
    Some(int()),
  );

let test_shorthand_member_signature_return_type =
  fully_consistent_typecheck(
    "Shorthand member with a return type, checked against its signature",
    {|module M : { let f : Int -> Int } = { let f(x): Int = x + 1 } in M.f(1)|},
    Some(int()),
  );

let test_shorthand_member_shadowed =
  fully_consistent_typecheck(
    "A later binding shadows a shorthand member",
    {|{ let f(x: Int) = x; let f = 2 }|},
    Some(sig_([val_("f", int())])),
  );

let test_shadowed_member_keeps_last_position =
  fully_consistent_typecheck(
    "A shadowed member's type is at the position of its last definition",
    {|{ let x = 1; let y = 2; let x = 3 }|},
    Some(sig_([val_("y", int()), val_("x", int())])),
  );

let interleaved_shadowing = (sig_x, first_x) =>
  Printf.sprintf(
    {|module M : {let y : Int; let x : %s} = {let x = %s; let y = 2; let x = 3} in M|},
    sig_x,
    first_x,
  );

let test_shadowed_member_checked_at_last_definition =
  Alcotest.test_case(
    "A shadowed member is checked against the signature at its last definition",
    `Quick,
    () => {
      let source = interleaved_shadowing("Bool", "1");
      let on_last =
        marks_at(
          source,
          fun
          | InfoExp({ user_term: { term: Atom(Int(m)), _ }, _ }) =>
            Bigint.equal(m, Bigint.of_int(3))
          | _ => false,
        );
      Alcotest.(check(int))(
        "exactly one mark",
        1,
        List.length(marks_of(source)),
      );
      Alcotest.(check(bool))(
        "it is on the last definition",
        false,
        List.is_empty(on_last),
      );
    },
  );

let test_shadowed_definition_not_checked_against_signature =
  no_marks_test(
    "A definition shadowed by a later one is not checked against the signature",
    interleaved_shadowing("Int", "true"),
  );

let test_shorthand_parameter_not_member =
  single_mark_test(
    "A shorthand's parameter is not a member",
    {|{ let f(x: Int) = x }.x|},
    fun
    | Language.Mark.ModuleMemberNotFound({ name: "x", members: ["f"] }) =>
      true
    | _ => false,
  );

let test_shorthand_member_mismatch_on_definition =
  Alcotest.test_case(
    "A shorthand member's mismatch is reported on its definition",
    `Quick,
    () => {
      let src = {|module M : { let f : Int -> Bool } = { let f(x) = x + 1 } in M|};
      let is_mismatch: Language.Mark.t => bool =
        fun
        | ExpectationMismatch(_) => true
        | _ => false;
      Alcotest.(check(bool))(
        "definition marked",
        true,
        List.exists(
          ~f=is_mismatch,
          marks_at(
            src,
            fun
            | InfoExp({ user_term: { term: BinOp(_), _ }, _ }) => true
            | _ => false,
          ),
        ),
      );
      Alcotest.(check(bool))(
        "module unmarked",
        true,
        List.is_empty(marks_at(src, is_module)),
      );
    },
  );

/* ===== CYCLIC MEMBER PATHS ===== */

/* `m.T` in a signature names the outer `m`, the one in scope there. Once
   the inner `m` is bound, its member `m.T` names the inner `m` itself: the
   path has no weak head normal form, and is `?` rather than a hang. */
let test_cyclic_member_path_let =
  no_marks_test(
    "A signature naming a same-named outer binding means the outer one, without a crash",
    {|let m = { type T = Int } in let m : { type T = m.T } = { type T = Int } in let y : m.T = 1 in y|},
  );

let test_cyclic_member_path_module =
  no_marks_test(
    "The module form of a signature naming a same-named outer module means the outer one, without a crash",
    {|module M = { type T = Int } in module M : { type T = M.T } = { type T = Int } in let y : M.T = 1 in y|},
  );

/* ===== SUBSTITUTING INTO A SIGNATURE ===== */

/* `f@<T>` where the alias T names Bool and the signature declares a type
   member also called T: the argument is not captured, so `m.v(1)` passes an
   Int where a Bool is expected. */
let test_alias_argument_not_captured_by_member =
  single_mark_test(
    "An alias type argument is not captured by a same-named type member",
    {|type T = Bool in
let f : poly a -> {type T = Int; let v : a -> Int} =
  typfun a -> {type T = Int; let v = fun x -> 1} in
let m = f@<T> in
m.v(1)|},
    fun
    | ExpectationMismatch({
        ana: { term: Var(t), _ },
        syn: { term: Atom(Int), _ },
        _,
      }) =>
      String.equal(Language.TyVar.written(t), "T")
    | _ => false,
  );

/* `f@<X>` where X is a type parameter in scope and the signature declares a
   type member [member]. */
let abstract_argument_source = member =>
  Printf.sprintf(
    {|let f : poly a -> {type %s = Int; let v : a -> Int} =
  typfun a -> {type %s = Int; let v = fun x -> 1} in
typfun X -> fun (y : X) -> let m = f@<X> in m.v(y)|},
    member,
    member,
  );

let test_abstract_argument_not_captured_by_member =
  fully_consistent_typecheck(
    "An abstract type argument is not captured by a same-named type member",
    abstract_argument_source("X"),
    Some(poly(TPat.var("X"), arrow(var("X"), int()))),
  );

let test_abstract_argument_without_collision_is_clean =
  no_marks_test(
    "An abstract type argument with no same-named type member is clean",
    abstract_argument_source("U"),
  );

/* `typfun X -> e` checked against `poly a -> S`: aligning the binder names
   substitutes X into S. */
let typfun_binder_source = binder =>
  Printf.sprintf(
    {|let h : poly a -> {type X = Int; let v : a -> Int} =
  typfun %s -> {type X = Int; let v = fun x -> 1} in
h|},
    binder,
  );

let test_typfun_binder_not_captured_by_member =
  no_marks_test(
    "A typfun binder named like the expected signature's type member is not captured",
    typfun_binder_source("X"),
  );

/* Info.tpat: a binder reported OK carries no marks. */
let test_typfun_binder_info_consistent =
  Alcotest.test_case(
    "A typfun binder's info is OK with no marks",
    `Quick,
    () => {
      let infos =
        Language.Id.Map.to_alist(
          statics(parse_exp(typfun_binder_source("X"))),
        )
        |> List.filter_map(~f=((_, info: Language.Info.t)) =>
             switch (info) {
             | InfoTPat({
                 user_term: { term: Var(x), _ },
                 marks,
                 message,
                 _,
               })
                 when String.equal(Language.TyVar.written(x), "X") =>
               Some((marks, message))
             | _ => None
             }
           );
      Alcotest.(check(bool))(
        "every X binder is OK",
        true,
        !List.is_empty(infos)
        && List.for_all(
             ~f=
               fun
               | ([], Some(Language.Message.TPatOk(_))) => true
               | _ => false,
             infos,
           ),
      );
    },
  );

/* As above, with the expected value member naming the parameter: the
   module's own `type X` is renamed apart from a typfun binder `X`, so the
   expectation `v : X -> Int`, read inside the module, still means the
   parameter, and `v` mismatches it as it does with the binder named `Y`. */
let typfun_parameter_source = binder =>
  Printf.sprintf(
    {|let h : poly a -> {type X = Int; let v : a -> Int} =
  typfun %s -> {type X = Int; let v = fun (x : Int) -> 1} in
h|},
    binder,
  );

let test_typfun_binder_not_captured_inside_module =
  Alcotest.test_case(
    "A module's type member named like a typfun binder does not capture it",
    `Quick,
    () => {
      let kinds = binder =>
        marks_of(typfun_parameter_source(binder))
        |> List.map(~f=Language.Mark.Variants.to_name)
        |> List.sort(~compare=String.compare);
      Alcotest.(check(bool))(
        "the binder named Y has mismatches",
        true,
        !List.is_empty(kinds("Y")),
      );
      Alcotest.(check(list(string)))(
        "the same marks as with the binder named Y",
        kinds("Y"),
        kinds("X"),
      );
    },
  );

/* A module applied where a sum is expected. Its name is read as the
   module (the newest binding of the name), so the application localizes
   errors as any function's does, even when the expected sum has a
   constructor of that name: the argument "s" is not analyzed against the
   constructor's Int. */
let applied_module_source = (name, args) =>
  Printf.sprintf(
    {|module %s = {let p : Int = 1} in
(%s(%s) : (+ T(Int)))|},
    name,
    name,
    args,
  );

let test_applied_module_named_like_constructor = args =>
  Alcotest.test_case(
    "A module applied as "
    ++ args
    ++ " has the same marks named as a constructor",
    `Quick,
    () => {
      let kinds = name =>
        marks_of(applied_module_source(name, args))
        |> List.map(~f=Language.Mark.Variants.to_name)
        |> List.sort(~compare=String.compare);
      Alcotest.(check(bool))(
        "the module named M has errors",
        true,
        !List.is_empty(kinds("M")),
      );
      Alcotest.(check(list(string)))(
        "the same marks as the module named M",
        kinds("M"),
        kinds("T"),
      );
    },
  );

let test_typfun_binder_without_collision_is_clean =
  no_marks_test(
    "A typfun binder with no same-named type member is clean",
    typfun_binder_source("b"),
  );

/* `type A = B in e`: the definition is substituted for A into e's type so
   that A does not escape; a type member named B does not capture it. */
let test_alias_definition_not_captured_by_member =
  fully_consistent_typecheck(
    "An alias definition is not captured by a type member in the body's type",
    {|type B = Bool in
type A = B in
let m : {type B = Int; let v : A -> Int} = {type B = Int; let v = fun x -> 1} in
m|},
    Some(sig_([type_("B", int()), val_("v", arrow(bool(), int()))])),
  );

/* ===== SIGNATURE SCOPING ===== */

let test_recursive_sig_type_member =
  no_marks_test(
    "A signature's type member may mention itself",
    {|module L : { type T = + Nil + Cons(Int, T); let empty : T; let push : (Int, T) -> T } = { type T = + Nil + Cons(Int, T); let empty = Nil; let push = fun (x, l) -> Cons(x, l) } in L.push(1, L.empty)|},
  );

let test_alias_cycle_through_path =
  has_mark_test(
    "An alias cycle through a type path is an error, not a hang",
    {|type A = B.x in type B = A in let y : A = 1 in y|},
    fun
    | Language.Mark.TypFreeTypeVariable("B") => true
    | _ => false,
  );

let test_later_module_shadows_alias_in_path =
  no_marks_test(
    "A module bound after a same-named type alias roots its type paths",
    {|type Point = (x = Int) in module Point = { type T = Int } in let p : Point.T = 1 in p|},
  );

/* A binder inside a type is named apart only from the context it is
   written in, so a module bound later can share its name. Under the binder
   a path rooted at that name still reaches the module: X is Int below. */
let test_module_bound_after_poly_binder_roots_paths_under_it =
  reports_errors(
    1,
    "A module bound after a poly binder of its name roots its type paths under that binder",
    {|let id : poly M -> M -> M = typfun M -> fun x -> x in
module M = { type T = Int } in type X = M.T in
(id : poly M -> M -> X)@<Bool>(true) + 1|},
  );

let test_module_bound_after_rec_binder_roots_paths_under_it =
  reports_errors(
    1,
    "A module bound after a rec binder of its name roots its type paths under that binder",
    {|fun (f : (rec M -> (M, M)) -> Int) ->
module M = { type T = Int } in type X = M.T in (f : (rec M -> (X, M)) -> Int)|},
  );

let test_module_bound_after_rec_binder_is_still_its_definition =
  reports_errors(
    0,
    "A module bound after a rec binder of its name is still its definition under that binder",
    {|fun (f : (rec M -> (Int, M)) -> Int) ->
module M = { type T = Int } in type X = M.T in (f : (rec M -> (X, M)) -> Int)|},
  );

let test_member_before_type_member_means_outer =
  no_marks_test(
    "A member declared before the signature's type member means the outer one",
    {|type T = Bool in module M : { let x : T; type T = Int } = { type T = Int; let x = true } in M.x|},
  );

let test_member_before_type_member_mismatch =
  single_mark_test(
    "A member declared before the signature's type member is checked against the outer one",
    {|type T = Bool in module M : { let x : T; type T = Int } = { type T = Int; let x = 1 } in M.x|},
    fun
    | ExpectationMismatch({ ana, syn, _ }) =>
      /* The outer `T`, by its name. */
      switch (Language.Typ.term_of(ana), Language.Typ.term_of(syn)) {
      | (Var(t), Atom(Int)) => String.equal(Language.TyVar.written(t), "T")
      | _ => false
      }
    | _ => false,
  );

/* `y : T` means the outer `U`, Bool, whatever the inner signature names U. */
let test_nested_member_keeps_outer_meaning =
  single_mark_test(
    "A nested signature's member keeps the outer meaning of a name it shadows",
    {|type U = Bool in let g = fun (m : { type T = U; let f : { type U = Int; let y : T } }) -> (m.f.y : Int) in g|},
    /* `m.f.y` is `m.T`: the outer signature's `T`, which is the outer `U` */
    fun
    | ExpectationMismatch({
        ana: { term: Atom(Int), _ },
        syn:
          {
            term:
              Path(
                Select(
                  { term: Var(m), _ },
                  TypeStep,
                  { term: Label("T"), _ },
                ),
              ),
            _,
          },
        _,
      }) =>
      String.equal(Language.TyVar.written(m), "m")
    | _ => false,
  );

let test_error_meet_compares_members_in_their_own_scope =
  has_mark_test(
    "Signatures whose same-named member means different types do not meet",
    {|type T = Bool in
type A = { let x : T; type T = Int } in
type B = { type T = Int; let x : T } in
let a : A = { let x = true; type T = Int } in
let b : B = a in
b.x + 1|},
    fun
    | ExpectationMismatch(_) => true
    | _ => false,
  );

let test_meet_ignores_member_order =
  fully_consistent_typecheck(
    "Signatures declaring the same members in another order meet",
    {|type A = { type T = Int; let x : T } in
type B = { let x : Int; type T = Int } in
let a : A = { type T = Int; let x = 1 } in
let b : B = a in
b.x + 1|},
    Some(int()),
  );

let test_sig_module_member_roots_path =
  fully_consistent_typecheck(
    "A path in a signature is rooted at an earlier sub-module of it",
    {|module P = { type U = Bool } in
module M : { module P : { type U = Int }; let x : P.U } = { module P = { type U = Int }; let x = 3 } in
M.x + 1|},
    Some(int()),
  );

let test_error_sig_module_member_roots_path =
  single_mark_test(
    "A definition is checked against a path rooted at the signature's own sub-module",
    {|module P = { type U = Bool } in
module M : { module P : { type U = Int }; let x : P.U } = { module P = { type U = Int }; let x = true } in
M.x|},
    is_int_vs(Bool),
  );

/* The middle of a path names a sub-module; only its end names a type. */
let test_sub_module_path_middle_is_a_module =
  Alcotest.test_case(
    "The middle of a module path is read as a module",
    `Quick,
    () => {
      let src = {|module M = { module P = { type U = Int } } in
let f = fun (x : M.P.U) -> x in f|};
      let message_of_path_to =
          (label: string, info: Language.Info.t)
          : option(option(Language.Message.t)) =>
        switch (info) {
        | InfoTyp({
            user_term:
              { term: Path(Select(_, _, { term: Label(l), _ })), _ },
            message,
            _,
          })
            when String.equal(l, label) =>
          Some(message)
        | _ => None
        };
      switch (
        Language.Id.Map.to_alist(statics(parse_exp(src)))
        |> List.find_map(~f=((_, info)) => message_of_path_to("P", info))
      ) {
      | Some(Some(Language.Message.TypOk(ModulePath({ signature, _ })))) =>
        Alcotest.check(
          testable_typ,
          "M.P is P's signature",
          closed_sig_([type_("U", int())]),
          signature,
        )
      | _ => Alcotest.fail("M.P is not read as a type")
      };
    },
  );

/* Binding a member or a binder named like an outer alias leaves what the
   earlier members mean alone: both `y.U` are the outer `T`. */
let test_type_member_named_like_outer_alias_keeps_earlier_paths =
  fully_consistent_typecheck(
    "A type member named like an outer alias keeps the earlier members' paths",
    {|type T = Int in
module y = { type U = T } in
let f = fun (m : { let a : y.U; type T = Bool; let b : y.U }) -> m.a + m.b in
f({ let a = 1; type T = Bool; let b = 2 })|},
    Some(int()),
  );

let test_poly_binder_named_like_outer_alias_keeps_paths =
  fully_consistent_typecheck(
    "A poly binder named like an outer alias keeps the paths in its body",
    {|type T = Int in
module y = { type U = T } in
let f : poly T -> { let v : y.U } -> Int = typfun T -> fun m -> m.v + 1 in
f@<Bool>({ let v = 1 })|},
    Some(int()),
  );

let test_poly_binder_named_like_outer_alias_keeps_bare_paths =
  fully_consistent_typecheck(
    "A poly binder named like an outer alias keeps a bare path in its body",
    {|type T = Int in
module y = { type U = T } in
let f : poly T -> (y.U) -> Int = typfun T -> fun x -> x + 1 in
f@<Bool>(3)|},
    Some(int()),
  );

/* The middle of a path may be a type member defined as a signature. */
let test_type_member_signature_continues_path =
  fully_consistent_typecheck(
    "A type member defined as a signature continues a path",
    {|module M = { type S = { type U = Int } } in
let f = fun (x : M.S..U) -> x + 1 in f(1)|},
    Some(int()),
  );

/* The middle of a path may also be a type member defined as a labeled
   tuple, or a member whose type is unknown. */
let test_path_continues_through_tuple_type_member =
  fully_consistent_typecheck(
    "A type member defined as a labeled tuple continues a path",
    {|module M = { type P = (x = Int) } in let y : M.P..x = 1 in y + 1|},
    Some(int()),
  );

let test_path_continues_through_unascribed_sub_module =
  no_marks_test(
    "A sub-module declared without a signature continues a path",
    {|fun (m : { module N }) -> (1 : m.N.T)|},
  );

let test_path_continues_through_unknown_member =
  no_marks_test(
    "A member of unknown type may be a module: a path continues through it",
    {|fun (m : { let n : ? }) -> (1 : m.n.T)|},
  );

let test_type_member_behind_same_named_value_continues_path =
  fully_consistent_typecheck(
    "A path continues through a type member named like a value member",
    {|let f = fun (m : { let x : Int; type x = { type U = Bool } }) -> fun (y : m.x..U) -> y && true in
f({ let x = 1; type x = { type U = Bool } })(true)|},
    Some(bool()),
  );

/* `type T = T` is read as `rec T -> T`; unrolling it makes no progress. */
let test_self_looping_type_member_is_a_mismatch =
  has_mark_test(
    "A self-looping type member checked against a signature is a mismatch",
    {|let g = fun (m : { type T = T; let v : T }) -> (m.v : { let q : Int }) in g|},
    fun
    | Language.Mark.ExpectationMismatch(_) => true
    | _ => false,
  );

let test_type_member_matches_through_alias =
  Alcotest.test_case(
    "A type member matches a declaration that names it through an alias",
    `Quick,
    () =>
    List.iter(
      ~f=
        source =>
          Alcotest.(check(int))(source, 0, List.length(marks_of(source))),
      [
        {|type B = Bool in let m : { type A = B } = { type A = Bool } in m|},
        {|type B = Bool in let m : { type A = Bool } = { type A = B } in m|},
        {|type B = Int in let m : { type A = [B] } = { type A = [Int] } in m|},
      ],
    )
  );

let test_type_member_consistency =
  Alcotest.test_case(
    "Type members use consistency through aliases, binders, recursion and holes",
    `Quick,
    () =>
    List.iter(
      [
        ("type A = Int in ", "poly a -> a -> A", "poly b -> b -> Int"),
        (
          "type A = Int in ",
          "rec a -> + Nil + Cons(A, a)",
          "rec b -> + Nil + Cons(Int, b)",
        ),
        (
          "type L = rec a -> + Nil + Cons(Int, a) in ",
          "L",
          "+ Nil + Cons(Int, L)",
        ),
        ("", "rec a -> Int", "Int"),
        ("type A = ? in ", "A", "Int"),
        ("", "?", "Int"),
      ],
      ~f=((prefix, left, right)) =>
      List.iter(
        [(left, right), (right, left)],
        ~f=((expected, actual)) => {
          let source =
            prefix
            ++ "module M : {type T = "
            ++ expected
            ++ "} = {type T = "
            ++ actual
            ++ "} in M";
          Alcotest.(check(int))(source, 0, List.length(marks_of(source)));
        },
      )
    )
  );

let test_type_member_inconsistent_despite_hole =
  single_mark_test(
    "An inconsistent type member with a hole is marked on its definition",
    {|module M : {type T = (Int, Bool)} = {type T = (Bool, ?)} in M|},
    fun
    | Language.Mark.ModuleTypeMemberMismatch({ name: "T", _ }) => true
    | _ => false,
  );

let test_type_member_inconsistent_under_renamed_binder =
  single_mark_test(
    "Renamed type member binders do not excuse inconsistent alias bodies",
    {|type A = Bool in module M : {type T = poly a -> a -> A} = {type T = poly b -> b -> Int} in M|},
    fun
    | Language.Mark.ModuleTypeMemberMismatch({ name: "T", _ }) => true
    | _ => false,
  );

let test_type_member_matches_reordered_signature =
  no_marks_test(
    "A type member defined as a signature matches one listing its members in another order",
    {|module M : { type T = { let a : Int; let b : Int } } = { type T = { let b : Int; let a : Int } } in M|},
  );

let test_self_mentioning_sig_alias =
  fully_consistent_typecheck(
    "A signature alias that mentions itself types a module",
    {|type S = { let n : Int; let f : S -> Int } in let m : S = { let n = 1; let f(s) = 2 } in m.n + 1|},
    Some(int()),
  );

let test_type_argument_path_not_captured_by_sub_module =
  fully_consistent_typecheck(
    "A type argument's path is not captured by a same-named sub-module of the signature",
    {|module N = { type U = Int } in
let f : poly X -> (X -> { module N : { type U = Bool }; let v : X }) =
  typfun X -> fun x -> { module N = { type U = Bool }; let v = x } in
let m = f@<N.U>(1) in
m.v + 1|},
    Some(int()),
  );

let test_sub_module_path_does_not_collide_with_type =
  no_marks_test(
    "A path rooted at a signature's own sub-module does not collide with a same-named type",
    {|type S = { module P : { type U = Int }; let y : P.U } in
{ type P = Bool; let v : S = ? }|},
  );

let test_module_member_not_in_scope_in_own_signature =
  no_marks_test(
    "A module member's signature means the outer module of that name",
    {|module M = { type T = Int } in
let s : { module M : { let y : M.T } } = ? in
s|},
  );

let test_shadowed_module_keeps_earlier_paths =
  fully_consistent_typecheck(
    "A module shadowed later keeps its meaning in earlier type paths",
    {|module N = { type U = Int } in
let x : N.U = 1 in
type A = N.U in
module N = { type U = Bool } in
let y : A = 2 in
x + y|},
    Some(int()),
  );

let test_shadowing_module_roots_later_paths =
  fully_consistent_typecheck(
    "A module shadowing another roots the type paths after it",
    {|module N = { type U = Int } in
module N = { type U = Bool } in
let y : N.U = true in
y && true|},
    Some(bool()),
  );

/* ===== CLOSED SIGNATURES ===== */

/* `f@<T>` into `{ let v : a; type T = a }`: the member T is written in terms
   of the applied T, not of itself. */
let test_type_argument_in_own_definition_not_captured =
  fully_consistent_typecheck(
    "A type argument substituted into a same-named member's own definition is not captured",
    {|let f : poly a -> a -> { let v : a; type T = a } =
  typfun a -> fun (x : a) -> { let v = x; type T = a } in
typfun T -> f@<T>|},
    Some(
      poly(
        TPat.var("T"),
        arrow(
          var("T"),
          closed_sig_([val_("v", var("T")), type_("T", var("T"))]),
        ),
      ),
    ),
  );

let test_member_typed_through_substituted_member =
  no_marks_test(
    "A member typed by a type member the argument defines has the argument's type",
    {|let f : poly a -> a -> { type T = a; let v : T } =
  typfun a -> fun (x : a) -> { let v = x; type T = a } in
typfun T -> fun (y : T) -> let m = f@<T>(y) in let z : T = m.v in z|},
  );

/* Shadowing the alias X closes f's type with X's definition; the member
   named T does not capture it. */
let test_shadowed_alias_closes_members_without_capture =
  fully_consistent_typecheck(
    "Shadowing an alias keeps a signature member's meaning past a same-named member",
    {|type T = Int in
type X = T in
let f : { type T = Bool; let g : X } = { type T = Bool; let g = 1 } in
type X = String in
f.g + 1|},
    Some(int()),
  );

/* A path rooted at a sub-module member is resolved when the signature is
   closed, so the function behind it is seen wherever the signature goes. */
let test_sub_module_path_function_cannot_be_compared =
  has_mark_test(
    "A member typed through a sub-module path is a function in comparisons, named in the mark",
    {|type S = { module Inner : { type F = Int -> Int }; let f : Inner.F } in
let h = fun (m : S) -> m == m in h|},
    fun
    | Language.Mark.CompareFun({ found: { members: ["f"], _ }, _ }) => true
    | _ => false,
  );

/* A `rec` binder stands for its closed type in the body, so a member typed
   by it is read without reaching an open signature. */
let test_rec_signature_binder_is_closed =
  no_marks_test(
    "A signature under a rec binder is read with the binder closed",
    {|let x : rec T -> { let next : T } = ? in x|},
  );

/* ===== ANNOTATED MEMBERS ===== */

/* The annotation `Bool` in `let x : Bool`: an ascription that does not fit
   what is expected is marked on the part of its written type that does
   not fit, here all of it. */
let is_annotation: Language.Info.t => bool =
  fun
  | InfoTyp({ user_term: { term: Atom(Bool), _ }, _ }) => true
  | _ => false;

let test_annotated_member_checked_against_signature =
  Alcotest.test_case(
    "A member's own annotation is checked against the signature, on the annotation",
    `Quick,
    () => {
      let src = {|module M : { let x : Int; type T = Int } = { let x : Bool = true; type T = Int } in M|};
      Alcotest.(check(int))("one mark", 1, List.length(marks_of(src)));
      Alcotest.(check(bool))(
        "Int expected, Bool annotated, on the annotation",
        true,
        List.exists(~f=is_int_vs(Bool), marks_at(src, is_annotation)),
      );
    },
  );

let test_annotated_member_checked_alongside_type_member =
  Alcotest.test_case(
    "A member's annotation is still checked when a type member also mismatches",
    `Quick,
    () => {
      let src = {|module M : { let x : Int; type T = Int } = { let x : Bool = true; type T = Bool } in M|};
      let marks = marks_of(src);
      Alcotest.(check(int))("two marks", 2, List.length(marks));
      Alcotest.(check(bool))(
        "the type member and the annotation",
        true,
        List.exists(
          ~f=
            fun
            | Language.Mark.ModuleTypeMemberMismatch({ name: "T", _ }) => true
            | _ => false,
          marks,
        )
        && List.exists(~f=is_int_vs(Bool), marks_at(src, is_annotation)),
      );
    },
  );

/* ===== UNANNOTATED COMPONENTS ===== */

/* The signature says nothing about `b`, so its slot in the expectation is a
   SynSwitch that the definition fills with Int even though `a` mismatches
   (#2742), so the use of `b` is checked against String. */
let test_unannotated_component_keeps_definition_type =
  Alcotest.test_case(
    "An unannotated component keeps its definition's type when a sibling mismatches (#2742)",
    `Quick,
    () => {
      let src = {|module M : { let a : Int; let s : String } = { let (a, b) = (true, 1); let s = b } in M|};
      let is_b: Language.Info.t => bool =
        fun
        | InfoExp({ user_term: { term: Var("b"), _ }, _ }) => true
        | _ => false;
      Alcotest.(check(bool))(
        "b is Int against String",
        true,
        List.exists(~f=is_atom_vs(String, Int), marks_at(src, is_b)),
      );
    },
  );

/* ===== EVALUATED BINDINGS ===== */

/* The stepper leaves a module as `[ModVal x; ModLet y]` after binding x;
   re-analysis types x by its value. */
/* The value of a module's evaluated member is in the later items already. A name
   there that is still a variable is another binding's. */
let test_evaluated_member_binds_no_value =
  Alcotest.test_case(
    "An evaluated member is a member, and no variable of the items after it",
    `Quick,
    () => {
      module F = Language.IdTagged.FreshGrammar;
      let member = (x, e) => Language.Mod.fresh(ModVal(x, parse_exp(e)));
      let checks = (name, expected, ~around=Fn.id, items) => {
        let exp = F.Exp.module_(items);
        let map = statics(around(exp));
        Alcotest.(check(list(string)))(
          name ++ ", its errors",
          [],
          errors(map)
          |> List.concat_map(~f=snd)
          |> List.map(~f=Language.Mark.Variants.to_name),
        );
        Alcotest.check(
          Alcotest.option(testable_typ),
          name,
          Some(expected_typ(sig_(expected))),
          Language.Statics.Map.ty_of(Language.Exp.rep_id(exp), map),
        );
      };
      checks(
        "a value",
        [val_("x", int()), val_("y", int())],
        [member("x", "1"), F.Mod.mod_let(F.Pat.var("y"), F.Exp.int(1))],
      );
      checks(
        "a builtin of the member's name",
        [val_("string_length", int()), val_("y", arrow(string(), int()))],
        [
          member("string_length", "1"),
          member("y", "fun (s : String) -> string_length(s)"),
        ],
      );
      checks(
        "a variable of the member's name",
        ~around=e => F.Exp.let_(F.Pat.var("x"), F.Exp.bool(true), e),
        [val_("x", int()), val_("y", bool())],
        [member("x", "1"), F.Mod.mod_let(F.Pat.var("y"), F.Exp.var("x"))],
      );
    },
  );

let test_folded_sig_pattern_checked_alike =
  Alcotest.test_case(
    "A folded signature pattern checks the module like the written one",
    `Quick,
    () => {
      let plain =
        parse_exp(
          "module M : { let x : Int } = { let x = true } in M.x && true",
        );
      let folded =
        Language.Exp.map_term(
          ~f_pat=
            (cont, p: Language.Pat.t) =>
              switch (p.term) {
              | Asc(_, _) =>
                Language.Pat.fresh(
                  Projector(
                    {
                      kind: Fold,
                      model: "",
                    },
                    p,
                  ): Language.Pat.term,
                )
              | _ => cont(p)
              },
          plain,
        );
      let marks = e => statics(e) |> errors |> List.concat_map(~f=snd);
      Alcotest.(check(bool))(
        "the written one has marks",
        false,
        List.is_empty(marks(plain)),
      );
      Alcotest.check(
        testable_issue,
        "same marks",
        Marks(marks(plain)),
        Marks(marks(folded)),
      );
    },
  );

let test_evaluated_module_binding_leaves_earlier_members =
  Alcotest.test_case(
    "A type's path starts at the evaluated module before it",
    `Quick,
    () => {
      module F = Language.IdTagged.FreshGrammar;
      let modval = (x, e) => Language.Mod.fresh(ModVal(x, e));
      let exp =
        F.Exp.module_([
          modval("P", parse_exp("{ type T = Int }")),
          modval("a", parse_exp("(1 : P.T)")),
          modval("b", parse_exp("(true : P.T)")),
          modval("P", parse_exp("{ type T = Bool }")),
          modval("c", parse_exp("(true : P.T)")),
        ]);
      Alcotest.(check(list(string)))(
        "only b, a Bool at the first P's T",
        ["P.T vs Bool"],
        statics(exp)
        |> errors
        |> List.concat_map(~f=snd)
        |> List.map(
             ~f=
               fun
               | Language.Mark.ExpectationMismatch({ ana, syn, _ }) =>
                 Language.Typ.pretty_print(ana)
                 ++ " vs "
                 ++ Language.Typ.pretty_print(syn)
               | mark => Language.Mark.Variants.to_name(mark),
           ),
      );
    },
  );

/* The extra member `T` settles the module on its signature, so the body's
   own type is its syn type. */
let test_outer_alias_member_keeps_its_name =
  Alcotest.test_case(
    "A member typed at an outer alias keeps that name beside the body's own type written alike",
    `Quick,
    () => {
      let exp =
        parse_exp(
          "type T = Bool in module M : { let x : T } = { type T = Int; let x = 1 } in M.x && true",
        );
      let body_ty =
        Language.Id.Map.to_alist(statics(exp))
        |> List.find_map(~f=((_, info: Language.Info.t)) =>
             switch (info) {
             | InfoExp({ user_term: { term: Module(_), _ }, syn_ty, ctx, _ }) =>
               Some(Language.Typ.normalize(ctx, syn_ty))
             | _ => None
             }
           );
      Alcotest.check(
        Alcotest.option(testable_typ),
        "body type, its names replaced by what they mean",
        Some(expected_typ(sig_([val_("x", bool())]))),
        body_ty,
      );
    },
  );

let test_renamed_alias_leaves_member_type =
  fully_consistent_typecheck(
    "A renamed alias leaves a module member type of the same name",
    {|type T = Int in
type T = Bool in
module M = { type T = String } in
let s : M.T = "a" in
string_length(s)|},
    Some(int()),
  );

let test_renamed_alias_leaves_module_of_same_name =
  fully_consistent_typecheck(
    "A renamed alias leaves the paths of a module of the same name",
    {|type N = Int in
type N = Bool in
module N = { type U = String } in
let s : N.U = "a" in
string_length(s)|},
    Some(int()),
  );

let test_renamed_alias_leaves_let_bound_module =
  fully_consistent_typecheck(
    "A renamed alias leaves the paths of a let-bound module of the same name",
    {|type m = Int in
type m = Bool in
let m = { type T = String } in
let y : m.T = "a" in
string_length(y)|},
    Some(int()),
  );

let test_renamed_alias_leaves_let_bound_module_alias =
  fully_consistent_typecheck(
    "A renamed alias leaves the paths of a let-bound alias of a module",
    {|module M = { type T = String } in
type n = Int in
type n = Bool in
let n = M in
let y : n.T = "a" in
string_length(y)|},
    Some(int()),
  );

let test_renamed_alias_avoids_let_bound_module_name =
  fully_consistent_typecheck(
    "A renamed alias does not take the name of a let-bound module in its scope",
    {|type t = Int in
type t = Bool in
let t' = { type u = Int } in
(true : t)|},
    Some(bool()),
  );

/* A module with no type items binds no type path, so its name leaves the
   renamed alias in place. Scope renaming stopped at any module-defining
   let or module and read [t] as the first alias (AI review of #2732, B1). */
let test_renamed_alias_survives_let_bound_module_without_types =
  fully_consistent_typecheck(
    "A renamed alias keeps its meaning past a let-bound module with no type items of its name",
    {|type t = Int in
type t = Bool in
let t = { let v = 1 } in
(true : t)|},
    Some(bool()),
  );

let test_renamed_alias_survives_module_without_types =
  fully_consistent_typecheck(
    "A renamed alias keeps its meaning past a module with no type items of its name",
    {|type N = Int in
type N = Bool in
module N = { let v = 1 } in
(true : N)|},
    Some(bool()),
  );

/* A module-defining let inside module braces roots [m.T] at itself, not at
   the renamed alias [m] (AI review of #2732, B2). */
let test_module_item_let_bound_module_roots_paths =
  fully_consistent_typecheck(
    "A let-bound module inside module braces roots later paths past a renamed alias",
    {|type m = Int in
type m = Bool in
module M = { let m = { type T = String }; let y : m.T = "a" } in
string_length(M.y)|},
    Some(int()),
  );

/* A path root names the newest type or value of its name, so where a value
   of the renamed name is bound, which may be a module, its paths are left
   alone; a bare type of that name still means the renamed alias. */
let test_renamed_alias_leaves_module_parameter_paths =
  fully_consistent_typecheck(
    ~normalize=true,
    "A renamed alias leaves the paths of a module parameter of the same name",
    {|type m = Int in
type m = Bool in
let f = fun (m : { type U = String }) ->
  (string_length(("a" : m.U)), (true : m)) in
f({ type U = String })|},
    Some(prod([int(), bool()])),
  );

let test_renamed_alias_leaves_signature_member_paths =
  fully_consistent_typecheck(
    "A renamed alias leaves the paths of a signature member of the same name",
    {|type x = Int in
type x = Bool in
let f = fun (s : { let x : { type U = Int }; let y : x.U }) -> s.y + 1 in
f({ let x = { type U = Int }; let y = 2 })|},
    Some(int()),
  );

let test_renamed_alias_leaves_module_member_paths =
  fully_consistent_typecheck(
    "A renamed alias leaves the paths of a module member of the same name",
    {|type m = Int in
type m = Bool in
module M = { let m = { type U = Int }; let y : m.U = 3; let z : m = true } in
M.y + 1|},
    Some(int()),
  );

/* ===== SIGNATURE ITEMS ===== */

/* A signature declares each member once, by name: a later declaration of
   a name is marked, and the first is the member; a `let` whose pattern is
   not a name is marked and declares nothing. Values and modules share a
   namespace, type members have their own. */
let duplicate_member = (member: Language.Sig.member, m: Language.Mark.t) =>
  switch (m) {
  | SigDuplicateMember(m) => Language.Sig.same_kind(m, member)
  | _ => false
  };
let duplicate_value = name =>
  duplicate_member(Val(name, Language.Typ.temp(Unknown(Internal))));
let duplicate_type = name =>
  duplicate_member(
    TypeManifest(name, Language.Typ.temp(Unknown(Internal))),
  );
let not_a_name = (m: Language.Mark.t) =>
  switch (m) {
  | ExpectedSignatureName => true
  | _ => false
  };

/* The one marked signature item, if exactly one item is marked. */
let marked_sig_item = (source): option(Language.Sig.t) => {
  let items =
    Language.Id.Map.fold(
      statics(parse_exp(source)),
      ~init=[],
      ~f=(~key as _, ~data as info: Language.Info.t, acc) =>
      switch (info) {
      | InfoSig({ user_term, marks: [_, ..._], _ })
          when
            !
              List.exists(
                ~f=
                  (i: Language.Sig.t) =>
                    Language.Id.equal(
                      Language.Sig.rep_id(i),
                      Language.Sig.rep_id(user_term),
                    ),
                acc,
              ) => [
          user_term,
          ...acc,
        ]
      | _ => acc
      }
    );
  switch (items) {
  | [item] => Some(item)
  | _ => None
  };
};

let test_duplicate_value_member =
  single_mark_test(
    "A value member declared twice is an error",
    {|type S = { let x : Int; let x : Bool } in 1|},
    duplicate_value("x"),
  );

let test_duplicate_value_member_on_later_item =
  Alcotest.test_case(
    "The later of two value declarations carries the mark",
    `Quick,
    () => {
      let later =
        switch (
          marked_sig_item({|type S = { let x : Int; let x : Bool } in 1|})
          |> Option.map(~f=Language.Sig.member_of_item)
        ) {
        | Some(Some(Val("x", ty))) =>
          switch (Language.Typ.term_of(ty)) {
          | Atom(Bool) => true
          | _ => false
          }
        | _ => false
        };
      Alcotest.(check(bool))("marked item is `let x : Bool`", true, later);
    },
  );

let test_duplicate_manifest_type_member =
  single_mark_test(
    "A manifest type member declared twice is an error",
    {|type S = { type T = Int; type T = Bool } in 1|},
    duplicate_type("T"),
  );

let test_duplicate_module_member =
  single_mark_test(
    "A module member declared twice is an error",
    {|type S = { module m : {}; module m : {} } in 1|},
    duplicate_value("m"),
  );

let test_duplicate_value_and_module_member =
  single_mark_test(
    "A value and a module member share a namespace",
    {|type S = { let m : Int; module m : {} } in 1|},
    duplicate_value("m"),
  );

let test_value_and_type_member_same_name =
  fully_consistent_typecheck(
    "A value member and a type member may share a name",
    {|type S = { let x : Int; type x = Int } in 1|},
    Some(int()),
  );

let test_first_declaration_is_the_member =
  single_mark_test(
    "The first of two declarations is the member a module is checked against",
    {|let m : { let x : Int; let x : Bool } = { let x = 1 } in m.x + 1|},
    duplicate_value("x"),
  );

let test_later_declaration_is_not_the_member =
  Alcotest.test_case(
    "A module matching only the later declaration is marked against the first",
    `Quick,
    () => {
      let marks =
        marks_of(
          {|let m : { let x : Int; let x : Bool } = { let x = true } in m.x|},
        );
      Alcotest.(check(bool))(
        "a duplicate mark and an Int-vs-Bool mismatch",
        true,
        List.exists(~f=duplicate_value("x"), marks)
        && List.exists(~f=is_int_vs(Bool), marks)
        && List.length(marks) == 2,
      );
    },
  );

let test_first_type_member_scopes_later_items =
  single_mark_test(
    "Later items see the first declaration of a type member",
    {|type S = { type T = Int; type T = Bool; let x : T } in let m : S = { type T = Int; let x = 1 } in m.x + 1|},
    duplicate_type("T"),
  );

let test_sig_let_not_a_name =
  single_mark_test(
    "A signature `let` whose pattern is not a name is an error",
    {|type S = { let (a, b) : (Int, Int) } in 1|},
    not_a_name,
  );

let test_sig_let_wildcard_not_a_name =
  single_mark_test(
    "A signature `let _` is an error",
    {|type S = { let _ : Int } in 1|},
    not_a_name,
  );

let test_sig_let_hole_declares_nothing =
  no_marks_test(
    "A signature `let` with a hole for its name is not an error",
    {|type S = { let ? : Int } in 1|},
  );

let test_sig_let_not_a_name_declares_nothing =
  Alcotest.test_case(
    "A `let` that is not a name declares no member",
    `Quick,
    () => {
      let marks =
        marks_of(
          {|type S = { let (a, b) : (Int, Int) } in fun (m : S) -> m.a|},
        );
      Alcotest.(check(bool))(
        "the pattern mark and a missing member",
        true,
        List.exists(~f=not_a_name, marks)
        && List.exists(
             ~f=
               (m: Language.Mark.t) =>
                 switch (m) {
                 | ModuleMemberNotFound({ name: "a", _ }) => true
                 | _ => false
                 },
             marks,
           )
        && List.length(marks) == 2,
      );
    },
  );

/* ===== PATHS LEAVING THEIR SCOPE =====
   A type path rooted at a module is read, where the module's scope ends,
   as what it denotes there: the binder is not in scope outside. */
let test_let_body_path_avoided =
  fully_consistent_typecheck(
    "A let body's path through the module it binds is its definition outside",
    {|module M = { type T = Int } in let y : M.T = 1 in y|},
    Some(int()),
  );

let test_fun_codomain_path_avoided =
  fully_consistent_typecheck(
    "A function's result path through its module parameter is its definition",
    {|fun (m : { type T = Int; let x : T }) -> (m.x : m.T)|},
    Some(arrow(sig_([type_("T", int()), val_("x", var("T"))]), int())),
  );

let test_case_arm_path_avoided =
  fully_consistent_typecheck(
    "A case arm's path through the module its pattern binds is its definition",
    {|case { type T = Int; let x = 1 : T } | m => (m.x : m.T) end|},
    Some(int()),
  );

let test_nested_path_avoided =
  fully_consistent_typecheck(
    "A path through a sub-module of a module leaving scope is its definition",
    {|module M = { type T = Int; module P = { type U = [T] } } in let z : M.P.U = [1] in z|},
    Some(list(int())),
  );

let test_dependent_parameter_path_avoided =
  fully_consistent_typecheck(
    "A parameter's signature naming an earlier parameter's member is spelled out",
    {|fun (m : { type T = Int }) -> fun (n : { type U = m.T }) -> (1 : n.U)|},
    Some(
      arrow(
        sig_([type_("T", int())]),
        arrow(sig_([type_("U", int())]), int()),
      ),
    ),
  );

/* The parameter is `?`-typed, so its path denotes nothing: the codomain is
   `?`, not a path read through whatever `m` is bound at a call. */
let test_unannotated_parameter_path_avoided =
  fully_consistent_typecheck(
    "A path through an unannotated parameter does not leave the function",
    {|let f = fun m -> (m.x : m.T) in
let m = { type T = Bool; let x : T = true } in
f(m) + 1|},
    Some(int()),
  );

/* The type projection stays in scope when the module leaves. */
let test_path_through_newer_type_not_avoided =
  fully_consistent_typecheck(
    ~normalize=true,
    "A type projection is independent of an earlier module of the same name",
    {|module M = { type T = Bool; let x = true } in
type M = { type T = Int } in
let y : M..T = 1 in
y|},
    Some(int()),
  );

/* ===== MEMBERS READ THROUGH THEIR PATH ===== */
let test_member_typed_through_its_path =
  fully_consistent_typecheck(
    "A member read through a module's path is typed by the path's type member",
    {|module M = { type T = Bool; let x : T = true } in let b : M.T = M.x in b && true|},
    Some(bool()),
  );

let test_member_through_path_synthesizes_path =
  Alcotest.test_case(
    "M.x synthesizes M.T",
    `Quick,
    () => {
      let dots =
        exp_infos_at(
          {|module M = { type T = Bool; let x : T = true } in M.x|},
          fun
          | InfoExp({ user_term: { term: Dot(_), _ }, _ }) => true
          | _ => false,
        );
      List.iter(
        ~f=
          (info: Language.Info.exp) =>
            Alcotest.check(
              testable_typ,
              "the dot's type",
              Language.Typ.project(var("M"), ["T"]),
              info.elab_syn_ty,
            ),
        dots,
      );
    },
  );

let test_member_through_path_mismatch_names_path =
  single_mark_test(
    "A member read through its path reports the path in a mismatch",
    {|module M = { type T = Bool; let x : T = true } in M.x + 1|},
    fun
    | ExpectationMismatch({
        syn:
          {
            term:
              Path(
                Select(
                  { term: Var(m), _ },
                  TypeStep,
                  { term: Label("T"), _ },
                ),
              ),
            _,
          },
        _,
      }) =>
      String.equal(Language.TyVar.written(m), "M")
    | _ => false,
  );

let test_sub_module_member_through_path =
  fully_consistent_typecheck(
    "A sub-module's member is typed through the sub-module's path",
    {|module M = { type T = Int; module Q = { type T = String; let x : T = "a" } } in let s : M.Q.T = M.Q.x in string_length(s)|},
    Some(int()),
  );

let test_member_of_a_literal_stands_alone =
  fully_consistent_typecheck(
    "A member of a module that is no path is typed by its definition",
    {|({ type T = Int; let x : T = 1 }).x|},
    Some(int()),
  );

let test_path_to_abstract_member_meets_the_variable =
  fully_consistent_typecheck(
    ~normalize=true,
    "A path to a member defined as an abstract type variable meets the variable",
    {|typfun U -> fun (m : { type T = U }) -> fun (y : U) -> (y : m.T)|},
    Some(
      poly(
        FTemp.TPat.var("U"),
        arrow(sig_([type_("T", var("U"))]), arrow(var("U"), var("U"))),
      ),
    ),
  );

/* Alias loops through a module name crashed statics before aliases
   resolved lexically (found by #2431's generators, listed on #2686). */
let test_alias_loop_through_module_name =
  inconsistent_typecheck(
    "An alias loop through a module name reports the unbound name",
    {|{ type y = x; module x = y; type z = x }|},
  );

/* The module [m] shadows the type variable [m] that its own [t] names;
   [m.t] still means that type variable, so [1] does not fit it. */
let test_module_shadowing_tvar_reports_mismatch =
  single_mark_test(
    "A module shadowing the type variable its member names reports the mismatch",
    {|typfun m -> let m = { type t = m; let v = 1 } in (1 : m.t)|},
    fun
    | ExpectationMismatch(_) => true
    | _ => false,
  );

/* A module's `type A` item binds over the items after it, not over what
   was written before the module: [a]'s type is the type variable A. */
let test_type_item_does_not_capture_abstract_tvar =
  single_mark_test(
    "A module's type item does not capture a same-named type variable",
    {|typfun A -> fun (a : A) -> module M = { type A = Int; let x : A = a } in M.x|},
    fun
    | ExpectationMismatch(_) => true
    | _ => false,
  );

let test_type_item_does_not_capture_abstract_tvar_in_arithmetic =
  single_mark_test(
    "A module's type item does not make a same-named type variable Int",
    {|typfun A -> fun (a : A) -> module M = { type A = Int; let x = a + 1 } in M.x|},
    fun
    | ExpectationMismatch(_) => true
    | _ => false,
  );

let test_nested_type_item_does_not_capture_abstract_tvar =
  single_mark_test(
    "A sub-module's type item does not capture a same-named type variable",
    {|typfun A -> fun (a : A) -> let m = { module N = { type A = Int; let x : A = a } } in m.N.x|},
    fun
    | ExpectationMismatch(_) => true
    | _ => false,
  );

/* Renamed in the body, the member keeps its name: [M.A] is the module's
   Int, and the item after it reads [A] as the member. */
let test_renamed_type_item_is_member_by_name =
  fully_consistent_typecheck(
    "A type item renamed for shadowing is still the member of its name",
    {|typfun A -> module M = { type A = Int; let x : A = 1 } in let y : M.A = M.x in y + 1|},
    Some(poly(TPat.var("A"), int())),
  );

/* A path's root names its binder, so a module bound under a name in scope
   captures no type naming the earlier one, such as an expected type carried
   into its scope. */
let test_module_shadowing_module_keeps_expected_type =
  reports_errors(
    1,
    "An expected type naming a module keeps its meaning under a module shadowing it",
    {|module B = { type T = Int } in
let x : B.T = (module B = { type T = Bool } in true) in
1|},
  );

let test_value_shadowing_module_keeps_expected_type =
  reports_errors(
    1,
    "An expected type naming a module keeps its meaning under a value shadowing it",
    {|let m = { type T = Int } in
let x : m.T = (let m = { type T = Bool } in true) in
x|},
  );

let test_module_type_escaping_its_scope =
  reports_errors(
    1,
    "A module's type escaping its scope is not read as the module it shadows",
    {|module B = { type T = Int } in
let x : B.T = (module B = { type T = Bool } in (true : B.T)) in
1|},
  );

/* A type leaving a module's scope has the member's type in place of the
   path, so no other module of that name reads it. */
let test_let_type_leaving_module_scope_is_member =
  fully_consistent_typecheck(
    "A let's type naming its own module's member leaves its scope as that member",
    {|let m = { type T = Int } in
let y = (let m = { type T = Bool } in (true : m.T)) in
!y|},
    Some(bool()),
  );

let test_let_type_leaving_module_scope_mismatch =
  reports_errors(
    1,
    "A let's type naming its own module's member is not the outer module's",
    {|let m = { type T = Int } in
let y = (let m = { type T = Bool } in (true : m.T)) in
(y : m.T)|},
  );

let test_let_type_leaving_unshadowed_module_scope =
  reports_errors(
    1,
    "A let's type naming its own module's member is that member outside it",
    {|let y = (let m = { type T = Bool } in (true : m.T)) in
y + 1|},
  );

let test_fun_result_leaving_module_scope =
  reports_errors(
    1,
    "A function's result naming its module argument's member is that member outside it",
    {|let m = { type T = Int } in
let f = fun (m : { type T = Bool }) -> (true : m.T) in
(f({ type T = Bool }) : m.T)|},
  );

let test_case_rule_leaving_module_scope =
  reports_errors(
    1,
    "A case rule's type naming its bound module's member is that member outside it",
    {|let y = (case { type T = Bool } | m => (true : m.T) end) in
y + 1|},
  );

let test_sig_member_keeps_outer_alias_def =
  fully_consistent_typecheck(
    "A signature's type member does not capture its name in an outer alias's definition",
    {|type A = Int in
type T = A in
let f = fun (s : { type A = Bool; let y : T; type T = Int }) -> s.y + 1 in
1|},
    Some(int()),
  );

let test_sig_member_keeps_outer_alias_def_mismatch =
  reports_errors(
    1,
    "A signature's type member named like an outer alias's definition is not it",
    {|type A = Int in
type T = A in
let f = fun (s : { type A = Bool; let y : T; type T = Int }) -> if s.y then 1 else 2 in
1|},
  );

let test_sig_module_member_keeps_outer_path_root =
  fully_consistent_typecheck(
    "A signature's module member does not capture the root of an outer alias's path",
    {|module M = { type U = Int } in
type T = M.U in
let f = fun (s : { module M : { type U = Bool }; let y : T; type T = Int; let z : M.U }) -> !(s.z) && (s.y + 1 == 2) in
1|},
    Some(int()),
  );

let test_renamed_sig_member_is_found_by_siblings =
  fully_consistent_typecheck(
    "A signature's renamed type member is the one its later items and nested signatures name",
    {|type A = Int in
let f = fun (s : { type A = Bool; let y : A; let w : { type A = Int; let v : A } }) -> !(s.y) && (s.w.v + 1 == 2) in
1|},
    Some(int()),
  );

/* ===== WHAT THE INSPECTOR IS TOLD ABOUT A PATH ===== */

let typ_infos_at =
    (source, pred: Language.Info.typ => bool): list(Language.Info.typ) =>
  switch (
    Language.Id.Map.to_alist(statics(parse_exp(source)))
    |> List.filter_map(~f=((_, info: Language.Info.t)) =>
         switch (info) {
         | InfoTyp(t) when pred(t) => Some(t)
         | _ => None
         }
       )
    |> List.dedup_and_sort(~compare=(a: Language.Info.typ, b) =>
         Language.Id.compare(
           Language.Typ.rep_id(a.user_term),
           Language.Typ.rep_id(b.user_term),
         )
       )
  ) {
  | [] => Alcotest.fail("No type node matches the predicate in " ++ source)
  | infos => infos
  };
let is_root = (name, info: Language.Info.typ) =>
  switch (info.user_term.term, info.expects) {
  | (Var(x), ProjectionExpected | EntryExpected) =>
    String.equal(Language.TyVar.written(x), name)
  | _ => false
  };
let is_path_to = (label, info: Language.Info.typ) =>
  switch (info.user_term.term) {
  | ProdProjection(_, { term: Label(l), _ })
  | Path(Select(_, _, { term: Label(l), _ })) => String.equal(l, label)
  | _ => false
  };
let cls_at = (source, pred) =>
  typ_infos_at(source, pred)
  |> List.map(~f=(info: Language.Info.typ) => Language.Cls.show(info.cls));
let message_at = (source, pred) =>
  switch (typ_infos_at(source, pred)) {
  | [info] => info.message
  | _ => Alcotest.fail("Expected one type node in " ++ source)
  };

let test_module_path_parts_classes =
  Alcotest.test_case(
    "A module path's root, projections and labels have module classes",
    `Quick,
    () => {
      let check = (what, source, pred, expected) =>
        Alcotest.(check(list(string)))(
          what,
          [expected],
          cls_at(source, pred),
        );
      let src = {|module M = { module P = { type T = Int } } in
let x : M.P.T = 1 in x|};
      check("root", src, is_root("M"), "Module reference");
      check("middle", src, is_path_to("P"), "Module projection");
      check("end", src, is_path_to("T"), "Module projection");
      let check_label = (what, source, label, expected) =>
        Alcotest.(check(list(string)))(
          what,
          [expected],
          label_infos_at(source, label)
          |> List.map(~f=(info: Language.Info.label) =>
               Language.Cls.show(info.cls)
             ),
        );
      check_label("sub-module label", src, "P", "Module reference");
      check_label("type member label", src, "T", "Module member");
      /* A value of unknown type, and an unbound name, may be modules. */
      check(
        "unknown root",
        {|fun m -> let x : m.T = 1 in x|},
        is_root("m"),
        "Module reference",
      );
      check(
        "unknown root's projection",
        {|fun m -> let x : m.T = 1 in x|},
        is_path_to("T"),
        "Module projection",
      );
      check(
        "unbound root",
        {|let x : N.T = 1 in x|},
        is_root("N"),
        "Module reference",
      );
      /* A tuple alias root stays a type. */
      let tuple = {|type pt = (x = Int, y = Int) in let a : pt..x = 1 in a|};
      check("tuple alias root", tuple, is_root("pt"), "Type variable");
      check("tuple projection", tuple, is_path_to("x"), "Tuple projection");
    },
  );

let test_projection_carriers = [
  no_marks_test(
    "A path can start with a type function returning a signature",
    {|type S(a) = { type T = a } in let x : S(Int)..T = 1 in x|},
  ),
  no_marks_test(
    "A parameterized signature can continue through a tuple field",
    {|type S(a) = { type T = (b = a) } in let x : (S(Bool))..T..b = true in x|},
  ),
  has_mark_test(
    "A renamed type parameter is also renamed at a path root",
    {|let f : poly A -> A = typfun B -> (let x : A..b = ? in x) in f|},
    fun
    | TypVariableCalled({ name: "A", called: "B" }) => true
    | _ => false,
  ),
  Alcotest.test_case(
    "A tuple field selected through a signature uses the tuple's labels",
    `Quick,
    () =>
    List.iter(
      [
        {|module M = { type T = (a=Int) } in let x : M.T..b = 1 in x|},
        {|type S = { type T = (a=Int) } in let x : S..T..b = 1 in x|},
        {|module M = { module I = { type T = (a=Int) } } in let x : (M.I.T)..b = 1 in x|},
      ],
      ~f=src => {
        Alcotest.(check(list(string)))(
          src,
          ["Tuple projection"],
          cls_at(src, is_path_to("b")),
        );
        Alcotest.(check(bool))(
          src,
          true,
          switch (marks_at(src, is_label("b"))) {
          | [Language.Mark.InvalidLabel("b", ["a"])] => true
          | _ => false
          },
        );
      },
    )
  ),
  Alcotest.test_case(
    "A submodule of unknown type is present on the path",
    `Quick,
    () => {
      let src = {|module M = { module P = ? } in let x : M.P.T = 1 in x|};
      switch (message_at(src, is_path_to("P"))) {
      | Some(TypOk(ModulePath({ signature: { term: Unknown(_), _ }, _ }))) =>
        ()
      | _ => Alcotest.fail(src)
      };
    },
  ),
];

let test_module_path_root_messages =
  Alcotest.test_case(
    "A path's root is described as a module, or as the alias it is",
    `Quick,
    () => {
      switch (
        message_at(
          {|module M = { type T = Int } in let x : M.T = 1 in x|},
          is_root("M"),
        )
      ) {
      | Some(TypOk(ModulePath({ signature, _ }))) =>
        Alcotest.check(
          testable_typ,
          "M's signature",
          closed_sig_([type_("T", int())]),
          signature,
        )
      | _ => Alcotest.fail("M is not described as a module")
      };
      switch (message_at({|fun m -> let x : m.T = 1 in x|}, is_root("m"))) {
      | Some(TypOk(ModulePath({ signature: { term: Unknown(_), _ }, _ }))) =>
        ()
      | _ => Alcotest.fail("m is not described as a possible module")
      };
      switch (
        message_at(
          {|type pt = (x = Int, y = Int) in let a : pt..x = 1 in a|},
          is_root("pt"),
        )
      ) {
      | Some(TypOk(TypeAlias(_, { term: Prod(_), _ }))) => ()
      | _ => Alcotest.fail("pt is not described as an alias of a tuple")
      };
      switch (
        message_at(
          {|type MT = { type T = Int } in let a : MT..T = 1 in a|},
          is_root("MT"),
        )
      ) {
      | Some(TypOk(TypeAlias(_, { term: Sig(_), _ }))) => ()
      | _ => Alcotest.fail("MT is not described as an alias of a signature")
      };
    },
  );

let test_unbound_path_root =
  single_mark_test(
    "An unbound path root is reported once, on the root",
    {|let x : N.T = 1 in x|},
    fun
    | Language.Mark.TypFreeTypeVariable("N") => true
    | _ => false,
  );

/* A path means the same with its left in parentheses or folded: each
   program, given how the left is written, has the marks it has bare. */
let test_wrapped_path_roots =
  [
    (
      "module",
      w =>
        "module M = { type T = Int } in let x : " ++ w("M") ++ ".T = 1 in x",
    ),
    (
      "wrong use of a member",
      w =>
        "module M = { type T = Int } in let x : "
        ++ w("M")
        ++ ".T = true in x",
    ),
    (
      "missing member",
      w =>
        "module M = { type T = Int } in let x : " ++ w("M") ++ ".U = 1 in x",
    ),
    (
      "root of a longer path",
      w =>
        "module M = { module N = { type T = Int } } in let x : "
        ++ w("M")
        ++ ".N.T = true in x",
    ),
    (
      "sub-module",
      w =>
        "module M = { module N = { type T = Int } } in let x : "
        ++ w("M.N")
        ++ ".T = true in x",
    ),
    (
      "sub-module of a wrapped root",
      w =>
        "module M = { module N = { type T = Int } } in let x : "
        ++ w(w("M") ++ ".N")
        ++ ".T = true in x",
    ),
    (
      "missing sub-module",
      w =>
        "module M = { type T = Int } in let x : " ++ w("M.N") ++ ".T = 1 in x",
    ),
    (
      "parameter",
      w =>
        "fun (m : { type T = Int }) -> let x : " ++ w("m") ++ ".T = true in x",
    ),
    ("parameter of unknown type", w => "fun m -> (1 : " ++ w("m") ++ ".T)"),
    ("unbound", w => "let x : " ++ w("N") ++ ".T = 1 in x"),
    (
      "not a module",
      w => "let n = 1 in let x : " ++ w("n") ++ ".T = 1 in x",
    ),
    ("not a path", w => "let x : " ++ w("Int") ++ ".y = 1 in x"),
    (
      "tuple alias",
      w =>
        "type P = (a = Int, b = Int) in let x : "
        ++ w("P")
        ++ "..a = true in x",
    ),
    (
      "module after an alias of its name",
      w =>
        "type M = Bool in module M = { type T = Int } in let x : "
        ++ w("M")
        ++ ".T = true in x",
    ),
    (
      "earlier item of a signature",
      w =>
        "fun (m : { module P : { type T = Int }; let y : "
        ++ w("P")
        ++ ".T }) -> (m.y : Bool)",
    ),
    (
      "earlier item of a module",
      w =>
        "{ module P = { type T = Int }; let y : " ++ w("P") ++ ".T = true }",
    ),
    (
      "module that leaves its scope",
      w =>
        "let f = (module M = { type T = Int } in fun (x : "
        ++ w("M")
        ++ ".T) -> x) in f(true)",
    ),
    (
      "function at its own name",
      w =>
        "let m = fun (x : Int) -> case x | (y : "
        ++ w("m")
        ++ ".T) => y end in 0",
    ),
  ]
  |> List.concat_map(~f=((name, program: (string => string) => string)) =>
       [
         ("in parentheses", root => "(" ++ root ++ ")"),
         ("in two parentheses", root => "((" ++ root ++ "))"),
         ("folded", root => "^^fold(" ++ root ++ ")"),
       ]
       |> List.map(~f=((how, wrap)) =>
            Alcotest.test_case(
              "A path's left " ++ how ++ ": " ++ name, `Quick, () =>
              Alcotest.(check(int))(
                program(wrap),
                List.length(marks_of(program(Fn.id))),
                List.length(marks_of(program(wrap))),
              )
            )
          )
     );

let test_missing_sub_module_message =
  Alcotest.test_case(
    "A missing sub-module in the middle of a path is described as one",
    `Quick,
    () =>
    switch (
      message_at(
        {|module M = {} in let a : M.P.T = 1 in a|},
        is_path_to("P"),
      )
    ) {
    | Some(
        TypOk(
          TypeUnderdetermined(
            ModuleMemberMissing(SubModule, { name: "P", _ }),
          ),
        ),
      ) =>
      ()
    | _ => Alcotest.fail("M.P is not described as a missing sub-module")
    }
  );

let test_sig_items_carry_their_members =
  Alcotest.test_case(
    "A signature item's info carries the member it declares, naming an earlier type member as the item's scope does",
    `Quick,
    () => {
      let members =
        Language.Id.Map.to_alist(
          statics(
            parse_exp(
              {|let m : { type T = Int; let x : T } = { type T = Int; let x = 1 } in m|},
            ),
          ),
        )
        |> List.filter_map(~f=((_, info: Language.Info.t)) =>
             switch (info) {
             | InfoSig({ member: Some(TypeManifest(name, ty)), ctx, _ }) =>
               Some(("type " ++ name, ctx, ty))
             | InfoSig({ member: Some(Val(name, ty)), ctx, _ }) =>
               Some(("let " ++ name, ctx, ty))
             | _ => None
             }
           )
        |> List.map(~f=((name, ctx, ty)) =>
             (name, Haz3lcore.ErrorPrint.Print.typ_among(ctx, [ty], ty))
           )
        |> List.dedup_and_sort(~compare=((a, _), (b, _)) =>
             String.compare(a, b)
           );
      Alcotest.(check(list(pair(string, string))))(
        "members",
        [("let x", "T"), ("type T", "Int")],
        members,
      );
    },
  );

let test_module_type_item_names_renamed_alias =
  fully_consistent_typecheck(
    "A module's type item names the renamed alias in scope where it is written",
    {|type S = Int in
type S = Bool in
module N = { type T = S; let x : T = true } in
let y : N.T = N.x in
y|},
    Some(bool()),
  );

/* [N] is unbound where [U] is written, so [M.U] is unknown, and the later
   [type N] does not capture it: the one error is the unbound name. */
let test_module_type_item_unbound_name_not_captured =
  reports_errors(
    1,
    "An unbound name in a module's type item is not captured by a later alias",
    {|module M = { type U = N } in
type N = Int in
let x : M.U = true in
x|},
  );

/* The [T] in [x]'s type names the member [type T = Bool], so [m.x] is Bool,
   and neither [T] outside is read for it. */
let test_sig_item_names_its_own_type_member =
  fully_consistent_typecheck(
    "A signature's item names its own type member, not an outer alias",
    {|type T = Int in
type T = String in
let f = fun (m : {type T = Bool; let x : T}) -> m.x in
let y : Bool = f({type T = Bool; let x = true}) in
y|},
    Some(bool()),
  );

/* [m.x] has the member's type, and not one that nothing binds, which would go
   with every other. */
let test_sig_item_type_member_is_no_other_type =
  Alcotest.test_case(
    "A signature's item with its own type member's type is of no outer type of that name",
    `Quick,
    () =>
    List.iter(["Int", "String"], ~f=outer =>
      Alcotest.check(
        Alcotest.int,
        outer,
        1,
        {|type T = Int in
type T = String in
let f = fun (m : {type T = Bool; let x : T}) -> m.x in
let y : |}
        ++ outer
        ++ {| = f(?) in
y|}
        |> parse_exp
        |> statics
        |> errors
        |> List.length,
      )
    )
  );

/* A signature closed as statics closes one. */
let closed_typ = (written: string): Language.Typ.t => {
  let ctx = Language.Ctx.empty;
  Language.TypeDecl.close(
    ctx,
    Language.Typ.resolve_vars(ctx, parse_typ(written)),
  );
};

/* A member may name one above it, take parameters, or be recursive. */
let test_sig_type_members_by_definition =
  Alcotest.test_case(
    "A signature's type members are read as in a program", `Quick, () =>
    List.iter(
      [
        ("{type T = Bool; type U = [T]; let x : U}", "[Bool]"),
        ("{type P(a, b) = (b, a); let x : P(Bool, Int)}", "(Int, Bool)"),
        ("{type L = + Nil + Cons(L); let x : L}", "rec L -> + Nil + Cons(L)"),
        ("{let n : {type T = Bool; let x : T}; let x : Int}", "Int"),
      ],
      ~f=((signature, field)) => {
      Alcotest.check(
        testable_typ,
        signature,
        parse_typ(field),
        {
          switch (closed_typ(signature).term) {
          | Sig(s) =>
            Language.Sig.find_value(Language.Typ.sig_members(s), "x")
            |> Option.value_exn
            |> Language.Typ.normalize(Language.Ctx.empty)
          | _ => Alcotest.fail("not a signature")
          };
        },
      )
    })
  );

/* No [T] is outside, so it is the member or nothing; [L] names itself. */
let test_sig_items_name_types_above =
  reports_errors(
    0,
    "A signature's items name the types declared above them",
    {|let m : {
  type T = Bool;
  type P(a) = (a, T);
  type L = + Nil + Cons(L);
  let x : P(Int);
  let n : {let l : L}
} = {
  type T = Bool;
  type P(a) = (a, T);
  type L = + Nil + Cons(L);
  let x = (1, true);
  let n = {let l = Cons(Nil)}
} in
m.x|},
  );

let test_sig_items_do_not_name_types_below =
  reports_errors(
    1,
    "A signature's item does not name a type declared below it",
    {|type S = {let x : T; type T = Bool} in 1|},
  );

/* `module M : S` in a signature: a field, as `let` declares one, whose name may
   be capitalized. */
let test_sig_module =
  fully_consistent_typecheck(
    "A signature declares a module",
    {|module M : { module N : { let x : Int }; let y : Bool } = { module N = { let x = 1 }; let y = true } in M.N|},
    Some(sig_([val_("x", int())])),
  );

let test_sig_module_as_let =
  Alcotest.test_case("A signature's module is read like a let", `Quick, () =>
    List.iter(
      [
        ("module n : { let x : Int }", "let n : { let x : Int }"),
        ("type T = Bool; module n : [T]", "type T = Bool; let n : [T]"),
        ("module n : ?", "let n : ?"),
        ("module n", "let n"),
      ],
      ~f=((module_, let_)) => {
        let read = item => closed_typ("{ " ++ item ++ "; let y : Int }");
        /* The keyword is kept, and says nothing of the type. */
        Alcotest.(check(bool))(
          module_,
          true,
          Language.Typ.equal_up_to_aliases(
            Language.Ctx.empty,
            read(let_),
            read(module_),
          ),
        );
      },
    )
  );

let test_sig_module_names_types_above =
  reports_errors(
    0,
    "A signature's module names the types declared above it",
    {|type T = Int in
module M : {
  type T = Bool;
  module N : { let x : T; type T = String; let y : T }
} = {
  type T = Bool;
  module N = { let x = true; type T = String; let y = "" }
} in
(M.N.x && true, M.N.y ++ "")|},
  );

let test_sig_module_unknown =
  reports_errors(
    0,
    "A module declared without a signature may be any",
    {|module M : { module N } = { module N = { let x = 1 } } in M.N.x + 1|},
  );

let test_sig_shadowing_does_not_capture_outer_poly =
  reports_errors(
    1,
    "A signature's type member does not capture a type parameter around it that an earlier member names",
    {|let f : poly a -> { type F(b) = (a, b); type a = Bool; type G(b) = F(b); let x : G(String) } = typfun a -> { type F(b) = (a, b); type a = Bool; type G(b) = F(b); let x = (true, "hi") } in (f@<Int>).x|},
  );

let test_sig_shadowing_does_not_capture_outer_sig_member =
  fully_consistent_typecheck(
    "A signature's type member does not capture one of the signature around it that an earlier member names",
    {|let m : { type T = Int; let n : { type A = T; type T = Bool; type C = A; let x : C } } = { type T = Int; let n = { type A = T; type T = Bool; type C = A; let x = 1 } } in m.n.x + 1|},
    Some(int()),
  );

let test_sig_unbound_not_captured_by_later_member =
  reports_errors(
    1,
    "A name that a signature's type member leaves unbound is not one declared below it",
    {|type S = { type A = B; type B = Int; type C = A; let x : C } in fun (m : S) -> (m.x : Bool)|},
  );

let test_sig_recursive_sig_member =
  reports_errors(
    1,
    "A signature's type member that is a signature may name itself",
    {|let m : { type T = { let x : T }; let a : T } = { type T = { let x : T }; let a = { let x = 42 } } in m.a.x|},
  );

let test_name_twice_in_pattern =
  reports_errors(
    2,
    "A name bound twice by one pattern is an error at each, and nowhere else",
    {|let m = { let (x, x) = (1, 2); let y = 1 } in m.y|},
  );

/* A module's name is bound as a value only, never as a type alias too, so
   it takes over no type of its name, and a type naming one module is not
   read against another. */

/* [x]'s [N] is the type variable, not the module [N] bound after it, so
   the ascription is a mismatch. */
let test_module_shadowing_tvar_keeps_variable_types =
  reports_errors(
    1,
    "A module shadowing an abstract type variable leaves the types of earlier variables",
    {|typfun N -> fun (x : N) -> module N = { type U = Int } in (x : (U = Int))|},
  );

/* The expected [B.T] names the outer [B], Int, not the inner one, Bool, so
   the inner [B.T] leaving its module's scope does not fit it. */
let test_ascription_under_shadowing_module_keeps_expected_type =
  reports_errors(
    1,
    "A module shadowing a module leaves an expected type naming the outer one",
    {|module B = { type T = Int } in
let x : B.T = (module B = { type T = Bool } in (true : B.T)) in
x|},
  );

/* The definition of [N] is the constructor, so [N] has no type [T]. */
let test_constructor_shadowing_module_exports_no_types =
  inconsistent_typecheck(
    "A constructor that shadows a module does not export its types",
    {|module M = { type T = Int } in type S = + M + B in let n = M in (1 : n.T)|},
  );

/* The items after [T] read [M] as the constructor, but the member [M] is
   still the module. */
let test_constructor_shadowing_module_keeps_member =
  reports_errors(
    0,
    "A module member with a constructor's name is still exported",
    {|module N = { module M = { let y = 1 }; type T = + M + B; let t : T = M } in
(N.M.y + 1, N.t)|},
  );

/* [P.A]'s [B] is [M]'s item, Int, not the later alias [B], Bool. */
let test_nested_module_type_keeps_enclosing_item =
  fully_consistent_typecheck(
    "A nested module's type naming an item of its enclosing module is not captured by a later alias",
    {|module M = { type B = Int; module P = { type A = B } } in
type B = Bool in
let z : M.P.A = 1 in
z + 1|},
    Some(int()),
  );

/* [U] is exported as what [T], the outer module's item, stands for: [T] is
   unbound outside [N]. */
let test_nested_module_names_outer_item =
  reports_errors(
    0,
    "A nested module's type naming an item of the outer module has its constructors",
    {|module N = { type T = + A + B(Int); module I = { type U = T } } in
let x : N.I.U = B(1) in
case x | A => 0 | B(n) => n end|},
  );

let test_error_nested_module_names_outer_item =
  reports_errors(
    1,
    "A nested module's type naming an item of the outer module is that type",
    {|module N = { type T = Int; module I = { type U = T } } in
let x : N.I.U = true in x|},
  );

/* [L]'s [A] is [M]'s item, Int, not the later alias [A], Bool. */
let test_module_recursive_type_keeps_earlier_item =
  reports_errors(
    0,
    "A module's recursive type naming an earlier item of the module is not captured by a later alias",
    {|module M = { type A = Int; type L = Nil + Cons(A, L) } in
type A = Bool in
let l : M.L = Cons(1, Nil) in
l|},
  );

/* [x] is bound as a value, so the ascription's [x] is an unbound type: a
   let whose definition is a variable aliases no type of that variable's
   name. */
let test_let_of_variable_is_not_a_type_alias =
  reports_errors(
    1,
    "A let whose definition is a variable does not alias a type of that name", // https://github.com/hazelgrove/hazel/issues/2956
    {|let y = 1 in type y = Bool in let x = y in (true : x)|},
  );

/* With [y] bound as a type twice, [x] is still bound as a value only, so
   the ascription's [x] is an unbound type: it aliases neither the [y] in
   scope, Bool, nor the shadowed one, Int. One error either way, so this
   checks which error, not how many. */
let test_let_of_variable_aliases_shadowed_type =
  Alcotest.test_case(
    "A let whose definition is a variable does not alias a shadowed type of that name",
    `Quick,
    () =>
    Alcotest.check(
      Alcotest.list(testable_issue),
      "marks",
      [Marks([TypFreeTypeVariable("x")])],
      {|let y = 1 in type y = Int in type y = Bool in let x = y in (true : x)|}
      |> parse_exp
      |> statics
      |> errors
      |> List.map(~f=((_, marks)) => Marks(marks)),
    )
  );

/* [M]'s signature names the [T] in scope, Bool. */
let test_module_sig_names_type_in_scope =
  fully_consistent_typecheck(
    "A module's signature names the type in scope where it is written",
    {|type T = Int in type T = Bool in module M : { let x : T } = { let x = true } in !M.x|},
    Some(bool()),
  );

/* The signature's [T] is the outer one, Int, not the module's own [T],
   Bool, so [x] matches it. */
let test_sig_annotation_not_captured_by_module_item =
  reports_errors(
    0,
    "A signature annotation's type is not captured by the module's own type item",
    {|type T = Int in let m : { let x : T } = { type T = Bool; let x = 1 } in m.x + 1|},
  );

let test_module_sig_by_name_checked =
  reports_errors(
    1,
    "A module's definition is checked at a signature given by its name",
    {|type S = { let x : Int } in module M : S = { let x = true } in M.x + 1|},
  );

let test_module_sig_of_variable_checked =
  reports_errors(
    1,
    "A module that is a variable is checked at a signature that names a type",
    {|type T = Int in let m = { let x = true } in module M : { let x : T } = m in M.x + 1|},
  );

let test_module_sig_not_captured_by_own_type =
  reports_errors(
    0,
    "A module's signature does not name the module's own type",
    {|type T = Int in module M : { let x : T } = { type T = Bool; let x = 1 } in M.x + 1|},
  );

let test_module_sig_checked_beside_own_type =
  reports_errors(
    1,
    "A module's member is checked at the type its signature names, not at the module's own",
    {|type T = Int in module M : { let x : T } = { type T = Bool; let x = true } in M.x + 1|},
  );

let test_let_sig_unbound_type_reported_once =
  reports_errors(
    1,
    "An unbound type in a module's signature is reported once",
    {|let m : { let x : T } = { let x = 1 } in m|},
  );

/* Checked twice at each depth, the innermost would be checked 2^18 times. */
let test_nested_module_definitions_checked_once = {
  let rec nested = i =>
    i > 18
      ? "{ let x = 1 }"
      : Printf.sprintf("(module M%d = %s in M%d)", i, nested(i + 1), i);
  reports_errors(
    0,
    "The definition of a module in a module's definition is checked once",
    nested(1) ++ ".x",
  );
};

/* A signature's type member is in scope in the items after it, wherever the
   signature is written (2955/F16). Each program's type is read through the
   signature, so it is the member's definition. */
let test_sig_type_member_in_scope =
  Alcotest.test_case(
    "a signature's type member is in scope in the items after it", `Quick, () =>
    List.iter(
      [
        (
          "Int",
          {|module M : { type T = Int; let x : T } = { type T = Int; let x = 3 } in M.x|},
        ),
        (
          "Int",
          {|module M : { type t = Int; let x : t } = { type t = Int; let x = 3 } in M.x|},
        ),
        (
          "Int",
          {|let m : { type T = Int; let x : T } = { type T = Int; let x = 3 } in m.x|},
        ),
        (
          "Int",
          {|let m : { type t = Int; let x : t } = { type t = Int; let x = 3 } in m.x|},
        ),
        (
          "Int",
          {|(fun (m : { type T = Int; let x : T }) -> m.x)({ type T = Int; let x = 3 })|},
        ),
        (
          "Int",
          {|let f = fun (m : { type t = Int; let x : t }) -> m.x in f({ type t = Int; let x = 3 })|},
        ),
        (
          "Int",
          {|type S = { type T = Int; let x : T } in let m : S = { type T = Int; let x = 3 } in m.x|},
        ),
        /* the member's type, not the outer alias it shadows */
        (
          "Int",
          {|type T = Bool in module M : { type T = Int; let x : T } = { type T = Int; let x = 3 } in M.x|},
        ),
        /* [U] is the outer [T], also where the member [T] shadows it */
        (
          "Bool",
          {|type T = Bool in module M : { type U = T; type T = Int; let x : U; let y : T } = { type U = T; type T = Int; let x = true; let y = 3 } in M.x && true|},
        ),
        (
          "Bool",
          {|type T = Bool in type U = T in let m : { type T = Int; let x : U; let y : T } = { type T = Int; let x = true; let y = 2 } in m.x && true|},
        ),
        /* a nested signature sees the outer signature's members */
        (
          "Int",
          {|module M : { type T = Int; let n : { type U = T; type T = Bool; let y : U; let z : T } } = { type T = Int; let n = { type U = T; type T = Bool; let y = 3; let z = true } } in M.n.y|},
        ),
        (
          "(Bool, Int)",
          {|module M : { type F(a) = (a, Int); let x : F(Bool) } = { type F(a) = (a, Int); let x = (true, 3) } in M.x|},
        ),
        /* a member with parameters: its constructors, and itself in its own
           definition */
        (
          "Int",
          {|module M : { type F(a) = + N + C(a); let x : F(Int) } = { type F(a) = + N + C(a); let x = C(3) } in case M.x | N => 0 | C(n) => n end|},
        ),
        (
          "Int",
          {|module M : { type L(a) = + Nil + Cons(a, L(a)); let x : L(Int) } = { type L(a) = + Nil + Cons(a, L(a)); let x = Cons(1, Cons(2, Nil)) } in case M.x | Nil => 0 | Cons(n, _) => n end|},
        ),
        (
          "Int",
          {|module M : { type L = abs a -> abs b -> + Nil + Cons(a, b, L(b)(a)); let x : L(Int)(Bool) } = { type L = abs a -> abs b -> + Nil + Cons(a, b, L(b)(a)); let x = Cons(1, true, Cons(false, 2, Nil)) } in case M.x | Nil => 0 | Cons(n, _, _) => n end|},
        ),
        (
          "Int",
          {|module M : { type L = +Nil +Cons(Int, L); let x : L } = { type L = +Nil +Cons(Int, L); let x = Cons(1, Nil) } in case M.x | Nil => 0 | Cons(n, _) => n end|},
        ),
      ],
      ~f=((ty, src)) => {
        let exp = parse_exp(src);
        let map = statics(exp);
        Alcotest.(check(list(testable_issue)))(
          src,
          [],
          List.map(errors(map), ~f=((_, ms)) => Marks(ms)),
        );
        Alcotest.(check(option(string)))(
          src,
          Some(ty),
          synthesized_type(~normalize=true, map, exp)
          |> Option.map(~f=Language.Typ.pretty_print),
        );
      },
    )
  );

/* An item is checked against its line, so an unannotated `g` has the line's
   type, also where the signature is given by an alias, or the item says its
   return type. */
let test_sig_line_reaches_item =
  Alcotest.test_case(
    "A signature's line reaches its item through an alias, and one with a return type",
    `Quick,
    () => {
      let line = "{ let f : (Int -> Int) -> Int; let k : Int }";
      let errors = src =>
        statics(parse_exp(src)) |> errors |> List.concat_map(~f=snd);
      List.iter(
        ~f=
          ((head, item)) => {
            let src = arg =>
              head ++ " = { " ++ item(arg) ++ "; let k = 1 } in M";
            let check = Alcotest.check(Alcotest.int);
            check(src("1"), 0, List.length(errors(src("1"))));
            check(src("true"), 1, List.length(errors(src("true"))));
          },
        [
          (
            "type S = " ++ line ++ " in module M : S",
            arg => "let f = fun g -> g(" ++ arg ++ ")",
          ),
          ("module M : " ++ line, arg => "let f(g) : Int = g(" ++ arg ++ ")"),
        ],
      );
    },
  );

let test_definition_type_exports =
  Alcotest.test_case(
    "a let and a module's item export the same types of a definition (2955/F15)",
    `Quick,
    () => {
      let count = src => List.length(errors(statics(parse_exp(src))));
      /* `(1 : N.T)`, where [N] is bound to [def] by a let and by an item */
      let check_both = (expected, scope, def) => {
        let both = [
          scope ++ " module N = " ++ def ++ " in (1 : N.T)",
          scope ++ " module P = { module N = " ++ def ++ " } in (1 : P.N.T)",
        ];
        Alcotest.(check(list(int)))(
          def,
          expected,
          List.map(both, ~f=count),
        );
      };
      check_both([0, 0], "", "{ type T = Int }");
      check_both([0, 0], "module M = { type T = Int } in", "M");
      check_both([0, 0], "module M = { type T = Int } in", "(M)");
      check_both([1, 1], "", "1");
      /* One without a name yet exports nothing, and the rest is as before. */
      Alcotest.(check(int))(
        "beside a module without a name",
        0,
        count(
          "module P = { module ? = { type S = Bool }; module N = { type T = Int } } in (1 : P.N.T)",
        ),
      );
      /* A constructor is not a module, though a type has its name. */
      check_both([1, 1], "type C = (T=Int) in type D = +C in", "C");
      /* An item names a module of an earlier item, not the constructor. */
      Alcotest.(check(int))(
        "an earlier item",
        0,
        count(
          {|type D = +M in module P = { module M = { type T = Int }; module N = M } in (1 : P.N.T)|},
        ),
      );
    },
  );

let marks = src =>
  List.concat_map(errors(statics(parse_exp(src))), ~f=snd);

let check_marks = (src, expected) => {
  Alcotest.(check(list(testable_issue)))(
    src,
    expected,
    List.map(marks(src), ~f=m => Marks([m])),
  );
};

let test_sig_let_name =
  Alcotest.test_case(
    "A signature let declares one name",
    `Quick,
    () => {
      /* Each with a type that fits it, or none does and it is Int */
      let not_names = [
        ("_", "Int"),
        ("3", "Int"),
        ("(3)", "Int"),
        ("true", "Bool"),
        ({|"s"|}, "String"),
        ("()", "()"),
        ("(even, odd)", "(Int, Int)"),
        ("x=y", "(x=Int)"),
        ("[a]", "[Int]"),
        ("(x::y)", "[Int]"),
        ("None", "Option(Int)"),
        ("Some", "Option(Int)"),
        ("Some(x)", "Option(Int)"),
        ("Nope", "Int"),
        ("f(x)", "Int"),
        ("3(x)", "Int"),
        ("(_ : Int)", "Int"),
      ];
      List.iter(
        List.concat_map(not_names, ~f=((p, fitting)) =>
          [p, p ++ " : " ++ fitting, p ++ " : Float", p ++ " : Int -> Int"]
        ),
        ~f=p => {
          let src = "type S = { let " ++ p ++ " } in 1";
          let m = statics(parse_exp(src));
          switch (errors(m)) {
          | [(id, [ExpectedSignatureName])] =>
            switch (Language.Statics.Map.lookup_pat(id, m)) {
            | Some({
                user_term:
                  {
                    term:
                      Wild | Atom(_) | Tuple(_) | ListLit(_) | Cons(_) |
                      LabelLit(_) |
                      Constructor(_) |
                      Ap(_),
                    _,
                  },
                _,
              }) =>
              ()
            /* A mark on the annotation misses the offending pattern. */
            | _ => Alcotest.fail(src)
            }
          | _ => Alcotest.fail(src)
          };
        },
      );
      /* The errors of its parts and of its annotation stay. */
      let int = Language.Typ.temp(Atom(Int));
      let bool = Language.Typ.temp(Atom(Bool));
      let misfit =
        Language.Mark.ExpectationMismatch({
          ana: bool,
          syn: int,
          written_size: None,
        });
      List.iter(
        [
          ("(3 : Bool, x) : Int", misfit),
          ("_ : Nope", TypFreeTypeVariable("Nope")),
          ("Nope(x) : Int", FreeConstructor("Nope")),
        ],
        ~f=((p, other)) => {
          let found = marks("type S = { let " ++ p ++ " } in 1");
          Alcotest.(check(int))(p, 2, List.length(found));
          List.iter([Language.Mark.ExpectedSignatureName, other], ~f=mark =>
            Alcotest.(check(bool))(
              p ++ ": " ++ Language.Mark.show(mark),
              true,
              List.mem(found, mark, ~equal=equal_mark),
            )
          );
        },
      );
      check_marks(
        "type S = { let 1abc } in 1",
        [Marks([BadToken("1abc")])],
      );
      check_marks("type S = { let (x y) : Int } in 1", [Marks([IsMulti])]);
      check_marks("type S = { let (x) : Int; let ? : Int } in 1", []);
      /* An ordinary `let` is checked against its annotation. */
      check_marks("let (x, y) = (1, 2) in x", []);
      check_marks("let _ : Int = 1 in 1", []);
      check_marks("let 3 : Bool = true in 1", [Marks([misfit])]);
      check_marks(
        "let (f(x), y) = (1, 2) in 1",
        [Marks([ExpectedConstructor])],
      );
    },
  );

let test_invalid_sig_items =
  Alcotest.test_case("An invalid signature item has its own error", `Quick, () =>
    List.iter(
      [
        ("{ _ }", "_"),
        ("{ 3 }", "3"),
        ("{ let x : Int; foo; let y : Int }", "foo"),
        ("{ module M : Int; M }", "M"),
      ],
      ~f=((sig_, token)) =>
      check_marks(
        "type S = " ++ sig_ ++ " in 1",
        [Marks([BadToken(token)])],
      )
    )
  );

let test_sig_invalid_module_name =
  Alcotest.test_case(
    "a module name in a signature that is none is an error",
    `Quick,
    () => {
      let bad_name = (token, src) => {
        let map = statics(parse_exp(src));
        Alcotest.(check(list(testable_issue)))(
          src,
          [Marks([BadToken(token)])],
          List.map(errors(map), ~f=((id, ms)) =>
            switch (Language.Id.Map.find_exn(map, id)) {
            | InfoMPat({ user_term: { term: Invalid(t), _ }, _ })
            | InfoPat({ user_term: { term: Invalid(t), _ }, _ })
                when String.equal(t, token) =>
              Marks(ms)
            | _ => Alcotest.fail("BadToken is not on the invalid name")
            }
          ),
        );
      };
      bad_name("_", "let x : { module _ : { let a : Int } } = ? in 1");
      bad_name("$_$", "let x : { module $_$ : { let a : Int } } = ? in 1");
      /* A definition's name is a pattern too, and has its error once. */
      bad_name("_", "module _ = { let a = 1 } in 2");
      bad_name("_", "{ module _ = { let a = 1 } }");
    },
  );

/* The errors of a signature's items: a use before the member is declared,
   a definition whose value does not have the member's type, and a type
   function used as a type, marked once, at the use. */
let test_sig_type_member_errors =
  Alcotest.test_case(
    "a signature's type member is checked where it is used",
    `Quick,
    () => {
      check_marks(
        {|module M : { let y : T; type T = Int; let x : T } = { type T = Int; let y = 1; let x = 3 } in M.x|},
        [Marks([TypFreeTypeVariable("T")])],
      );
      check_marks(
        {|let m : { let y : T; type T = Int; let x : T } = { type T = Int; let y = 1; let x = 3 } in m.x|},
        [Marks([TypFreeTypeVariable("T")])],
      );
      check_marks(
        {|module M : { type F(a) = (a, Int); let x : F } = { type F(a) = (a, Int); let x = 3 } in M.x|},
        [
          Marks([
            TypKindMismatch({
              expected: Type,
              actual: Language.TypKind.of_param_count(1),
            }),
          ]),
        ],
      );
      /* A base type's name is marked and binds nothing, as in an alias, and
         a hole names nothing; the items after are read as without them. */
      check_marks(
        {|let m : { type Int = Bool; let x : Int; let y : Bool } = { let x = 3; let y = true } in m.x|},
        [Marks([TPatShadowsType("Int", BaseTyp)])],
      );
      check_marks(
        {|let m : { type ? = U; let x : Int; let y : Bool } = { let x = 3; let y = true } in m.x|},
        [Marks([TypFreeTypeVariable("U")])],
      );
      Alcotest.(check(int))(
        "a value of another type",
        1,
        List.length(
          marks(
            {|module M : { type T = Int; let x : T } = { type T = Int; let x = true } in M.x|},
          ),
        ),
      );
    },
  );

let test_module_param_base_typ_not_bound =
  Alcotest.test_case(
    "module parameterized alias with base-type parameter reports shadow cleanly",
    `Quick,
    () => {
      let check_shadow = (name, src) => {
        let marks =
          src |> parse_exp |> statics |> errors |> List.concat_map(~f=snd);
        Alcotest.check(
          Alcotest.list(testable_issue),
          name,
          [Marks([Language.Mark.TPatShadowsType("Int", BaseTyp)])],
          List.map(~f=m => Marks([m]), marks),
        );
      };
      check_shadow(
        "single base-type param in module sum",
        {|module M = { type T(Int) = + Mk(Int) } in 1|},
      );
      check_shadow(
        "base-type param alongside normal param in module",
        {|module M = { type T(Int, a) = + Mk(Int, a) } in 1|},
      );
      check_shadow(
        "base-type param in module alias does not corrupt body Int",
        {|module M = { type T(Int, a) = (Int, a) } in let x : M.T(Bool, String) = (1, "hi") in x|},
      );
    },
  );

let test_type_hole_head_stands_for_missing_members =
  Alcotest.test_case(
    "A parenthesized or parameterized hole type head stands for missing members",
    `Quick,
    () => {
      Alcotest.(check(int))(
        "type (?) = Int has no static errors",
        0,
        List.length(
          marks_of(
            "let m : { type T = Int; let x : Int } = { type (?) = Int; let x = 1 } in m.x",
          ),
        ),
      );
      let marks =
        marks_of(
          "let m : { type T(a) = [a]; let x : Int } = { type ?(a) = [a]; let x = 1 } in m.x",
        );
      Alcotest.(check(bool))(
        "type ?(a) = [a] has no ModuleMissingMembers mark",
        false,
        List.exists(
          ~f=
            fun
            | Language.Mark.ModuleMissingMembers(_) => true
            | _ => false,
          marks,
        ),
      );
    },
  );

let test_hole_fn_shorthand_stands_for_missing_members =
  Alcotest.test_case(
    "A hole in function-name position stands for missing members",
    `Quick,
    () => {
      let marks =
        marks_of("let m : { let f : Int -> Int } = { let ?(x) = 1 } in m");
      Alcotest.(check(bool))(
        "let ?(x) = 1 has no ModuleMissingMembers mark",
        false,
        List.exists(
          ~f=
            fun
            | Language.Mark.ModuleMissingMembers(_) => true
            | _ => false,
          marks,
        ),
      );
    },
  );

let test_sig_base_type_item_not_exported =
  Alcotest.test_case(
    "A signature type item naming a base type is not exported as a required member",
    `Quick,
    () => {
      let prog = "type S = { type Int = Bool; let x : Int } in let m : S = { type Int = Bool; let x = 1 } in m.x";
      let marks = marks_of(prog);
      Alcotest.(check(bool))(
        "no ModuleMissingMembers mark",
        false,
        List.exists(
          ~f=
            fun
            | Language.Mark.ModuleMissingMembers(_) => true
            | _ => false,
          marks,
        ),
      );
      Alcotest.(check(int))(
        "only the two TPatShadowsType marks",
        2,
        List.length(marks),
      );
    },
  );

let test_proof_escape =
  Alcotest.test_case(
    "A proof in a result type cannot outlive the value it names",
    `Quick,
    () => {
      let escapes = (name, source) => {
        let names =
          marks_of(source)
          |> List.filter_map(
               ~f=
                 fun
                 | Language.Mark.ProofEscapes(x) => Some(x)
                 | _ => None,
             )
          |> List.dedup_and_sort(~compare=String.compare);
        Alcotest.(check(list(string)))(source, [name], names);
      };
      List.iter(
        [
          "let x=true in {type T=proof_of x end}",
          "fun (x : Int, p : proof_of (let g(y) = 1 in x) == 1 end) -> p",
          "let m = (let x=true in { type T = proof_of x end;let a=1}) in let x=false in (m : {type T=proof_of x end;let a:Int}).a",
          "fun (x:Bool) -> {type T=proof_of x end}",
          "case true | x => {type T=proof_of x end} end",
          "{let x=true;type T=proof_of x end}",
          "{let x=true;module I={type T=proof_of x end}}",
          "({let x=true;type T=proof_of x end}:{let x:Bool;type T=proof_of x end}).x",
          "type S = { let x : Bool; type P = proof_of x end } in 1",
          "let x=true in type P=proof_of x end in (?:P)",
          "let x=true in theorem p=x in p",
          "module x={let y=true} in {type T=proof_of x.y end}",
          "let (x,y)=(true,1) in [{type T=proof_of x end}]",
          "let x=true in proof_object x end :: []",
          "let x=true in theorem p=x in p :: []",
          "let x=true in (fun (a:proof_of x end) -> a)",
          "let x=true in type P=proof_of x end in fun x -> (?:P)",
        ],
        ~f=escapes("x"),
      );
      List.iter(
        [
          "module M = { let y = true } in { type T = proof_of M.y end }",
          "module M = { type T = Bool } in type N = Int in let p : proof_of module N = M in (true : N.T) == true end = ? in p",
          "{ module M = { let y = true }; type T = proof_of M.y end }",
          "type S = { module M : { let y : Bool }; type P = proof_of M.y end } in 1",
          "module M = { let y = true } in (?:proof_of M.y end)",
          "module M = { let y = true } in let f=fun v -> (?:proof_of M.y end) in f",
        ],
        ~f=escapes("M"),
      );
      escapes(
        "M",
        "module M = { let y = true } in module N=M in {type T=proof_of N.y end}",
      );
      escapes(
        "N",
        "module M={let x=true} in let _=(module N={let x=true} in {type P=proof_of N.x end}) in 0",
      );
      escapes(
        "N",
        "module M={type T=Int;let x=true} in let _=(module N:{type T;let x:Bool}=M in {type P=proof_of N.x end}) in 0",
      );
      List.iter(
        [
          "module M={let x=true} in let _=(module N=M in {type P=proof_of N.x end}) in 0",
          "module M={let x=true} in let _=(module N={module A=M} in {type P=proof_of N.A.x end}) in 0",
          "module M={let x=true} in let _=(module N=M in module M={let x=false} in {type P=proof_of N.x end}) in 0",
          "module M={let x=true} in let _=(module N=M in proof_object N.x end) in 0",
          "module M={let x=true} in let h={module N=M;let n={type P=proof_of N.x end;let z=1}} in (h.n : {type P=proof_of M.x end;let z:Int}).z",
          "module M = { let y = true } in {type T=proof_of (module M={let y=false} in M.y) end}",
          "module M = { type T = Bool } in {type P = proof_of (true : M.T) end}",
          "let m = { type T = Bool } in {type P = proof_of (true : m.T) end}",
          "module M = { let y = true } in type S=+M in {type P = proof_of M==M end}",
          "let x = true in ({ type T = proof_of x end; let a = 1 } : { type T = proof_of x end; let a : Int }).a",
          "let x = true in let n = {type P=proof_of x end;let a=5} in let f = fun (m : {type P = proof_of x end; let a:Int}) -> m.a in let x = false in f(n)",
          "let x=true in let m = {type T=proof_of x end} in let n = (let x=false in m) in 1",
          "let x=true in {type T=proof_of (let x=false in x) end}",
          "let x=true in ({let f=fun (y:proof_of x end) -> y;let z=3}).z",
          "let x=true in type P=proof_of x end in let f=fun x -> (?:P) in 0",
        ],
        ~f=source =>
        Alcotest.(check(int))(source, 0, List.length(marks_of(source)))
      );
    },
  );

let test_proof_of_binding_scoping =
  Alcotest.test_case(
    "proof_of types resolve pattern, function-sugar, ModuleExp, and unit-tuple bindings like statics",
    `Quick,
    () => {
      List.iter(
        [
          "module M={let x=1} in theorem t=M.x==1 in let (n,p:proof_of n.x==1 end)=(M,t) in 0",
          "module M={let x=1} in theorem t=M.x==1 in case (M,t) | (n,p:proof_of n.x==1 end) => 0 end",
          "module M={let x=1} in theorem t=M.x==1 in {let (a=n,b=p:proof_of n.x==1 end)=(b=t,a=M);let y=0}:{let y:Int}",
          "let m = { type T = Int } in fun (p : proof_of ((fun (m : { type T = Bool }, x : m.T) -> x)({ type T = Bool }, true)) end) -> p",
          "let m = { type T = Int } in fun (p : proof_of (let f(x : m.T)(m : { type T = Bool }) : m.T = true in f(1)({ type T = Bool })) end) -> p",
          "let m = { type T = () } in type P = proof_of (let m = (() : m.T) in true) end in let m = { type T = Int } in fun (p : P) -> p",
        ],
        ~f=prog =>
        Alcotest.(check(int))(prog, 0, List.length(marks_of(prog)))
      );
      List.iter(
        [
          "let m = { type T = Bool } in fun (p : proof_of ((fun (m : { type T = Int }, x : m.T) -> x)({ type T = Int }, true)) end) -> p",
          "module M = { type T = Int } in fun (p : proof_of (module M = fun x -> (1 : M.T) in true) end) -> p",
        ],
        ~f=prog =>
        Alcotest.(check(bool))(prog, true, !List.is_empty(marks_of(prog)))
      );
    },
  );

let test_labeled_pattern_scope =
  Alcotest.test_case(
    "Labels pair fields without changing the scope of an earlier module",
    `Quick,
    () => {
      List.iter(
        [
          {|case (a=true, b={ type T = Bool }) | (b=m, a=x : m.T) => if x then 1 else 2 end|},
          {|case (b={ type T = Bool }, a=true) | (b=m, a=x : m.T) => if x then 1 else 2 end|},
          {|let f : (a=Bool,b={type T=Bool}) -> Int = fun (b=m, a=x:m.T) -> if x then 1 else 2 in f(a=true,b={type T=Bool})|},
          {|module M = { type T = + A + B; let x : T = B } in case (a=M.x, b=M) | (b=m, a=A : m.T) => 0 | (b=m,a=B:m.T) => 1 end|},
          {|case (l=true,c=0,r={type T=Bool}) | (r=m, i, l=y : m.T) => if y then i else 2 end|},
          {|module m={type T=Int} in case (b={type T=Bool},a=3) | (a=x:m.T,b=m) => x+1 end|},
          {|module m={type T=Int} in case (a=true,b={type T=Bool}) | (b=m,a=x:m.T) => if x then 1 else 0 end|},
          {|case (a=(y=1),b={type T=Int}) | (b=m, a=(y=x : m.T)) => x end|},
          {|case (a=[1],b={type T=Int}) | (b=m, a=[x : m.T]) => x | _ => 1 end|},
        ],
        ~f=prog =>
        Alcotest.(check(int))(prog, 0, List.length(marks_of(prog)))
      );
      let one = (prog, wanted) => {
        /* The three delimiters of a case share one diagnostic. */
        let marks =
          statics(parse_exp(prog))
          |> Language.Id.Map.filteri(~f=(~key, ~data) =>
               Language.Id.equal(key, Language.Info.id_of(data))
             )
          |> errors
          |> List.concat_map(~f=snd);
        Alcotest.(check(bool))(
          prog,
          true,
          switch (marks) {
          | [mark] => wanted(mark)
          | _ => false
          },
        );
      };
      one(
        {|case (b={ type T = Bool }, a=true) | (a=x : m.T,b=m) => if x then 1 else 2 end|},
        fun
        | Language.Mark.TypFreeTypeVariable("m") => true
        | _ => false,
      );
      one(
        {|module M = { type T = + A + B; let x : T = B } in case (a=M.x, b=M) | (b=m, a=A : m.T) => 0 end|},
        fun
        | Language.Mark.InexhaustiveMatch(_) => true
        | _ => false,
      );
      one(
        {|case (a=true,b={type T=Int}) | (b=m,a=x:m.T) => x end|},
        fun
        | Language.Mark.ExpectationMismatch(_) => true
        | _ => false,
      );
    },
  );

let test_dependent_tuple_pattern_path_does_not_escape =
  Alcotest.test_case(
    "A path m.T in a tuple pattern leaves scope for def_ana, coverage, Fun elaboration, and Theorem",
    `Quick,
    () => {
      List.iter(
        [
          "let (m : { type T = + A + B }, x : m.T) = ({ type T = + A + B }, A) in x",
          "let (m : { type T = Float }, x : m.T) = ({ type T = Float }, 1) in x",
        ],
        ~f=prog =>
        Alcotest.(check(int))(prog, 0, List.length(marks_of(prog)))
      );
      let is_inexhaustive =
        fun
        | Language.Mark.InexhaustiveMatch(_) => true
        | _ => false;
      List.iter(
        [
          "fun (m : { type T = Bool }, true : m.T) -> 1",
          "let (m : { type T = Bool }, true : m.T) = ? in 1",
        ],
        ~f=prog =>
        Alcotest.(check(bool))(
          prog,
          true,
          List.exists(~f=is_inexhaustive, marks_of(prog)),
        )
      );
      let (_, elab) =
        Language.Statics.mk(
          Language.CoreSettings.on,
          Language.Builtins.ctx_init(Some(Int)),
          parse_exp("fun (m : { type T = Int }, x : m.T) -> x"),
        );
      let has_embedded_int =
        switch (elab.term) {
        | Fun(
            _,
            _,
            Some({ term: Prod([_, Unlabeled({ term: Atom(Int), _ })]), _ }),
            _,
          ) =>
          true
        | _ => false
        };
      Alcotest.(check(bool))(
        "Fun embeds Int, not ?, for m.T",
        true,
        has_embedded_int,
      );
      let theorem_prog = "let t = (theorem (m : { type T = Int }) = true in (1 : m.T)) in let b : Bool = t in b";
      Alcotest.(check(bool))(
        "Theorem body path leaves scope so mismatch against Bool is reported",
        true,
        List.exists(
          ~f=
            fun
            | Language.Mark.ExpectationMismatch(_) => true
            | _ => false,
          marks_of(theorem_prog),
        ),
      );
      /* A non-module binder can be an argument in a hidden path. */
      let returned = {|type C = { type T; let v : T } in
let mk : ? -> C = fun _ -> { type T = Int; let v = 42 } in
let x = (theorem th = true in mk(th).v) in x + 1|};
      Alcotest.(check(bool))(
        returned,
        true,
        List.exists(
          marks_of(returned),
          ~f=
            fun
            | Language.Mark.HiddenType(Escapes(_, "th")) => true
            | _ => false,
        ),
      );
    },
  );

let test_misfit_ascription_with_open_signature_does_not_crash =
  Alcotest.test_case(
    "Misfit ascription with a signature in a rec or type-application callee does not raise OpenSignature",
    `Quick,
    () => {
    List.iter(
      [
        "let x : (rec Y -> Bool) = (1 : rec X -> { type T = Int }..T) in x",
        "type F(a) = (a, a) in let x : F(Bool) = (1 : ({ type G(a) = (a, a) }..G)(Int)) in x",
      ],
      ~f=prog =>
      Alcotest.(check(bool))(prog, true, List.length(marks_of(prog)) > 0)
    )
  });

let test_meet_refining_submodule_does_not_tighten_sibling_path =
  Alcotest.test_case(
    "Meeting two signatures when a sub-module is refined does not tighten later I.T references",
    `Quick,
    () => {
      let prog = branches =>
        "let m1 : { module I : { type T = ? }; let x : (I.T, Int) } = { module I = { type T = Bool }; let x = (true, 1) } in "
        ++ "let m2 : { module I : { type T = Int }; let x : (?, ?) } = { module I = { type T = Int }; let x = (\"a\", 2) } in "
        ++ "let m = "
        ++ branches
        ++ " in let (a, _) = m.x in (a : Bool)";
      List.iter(
        ["if true then m2 else m1", "if true then m1 else m2"], ~f=branches =>
        Alcotest.(check(int))(
          branches,
          0,
          List.length(marks_of(prog(branches))),
        )
      );
    },
  );

/* Statics also runs on terms built in code, whose items may share ids. */
let test_module_items_sharing_an_id =
  Alcotest.test_case(
    "Module items sharing an id are typed without a crash",
    `Quick,
    () => {
      let exp = parse_exp("{ let x = 1; let y = true }");
      let shared: Language.Exp.t =
        switch (exp.term) {
        | Module([first, second]) => {
            ...exp,
            term:
              Module([
                first,
                {
                  ...second,
                  annotation: first.annotation,
                },
              ]),
          }
        | _ => Alcotest.fail("Expected a module of two items")
        };
      Alcotest.(check(bool))(
        "typed",
        true,
        Option.is_some(type_of(shared)),
      );
    },
  );

/* ===== CLOSED OUTPUT ===== */

let closed_output_test = (name, source) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.(
      check(list(string), "open signatures", [], open_signatures(source))
    )
  );

let closed_output_tests = [
  Alcotest.test_case(
    "A quoted signature binds its own types even at an item hole", `Quick, () =>
    List.iter(
      [
        "theorem x = type x = { ? } in () in []",
        "theorem p = type A(t) = { type B = t; ? } in true in p",
        "theorem p = type A=Bool in let m:{ let x:A } = {let x=true} in m.x in p",
        "proof_object let m = {type T=Int; type U={type V=T; ?}} in true end",
        "proof_object (typfun t -> fun (m : {type U=t; ?}) -> true)@<Int>({type U=Int}) end",
        "proof_object let x=1 in let m:{?} = {} in true end",
      ],
      ~f=source => {
        ignore(statics(parse_exp(source)));
        Alcotest.(check(list(string), source, [], open_signatures(source)));
      },
    )
  ),
  closed_output_test(
    "Checking the statement of a theorem closes its signature",
    {|theorem _ = () : {} in ()|},
  ),
  closed_output_test(
    "Checking a quoted type argument closes its signature",
    {|theorem [] = [() @< {} >] in ()|},
  ),
  closed_output_test(
    "Checking a quoted function closes its parameter signature",
    {|proof_object (fun (m : { type T = Bool; let x : T }) -> m.x)({type T = Bool; let x = true}) end|},
  ),
  closed_output_test(
    "An annotated module's signature is closed",
    {|module M : { type T = Int; let x : T } = { type T = Int; let x = 1 } in M.x|},
  ),
  closed_output_test(
    "A nested signature is closed",
    {|module M : { let x : Int; module P : { let y : Int } } = { let x = 1; module P = { let y = 2 } } in M.P.y|},
  ),
  closed_output_test(
    "A signature alias is closed",
    {|type S = { type T = Int; let x : T } in module M : S = { type T = Int; let x = 1 } in M.x|},
  ),
  closed_output_test(
    "A parameter's signature is closed",
    {|let f = fun (m : { type T = Int; let x : T }) -> m.x in f({ type T = Int; let x = 1 })|},
  ),
  closed_output_test(
    "A signature member of a signature is closed",
    {|let m : { type S = { let x : Int } } = { type S = { let x : Int } } in m|},
  ),
  closed_output_test(
    "An explicit _ entry's signature is closed",
    {|let x : (_ = { let a : Int }) = ({ let a = 1 }) in x|},
  ),
  /* Meeting the two rec types once read the label's signature
     (#2493/F30) */
  closed_output_test(
    "A signature in a label's place is left alone, and nothing reads it",
    {|let x : rec T -> ({ let a : Int } = Int) = (1 : rec T -> ({ let a : Int } = Int)) in x|},
  ),
  closed_output_test(
    "A signature where a sum expects a constructor is left alone",
    {|let m : { type T = + { let x : Int } } = { type T = + { let x : Int } } in m|},
  ),
  /* Joining or comparing two such sums compares the entries as written. */
  closed_output_test(
    "Two sums with a signature where a constructor goes are joined",
    {|type A = + { let a : Int } in type B = + { let b : Int } in if true then (1 : A) else (1 : B)|},
  ),
  closed_output_test(
    "A sum with a signature where a constructor goes is compared with itself",
    {|type A = + { let a : Int } in [(? : A), (? : (+ { let a : Int }))]|},
  ),
  closed_output_test(
    "A projected type's signature is closed",
    {|module M = { type T = Int; let x : T = 1 } in let y : M.T = M.x in y|},
  ),
];

let test_module_reordered_members_match_sig =
  Alcotest.test_case(
    "A module's members match its signature regardless of order", `Quick, () =>
    List.iter(
      [
        {|module M : { let x : Int; let y : Bool } = { let y = true; let x = 1 } in (M.x, M.y)|},
        {|module M : { let x : Int; let y : Bool } = { let x = "first"; let y = true; let x = 1 } in (M.x, M.y)|},
        {|module Outer : { module A : { let x : Int }; module B : { let y : Bool } } = { module B = { let y = true }; module A = { let x = 1 } } in (Outer.A.x, Outer.B.y)|},
        {|let f = fun (m : { let x : Int; let y : Bool }) -> (m.x, m.y) in f({ let y = true; let x = 1 })|},
      ],
      ~f=src =>
      Alcotest.check(
        Alcotest.int,
        src,
        0,
        src |> parse_exp |> statics |> errors |> List.length,
      )
    )
  );

let test_name_twice_in_sig =
  Alcotest.test_case(
    "A name twice in a signature is an error at the second, whatever it names",
    `Quick,
    () =>
    List.iter(
      [
        "{ let x : Int; let x : Bool }",
        "{ let x : Int; let x : Int; let y : Int }",
        "{ let x : Int; module x : { let a : Bool } }",
        "{ module x : { let a : Bool }; let x : Int }",
        "{ module x : { let a : Int }; module x : { let a : Bool } }",
      ],
      ~f=signature => {
        let exp =
          parse_exp(
            "module M : " ++ signature ++ " = { let x = ?; let y = 3 } in M",
          );
        let second = ref([]);
        ignore(
          Language.TermBase.Exp.map_term(
            ~f_typ=
              (continue, ty) => {
                switch (ty.term) {
                | Sig(Open([_, item, ..._])) =>
                  second := [Language.Sig.rep_id(item)]
                /* Only the outer signature has more than one item. */
                | _ => ()
                };
                continue(ty);
              },
            exp,
          ),
        );
        Alcotest.(
          check(
            list(pair(testable(Util.Id.pp, Util.Id.equal), list(string))),
          )
        )(
          signature,
          List.map(second^, ~f=id => (id, ["SigDuplicateMember"])),
          statics(exp)
          |> errors
          |> List.map(~f=((id, marks)) =>
               (id, List.map(marks, ~f=Language.Mark.Variants.to_name))
             ),
        );
      },
    )
  );

/* One dot selects the module, two select the type, under any binder. */
let test_path_root_by_namespace =
  Alcotest.test_case(
    "The spelling of the projection selects its namespace in a quote, signature or program",
    `Quick,
    () =>
    List.iter(
      [
        /* In an expression of a type. */
        (
          {|module M = { type T = Int } in type P = proof_of type M = { type T = Bool } in (true : M..T) == true end in 1|},
          [],
        ),
        (
          {|module M = { type T = Int } in type P = proof_of type M = Int in (1 : M.T) == 1 end in 1|},
          [],
        ),
        (
          {|module M = { type T = Int } in type P = proof_of type A = { type T = Bool } in type M = A in type A = Int in (true : M..T) == true end in 1|},
          [],
        ),
        (
          {|module M = { type T = Int } in type P = proof_of type A = Int in type M = A in type A = { type T = Bool } in (1 : M.T) == 1 end in 1|},
          [],
        ),
        /* In a signature. */
        (
          {|type S = { module M : { type T = Int }; type M(a) = { type T = a }; let x : M.T } in fun (m : S) -> m.x + 1|},
          [],
        ),
        (
          {|type S = { module M : { type T = Int }; type M = + Nil + Cons(M); let x : M.T } in fun (m : S) -> m.x + 1|},
          [],
        ),
        (
          {|module M = { type T = Int } in type S = { type M = M; let x : M.T } in fun (m : S) -> m.x + 1|},
          [],
        ),
        (
          {|type m = { type T = Int } in type S = { type R = (a=Int); let m : R; let x : m..T } in fun (s : S) -> s.x + 1|},
          [],
        ),
        /* In a program. */
        (
          {|module M = { type T = Int } in type M(a) = { type T = a } in let x : M.T = 1 in x|},
          [],
        ),
        (
          {|module M = { type T = Int } in type M = + Nil + Cons(M) in let x : M.T = 1 in x|},
          [],
        ),
        /* The bare recursive type has no entries. */
        ({|type S = { type M = M; let x : M..T } in 1|}, ["TypWantProduct"]),
      ],
      ~f=((program, marks)) =>
      Alcotest.(check(list(string)))(
        program,
        marks,
        marks_of(program) |> List.map(~f=Language.Mark.Variants.to_name),
      )
    )
  );
let implicit_field_mismatch = (title, src) =>
  Alcotest.test_case(
    title,
    `Quick,
    () => {
      let m = statics(parse_exp(src));
      switch (errors(m)) {
      | [(id, [ExpectationMismatch(_)])] =>
        switch (Language.Statics.Map.lookup_exp(id, m)) {
        | Some({
            user_term: { term: Fun(_), _ },
            ana,
            syn_ty,
            elab_syn_ty,
            _,
          }) =>
          Alcotest.(check(list(string)))(
            src,
            ["Int", "poly a -> a -> a", "Int"],
            List.map(
              [ana, syn_ty, elab_syn_ty],
              ~f=Language.Typ.pretty_print,
            ),
          )
        /* The implicit wrapper has no place on the screen. */
        | _ => Alcotest.fail(src)
        }
      | _ => Alcotest.fail(src)
      };
    },
  );
/* Where a module's type member is not what is expected of it, `module` and
   `let` bindings of the module report the same mistake. */
let module_and_let_report_the_same = (expected: Language.Typ.t): bool => {
  open Language.IdTagged.FreshGrammar;
  let module_with = t => Exp.module_([Mod.mod_type(TPat.var("T"), t)]);
  let def = module_with(Typ.int());
  /* `(1 : B.T)` checked, where `B.T` is `Int` and the annotation's `T` is a
     list, which never agrees with it. */
  let body = Exp.int(1);
  let mismatch = binding => {
    let ascribed =
      Exp.asc(
        binding,
        Language.Typ.fresh(
          Path(Select(Typ.var("B"), TypeStep, Label.label("T"))),
        ),
      );
    let m =
      statics_unchecked(
        Exp.module_exp(
          MPat.var("B"),
          module_with(Typ.list(expected)),
          ascribed,
        ),
      );
    /* The expected type now reaches the body through the binding.
       A mismatch belongs to the expression that supplied the Int. */
    Language.Info.marks_of(
      Language.Id.Map.find_exn(m, Language.Exp.rep_id(body)),
    );
  };
  let as_let = mismatch(Exp.let_(Pat.var("B"), def, body));
  !List.is_empty(as_let)
  && Alcotest.equal(
       testable_issue,
       Marks(as_let),
       Marks(mismatch(Exp.module_exp(MPat.var("B"), def, body))),
     );
};

let tests = (
  "Statics.Modules",
  last_bindings
  @ [
    no_marks_test(
      "A cast inside a recursive signature closes the target's binder",
      "let m : { let a : ? } = { let a = fun _ -> 1 } in (m : rec R -> { let a : (R, { let x : Int }) -> Int })",
    ),
    no_marks_test(
      "One dot selects from a module even under a type of the same name",
      "module S={type A=Bool} in type S={type A=Int} in ((true:S.A),(1:S..A))",
    ),
    no_marks_test(
      "Two dots select from a type even under a module of the same name",
      "type S={type A=Int} in module S={type A=Bool} in ((true:S.A),(1:S..A))",
    ),
    no_marks_test(
      "Project a tuple field of a module's type",
      "module M={type P=(x=Int)} in (1:M.P..x)",
    ),
    no_marks_test(
      "Project a member defined by another member after application",
      "type S(a)={type A=a;type T=[A]} in ([1]:S(Int)..T)",
    ),
    no_marks_test(
      "Project through the signature of a submodule",
      "type R={module M:{type T=Int}} in (1:R..M..T)",
    ),
    no_marks_test(
      "Project from a recursive tuple family with growing arguments",
      "type A(t)=(x=A([t])..y, y=[A(t)..x], z=t) in (([]:A(Int)..x), ([]:A(Int)..y), (1:A(Int)..z))",
    ),
    no_marks_test(
      "Project through a recursive signature at its new arguments",
      "type A(t)={type T=t; module N:A([t])} in ([1]:A(Int)..N..T)",
    ),
    inconsistent_typecheck(
      "The signature reached through a family still depends on its argument",
      "type A(t)={type T=t; module N:A([t])} in ([true]:A(Int)..N..T)",
    ),
    no_marks_test(
      "Project the entry of a recursive signature",
      "type R={type A=[R..A]} in ([]:R..A)",
    ),
    inconsistent_typecheck(
      "A projected member retains its definition",
      "type S(a)={type A=a;type T=[A]} in ([true]:S(Int)..T)",
    ),
    no_marks_test(
      "A module at the start of a path can have the spelling of a base type",
      {|module Int = {type T=Bool;let x:T=true} in ((Int.x:Int.T), (1:Int))|},
    ),
    no_marks_test(
      "A parenthesized module named Void can stand before a module selection",
      {|module Void = {module I={type T=Int}} in (1:(Void).I.T)|},
    ),
    no_marks_test(
      "The same base spelling in a signature refers to the module at a dot",
      {|type S={module Bool:{type T=Int};let x:Bool.T} in fun (m:S)->m.x+1|},
    ),
    inconsistent_typecheck(
      "A base spelling alone still names the base type",
      {|module Int = {type T=Bool;let x:T=true} in (Int.x:Int)|},
    ),
    no_marks_test(
      "A quoted module path follows the local value binder",
      {|({type P=proof_of let m={type T=Bool} in (true:m.T) end;let y=1}:{type P=proof_of let n={type T=Bool} in (true:n.T) end;let y:Int}).y|},
    ),
    no_marks_test(
      "A local path and a type projection can have different binders",
      {|({type P=proof_of let m={type T=Bool} in type m=(T=Int) in let _=(1:m..T) in (true:m.T) end;let y=1}:{type P=proof_of let k={type T=Bool} in type m=(T=Int) in let _=(1:m..T) in (true:k.T) end;let y:Int}).y|},
    ),
    single_mark_test(
      "Exchanging two binders changes the meaning of a quoted module path",
      {|({type P=proof_of let a={type T=Bool} in let b={type T=Int} in let _=([]:[a.T]) in true end;let y=1}:{type P=proof_of let b={type T=Bool} in let a={type T=Int} in let _=([]:[a.T]) in true end;let y:Int}).y|},
      fun
      | Language.Mark.ModuleTypeMemberMismatch({ name: "P", _ }) => true
      | _ => false,
    ),
    no_marks_test(
      "A proposition sees another name of the same module",
      {|module A={let x=1} in module B=A in let m:{type P=proof_of B.x==1 end}={type P=proof_of A.x==1 end} in 1|},
    ),
    no_marks_test(
      "A quoted module selection keeps its site through a shadow",
      {|module A={module I={let x=true}} in let b=A.I in let p:proof_of A.I.x end=? in module A={} in let _:proof_of b.x end=p in 1|},
    ),
    no_marks_test(
      "The quoted owner may also have a second exported name",
      {|module A={let x=true} in module P={module I=A} in let p:proof_of A.x end=? in let _:proof_of P.I.x end=p in 1|},
    ),
    inconsistent_typecheck(
      "Distinct modules with the same name in two propositions",
      {|module A={let x=true} in let p:proof_of A.x end=? in module A={let x=false} in let _:proof_of A.x end=p in 1|},
    ),
    inconsistent_typecheck(
      "Copies of a module are distinct in a proposition",
      {|module A={let x=true} in module B={let x=true} in let p:proof_of A.x end=? in let _:proof_of B.x end=p in 1|},
    ),
    inconsistent_typecheck(
      "An inner binder of a quotation shadows a free module alias",
      {|module A={let x=true} in module B=A in let p:proof_of (module B={let x=false} in B.x) end=? in let _:proof_of (module B={let x=false} in A.x) end=p in 1|},
    ),
    inconsistent_typecheck(
      "Free scalar occurrences have sites too",
      {|let x=true in let p:proof_of x end=? in let x=false in let _:proof_of x end=p in 1|},
    ),
    no_marks_test(
      "Values introduced by the quoted expression compare up to renaming",
      {|let x=false in let p:proof_of (let x=true in x) end=? in let _:proof_of (let y=true in y) end=p in 1|},
    ),
    no_marks_test(
      "A constructor declared in a quotation shadows an outer module",
      {|module M={let x=1} in let p:proof_of (type S=+M in M==M) end=? in module M={let x=2} in let _:proof_of (type S=+M in M==M) end=p in 1|},
    ),
    no_marks_test(
      "A constructor brought back by a type alias shadows a module too",
      {|type V=+M in module M={let x=1} in let p:proof_of (type S=V in M==M) end=? in module M={let x=2} in let _:proof_of (type S=V in M==M) end=p in 1|},
    ),
    no_marks_test(
      "An open annotation in a quoted expression can take a parameter",
      {|type F(a)=proof_of let _: {let x:[a]} = {let x=[]} in true end in fun (p:F(Bool))->(p:proof_of let _: {let x:[Bool]} = {let x=[]} in true end)|},
    ),
    inconsistent_typecheck(
      "Different arguments of a type function reach its quoted annotations",
      {|type F(a)={type P=proof_of let _=([]:[a]) in true end} in fun (m:F(Int)) -> (m:F(Bool))|},
    ),
    inconsistent_typecheck(
      "An argument used in a proposition matters in a recursive signature",
      {|type F(a)={type P=proof_of let _=([]:[a]) in true end;let l:[F(a)]} in fun (m:F(Int)) -> (m:F(Bool))|},
    ),
    inconsistent_typecheck(
      "Folding preserves equality of arguments used by a proposition",
      {|type F(a)={type P=proof_of let _=([]:[a]) in true end;type K=[F(a)]} in fun (m:F(Int)) -> (m:F(?))|},
    ),
    no_marks_test(
      "An argument used only as an ordinary type can still meet a hole",
      {|type F(a)={type P=a;type K=[F(a)]} in fun (m:F(Int)) -> (m:F(?))|},
    ),
    inconsistent_typecheck(
      "A quotation can observe the argument of the next recursive call",
      {|type F(a,b)={type P=proof_of let _=([]:[a]) in true end;type K=[F(b,a)]} in fun (m:F(Int,Int)) -> (m:F(Int,?))|},
    ),
    inconsistent_typecheck(
      "A recursive signature sees an argument of a quoted signature",
      {|type F(a)={type P=proof_of let _:{let x:[a]}={let x=[]} in true end;let l:[F(a)]} in fun (m:F(Int)) -> (m:F(Bool))|},
    ),
    no_marks_test(
      "A parameter erased by a constant alias stays unused inside a quotation",
      {|type K(b)=Int in type F(a)={type P=proof_of (1:K(a))==1 end;let l:[F(a)]} in fun (m:F(Int)) -> (m:F(Bool))|},
    ),
    no_marks_test(
      "A recursive call does not observe a parameter hidden in its proposition",
      {|type F(a)={type P=proof_of type a=Int in let _=([]:[a]) in true end;let l:[F(a)]} in fun (m:F(Int)) -> (m:F(Bool))|},
    ),
    inconsistent_typecheck(
      "An explicit abstraction binds through a quotation too",
      {|type F=abs a -> {type P=proof_of let _=([]:[a]) in true end} in fun (m:F(Int)) -> (m:F(Bool))|},
    ),
    inconsistent_typecheck(
      "The argument of a module member reaches a quoted annotation",
      {|module A={type F(a)=proof_of let _=([]:[a]) in true end} in fun (m:A.F(Int)) -> (m:A.F(Bool))|},
    ),
    no_marks_test(
      "An argument reaches the annotation of a pattern in a proposition",
      {|type F(a)={type P=proof_of (fun (xs:[a])->true)([]) end} in fun (m:F(Int)) -> (m:{type P=proof_of (fun (ys:[Int])->true)([]) end})|},
    ),
    no_marks_test(
      "An inner declaration in a proposition has its own parameter",
      {|type F(a)={type P=proof_of type a=Int in let _=([]:[a]) in true end} in fun (m:F(Int)) -> (m:F(Bool))|},
    ),
    no_marks_test(
      "A quoted signature can use a local type parameter",
      {|let p=proof_object type F(a)=a in let _=(fun (m:{let x:F(Int)})->m.x) in true end in (p:proof_of type F(a)=a in let _=(fun (m:{let x:F(Int)})->m.x) in true end)|},
    ),
    inconsistent_typecheck(
      "The argument of a local alias in a quoted signature matters",
      {|let p=proof_object type F(a)=a in let _=(fun (m:{let x:F(Int)})->m.x) in true end in (p:proof_of type F(a)=a in let _=(fun (m:{let x:F(Bool)})->m.x) in true end)|},
    ),
    inconsistent_typecheck(
      "The argument of a module path inside a quoted signature matters",
      {|module M={type F(a)=a} in let p=proof_object let _=(fun (m:{let x:M.F(Int)})->m.x) in true end in (p:proof_of let _=(fun (m:{let x:M.F(Bool)})->m.x) in true end)|},
    ),
    no_marks_test(
      "A statement and its proof type read the same quoted signature",
      {|let p=proof_object ({type T=Bool;let x=true}:{type T=Bool;let x:T}).x end in (p:proof_of ({type T=Bool;let x=true}:{type T=Bool;let x:T}).x end)|},
    ),
    no_marks_test(
      "Two names of the same type agree inside a proposition",
      {|module M={type T=Bool} in module N=M in let p=proof_object (true:M.T) end in module M={} in (p:proof_of (true:N.T) end)|},
    ),
    no_marks_test(
      "A type in a pattern in a proposition has the same aliases",
      {|module M={type T=Bool} in let p:proof_of (fun (x:M.T)->x)(true) end=? in (p:proof_of (fun (y:Bool)->y)(true) end)|},
    ),
    inconsistent_typecheck(
      "The proposition must agree as well as the types in it",
      {|module M={type T=Bool} in module N=M in let p=proof_object (true:M.T) end in (p:proof_of (false:N.T) end)|},
    ),
    inconsistent_typecheck(
      "A hole consistent with an annotation does not make proofs equal",
      {|module M={type T=Bool} in let p:proof_of (true:M.T) end=? in (p:proof_of (true:?) end)|},
    ),
    inconsistent_typecheck(
      "Different annotations can make different propositions",
      {|module M={type T=Int} in module N={type T=Bool} in let p:proof_of (?:M.T)==? end=? in (p:proof_of (?:N.T)==? end)|},
    ),
    no_marks_test(
      "The annotation in a proposition can leave its module",
      {|let it=(module A={type T=Int} in {type P=proof_of (1:A.T)==1 end}) in (it:{type P=proof_of (1:Int)==1 end})|},
    ),
    no_marks_test(
      "A proposition can use the type member of its own signature",
      {|let m:{type T=Int;type P=proof_of (1:T)==1 end}={type T=Int;type P=proof_of (1:T)==1 end} in m|},
    ),
    no_marks_test(
      "A local type in a proposition is closed on export",
      {|let m=type T=Int in {type P=proof_of (1:T)==1 end} in (m:{type P=proof_of (1:Int)==1 end})|},
    ),
    no_marks_test(
      "An inner binder keeps its type when a proof is exported",
      {|let m=type T=Int in {type P=proof_of type T=Bool in (true:T) end} in (m:{type P=proof_of type T=Bool in (true:T) end})|},
    ),
    inconsistent_typecheck(
      "A single dot requires a module even with a tuple type in scope",
      {|module M = { type T = (a = Int); module T = { type a = Bool } } in if { type P = M.T; let x:P.a = 1 }.x then 1 else 2|},
    ),
    no_marks_test(
      "A single dot inside a type always goes through the module",
      {|module M = { type T = (a = Int); module T = { type a = Bool } } in let i : M.T..a = 1 in if (true : M.T.a) then i else 0|},
    ),
    no_marks_test(
      "A signature gives a module member's signature at two dots",
      {|type S(a) = { module M : { type T = a } } in (1 : S(Int)..M..T)|},
    ),
    no_marks_test(
      "A type member of a signature has the same meaning alone and before another projection",
      {|type R = { type M = (a = Int); module M : { type a = Bool } } in type P = R..M in ((1 : R..M..a) : P..a)|},
    ),
    inconsistent_typecheck(
      "A missing field of a type cannot turn its prefix into a module",
      {|type R = { module M : { type T = Bool }; type M = (a = Int) } in (true : R..M..T)|},
    ),
    inconsistent_typecheck(
      "A type projection cannot turn a signature into a module value",
      {|type S = { type X = { type T = Int } } in (1 : S..X.T)|},
    ),
    inconsistent_typecheck(
      "A type projection does not select an ordinary value",
      {|type S = { let x : Int } in (1 : S..x)|},
    ),
    inconsistent_typecheck(
      "Following a type alias still selects from the type",
      {|module M = { type T = (a = Int); module T = { type a = Bool } } in if { type P = M.T; let x : P..a = 1 }.x then 1 else 2|},
    ),
    no_marks_test(
      "A sibling module with unknown type stays the owner of its member",
      {|let q = { type M = { type T = Int }; module M : ? = true; let y : M.T = true } in (q.y : Bool)|},
    ),
    no_marks_test(
      "The type and module under one label support distinct selections",
      {|module M = { type T = (a = Int); module T = { type a = Bool } } in let i = {type P = M.T; let x : P..a = 1}.x in if (true : M.T.a) then i + 1 else 2|},
    ),
    inconsistent_typecheck(
      "The type member does not supply a missing submodule field",
      {|module M = { type T = (a = Int); module T = { type a = Bool } } in (1 : M.T.a)|},
    ),
    inconsistent_typecheck(
      "A tuple field between modules does not name a type path",
      {|module M = { let p = (a = { type T = Bool; let x : T = true }); type p = (a = {}) } in M.p.a.x + 1|},
    ),
    inconsistent_typecheck(
      "A module reached through a tuple has its own name when bound",
      {|module M = { let p = (a = { type T = Bool; let x : T = true }) } in let y = (let n = M.p.a in n.x) in y + 1|},
    ),
    no_marks_test(
      "A module reached through a tuple keeps its field type",
      {|module M = { let p = (a = { type T = Bool; let x : T = true }); type p = (a = { type T = Int }) } in (M.p.a.x : Bool)|},
    ),
  ]
  @ closed_output_tests
  @ test_projection_carriers
  @ [
    /* Well-typed tests */
    test_empty_module,
    test_single_binding,
    test_multiple_bindings,
    test_shadowing,
    test_type_alias,
    test_bare_expression,
    test_module_access,
    test_type_paths_in_function_type,
    test_type_paths_in_tuple_type,
    test_module_complex_expression,
    test_bound_module_member_access,
    test_module_in_let_def,
    test_module_two_bindings_in_let,
    test_expansion_directly,
    test_expansion_in_let,
    test_nested_module,
    test_nested_field_access,
    test_module_bool,
    test_module_float,
    test_module_list,
    test_module_tuple,
    test_sequential_binding_ref,
    /* Signature synthesis */
    test_interleaved_members,
    test_type_only_module,
    test_shadowed_type_member,
    test_nested_type_member_through_variable,
    test_sig_alias_stays_sig,
    test_unannotated_sig_member,
    test_dot_on_sig_with_type_member,
    test_item_types,
    test_item_infos_are_module_items,
    test_bare_item_in_a_hole_is_its_expression,
    test_probed_module_hole,
    Alcotest.test_case(
      "a member error leaves the module consistent after narrowing", `Quick, () =>
      List.iter(
        [
          "module A : { let x : Int } = { let h = 1; let x : Bool = true } in A",
          "module A : { let x : Int } = { let x : Bool = true } in A",
          "let a : { let x : Int } = { type T = Int; let x : Bool = true } in a",
        ],
        ~f=source => {
          let info =
            info_where(
              statics(parse_exp(source)),
              fun
              | Module(_) => true
              | _ => false,
            );
          Alcotest.(check(bool))(
            source,
            true,
            switch (info.marks, info.message) {
            | ([], Exp(Common(Ana(Consistent(_))))) => true
            | _ => false
            },
          );
        },
      )
    ),
    test_item_scope_references_are_variables,
    /* Sig annotation tests */
    test_empty_sig_annotation,
    test_matching_sig_annotation,
    test_matching_sig_multi,
    test_sig_type_member_matches,
    test_sig_type_argument,
    test_sig_type_member_defined_later,
    test_sig_type_member_defined_later_mismatch,
    test_sig_type_member_redefined_later,
    test_sig_module_member,
    test_sig_module_member_binder_type,
    test_sig_lowercase_nested,
    /* Signature mismatch marks */
    test_missing_member_mark,
    test_unchecked_member_mismatch_beside_extra,
    test_unchecked_member_mismatch_beside_missing,
    test_conflicting_list_member_mismatch_beside_extra,
    test_unchecked_member_fits_beside_extra,
    test_type_member_mismatch_mark,
    test_type_member_mismatch_on_the_definition,
    test_type_member_mismatch_with_right_definition,
    /* Projection error attribution */
    test_member_not_found_on_label,
    test_type_member_as_value_mark,
    test_dot_on_non_module_mark,
    test_dot_awaiting_label_on_unknown,
    test_dot_on_unknown_alias,
    has_mark_test(
      "A sibling closes the label of a tuple entry even without a module name",
      {|(? : { type T = ?; let v : (T, Int) }).v.a|},
      fun
      | Language.Mark.LabelNotFound("a", []) => true
      | _ => false,
    ),
    has_mark_test(
      "A nested signature also keeps its enclosing member's label closed",
      {|(? : { type T = ?; module N : { let v : (T, Int) } }).N.v.a|},
      fun
      | Language.Mark.LabelNotFound("a", []) => true
      | _ => false,
    ),
    no_marks_test(
      "A bare hole in the member's type leaves its tuple label open",
      {|(? : { type T = ?; let v : (?, Int) }).v.a|},
    ),
    test_type_member_not_found_mark,
    test_no_type_members_mark,
    test_member_label_is_the_member,
    test_module_path_parts_classes,
    test_module_path_root_messages,
    test_unbound_path_root,
    test_missing_sub_module_message,
    test_sig_items_carry_their_members,
    test_tuple_projection_class,
    test_tuple_label_not_found_on_label,
    test_type_member_as_value_dot_message,
    test_submodule_not_found_mark,
    test_value_used_as_module_path_mark,
    test_value_and_type_of_one_name_root_paths,
    test_module_and_type_member_of_one_name,
    test_unknown_typed_root_is_not_an_error,
    test_path_root_goes_to_its_module,
    test_member_path_of_shadowing_parameter,
    test_paths_at_a_parameter_are_not_free,
    /* Hole binders */
    test_holes_assume_missing_members,
    test_hole_binder_namespace,
    test_signature_hole_declares_extra_members,
    test_type_member_in_an_entry_that_is_no_constructor,
    test_signature_hole_member_is_unknown,
    test_signature_hole_type_member_in_path,
    test_error_missing_member_of_recursive_signature,
    test_error_wildcard_binder_does_not_assume,
    test_error_non_binder_holes_do_not_assume,
    test_error_shorthand_parameter_hole_does_not_assume,
    /* Nested expectations */
    test_nested_missing_member_localized,
    test_nested_type_member_mismatch_localized,
    test_nested_definition_mismatch_localized,
    test_nested_user_annotation_kept,
    test_error_nested_module_sealed,
    test_tuple_binder_mismatch_localized,
    test_tuple_binder_ok,
    test_labeled_tuple_binder_ok,
    no_marks_test(
      "A signature gives tuple binders types without fixing their labels",
      {|let m : { let x : Int; let y : String } = { let (x, y) = (a=1, b="hi") } in m|},
    ),
    single_mark_test(
      "An inferred label still checks its value against the member type",
      {|let m : { let x : Int; let y : String } = { let (x, y) = (a=true, b="hi") } in m|},
      is_int_vs(Bool),
    ),
    test_nested_tuple_binder_mismatch_localized,
    test_cons_binder_mismatch_localized,
    test_list_binder_every_component_checked,
    test_cons_binder_tail_checked,
    test_refutable_item_pattern_reported_on_item,
    test_bare_item_parent_is_the_module,
    test_type_member_compared_outside_the_body,
    /* Type error tests */
    test_error_sig_type_mismatch,
    test_error_sig_partial_mismatch,
    test_error_sig_too_wide,
    test_error_sig_too_wide_empty,
    test_error_wrong_type_in_body,
    test_error_free_variable,
    test_error_nested_type_mismatch,
    test_error_bad_field_access,
    test_error_bad_field_via_var,
    test_error_field_type_mismatch,
    test_error_binding_annotation_mismatch,
    test_error_sequential_type,
    /* Signatures are distinct from labeled tuple types */
    test_modules_and_labeled_tuples_are_distinct,
    /* Members that a signature does not list */
    test_width_empty_sig,
    test_width_narrower_sig,
    test_label_mismatch_hole,
    test_signature_name_holes,
    /* Module keyword tests */
    test_module_keyword_lowercase,
    test_module_keyword_capitalized,
    test_module_keyword_in_mod,
    test_module_keyword_returns_module,
    test_capitalized_dot_access,
    test_module_shadowing_a_constructor,
    test_error_module_name_invalid,
    test_error_module_name_multihole,
    test_error_module_item_name_invalid,
    test_error_module_name_invalid_ascribed,
    test_error_module_name_multihole_ascribed,
    test_error_module_item_name_invalid_ascribed,
    test_module_name_empty_hole,
    /* Module keyword annotation tests */
    test_module_keyword_sig_annotation,
    test_error_module_keyword_sig_mismatch,
    /* Qualified type access tests */
    test_qualified_type_basic,
    test_qualified_type_multiple,
    test_qualified_type_internal_ref,
    test_qualified_type_nested,
    test_qualified_type_lowercase,
    test_qualified_type_also_used_inside,
    test_error_qualified_type_unknown,
    test_qualified_type_parameterized,
    test_qualified_type_parameterized_recursive,
    test_qualified_type_parameterized_recursive_local_alias,
    test_error_qualified_type_parameterized_recursive_local_alias,
    test_error_qualified_type_parameterized_recursive_shadowing_local_alias,
    test_error_qualified_type_recursive_local_alias,
    test_qualified_type_parameterized_shadowed_outer,
    test_qualified_recursive_type,
    test_signature_literal_in_a_type_path,
    test_parenthesized_signature_literal_in_a_type_path,
    test_annotation_types_are_the_annotations_closed,
    test_qualified_type_sig_alias,
    /* Qualified type access aliasing tests */
    test_qualified_type_var_alias,
    test_qualified_type_module_alias,
    test_qualified_type_chained_alias,
    test_qualified_type_nested_with_values,
    test_qualified_type_nested_alias,
    test_qualified_type_nested_alias_with_sibling,
    /* Type alias shadowing tests */
    test_type_alias_shadowing_in_nested_module,
    test_type_alias_shadowing_sequential,
    test_type_alias_shadowing_nested_module,
    /* Function shorthand members */
    test_shorthand_member_exported,
    test_shorthand_member_forms,
    test_shorthand_member_signature,
    test_shorthand_member_signature_return_type,
    test_shorthand_member_shadowed,
    test_shadowed_member_keeps_last_position,
    test_shadowed_member_checked_at_last_definition,
    test_shadowed_definition_not_checked_against_signature,
    /* Signature items */
    test_duplicate_value_member,
    test_duplicate_value_member_on_later_item,
    test_duplicate_manifest_type_member,
    test_duplicate_module_member,
    test_duplicate_value_and_module_member,
    test_value_and_type_member_same_name,
    test_first_declaration_is_the_member,
    test_later_declaration_is_not_the_member,
    test_first_type_member_scopes_later_items,
    test_sig_let_not_a_name,
    single_mark_test(
      "A signature cannot discard the parameters of a module declaration",
      {|type S = { module M@<a>(x : Int) : Int } in 1|},
      not_a_name,
    ),
    single_mark_test(
      "An item with type parameters in a signature needs one name",
      {|type S = { let f(x : Int)@<a> : Int } in 1|},
      not_a_name,
    ),
    single_mark_test(
      "A declaration cannot discard curried parameters",
      {|type S = { module M(x)(y) : Int } in 1|},
      not_a_name,
    ),
    test_sig_let_wildcard_not_a_name,
    test_sig_let_hole_declares_nothing,
    test_sig_let_not_a_name_declares_nothing,
    test_shorthand_parameter_not_member,
    test_shorthand_member_mismatch_on_definition,
    /* Cyclic member paths */
    test_cyclic_member_path_let,
    test_cyclic_member_path_module,
    /* Substituting into a signature */
    test_alias_argument_not_captured_by_member,
    test_abstract_argument_not_captured_by_member,
    test_abstract_argument_without_collision_is_clean,
    test_typfun_binder_not_captured_by_member,
    test_typfun_binder_info_consistent,
    test_typfun_binder_not_captured_inside_module,
    test_applied_module_named_like_constructor({|"s"|}),
    test_applied_module_named_like_constructor({|"s", _|}),
    test_typfun_binder_without_collision_is_clean,
    test_alias_definition_not_captured_by_member,
    /* Signature scoping */
    test_recursive_sig_type_member,
    test_alias_cycle_through_path,
    test_later_module_shadows_alias_in_path,
    test_module_bound_after_poly_binder_roots_paths_under_it,
    test_module_bound_after_rec_binder_roots_paths_under_it,
    test_module_bound_after_rec_binder_is_still_its_definition,
    test_member_before_type_member_means_outer,
    test_member_before_type_member_mismatch,
    test_nested_member_keeps_outer_meaning,
    test_type_argument_in_own_definition_not_captured,
    test_member_typed_through_substituted_member,
    test_shadowed_alias_closes_members_without_capture,
    test_sub_module_path_function_cannot_be_compared,
    Alcotest.test_case(
      "A recursive signature compares only functions reached through values",
      `Quick,
      () => {
      List.iter(
        [
          (
            "type R = {type F = Int -> Int; let f : R..F} in let m : R = {type F = Int -> Int; let f = fun x -> x} in m == m",
            true,
          ),
          (
            "type R = {type F = Int -> Int; let f : R..F} in fun (m : R) -> m != m",
            true,
          ),
          (
            "type R(a) = {type F(b) = b -> a; let f : R(a)..F(a)} in fun (m : R(Int)) -> m == m",
            true,
          ),
          (
            "type R = {type F = Int -> Int; let tag : Int; let next : [R]} in fun (m:R) -> m == m",
            false,
          ),
          (
            "type R = {type F = Int -> Int; let next : [R]; let f : R..F} in fun (m:R) -> m == m",
            true,
          ),
          (
            "type R = {type F(a)=Int; let f : R..F(Int->Int)} in fun (m:R) -> m == m",
            false,
          ),
          (
            "type R = {type F(a)=+X(R..F(a))+Y(a); let f : R..F(Int->Int)} in fun (m:R) -> m == m",
            true,
          ),
          (
            "type R = {type F(a)=+X(R..F(a))+Y; let f : R..F(Int->Int)} in fun (m:R) -> m == m",
            false,
          ),
        ],
        ~f=((source, has_function)) => {
          let marks = marks_of(source);
          Alcotest.(check(bool))(
            source,
            true,
            switch (marks, has_function) {
            | (
                [
                  Language.Mark.CompareFun({
                    found: { members: ["f"], _ },
                    _,
                  }),
                ],
                true,
              )
            | ([], false) => true
            | _ => false
            },
          );
        },
      )
    }),
    test_rec_signature_binder_is_closed,
    test_annotated_member_checked_against_signature,
    test_annotated_member_checked_alongside_type_member,
    test_unannotated_component_keeps_definition_type,
    reports_errors(
      1,
      "A disagreement marked on a local name reaches a later member through its signature",
      {|module M:{module I:{type T=Int};let y:I.T}={module I=(module J={type T=Bool} in J);let y=true} in M.y+1|},
    ),
    reports_errors(
      2,
      "A later member agrees with neither the named definition nor its signature",
      {|module J={type T=Bool} in module M:{module I:{type T=Int};let y:I.T}={module I=J;let y="s"} in M.y+1|},
    ),
    reports_errors(
      2,
      "A disputed member of a call leaves the other members known",
      {|let f=fun n->{module K={let z=1;let x="s"}} in module M:{module I:{module K:{let x:Int;let z:Int}};let y:String}={module I=f(0);let y=I.K.x++I.K.z} in M.y|},
    ),
    has_mark_test(
      "A sibling's conflicting annotation leaves an undeclared member at its inferred type",
      {|module M : { let x : Int } = { let (x : String, y) = ("a", 42); let z : Bool = y } in M|},
      is_atom_vs(Bool, Int),
    ),
    test_evaluated_member_binds_no_value,
    test_error_meet_compares_members_in_their_own_scope,
    test_meet_ignores_member_order,
    test_sig_module_member_roots_path,
    test_error_sig_module_member_roots_path,
    test_sub_module_path_middle_is_a_module,
    test_self_looping_type_member_is_a_mismatch,
    test_type_member_named_like_outer_alias_keeps_earlier_paths,
    test_poly_binder_named_like_outer_alias_keeps_paths,
    test_poly_binder_named_like_outer_alias_keeps_bare_paths,
    test_type_member_signature_continues_path,
    test_type_member_behind_same_named_value_continues_path,
    test_type_member_matches_through_alias,
    test_type_member_matches_reordered_signature,
    test_type_member_consistency,
    test_type_member_inconsistent_despite_hole,
    test_type_member_inconsistent_under_renamed_binder,
    test_self_mentioning_sig_alias,
    test_type_argument_path_not_captured_by_sub_module,
    test_sub_module_path_does_not_collide_with_type,
    test_module_member_not_in_scope_in_own_signature,
    test_shadowed_module_keeps_earlier_paths,
    test_shadowing_module_roots_later_paths,
    test_folded_sig_pattern_checked_alike,
    test_evaluated_module_binding_leaves_earlier_members,
    test_outer_alias_member_keeps_its_name,
    test_type_member_as_value_dot_not_missing,
    test_signature_literal_in_use_path,
    test_hole_signature_declares_type_member,
    test_hole_signature_declares_module_members,
    test_type_member_with_hole_is_consistent,
    test_path_continues_through_tuple_type_member,
    test_path_continues_through_unascribed_sub_module,
    test_path_continues_through_unknown_member,
    test_renamed_alias_leaves_member_type,
    test_renamed_alias_leaves_module_of_same_name,
    test_renamed_alias_leaves_let_bound_module,
    test_renamed_alias_leaves_let_bound_module_alias,
    test_renamed_alias_avoids_let_bound_module_name,
    test_renamed_alias_survives_let_bound_module_without_types,
    test_renamed_alias_survives_module_without_types,
    test_module_item_let_bound_module_roots_paths,
    test_renamed_alias_leaves_module_parameter_paths,
    test_renamed_alias_leaves_signature_member_paths,
    test_renamed_alias_leaves_module_member_paths,
    test_let_body_path_avoided,
    test_fun_codomain_path_avoided,
    test_case_arm_path_avoided,
    test_nested_path_avoided,
    test_dependent_parameter_path_avoided,
    test_unannotated_parameter_path_avoided,
    test_path_through_newer_type_not_avoided,
    test_member_typed_through_its_path,
    test_member_through_path_synthesizes_path,
    test_member_through_path_mismatch_names_path,
    test_sub_module_member_through_path,
    test_member_of_a_literal_stands_alone,
    test_path_to_abstract_member_meets_the_variable,
    /* Parenthesized / folded module definitions */
    test_qualified_type_parenthesized_module,
    test_qualified_type_folded_module,
    test_qualified_type_parenthesized_alias,
    test_qualified_type_parenthesized_nested_module,
    test_qualified_type_parenthesized_nested_alias,
    test_sig_parenthesized_var,
    test_sig_folded_var,
    test_sig_parenthesized_ascription,
    test_alias_loop_through_module_name,
    test_module_shadowing_tvar_reports_mismatch,
    test_module_shadowing_module_keeps_expected_type,
    test_value_shadowing_module_keeps_expected_type,
    test_module_type_escaping_its_scope,
    test_let_type_leaving_module_scope_is_member,
    test_let_type_leaving_module_scope_mismatch,
    test_let_type_leaving_unshadowed_module_scope,
    test_fun_result_leaving_module_scope,
    test_case_rule_leaving_module_scope,
    test_type_item_does_not_capture_abstract_tvar,
    test_type_item_does_not_capture_abstract_tvar_in_arithmetic,
    test_nested_type_item_does_not_capture_abstract_tvar,
    test_renamed_type_item_is_member_by_name,
    test_sig_member_keeps_outer_alias_def,
    test_sig_member_keeps_outer_alias_def_mismatch,
    test_sig_module_member_keeps_outer_path_root,
    test_renamed_sig_member_is_found_by_siblings,
    test_module_type_item_names_renamed_alias,
    test_module_type_item_unbound_name_not_captured,
    test_sig_item_names_its_own_type_member,
    test_sig_item_type_member_is_no_other_type,
    test_sig_type_members_by_definition,
    test_sig_items_name_types_above,
    test_sig_items_do_not_name_types_below,
    test_sig_module,
    test_sig_module_as_let,
    test_sig_module_names_types_above,
    test_sig_module_unknown,
    test_name_twice_in_pattern,
    test_sig_shadowing_does_not_capture_outer_poly,
    test_sig_shadowing_does_not_capture_outer_sig_member,
    test_sig_unbound_not_captured_by_later_member,
    test_sig_recursive_sig_member,
    test_module_shadowing_tvar_keeps_variable_types,
    test_ascription_under_shadowing_module_keeps_expected_type,
    test_constructor_shadowing_module_exports_no_types,
    test_constructor_shadowing_module_keeps_member,
    test_nested_module_type_keeps_enclosing_item,
    test_module_recursive_type_keeps_earlier_item,
    test_nested_module_names_outer_item,
    test_error_nested_module_names_outer_item,
    test_let_of_variable_is_not_a_type_alias,
    test_let_of_variable_aliases_shadowed_type,
    test_module_sig_names_type_in_scope,
    test_sig_annotation_not_captured_by_module_item,
    test_module_sig_by_name_checked,
    test_module_sig_of_variable_checked,
    test_module_sig_not_captured_by_own_type,
    test_module_sig_checked_beside_own_type,
    test_let_sig_unbound_type_reported_once,
    test_nested_module_definitions_checked_once,
    test_module_param_base_typ_not_bound,
    test_sig_type_member_in_scope,
    Alcotest.test_case("An invalid token alone as a module item", `Quick, () =>
      check_marks("module M = { ^o^ } in 1", [Marks([BadToken("^o^")])])
    ),
    implicit_field_mismatch(
      "An implicit type function cannot fill an Int field",
      "module M : { let x : (l = Int) } = { let x = fun y : a -> y } in M.x.l + 1",
    ),
    implicit_field_mismatch(
      "An implicit type function cannot fill a nested Int field",
      "module M : { let x : (l = (k = Int)) } = { let x = fun y : a -> y } in M.x.l.k + 1",
    ),
    test_invalid_sig_items,
    test_sig_let_name,
    reports_errors(
      1,
      "A lowered module binding retains its type mismatch",
      "module B = { type T = Bool } in (module B = { type T = Int } in 1) : B.T",
    ),
    test_sig_invalid_module_name,
    test_sig_type_member_errors,
    test_definition_type_exports,
    test_sig_line_reaches_item,
    test_module_items_sharing_an_id,
    test_module_reordered_members_match_sig,
    test_name_twice_in_sig,
    test_meet_refining_submodule_does_not_tighten_sibling_path,
    test_misfit_ascription_with_open_signature_does_not_crash,
    test_labeled_pattern_scope,
    test_dependent_tuple_pattern_path_does_not_escape,
    Alcotest.test_case(
      "expanding a module binding does not add an ancestor", `Quick, () => {
      Language.(
        List.iter(
          [
            "module M = { let x = 1 } in M.x",
            "let y = 1 in module M = { let x = y } in module N = M in N.x",
          ],
          ~f=src => {
            let exp = parse_exp(src);
            let infos = statics(exp);
            let root = Id.Map.find_exn(infos, Exp.rep_id(exp));
            Alcotest.(check(bool))(
              src,
              true,
              Option.is_none(Info.parent_id_of(root)),
            );
            Id.Map.iteri(
              infos,
              ~f=(~key, ~data) => {
                let ids =
                  [key, ...Info.ancestors_of(data)]
                  |> List.filter(~f=id =>
                       switch (Id.Map.find(infos, id)) {
                       | Some(
                           InfoExp({
                             user_term: { term: ModuleExp(_), _ },
                             _,
                           }),
                         ) =>
                         true
                       | _ => false
                       }
                     );
                Alcotest.(check(bool))(
                  "a module binding appears once along a parent chain",
                  false,
                  List.contains_dup(ids, ~compare=Id.compare),
                );
              },
            );
          },
        )
      )
    }),
    Alcotest.test_case(
      "A lifted parameter has one binding site in the body and its type",
      `Quick,
      () => {
        open Language;
        List.iter(
          ["m", "(m)"],
          ~f=param => {
            let source =
              "let f : (m = { type T = Int }) -> Int = fun "
              ++ param
              ++ " -> (1 : m.T) in f";
            let functions =
              exp_infos_at(
                source,
                fun
                | InfoExp({ user_term: { term: Fun(_), _ }, _ }) => true
                | _ => false,
              );
            List.iter(functions, ~f=(fn: Info.exp) =>
              Alcotest.(check(bool))(
                source,
                true,
                switch (fn.elab_syn_ty.term) {
                | Arrow(_, result) =>
                  Typ.equal_up_to_aliases(fn.ctx, result, FTemp.Typ.int())
                | _ => false
                },
              )
            );
          },
        );
        let m =
          statics(parse_exp("let f : (a = Int) -> Int = fun a -> a in f"));
        let site =
          Id.Map.data(m)
          |> List.find_map(
               ~f=
                 fun
                 | Info.InfoExp({ user_term: { term: Var("a"), _ }, _ }) as info =>
                   Info.get_binding_site(info)
                 | _ => None,
             );
        Alcotest.(check(bool))(
          "binding site exists",
          true,
          Option.exists(site, ~f=Id.Map.mem(m)),
        );
      },
    ),
    has_mark_test(
      "The type of a fixpoint leaves the scope of its tuple binder",
      {|let (_, y) = fix (m : { type T = Int }, x : m.T) -> ({ type T = Int }, 1) in let z : String = y in z|},
      fun
      | Language.Mark.ExpectationMismatch({
          ana: { term: Atom(String), _ },
          syn: { term: Atom(Int), _ },
          _,
        }) =>
        true
      | _ => false,
    ),
    fully_consistent_typecheck(
      "A path in a fixpoint pattern refers to the module beside it",
      {|module m = { type T = Bool } in let (_, y) = fix (m : { type T = Int }, x : m.T) -> ({ type T = Int }, 1) in y+1|},
      Some(int()),
    ),
    test_proof_escape,
    test_proof_of_binding_scoping,
    test_sig_base_type_item_not_exported,
    test_type_hole_head_stands_for_missing_members,
    test_hole_fn_shorthand_stands_for_missing_members,
    test_path_root_by_namespace,
  ]
  @ test_wrapped_path_roots
  @ test_paths_in_a_function_at_its_own_name
  @ test_paths_in_a_proof_type
  @ test_paths_in_a_function_at_an_outer_module
  @ QuickAndSlow.law(
      ~quick=8,
      ~count=100,
      "Module and let bindings report the same mismatch in an expected type",
      QCheck_Util.arb_typ_full(~size=3, ~fuel=2, ()),
      module_and_let_report_the_same,
    ),
);
