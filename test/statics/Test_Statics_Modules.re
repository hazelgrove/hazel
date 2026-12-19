open Test_Statics_Prelude;
open FTemp;
open Typ;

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

/* The type of the expressions satisfying [pred] (one type among them) is
   [expected]: a type read inside a scope a root type cannot show. */
let subexp_type_test =
    (name, source, pred: Language.Exp.term => bool, expected) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let found =
        exp_infos_at(
          source,
          fun
          | InfoExp({user_term, _}) => pred(user_term.term)
          | _ => false,
        )
        |> List.fold_left(
             ~f=
               (acc, e: Language.Info.exp) =>
                 List.exists(~f=Language.Typ.fast_equal(e.elab_syn_ty), acc)
                   ? acc : [e.elab_syn_ty, ...acc],
             ~init=[],
           );
      Alcotest.(check(list(testable_typ)))(name, [expected], found);
    },
  );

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
  | InfoExp({user_term: {term: Dot(_), _}, _}) => true
  | _ => false;
let is_label = (l: string): (Language.Info.t => bool) =>
  fun
  | InfoExp({user_term: {term: Label(name), _}, _}) =>
    String.equal(name, l)
  | _ => false;
let is_module: Language.Info.t => bool =
  fun
  | InfoExp({user_term: {term: Module(_), _}, _}) => true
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
            | Language.Mark.ModuleMemberNotFound({name: "y", members: ["x"]}) =>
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
    "The label of `m.x` is a module member at the member's type, under a module projection",
    `Quick,
    () => {
      let src = {|let m = { let x = 1 } in m.x|};
      let label =
        exp_infos_at(src, is_label("x"))
        |> List.for_all(~f=(info: Language.Info.exp) =>
             switch (info.cls, Language.Typ.term_of(info.elab_syn_ty)) {
             | (Exp(ModuleMember), Atom(Int)) => true
             | _ => false
             }
           );
      let projection =
        exp_infos_at(src, is_dot)
        |> List.for_all(~f=(info: Language.Info.exp) =>
             switch (info.cls) {
             | Exp(ModuleProjection) => true
             | _ => false
             }
           );
      Alcotest.(check(bool))("label x : Int", true, label);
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
          "dot unmarked, with a message: " ++ src,
          true,
          exp_infos_at(src, is_dot)
          |> List.for_all(~f=(info: Language.Info.exp) =>
               switch (info.marks, info.message) {
               | ([], Exp(TupleLabelNotFound("y", ["x"]))) => true
               | _ => false
               }
             ),
        );
      };
      check_source({|let t = (x = 1) in t.y|});
      check_source({|let ts = [(x = 1)] in ts.y|});
    },
  );

let test_tuple_label_at_element_type =
  Alcotest.test_case(
    "The label of `t.x` is at the element's type; a column's label at the element's",
    `Quick,
    () => {
      /* The tuple comes from an annotation, so the only expression label
         named x is the projection's. */
      let label_type = src =>
        exp_infos_at(src, is_label("x"))
        |> List.map(~f=(info: Language.Info.exp) =>
             Language.Typ.term_of(info.elab_syn_ty)
           );
      Alcotest.(check(bool))(
        "tuple",
        true,
        switch (label_type({|fun (t : (x = Int)) -> t.x|})) {
        | [Atom(Int)] => true
        | _ => false
        },
      );
      Alcotest.(check(bool))(
        "list column",
        true,
        switch (label_type({|fun (ts : [(x = Int)]) -> ts.x|})) {
        | [Atom(Int)] => true
        | _ => false
        },
      );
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
             | InfoExp({user_term: {term: Dot(_), _}, message, _}) =>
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

let test_type_member_not_found_mark =
  has_mark_test(
    "A missing type member names the module's type members",
    {|module M = { type Real = Int } in let bad : M.Fake = 1 in bad|},
    fun
    | Language.Mark.ModuleTypeMemberNotFound(
        TypeMember,
        {name: "Fake", members: ["Real"]},
      ) =>
      true
    | _ => false,
  );

let test_no_type_members_mark =
  has_mark_test(
    "A module without type members says so",
    {|module E = {} in let bad : E.T = 1 in bad|},
    fun
    | Language.Mark.ModuleTypeMemberNotFound(_, {name: "T", members: []}) =>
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
        {name: "Q", members: ["P"]},
      ) =>
      true
    | _ => false,
  );

let test_value_used_as_module_path_mark =
  has_mark_test(
    "A value that is not a module cannot root a type path",
    {|let n = 1 in let y : n.T = 2 in y|},
    fun
    | Language.Mark.TypWantModule({name: "n", _}) => true
    | _ => false,
  );

/* The root is the newest binding of its name, so a value bound after a
   labeled-tuple alias of the same name is the root, as for a signature
   alias: `pt.x` must not fall to `?` unreported (#2493 review). */
let test_value_shadowing_tuple_alias_roots_path =
  single_mark_test(
    "A value bound after a tuple alias of its name roots the type path",
    {|type pt = (x = Int, y = Int) in let pt = 5 in let a : pt.x = true in a|},
    fun
    | Language.Mark.TypWantModule({name: "pt", _}) => true
    | _ => false,
  );

let test_value_shadowing_tuple_alias_hides_its_labels =
  single_mark_test(
    "A tuple alias shadowed by a value offers no labels to its path",
    {|type pt = (x = Int, y = Int) in let pt = 5 in let a : pt.z = true in a|},
    fun
    | Language.Mark.TypWantModule({name: "pt", _}) => true
    | _ => false,
  );

/* Go to definition on a path's root (`N` in `N.T`) finds the module it
   names, a value, as statics reads the root. */
let path_root_binding_site = (program: string, root: string): option(string) => {
  let map = statics(parse_exp(program));
  let root_infos =
    Language.Id.Map.fold(
      map, ~init=[], ~f=(~key as _, ~data as info: Language.Info.t, acc) =>
      switch (info) {
      | InfoTyp({user_term: {term: Var(x), _}, expects: ProductExpected, _})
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

let test_signature_literal_in_use_path =
  no_marks_test(
    "A signature literal's type member names a `use` mode",
    {|use {type T = Int}.T in 1|},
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

/* The mirror of a hole binder: a hole item in the signature may declare
   the members the module adds. */
let test_signature_hole_declares_extra_members =
  no_marks_test(
    "A hole item in the signature stands in for the module's extra members",
    {|let m : { let x : Int; ? } = { let x = 1; let y = 2 } in m|},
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
  | ExpectationMismatch({ana, syn}) =>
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
    | Language.Mark.ModuleTypeMemberMismatch({name: "T", _}) => true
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
    {|module M : { module Inner : { let x : Int } } = { module Inner = { let x = 1; let y = 2 } } in M.Inner.y|}
    |> parse_exp,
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

/* Expectations on one component that cannot be met together: the names
   whose expectation is dropped are not sealed at the signature's type, so
   the module reports the disagreement. */
let test_list_binder_every_component_checked =
  inconsistent_typecheck(
    "A list-destructured member the signature types differently is reported",
    parse_exp(
      {|module M : { let a : Int; let b : Bool } = { let [a, b] = [1, 2] } in M.b|},
    ),
  );

let test_cons_binder_tail_checked =
  inconsistent_typecheck(
    "A cons-destructured tail the signature types differently is reported",
    parse_exp(
      {|module M : { let a : Int; let rest : [Bool] } = { let a :: rest = [1, 2] } in M|},
    ),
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
             | InfoExp({user_term: {term: BinOp(_), _}, _}) =>
               Some(Language.Statics.Map.parent_term_of(s, id))
             | _ => None
             }
           );
      Alcotest.(check(bool))(
        "the module",
        true,
        switch (parent_of_sum) {
        | Some(Some(Exp({term: Module(_), _}))) => true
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

let test_item_scope_references_are_variables =
  Alcotest.test_case(
    "A module item's scope co-context holds only variable references",
    `Quick,
    () => {
      let s = statics(parse_exp({|{ let x = 1; let y = x }|}));
      let is_var_ref = (entry: Language.CoCtx.entry) =>
        switch (Language.Id.Map.find(s, entry.id)) {
        | Some(InfoExp({user_term: {term: Var(_), _}, _})) => true
        | _ => false
        };
      let refs =
        Language.Id.Map.to_alist(s)
        |> List.concat_map(~f=((_, info: Language.Info.t)) =>
             switch (info) {
             | InfoMod({scope_co_ctx, _}) =>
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
    | Language.Mark.ModuleTypeMemberMismatch({name: "T", _}) => true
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
    Some(prod([tup_label(label("y"), int())])),
  );

let test_expansion_in_let =
  fully_consistent_typecheck(
    "Labeled tuple built from a let, bound",
    {|let m = (let y = 1 in (y=y)) in m|},
    Some(prod([tup_label(label("y"), int())])),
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
                | Some(InfoMod({cls, _})) => Some(cls)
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
    "A constructor-pattern member that does not fit is reported though an extra member is sealed away",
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
    "A list-pattern member the signature types differently is reported though an extra member is sealed away",
    {|let m : { let a : Int; let b : Bool } = { let [a, b] = [1, 2]; let z = 3 } in m.b && true|},
    fun
    | Language.Mark.ExpectationMismatch(_) => true
    | _ => false,
  );

let test_unchecked_member_fits_beside_extra =
  Alcotest.test_case(
    "A constructor-pattern member that fits beside an extra member leaves nothing marked",
    `Quick,
    () =>
    Alcotest.(check(int))(
      "no marks",
      0,
      List.length(
        marks_of(
          {|type T = + A(Bool) in let m : { let x : Bool } = { let A(x) = A(true); let z = 2 } in m.x && true|},
        ),
      ),
    )
  );

let test_type_member_mismatch_mark =
  has_mark_test(
    "Differing type member is reported on the type item",
    {|let m : { type T = Int; let x : T } = { type T = Bool; let x = true } in m|},
    fun
    | Language.Mark.ModuleTypeMemberMismatch({name: "T", _}) => true
    | _ => false,
  );

/* The signature's `x : T` means Int: a value member is checked against the
   signature's definition of a type member, not the module's. */
let test_type_member_mismatch_on_the_definition =
  Alcotest.test_case(
    "A differing type member is marked on its definition type, and the member declared through it against the signature's definition",
    `Quick,
    () => {
      let src = {|module M : { type T = Int; let x : T } = { type T = Bool; let x = true } in M|};
      Alcotest.(check(int))("two marks", 2, List.length(marks_of(src)));
      Alcotest.(check(bool))(
        "true marked against Int",
        true,
        List.exists(~f=is_int_vs(Bool), marks_of(src)),
      );
      Alcotest.(check(bool))(
        "Bool marked",
        true,
        List.exists(
          ~f=
            fun
            | Language.Mark.ModuleTypeMemberMismatch({name: "T", _}) => true
            | _ => false,
          marks_at(
            src,
            fun
            | InfoTyp({user_term: {term: Atom(Bool), _}, _}) => true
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
    {|let annotated : { let x : Int } = { let x = true } in annotated|}
    |> parse_exp,
  );

/* Module with matching and non-matching members */
let test_error_sig_partial_mismatch =
  inconsistent_typecheck(
    "Sig annotation with one matching and one mismatched member",
    {|let annotated : { let x : Int; let y : Bool } = { let x = 1; let y = 2 } in annotated|}
    |> parse_exp,
  );

/* Module missing members (sig wider than module) */
let test_error_sig_too_wide =
  inconsistent_typecheck(
    "Module missing members required by sig",
    {|let annotated : { let x : Int; let y : Bool; let z : String } = { let x = 1; let y = true } in annotated|}
    |> parse_exp,
  );

/* Empty module missing all members */
let test_error_sig_too_wide_empty =
  inconsistent_typecheck(
    "Empty module missing all members required by sig",
    {|let annotated : { let x : Int; let y : Bool } = {} in annotated|}
    |> parse_exp,
  );

/* Wrong type used in module body */
let test_error_wrong_type_in_body =
  inconsistent_typecheck(
    "Wrong type in annotated module body",
    {|{ let x = 1 + true }|} |> parse_exp,
  );

/* Free variable in module */
let test_error_free_variable =
  inconsistent_typecheck(
    "Free variable in module",
    {|{ let x = unbound_var }|} |> parse_exp,
  );

/* Type error in nested module */
let test_error_nested_type_mismatch =
  inconsistent_typecheck(
    "Type error in nested module",
    {|{ let inner = { let x = 1 + true } }|} |> parse_exp,
  );

/* Dot access on non-existent field */
let test_error_bad_field_access =
  inconsistent_typecheck(
    "Access non-existent module field",
    {|{ let x = 1 }.y|} |> parse_exp,
  );

/* Dot access on non-existent field via variable */
let test_error_bad_field_via_var =
  inconsistent_typecheck(
    "Access non-existent field via module variable",
    {|let m = { let x = 1 } in m.y|} |> parse_exp,
  );

/* Type error from using module field with wrong type */
let test_error_field_type_mismatch =
  inconsistent_typecheck(
    "Using module field where wrong type expected",
    {|let m = { let x = "hello" } in m.x + 1|} |> parse_exp,
  );

/* Type annotation with wrong type on binding inside module */
let test_error_binding_annotation_mismatch =
  inconsistent_typecheck(
    "Annotated binding type mismatch inside module",
    {|{ let x : Int = "hello" }|} |> parse_exp,
  );

/* Type error in sequential binding reference */
let test_error_sequential_type =
  inconsistent_typecheck(
    "Type error from sequential binding",
    {|{ let x = "hello"; let y = x + 1 }|} |> parse_exp,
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

/* ===== SEALING AT COERCION SITES ===== */
/* At an ascription, an annotated binder or an application argument a module
   may export more than the signature declares; the extras are sealed away and
   the binder has exactly the signature's type. Everywhere else signatures
   match exactly. */
let test_width_empty_sig =
  fully_consistent_typecheck(
    "Extra member is sealed away by an empty signature",
    {|let annotated : {} = { let x = 1 } in annotated|},
    Some(sig_([])),
  );

let test_width_extra_member =
  fully_consistent_typecheck(
    "Extra member is sealed away by the signature",
    {|let annotated : { let x : Int } = { let x = 1; let y = 2 } in annotated|},
    Some(sig_([val_("x", int())])),
  );

let test_width_narrower_sig =
  fully_consistent_typecheck(
    "Signature narrower than module seals the rest",
    {|let annotated : { let x : Int; let y : Bool } = { let x = 1; let y = true; let z = "hello" } in annotated|},
    Some(sig_([val_("x", int()), val_("y", bool())])),
  );

let test_width_extra_type_member =
  fully_consistent_typecheck(
    "Extra type member is sealed away",
    {|let m : { let x : Int } = { type T = Int; let x = 1 } in m|},
    Some(sig_([val_("x", int())])),
  );

let test_sealed_member_inaccessible =
  inconsistent_typecheck(
    "Sealed-away member is not accessible",
    {|let m : { let x : Int } = { let x = 1; let y = 2 } in m.y|} |> parse_exp,
  );

let test_width_in_asc =
  fully_consistent_typecheck(
    "Sealing at an ascription",
    {|({ let x = 1; let y = 2 } : { let x : Int })|},
    Some(sig_([val_("x", int())])),
  );

let test_width_in_module_keyword =
  fully_consistent_typecheck(
    "Sealing with the module keyword",
    {|module M : { let x : Int } = { let x = 1; let y = 2 } in M|},
    Some(sig_([val_("x", int())])),
  );

let test_width_function_argument_literal =
  fully_consistent_typecheck(
    "Sealing a module literal argument",
    {|let f = fun (m : { let x : Int }) -> m.x in f({ let x = 1; let y = 2 })|},
    Some(int()),
  );

let test_width_function_argument_variable =
  fully_consistent_typecheck(
    "Sealing a module variable argument",
    {|let big = { let x = 1; let y = 2 } in let f = fun (m : { let x : Int }) -> m.x in f(big)|},
    Some(int()),
  );

let test_width_bound_variable =
  fully_consistent_typecheck(
    "Sealing when binding a module variable",
    {|let big = { let x = 1; let y = 2 } in let m : { let x : Int } = big in m|},
    Some(sig_([val_("x", int())])),
  );

let test_width_hole_member =
  fully_consistent_typecheck(
    "Hole-typed member accepts any type, extras sealed",
    {|let m : { let x : ? } = { let x = 1; let y = 2 } in m|},
    Some(sig_([val_("x", unknown(Hole(EmptyHole)))])),
  );

let test_width_depth =
  fully_consistent_typecheck(
    "Sealing through a nested module member",
    {|let n : { let m : { let x : Int } } = { let m = { let x = 1; let y = 2 } } in n|},
    Some(sig_([val_("m", sig_([val_("x", int())]))])),
  );

/* Function types match exactly: a function on a narrower module is not
   coerced to one on a wider module (eta-expand instead). */
let test_error_width_no_contravariance =
  inconsistent_typecheck(
    "A function on a narrower module is not coerced to a wider domain",
    {|let g : { let x : Int; let y : Int } -> Int = fun (m : { let x : Int }) -> m.x in g|}
    |> parse_exp,
  );

let test_error_width_covariant_domain =
  inconsistent_typecheck(
    "A function on a wider module does not accept a narrower one",
    {|let g : { let x : Int } -> Int = fun (m : { let x : Int; let y : Int }) -> m.x in g|}
    |> parse_exp,
  );

/* Consistency stays exact: branches must agree on their members. */
let test_error_width_not_in_if =
  inconsistent_typecheck(
    "Width does not apply across if branches",
    {|if true then { let x = 1 } else { let x = 1; let y = 2 }|} |> parse_exp,
  );

/* If branches are not coercion sites: under an annotation the wider branch
   itself carries the mismatch. */
let test_error_width_not_in_if_annotated =
  Alcotest.test_case(
    "Under an annotation a wider if branch is marked on the branch",
    `Quick,
    () => {
      let marks =
        marks_at(
          {|let m : { let x : Int } = if true then { let x = 1 } else { let x = 1; let y = 2 } in m|},
          fun
          | InfoExp({user_term: {term: Module(items), _}, _}) =>
            List.length(items) == 2
          | _ => false,
        );
      Alcotest.(check(bool))(
        "wider branch marked",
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

let test_if_identical_sigs =
  fully_consistent_typecheck(
    "If branches with identical signatures",
    {|if true then { let x = 1 } else { let x = 2 }|},
    Some(sig_([val_("x", int())])),
  );

let test_width_not_for_tuples =
  inconsistent_typecheck(
    "Labeled tuples are not sealed by width",
    {|let t : (x=Int) = (x=1, y=2) in t|} |> parse_exp,
  );

/* Slide examples: sealing in use */
let test_width_interface_function =
  fully_consistent_typecheck(
    "A function over any module with the members it needs",
    {|let greet = fun (m : { let name : String }) -> "hello " ++ m.name in
module Alice = { let name = "Alice"; let age = 30 } in
module Bob = { let name = "Bob"; let email = "bob@example.com" } in
greet(Alice) ++ greet(Bob)|},
    Some(string()),
  );

let test_width_hides_helper =
  fully_consistent_typecheck(
    "Only the signature's members are exported",
    {|module Stack : {
  let empty : [Int];
  let push : Int -> [Int] -> [Int];
  let top : [Int] -> Int
} = {
  let default = 0;
  let empty = [];
  let push = fun x -> fun s -> x :: s;
  let top = fun s -> case s | h :: _ => h | [] => default end
} in
Stack.top(Stack.push(1)(Stack.empty))|},
    Some(int()),
  );

let test_error_width_hidden_helper =
  inconsistent_typecheck(
    "A helper the signature omits is not accessible",
    {|module Stack : { let top : [Int] -> Int } = {
  let default = 0;
  let top = fun s -> case s | h :: _ => h | [] => default end
} in
Stack.default|}
    |> parse_exp,
  );

let test_width_nested_member_wider =
  fully_consistent_typecheck(
    "Nested members may be wider than declared",
    {|module Config : { module Db : { let host : String } } = {
  module Db = { let host = "localhost"; let port = 5432 }
} in
Config.Db.host|},
    Some(string()),
  );

let test_width_if_branch_ascribed =
  fully_consistent_typecheck(
    "Ascribing the wider branch seals it so the branches agree",
    {|let pick = fun b -> if b then { let x = 1 } else ({ let x = 1; let y = 2 } : { let x : Int }) in pick(true).x|},
    Some(int()),
  );

/* Non-sites: the same wider module is a mismatch anywhere but under an
   ascription, an annotated binder or in argument position, up to parentheses
   and tuple structure. */
let test_error_sealing_not_in_list =
  inconsistent_typecheck(
    "A wider module is not sealed as a list element",
    {|let wide = { let x = 1; let y = 2 } in let l : [{ let x : Int }] = [wide] in l|}
    |> parse_exp,
  );

let test_sealing_in_list_ascribed =
  fully_consistent_typecheck(
    "Ascribing a list element seals it",
    {|let wide = { let x = 1; let y = 2 } in let l : [{ let x : Int }] = [(wide : { let x : Int })] in l|},
    Some(list(sig_([val_("x", int())]))),
  );

let test_error_sealing_module_literal_in_list =
  has_mark_test(
    "A module literal with extra members as a list element is a mismatch",
    {|let l : [{ let x : Int }] = [{ let x = 1; let y = 2 }] in l|},
    fun
    | Language.Mark.ExpectationMismatch(_) => true
    | _ => false,
  );

let test_sealing_tuple_argument =
  fully_consistent_typecheck(
    "Each component of a tuple argument is sealed",
    {|let f = fun (m : { let x : Int }, n : Int) -> m.x + n in
let wide = { let x = 1; let y = 2 } in
f(wide, 1)|},
    Some(int()),
  );

let test_sealing_tuple_literal_annotated =
  fully_consistent_typecheck(
    "An annotation seals the components of a tuple literal",
    {|let wide = { let x = 1; let y = 2 } in let p : (Int, { let x : Int }) = (1, wide) in p|},
    Some(prod([int(), sig_([val_("x", int())])])),
  );

let test_sealing_labeled_tuple_component =
  fully_consistent_typecheck(
    "An annotation seals a labeled tuple component",
    {|let wide = { let x = 1; let y = 2 } in let p : (m={ let x : Int }, n=Int) = (m=wide, n=1) in p.n|},
    Some(int()),
  );

/* The coercion is structural through tuples, so a variable of tuple type is
   coerced componentwise at a site too. */
let test_sealing_tuple_variable =
  fully_consistent_typecheck(
    "A variable of tuple type is coerced componentwise at a site",
    {|let wide = { let x = 1; let y = 2 } in let q = (1, wide) in let p : (Int, { let x : Int }) = q in p|},
    Some(prod([int(), sig_([val_("x", int())])])),
  );

let test_error_sealing_not_in_case_pattern =
  inconsistent_typecheck(
    "A pattern annotation narrower than the scrutinee is a mismatch",
    {|let wide = { let x = 1; let y = 2 } in case wide | (m : { let x : Int }) => m.x end|}
    |> parse_exp,
  );

let test_sealing_scrutinee_ascribed =
  fully_consistent_typecheck(
    "Ascribing the scrutinee seals it",
    {|let wide = { let x = 1; let y = 2 } in case (wide : { let x : Int }) | m => m.x end|},
    Some(int()),
  );

/* A function literal's body is its result: under an expected arrow type it
   is sealed to the codomain, like a functor body to its result signature.
   The parameter is still matched exactly (no contravariance). */
let test_sealing_function_body =
  fully_consistent_typecheck(
    "A function body is sealed to the expected codomain",
    {|let f : { let x : Int } -> { let x : Int } = fun m -> { let x = m.x; let y = 1 } in f({ let x = 1 })|},
    Some(sig_([val_("x", int())])),
  );

let test_sealing_through_parens =
  fully_consistent_typecheck(
    "Parentheses do not block sealing",
    {|let wide = { let x = 1; let y = 2 } in let n : { let x : Int } = ((wide)) in n|},
    Some(sig_([val_("x", int())])),
  );

let test_error_sealing_not_through_let_body =
  inconsistent_typecheck(
    "A let body is not a coercion site",
    {|let wide = { let x = 1; let y = 2 } in let n : { let x : Int } = (let h = 1 in wide) in n|}
    |> parse_exp,
  );

let test_error_sealing_not_in_if_branches =
  inconsistent_typecheck(
    "If branches are not coercion sites",
    {|let wide = { let x = 1; let y = 2 } in let n : { let x : Int } = if true then wide else wide in n|}
    |> parse_exp,
  );

let test_sealing_constructor_argument =
  fully_consistent_typecheck(
    "A constructor argument is sealed like any application argument",
    {|type Box = Wrap({ let x : Int }) + Empty in
let b : Box = Wrap({ let x = 1; let y = 2 }) in
case b | Wrap(m) => m.x | Empty => 0 end|},
    Some(int()),
  );

let test_error_sealing_not_through_sum_variable =
  inconsistent_typecheck(
    "A variable of a wider sum type is not coerced",
    {|type Box = Wrap({ let x : Int }) + Empty in
type Wide = Wrap({ let x : Int; let y : Int }) + Empty in
let w : Wide = Wrap({ let x = 1; let y = 2 }) in
let b : Box = w in b|}
    |> parse_exp,
  );

/* A hole-named signature member is not a required member, and the module's
   binding is an extra member the signature seals away. */
let test_hole_named_member_matches_any =
  fully_consistent_typecheck(
    "Signature member with a hole for its name accepts a module member",
    {|let m : { let ? : ? } = { let y = 1 } in 0|},
    Some(int()),
  );

/* A hole-typed member is still a required member */
let test_label_mismatch_hole =
  inconsistent_typecheck(
    "Label mismatch with hole type is a missing member",
    {|let m : { let x : ? } = { let y = 1 } in m|} |> parse_exp,
  );

/* ===== ABSTRACT TYPE MEMBERS ===== */

/* `type T` with no definition. A module sealed by such a signature must
   define T, but outside the module T is known only as the path `M.T`. */
let abs_ = t => Sig.sig_type_abstract(TPat.var(t));
let path = (m, t) => prod_projection(var(m), label(t));
let sealed_m = {|module M : { type T; let x : T } = { type T = Int; let x = 1 } in |};

let test_abstract_member_wellformed =
  fully_consistent_typecheck(
    "A signature may declare an abstract type member",
    {|type S = { type T; let x : T } in 1|},
    Some(int()),
  );

/* A module variable names its own abstract types: M's signature is seen as
   `{ type T = M.T; let x : T }` inside M's scope. Outside it, M's type
   cannot mention M, so T is abstract again (Typ.avoid). */
let test_sealed_module_type =
  subexp_type_test(
    "A sealed module names its abstract member by the path M.T",
    sealed_m ++ {|M|},
    fun
    | Constructor("M", _) => true
    | _ => false,
    closed_sig_([
      type_("T", path("M", "T")),
      val_("x", type_member("T")),
    ]),
  );

let test_sealed_module_leaves_scope_abstract =
  fully_consistent_typecheck(
    "Outside its binding a sealed module's type has T abstract again",
    sealed_m ++ {|M|},
    Some(sig_([abs_("T"), val_("x", var("T"))])),
  );

let test_sealed_member_has_path_type =
  subexp_type_test(
    "A member of abstract type has the path type",
    sealed_m ++ {|M.x|},
    fun
    | Dot(_, {term: Label("x"), _}) => true
    | _ => false,
    path("M", "T"),
  );

let test_error_sealed_representation_hidden =
  inconsistent_typecheck(
    "Sealing hides the representation",
    sealed_m ++ {|M.x + 1|} |> parse_exp,
  );

let test_abstract_member_used_through_interface =
  fully_consistent_typecheck(
    "Values of abstract type flow through the module's own functions",
    {|module C : { type T; let zero : T; let get : T -> Int } = { type T = Int; let zero = 0; let get = fun t -> t } in C.get(C.zero)|},
    Some(int()),
  );

let test_abstract_path_annotation =
  fully_consistent_typecheck(
    "An abstract path annotates a binding; it does not leave M's scope",
    sealed_m ++ {|let q : M.T = M.x in q|},
    Some(escaped("M.T")),
  );

let test_error_distinct_sealings =
  inconsistent_typecheck(
    "Separately sealed modules have distinct abstract types",
    sealed_m
    ++ {|module N : { type T; let x : T } = { type T = Int; let x = 1 } in let y : N.T = M.x in y|}
    |> parse_exp,
  );

let test_error_same_sig_alias_distinct_instances =
  inconsistent_typecheck(
    "Two modules sealed by the same signature alias are distinct",
    {|type S = { type T; let x : T } in module M : S = { type T = Int; let x = 1 } in module N : S = { type T = Int; let x = 1 } in let y : N.T = M.x in y|}
    |> parse_exp,
  );

let test_module_alias_shares_abstract_type =
  fully_consistent_typecheck(
    "module N = M shares M's abstract type",
    sealed_m ++ {|module N = M in let y : N.T = M.x in y|},
    Some(escaped("M.T")),
  );

let test_variable_alias_shares_abstract_type =
  fully_consistent_typecheck(
    "let m = M shares M's abstract type",
    sealed_m ++ {|let m = M in let z : m.T = m.x in z|},
    Some(escaped("M.T")),
  );

/* Comparing the signatures binds T abstract under a renaming, as an outer
   T is in scope; a later member read by T's name would mean the outer
   alias unless renamed with it. */
let test_error_abstract_member_is_not_outer_alias =
  inconsistent_typecheck(
    "An abstract member is not an outer alias of its name",
    {|type T = Int in fun (f : { type T; let x : T } -> Int) -> (f : { type T; let x : Int } -> Int)|}
    |> parse_exp,
  );

/* A module value's member is projected from the binding the module's name
   means where it is written: the newest one, here a parameter or a sealed
   module renamed apart from an outer module of the same name. Rooted at the
   outer module, `show` would take its Bool, not the inner T. */
let test_member_of_shadowing_module_parameter =
  fully_consistent_typecheck(
    "A member of a module parameter is not the outer module's of its name",
    {|type SHOW = { type T; let show : T -> String } in
module s = { type T = Bool; let show = fun b -> "b" } in
let g = fun (s : SHOW) -> fun (x : s.T) -> s.show(x) in
"ok"|},
    Some(string()),
  );

let test_member_of_shadowing_sealed_module =
  fully_consistent_typecheck(
    "A member of a sealed module is not the older module's of its name",
    {|type SHOW = { type T; let show : T -> String } in
module S = { type T = Bool; let show = fun b -> "b" } in
module S : SHOW = { type T = Int; let show = string_of_int } in
let f = fun (x : S.T) -> S.show(x) in
"ok"|},
    Some(string()),
  );

/* A sealed body's own `type T` is bound apart from an outer `T`; what the
   signature expects of the body's items is read with T meaning the body's,
   for a value item and for a type item, and sealing still hides it. */
let test_sealed_body_member_named_like_outer_alias =
  fully_consistent_typecheck(
    "A sealed body's abstract member is its own, not an outer alias of its name",
    {|type T = Bool in
module M : { type T; type U = T; let x : U; let f : T -> Int } =
  { type T = Int; type U = T; let x : U = 1; let f = fun (y : T) -> y + 1 } in
M.f(M.x)|},
    Some(int()),
  );

let test_sealed_member_named_like_outer_alias_stays_abstract =
  inconsistent_typecheck(
    "A sealed member named like an outer alias is not that alias",
    {|type T = Bool in
module M : { type T; let x : T } = { type T = Int; let x : T = 1 } in
(M.x : Bool)|}
    |> parse_exp,
  );

let test_manifest_member_stays_transparent =
  fully_consistent_typecheck(
    "A manifest type member is transparent",
    {|module M : { type T = Int; let x : T } = { type T = Int; let x = 1 } in M.x + 1|},
    Some(int()),
  );

let test_unsealed_module_stays_transparent =
  fully_consistent_typecheck(
    "An unsealed module's type members are transparent",
    {|module M = { type T = Int; let x = 1 : T } in M.x + 1|},
    Some(int()),
  );

/* Known gaps: these fail until the gap is fixed. */

/* A sealed manifest member defined as an abstract one is as abstract as
   it, so M.x : M.U is not a Bool. */
let test_error_sealed_alias_of_abstract_member_stays_abstract =
  inconsistent_typecheck(
    "A sealed `type U = T` is as abstract as T",
    {|module M : { type T; type U = T; let x : U } = { type T = Int; type U = T; let x = 1 } in
let b : Bool = M.x in
b|}
    |> parse_exp,
  );

/* A variable bound to a module variable shares its abstract types, as
   `module N = M` and `let m = M` do for a sealed module: strengthening reads
   through the signature alias `S`, so t.T is s.T. */
let test_let_alias_of_module_variable_shares_abstract_type =
  fully_consistent_typecheck(
    "let t = s shares s's abstract type",
    {|type S = { type T; let x : T; let f : T -> Int } in
let s : S = { type T = Int; let x = 1; let f = fun y -> y } in
let t = s in
s.f(t.x)|},
    Some(int()),
  );

/* A module variable has its strengthened type, read through its
   signature alias, so it fits a signature naming its own abstract type. */
let test_module_variable_fits_its_strengthened_signature =
  fully_consistent_typecheck(
    "A module variable fits a signature naming its own abstract type",
    {|type S = { type T; let x : T; let f : T -> Int } in
let s : S = { type T = Int; let x = 1; let f = fun y -> y } in
let u : { type T = s.T; let x : T } = s in
s.f(u.x)|},
    Some(int()),
  );

let test_missing_type_member_mark =
  has_mark_test(
    "A module lacking an abstract member's definition is missing it",
    {|module M : { type T; let x : T } = { let x = 1 } in M|},
    fun
    | Language.Mark.ModuleMissingMembers(["T"]) => true
    | _ => false,
  );

/* Later signature items may reach an earlier module member's type members
   through it. */
let test_sig_member_path_through_sibling_module =
  fully_consistent_typecheck(
    "A signature member may be typed by a sibling module member's type",
    {|type S = { module Inner : { type T }; let y : Inner.T } in 1|},
    Some(int()),
  );

let test_sig_member_path_through_sibling_value =
  fully_consistent_typecheck(
    "A signature member may be typed by a sibling value member's type",
    {|type S = { let inner : { type T = Int }; let y : inner.T } in 1|},
    Some(int()),
  );

let test_module_matches_sibling_path_member =
  fully_consistent_typecheck(
    "A module matches a signature whose member is typed through a sibling",
    {|module M : { module Inner : { type T; let x : T }; let y : Inner.T } = { module Inner = { type T = Int; let x = 1 }; let y = Inner.x } in 1|},
    Some(int()),
  );

/* Every mark in the program satisfies [pred], and there is at least one. */
let only_marks_test = (name, source, pred: Language.Mark.t => bool) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let marks =
        statics(parse_exp(source)) |> errors |> List.concat_map(~f=snd);
      Alcotest.(check(bool))(
        name,
        true,
        !List.is_empty(marks) && List.for_all(~f=pred, marks),
      );
    },
  );

let is_missing_members: Language.Mark.t => bool =
  fun
  | ModuleMissingMembers(_) => true
  | _ => false;

/* The signature is well-formed: the missing member is reported on the
   module only, not as a free type variable on the signature's `T`. */
let test_missing_type_member_only_error =
  only_marks_test(
    "A missing abstract member is the module's only error",
    {|module M : { type T; let x : T } = { let x = 1 } in M|},
    is_missing_members,
  );

let test_missing_sibling_module_only_error =
  only_marks_test(
    "A missing sub-module that a member's type goes through is the only error",
    {|module M : { module Inner : { type T }; let y : Inner.T } = { let y = 1 } in M|},
    is_missing_members,
  );

let test_error_type_member_kind_mismatch =
  inconsistent_typecheck(
    "A value member does not satisfy a type member of the same name",
    {|module M : { type x } = { let x = 1 } in M|} |> parse_exp,
  );

let test_error_forward_reference_in_sig =
  inconsistent_typecheck(
    "Signature members cannot mention a later type member",
    {|type S = { let x : T; type T } in 1|} |> parse_exp,
  );

/* The body's own `type T` is what `x : T` is checked against: the wrong
   definition is reported there, once. */
let test_abstract_member_checked_at_definition =
  single_mark_test(
    "A member typed by an abstract member is checked against the body's definition",
    {|let m : { type T; let x : T } = { type T = Int; let x = true } in m|},
    fun
    | Language.Mark.ExpectationMismatch(_) => true
    | _ => false,
  );

let test_sealing_through_abstract_path =
  subexp_type_test(
    "A module may realize its abstract type by another module's path",
    sealed_m
    ++ {|module N : { type U; let y : U } = { type U = M.T; let y = M.x } in N.y|},
    fun
    | Dot(_, {term: Label("y"), _}) => true
    | _ => false,
    path("N", "U"),
  );

/* A signature alias names no module, so it cannot name an abstract member:
   `S.T` is an error on the label. Manifest members through an alias, and
   abstract members through a module, are unaffected. */
let test_error_abstract_member_through_alias =
  single_mark_test(
    "An abstract member cannot be named through a signature alias",
    {|type S = { type T; let x : T } in let y : S.T = 1 in y|},
    fun
    | Language.Mark.TypAbstractMemberOfSignature("T") => true
    | _ => false,
  );

let test_error_abstract_member_through_alias_of_module_value =
  single_mark_test(
    "The alias error is reported even when a module of that signature exists",
    {|type S = { type T; let x : T } in module M : S = { type T = Int; let x = 1 } in let y : S.T = M.x in 1|},
    fun
    | Language.Mark.TypAbstractMemberOfSignature("T") => true
    | _ => false,
  );

let test_manifest_member_through_alias_ok =
  fully_consistent_typecheck(
    "A manifest member is named through a signature alias",
    {|type S = { type T = Int; let x : T } in let y : S.T = 1 in y + 0|},
    Some(int()),
  );

let test_abstract_member_through_module_of_alias_ok =
  fully_consistent_typecheck(
    "An abstract member is named through a module of the alias's signature",
    {|type S = { type T; let x : T } in module M : S = { type T = Int; let x = 1 } in let y : M.T = M.x in 1|},
    Some(int()),
  );

let test_error_missing_member_through_alias =
  has_mark_test(
    "A missing type member through an alias is still a missing member",
    {|type S = { type T; let x : T } in let y : S.Fake = 1 in y|},
    fun
    | Language.Mark.ModuleTypeMemberNotFound(_, {name: "Fake", _}) => true
    | _ => false,
  );

/* Only a path can name an abstract member; projecting from any other
   expression of the signature's type yields an escaped type of its own,
   still abstract, never `?`. */
let test_non_path_projection_escapes =
  fully_consistent_typecheck(
    "An abstract member projected from a non-path is an escaped type",
    sealed_m ++ {|(M : { type T; let x : T }).x|},
    Some(escaped("_.T")),
  );

let test_error_unknown_member_on_sealed =
  inconsistent_typecheck(
    "A member absent from the sealing signature is not accessible",
    sealed_m ++ {|M.y|} |> parse_exp,
  );

/* Matching on a member of abstract type: the stuck path is opaque to the
   coverage check, like a type variable, so a variable or wildcard pattern
   exhausts it (the checker used to fail on the path as non-normalized). */
let test_match_on_abstract_member =
  fully_consistent_typecheck(
    "Matching on a member of abstract type is checked for coverage",
    {|fun (m : { type T; let x : T }) -> case m.x | y => 1 end|},
    Some(arrow(sig_([abs_("T"), val_("x", var("T"))]), int())),
  );

let test_match_on_abstract_list =
  fully_consistent_typecheck(
    "Matching on a list of an abstract type is checked for coverage",
    {|fun (m : { type T; let xs : [T] }) -> case m.xs | [] => 0 | y::rest => 1 end|},
    Some(arrow(sig_([abs_("T"), val_("xs", list(var("T")))]), int())),
  );

/* ===== MODULE-TYPED FUNCTIONS ===== */

/* A module path rooted at a binder cannot leave the binder's scope. Leaving
   a function body, a let or a case arm it becomes `?`; a signature member
   defined as it becomes abstract instead (generativity). */
let s_tx = sig_([abs_("T"), val_("x", var("T"))]);
let generative = {|let f = fun () -> ({ type U = Int; let y = 1 } : { type U; let y : U }) in |};

let test_module_typed_parameter_interface =
  fully_consistent_typecheck(
    "A function uses its module parameter through its interface",
    {|fun (m : { type T; let x : T; let f : T -> Int }) -> m.f(m.x)|},
    Some(
      arrow(
        sig_([
          abs_("T"),
          val_("x", var("T")),
          val_("f", arrow(var("T"), int())),
        ]),
        int(),
      ),
    ),
  );

let test_parameter_member_has_path_type_inside =
  subexp_type_test(
    "Inside the body a parameter's member has the path type",
    {|fun (m : { type T; let x : T }) -> m.x|},
    fun
    | Dot(_, {term: Label("x"), _}) => true
    | _ => false,
    path("m", "T"),
  );

let test_escaping_member_type_escapes =
  fully_consistent_typecheck(
    "A member of abstract type cannot escape its function parameter",
    {|fun (m : { type T; let x : T }) -> m.x|},
    Some(arrow(s_tx, escaped("m.T"))),
  );

let test_escaping_path_nested_escapes =
  fully_consistent_typecheck(
    "An escaping path nested in a larger type escapes there too",
    {|fun (m : { type T; let x : T }) -> (m.x, 1)|},
    Some(arrow(s_tx, prod([escaped("m.T"), int()]))),
  );

let test_returning_parameter_is_generative =
  fully_consistent_typecheck(
    "Returning the module parameter yields the signature again",
    {|fun (m : { type T; let x : T }) -> m|},
    Some(arrow(s_tx, s_tx)),
  );

let test_signature_identity_function =
  fully_consistent_typecheck(
    "S -> S accepts the identity",
    {|type S = { type T; let x : T } in let f : S -> S = fun m -> m in 1|},
    Some(int()),
  );

let test_escaping_into_module_becomes_abstract =
  fully_consistent_typecheck(
    "A module defining a type as an escaping path exports it abstract",
    {|fun (m : { type T; let x : T }) -> { type V = m.T; let w = m.x }|},
    Some(arrow(s_tx, sig_([abs_("V"), val_("w", var("V"))]))),
  );

let test_module_typed_argument_application =
  fully_consistent_typecheck(
    "Applying a module-typed function to a module literal",
    {|let f = fun (m : { type T; let x : T; let show : T -> Int }) -> m.show(m.x) in f({ type T = Int; let x = 2; let show = fun t -> t * 10 })|},
    Some(int()),
  );

let test_generative_result_wellformed =
  fully_consistent_typecheck(
    "A generative function's result has usable abstract members",
    generative ++ {|let m = f() in let z : m.U = m.y in 1|},
    Some(int()),
  );

let test_generative_result_escapes =
  fully_consistent_typecheck(
    "A path rooted at a let binder escapes outside the let",
    generative ++ {|let m = f() in m.y|},
    Some(escaped("m.U")),
  );

let test_error_generative_distinct_calls =
  inconsistent_typecheck(
    "Two calls of a generative function have distinct abstract types",
    generative
    ++ {|let a = f() in let b = f() in let z : a.U = b.y in z|}
    |> parse_exp,
  );

let test_match_binder_path_inside_arm =
  subexp_type_test(
    "Inside a case arm a binder's member has the path type",
    generative ++ {|case f() | n => n.y end|},
    fun
    | Dot(_, {term: Label("y"), _}) => true
    | _ => false,
    path("n", "U"),
  );

let test_match_binder_path_escapes =
  fully_consistent_typecheck(
    "A path rooted at a case binder escapes outside the case",
    generative ++ {|case f() | n => n.y end|},
    Some(escaped("n.U")),
  );

let test_sealed_let_member_escapes =
  fully_consistent_typecheck(
    "A sealed module's member type escapes outside the module's let",
    sealed_m ++ {|M.x|},
    Some(escaped("M.T")),
  );

/* An escaped abstract type is still a type: it may be bound and passed
   where nothing concrete is required, and using it at a concrete type is an
   error that says the type escaped its module's scope. */
let boxed = {|type BOX = {type T; let x : T} in
module B : BOX = {type T = Int; let x = 1} in
let get = fun (m : BOX) -> m.x in
|};

let test_escaped_value_is_not_concrete =
  single_mark_test(
    "An escaped abstract type cannot be used where a concrete type is required",
    boxed ++ {|get(B) + 1|},
    fun
    | Language.Mark.EscapedType({path, side: Supplied}) =>
      String.equal(path, "m.T")
    | _ => false,
  );

let test_escaped_value_flows_into_unknown =
  fully_consistent_typecheck(
    "An escaped abstract type still fits an unannotated binding",
    boxed ++ {|let id = fun y -> y in let z : ? = get(B) in id(z)|},
    Some(unknown(SynSwitch)),
  );

/* Generativity: each application site escapes its own abstract type, so two
   calls yield types that do not join, while one call's value joins with
   itself. */
let test_escapes_are_generative_per_call =
  has_mark_test(
    "Two calls escape two different abstract types",
    boxed ++ {|if true then get(B) else get(B)|},
    fun
    | Language.Mark.NoMeet(_, _) => true
    | _ => false,
  );

let test_escape_joins_with_itself =
  fully_consistent_typecheck(
    "One call's escaped type joins with itself",
    boxed ++ {|let y = get(B) in if true then y else y|},
    Some(escaped("m.T")),
  );

/* A parameter annotated with an earlier component's member is closed the
   same way, so the caller's argument is checked against an escaped type
   rather than against nothing. */
let test_dependent_parameter_escapes =
  has_mark_test(
    "A parameter annotated with a sibling module parameter's member escapes",
    {|type SHOW = {type T; let show : T -> String} in
module ShowInt : SHOW = {type T = Int; let show = string_of_int} in
let dup = fun (m : SHOW, x : m.T) -> (x, x) in
dup(ShowInt, 3)|},
    fun
    | Language.Mark.EscapedType({path, side: Required}) =>
      String.equal(path, "m.T")
    | _ => false,
  );

/* Sibling members: a member typed by another member's abstract type
   projects through the module (`M.y : M.Inner.T`). */
let test_sibling_member_path_projects_through_module =
  fully_consistent_typecheck(
    "A member typed by a sibling's abstract type projects through the module",
    {|module M = { module Inner : { type T; let x : T } = { type T = Int; let x = 1 }; let y = Inner.x } in let z : M.Inner.T = M.y in 1|},
    Some(int()),
  );

let test_error_sibling_member_path_is_abstract =
  inconsistent_typecheck(
    "A member typed by a sibling's abstract type is not an Int",
    {|module M = { module Inner : { type T; let x : T } = { type T = Int; let x = 1 }; let y = Inner.x } in let z : Int = M.y in z|}
    |> parse_exp,
  );

/* A signature alias substituted away leaves `{ type T = Int }.T`, which
   still projects. */
let test_written_out_signature_projection =
  fully_consistent_typecheck(
    ~normalize=true,
    "A projection out of a written-out signature reduces",
    {|type S = { type T = Int } in let x : S.T = 1 in x|},
    Some(int()),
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

/* A module name is checked as the pattern it binds (`MPat.to_pat`). */
let test_invalid_module_name_is_a_bad_token =
  single_mark_test(
    "An invalid module name is marked as a bad token",
    {|module 1 = { let x = 1 } in 2|},
    fun
    | BadToken("1") => true
    | _ => false,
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
    {|module M : { let x : Int } = { let x = true } in M|} |> parse_exp,
  );

/* ===== QUALIFIED TYPE ACCESS TESTS ===== */
/* Use `x + 0` etc. to force the result to a concrete type, since
   the annotation M.T stores as ProdProjection in the info map. */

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
    {|module M = { type T = Int } in let x : M.U = 5 in x|} |> parse_exp,
  );

/* Signature alias type member */
let test_signature_literal_in_a_type_path =
  fully_consistent_typecheck(
    ~normalize=true,
    "A signature literal is a module path",
    {|let f = fun (x : { type T = Int }.T) -> x in f|},
    Some(arrow(int(), int())),
  );

let test_parenthesized_signature_literal_in_a_type_path =
  fully_consistent_typecheck(
    ~normalize=true,
    "A parenthesized signature literal is a module path",
    {|let y : ({ type T = Int }).T = 1 in y|},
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
             | InfoTyp({user_term, ty, ctx, _})
                 when
                   !
                     Language.Typ.fast_equal(
                       ty,
                       Language.Typ.close(ctx, user_term),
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
    {|type MS = { type T = Int; let x : T } in let y : MS.T = 3 in y + 0|},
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
          | InfoExp({user_term: {term: Atom(Int(m)), _}, _}) =>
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
    | Language.Mark.ModuleMemberNotFound({name: "x", members: ["f"]}) => true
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
            | InfoExp({user_term: {term: BinOp(_), _}, _}) => true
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
        ana: {term: Var(t), _},
        syn: {term: Atom(Int), _},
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
             | InfoTPat({user_term: {term: Var(x), _}, marks, message, _})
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
    | Language.Mark.TypFreePathRoot("B") => true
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
    | ExpectationMismatch({ana, syn}) =>
      switch (Language.Typ.term_of(ana), Language.Typ.term_of(syn)) {
      | (Atom(Bool), Atom(Int)) => true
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
        ana: {term: Atom(Int), _},
        syn:
          {
            term: ProdProjection({term: Var(m), _}, {term: Label("T"), _}),
            _,
          },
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
            user_term: {term: ProdProjection(_, {term: Label(l), _}), _},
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
      | Some(Some(Language.Message.TypOk(ModulePath({signature, _})))) =>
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
let f = fun (x : M.S.U) -> x + 1 in f(1)|},
    Some(int()),
  );

/* The middle of a path may also be a type member defined as a labeled
   tuple, or a member whose type is unknown. */
let test_path_continues_through_tuple_type_member =
  fully_consistent_typecheck(
    "A type member defined as a labeled tuple continues a path",
    {|module M = { type P = (x = Int) } in let y : M.P.x = 1 in y + 1|},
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
    {|let f = fun (m : { let x : Int; type x = { type U = Bool } }) -> fun (y : m.x.U) -> y && true in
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
    | Language.Mark.ModuleTypeMemberMismatch({name: "T", _}) => true
    | _ => false,
  );

let test_type_member_inconsistent_under_renamed_binder =
  single_mark_test(
    "Renamed type member binders do not excuse inconsistent alias bodies",
    {|type A = Bool in module M : {type T = poly a -> a -> A} = {type T = poly b -> b -> Int} in M|},
    fun
    | Language.Mark.ModuleTypeMemberMismatch({name: "T", _}) => true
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
    | Language.Mark.CompareFun({found: {members: ["f"], _}, _}) => true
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

let is_annotation: Language.Info.t => bool =
  fun
  | InfoPat({user_term: {term: Asc(_), _}, _}) => true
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
            | Language.Mark.ModuleTypeMemberMismatch({name: "T", _}) => true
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
        | InfoExp({user_term: {term: Var("b"), _}, _}) => true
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
let test_evaluated_member_keeps_its_type =
  Alcotest.test_case(
    "An evaluated binding's member has its value's type",
    `Quick,
    () => {
      module F = Language.IdTagged.FreshGrammar;
      let exp =
        F.Exp.module_([
          Language.Mod.fresh(ModVal("x", F.Exp.int(1))),
          F.Mod.mod_let(F.Pat.var("y"), F.Exp.var("x")),
        ]);
      Alcotest.check(
        Alcotest.option(testable_typ),
        "closed signature",
        Some(expected_typ(sig_([val_("x", int()), val_("y", int())]))),
        Language.Statics.Map.ty_of(Language.Exp.rep_id(exp), statics(exp)),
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

let test_evaluated_module_binding_recloses_earlier_members =
  Alcotest.test_case(
    "An evaluated module binding re-closes the members before it",
    `Quick,
    () => {
      module F = Language.IdTagged.FreshGrammar;
      let modval = (x, e) => Language.Mod.fresh(ModVal(x, e));
      let exp =
        F.Exp.module_([
          modval("P", parse_exp("{ type T = Int }")),
          modval("f", parse_exp("fun (y : P.T) -> y")),
          modval("P", parse_exp("{ type T = Bool }")),
          F.Mod.mod_let(F.Pat.var("z"), parse_exp("f(true)")),
        ]);
      Alcotest.(check(bool))(
        "f(true) is Bool against Int",
        true,
        switch (statics(exp) |> errors |> List.concat_map(~f=snd)) {
        | [m] => is_int_vs(Bool, m)
        | _ => false
        },
      );
    },
  );

/* The extra member `T` settles the module on its signature, so the body's
   own type is its syn type. */
let test_outer_alias_member_exported_expanded =
  Alcotest.test_case(
    "A member typed at an outer alias is exported expanded beside the body's own type of that name",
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
             | InfoExp({user_term: {term: Module(_), _}, syn_ty, _}) =>
               Some(syn_ty)
             | _ => None
             }
           );
      Alcotest.check(
        Alcotest.option(testable_typ),
        "body type",
        Some(expected_typ(sig_([type_("T", int()), val_("x", bool())]))),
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
  | SigLetNotAName => true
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
      | InfoSig({user_term, marks: [_, ..._], _})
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
        "the item mark and a missing member",
        true,
        List.exists(~f=not_a_name, marks)
        && List.exists(
             ~f=
               (m: Language.Mark.t) =>
                 switch (m) {
                 | ModuleMemberNotFound({name: "a", _}) => true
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

/* A path root is the newest type or value of its name, here a type newer
   than the module, so the path does not leave with the module. */
let test_path_through_newer_type_not_avoided =
  fully_consistent_typecheck(
    ~normalize=true,
    "A path through a type newer than a module of its name is the type's",
    {|module M = { type T = Bool; let x = true } in
type M = { type T = Int } in
let y : M.T = 1 in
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
          | InfoExp({user_term: {term: Dot(_), _}, _}) => true
          | _ => false,
        );
      List.iter(
        ~f=
          (info: Language.Info.exp) =>
            Alcotest.check(
              testable_typ,
              "the dot's type",
              prod_projection(var("M"), label("T")),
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
            term: ProdProjection({term: Var(m), _}, {term: Label("T"), _}),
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
    {|{ type y = x; module x = y; type z = x }|} |> parse_exp,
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
  | (Var(x), ProductExpected) =>
    String.equal(Language.TyVar.written(x), name)
  | _ => false
  };
let is_path_to = (label, info: Language.Info.typ) =>
  switch (info.user_term.term) {
  | ProdProjection(_, {term: Label(l), _}) => String.equal(l, label)
  | _ => false
  };
let is_path_label = (label, info: Language.Info.typ) =>
  switch (info.user_term.term, info.expects) {
  | (Label(l), ModuleMemberExpected(_) | LabelProjectionExpected(_)) =>
    String.equal(l, label)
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
      check("sub-module label", src, is_path_label("P"), "Module member");
      check("type member label", src, is_path_label("T"), "Module member");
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
      let tuple = {|type pt = (x = Int, y = Int) in let a : pt.x = 1 in a|};
      check("tuple alias root", tuple, is_root("pt"), "Type variable");
      check("tuple projection", tuple, is_path_to("x"), "Tuple projection");
      check("tuple label", tuple, is_path_label("x"), "Label");
    },
  );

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
      | Some(TypOk(ModulePath({signature, _}))) =>
        Alcotest.check(
          testable_typ,
          "M's signature",
          closed_sig_([type_("T", int())]),
          signature,
        )
      | _ => Alcotest.fail("M is not described as a module")
      };
      switch (message_at({|fun m -> let x : m.T = 1 in x|}, is_root("m"))) {
      | Some(TypOk(ModulePath({signature: {term: Unknown(_), _}, _}))) =>
        ()
      | _ => Alcotest.fail("m is not described as a possible module")
      };
      switch (
        message_at(
          {|type pt = (x = Int, y = Int) in let a : pt.x = 1 in a|},
          is_root("pt"),
        )
      ) {
      | Some(TypOk(TypeAlias(_, {term: Prod(_), _}))) => ()
      | _ => Alcotest.fail("pt is not described as an alias of a tuple")
      };
      switch (
        message_at(
          {|type MT = { type T = Int } in let a : MT.T = 1 in a|},
          is_root("MT"),
        )
      ) {
      | Some(TypOk(TypeAlias(_, {term: Sig(_), _}))) => ()
      | _ => Alcotest.fail("MT is not described as an alias of a signature")
      };
    },
  );

let test_unbound_path_root =
  single_mark_test(
    "An unbound path root is reported once, on the root",
    {|let x : N.T = 1 in x|},
    fun
    | Language.Mark.TypFreePathRoot("N") => true
    | _ => false,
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
            ModuleMemberMissing(SubModule, {name: "P", _}),
          ),
        ),
      ) =>
      ()
    | _ => Alcotest.fail("M.P is not described as a missing sub-module")
    }
  );

let test_sig_items_carry_their_members =
  Alcotest.test_case(
    "A signature item's info carries the member it declares, closed, naming an earlier type member by its leaf",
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
             | InfoSig({member: Some(TypeManifest(name, ty)), _}) =>
               Some(("type " ++ name, ty))
             | InfoSig({member: Some(Val(name, ty)), _}) =>
               Some(("let " ++ name, ty))
             | _ => None
             }
           )
        |> List.dedup_and_sort(~compare=((a, _), (b, _)) =>
             String.compare(a, b)
           );
      Alcotest.(check(list(pair(string, testable_typ))))(
        "members",
        [
          ("let x", Language.Typ.temp(TypeMember("T"))),
          ("type T", int()),
        ],
        members,
      );
    },
  );

/* A module's type item is resolved where it is written: the [S] in [T]
   names the second, renamed [S], so [N.T] is Bool, as [N.x] is. Reading
   the item as written would find the first [S] instead, Int. */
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

/* The [T] in [x]'s type names the signature's own member [type T = Bool],
   not an outer [T], so [m.x] is Bool. */
let test_sig_item_names_its_own_type_member =
  fully_consistent_typecheck(
    "A signature's item names its own type member, not an outer alias",
    {|type T = Int in
type T = String in
let f = fun (m : {type T = Bool; let x : T}) -> m.x in
let y : Bool = f(?) in
y|},
    Some(bool()),
  );

/* A module's name is bound as a value only, never as a type alias too, so
   it takes over no type of its name, and a type naming one module is not
   read against another. */

/* [x]'s [N] is the type variable, not the module [N] bound after it, so
   the ascription is a mismatch. It is marked twice: once on [x] and once on
   the copy lifted into the singleton labeled tuple (a known #2849 gap). */
let test_module_shadowing_tvar_keeps_variable_types =
  reports_errors(
    2,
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
      testable_issue,
      "marks",
      Marks([TypFreeTypeVariable("x")]),
      Marks(
        {|let y = 1 in type y = Int in type y = Bool in let x = y in (true : x)|}
        |> parse_exp
        |> statics
        |> errors
        |> List.concat_map(~f=snd),
      ),
    )
  );

/* [M]'s signature names the [T] in scope, Bool, where it is written, so
   [M] matches it. */
let test_module_sig_rechecked_unresolved =
  fully_consistent_typecheck(
    "A module's signature names the type in scope where it is written",
    {|type T = Int in type T = Bool in module M : { let x : T } = { let x = true } in !M.x|},
    Some(bool()),
  );

/* The signature's [T] is the outer one, Int, not the module's own [T],
   Bool, so [x] matches it, and the annotated binder seals the module's
   extra type item away. Were [T] captured, [x = 1] would not be a Bool. */
let test_sig_annotation_not_captured_by_module_item =
  fully_consistent_typecheck(
    "A signature annotation's type is not captured by the module's own type item",
    {|type T = Int in let m : { let x : T } = { type T = Bool; let x = 1 } in m.x + 1|},
    Some(int()),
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

/* ===== ABSTRACTION SAFETY ===== */

/* A manifest member defined by an abstract sibling is that sibling, read
   through the same path: `M.U` is `M.T`, abstract, not `?`. */
let alias_m = {|module M : { type T; type U = T; type V = U; type L = [U]; type P = (U, Int); let x : T; let get : T -> Int; let get_l : L -> Int; let get_p : P -> Int } = { type T = Int; type U = T; type V = U; type L = [U]; type P = (U, Int); let x = 1; let get = fun t -> t; let get_l = fun l -> 0; let get_p = fun p -> 0 } in |};

let test_error_manifest_alias_of_abstract_member =
  inconsistent_typecheck(
    "A manifest alias of an abstract member is as opaque as the member",
    alias_m ++ {|M.get((true : M.U))|} |> parse_exp,
  );

let test_error_manifest_alias_chain_of_abstract_member =
  inconsistent_typecheck(
    "A chain of manifest aliases of an abstract member stays opaque",
    alias_m ++ {|M.get((true : M.V))|} |> parse_exp,
  );

let test_error_manifest_alias_in_list_of_abstract_member =
  inconsistent_typecheck(
    "An abstract member under a list alias stays opaque",
    alias_m ++ {|M.get_l(([true] : M.L))|} |> parse_exp,
  );

let test_error_manifest_alias_in_tuple_of_abstract_member =
  inconsistent_typecheck(
    "An abstract member under a tuple alias stays opaque",
    alias_m ++ {|M.get_p(((true, 1) : M.P))|} |> parse_exp,
  );

let test_error_manifest_alias_of_abstract_member_is_not_int =
  inconsistent_typecheck(
    "A manifest alias of an abstract member is not its representation",
    alias_m ++ {|let y : M.U = M.x in y + 1|} |> parse_exp,
  );

let test_manifest_alias_of_abstract_member_is_member =
  fully_consistent_typecheck(
    "A manifest alias of an abstract member is the member",
    alias_m
    ++ {|let u : M.U = M.x in let v : M.V = u in M.get(v) + M.get_l([v]) + M.get_p((u, 1))|},
    Some(int()),
  );

let test_manifest_alias_of_abstract_parameter_member =
  fully_consistent_typecheck(
    "A manifest alias of an abstract parameter member is the member's path",
    {|fun (m : { type T; type U = T; let x : T }) -> let y : m.U = m.x in 1|},
    Some(
      arrow(
        sig_([abs_("T"), type_("U", var("T")), val_("x", var("T"))]),
        int(),
      ),
    ),
  );

let test_error_manifest_alias_through_sub_module =
  inconsistent_typecheck(
    "A manifest alias in a sub-module of an outer abstract member stays opaque",
    {|fun (m : { type T; module P : { type U = T; let x : U } }) -> (true : m.P.U)|}
    |> parse_exp,
  );

let test_manifest_alias_through_sub_module_is_member =
  fully_consistent_typecheck(
    "A sub-module's alias of an outer abstract member is the outer member",
    {|fun (m : { type T; let get : T -> Int; module P : { type U = T; let x : U } }) -> m.get(m.P.x)|},
    Some(
      arrow(
        sig_([
          abs_("T"),
          val_("get", arrow(var("T"), int())),
          mod_("P", sig_([type_("U", var("T")), val_("x", var("U"))])),
        ]),
        int(),
      ),
    ),
  );

/* A projection from a module expression that is no path: each abstract
   member it reaches is an escaped type of that projection, so it is not
   its representation, and two projections do not share it. */
let make_tx = {|let make = fun () -> ({ type T = Int; let x = 1; let get = fun t -> t } : { type T; let x : T; let get : T -> Int }) in |};

let test_error_non_path_sealed_projection_is_not_int =
  inconsistent_typecheck(
    "A sealed module's abstract member projected from an ascription is not Int",
    sealed_m ++ {|(M : { type T; let x : T }).x + 1|} |> parse_exp,
  );

let test_error_application_projection_is_not_int =
  inconsistent_typecheck(
    "A generative function's abstract member projected from a call is not Int",
    make_tx ++ {|make().x + 1|} |> parse_exp,
  );

let test_application_projection_escapes =
  fully_consistent_typecheck(
    "An abstract member projected from a call is an escaped type",
    make_tx ++ {|make().x|},
    Some(escaped("_.T")),
  );

let test_error_application_projections_are_distinct =
  inconsistent_typecheck(
    "Two projections from calls have distinct abstract types",
    make_tx ++ {|make().get(make().x)|} |> parse_exp,
  );

let test_error_non_path_projection_through_sibling =
  inconsistent_typecheck(
    "A non-path projection typed by a sibling's abstract member is not Int",
    {|module A = { module Inner : { type T; let v : T } = { type T = Int; let v = 1 }; let y = Inner.v } in
(A : { module Inner : { type T; let v : T }; let y : Inner.T }).y + 1|}
    |> parse_exp,
  );

let test_non_path_manifest_projection_is_definition =
  fully_consistent_typecheck(
    "A non-path projection of a manifest member is its definition",
    {|({ type T = Int; let x = 1 } : { type T = Int; let x : T }).x + 1|},
    Some(int()),
  );

/* Width coercion reads a path through a sibling (`Inner.T`) as the
   coerced module's own sibling: abstract there, it is opaque. */
let error_width_sibling = {|module A = { module Inner : { type T; let get : T -> Int } = { type T = Int; let get = fun t -> t }; let y = true; let extra = 0 } in
module B : { module Inner : { type T; let get : T -> Int }; let y : Inner.T } = A in
B.Inner.get(B.y)|};

let test_error_width_coercion_keeps_abstract_sibling =
  inconsistent_typecheck(
    "Width coercion does not forget a member's dependency on an abstract sibling",
    error_width_sibling |> parse_exp,
  );

let test_error_width_coercion_keeps_abstract_sibling_marked =
  has_mark_test(
    "Width coercion to a sibling's abstract type is a mismatch at the coercion",
    error_width_sibling,
    fun
    | Language.Mark.ExpectationMismatch(_)
    | Language.Mark.ModuleTypeMemberMismatch(_) => true
    | _ => false,
  );

let test_error_width_coercion_keeps_abstract_sibling_reordered =
  inconsistent_typecheck(
    "Width coercion keeps an abstract sibling whatever the module's member order",
    {|module A = { let extra = 0; module Inner : { type T; let get : T -> Int } = { type T = Int; let get = fun t -> t }; let y = true } in
module B : { module Inner : { type T; let get : T -> Int }; let y : Inner.T } = A in
B.Inner.get(B.y)|}
    |> parse_exp,
  );

let test_error_width_coercion_keeps_nested_abstract_sibling =
  inconsistent_typecheck(
    "Width coercion keeps an abstract sibling of a nested sub-module",
    {|module A = { module Outer = { module Inner : { type T; let get : T -> Int } = { type T = Int; let get = fun t -> t }; let y = true; let extra = 0 } } in
module B : { module Outer : { module Inner : { type T; let get : T -> Int }; let y : Inner.T } } = A in
B.Outer.Inner.get(B.Outer.y)|}
    |> parse_exp,
  );

let test_error_width_coercion_from_parameter_sibling =
  inconsistent_typecheck(
    "Width coercion of a parameter's member typed by its abstract sibling to a concrete type",
    {|fun (a : { module Inner : { type T }; let y : Inner.T; let extra : Int }) -> (a : { module Inner : { type T }; let y : Bool })|}
    |> parse_exp,
  );

let test_width_coercion_keeps_abstract_sibling_ok =
  fully_consistent_typecheck(
    "Width coercion accepts a member of its abstract sibling's type",
    {|module A = { module Inner : { type T; let x : T; let get : T -> Int } = { type T = Int; let x = 1; let get = fun t -> t }; let y = Inner.x; let extra = 0 } in
module B : { module Inner : { type T; let x : T; let get : T -> Int }; let y : Inner.T } = A in
B.Inner.get(B.y)|},
    Some(int()),
  );

let test_width_coercion_through_manifest_sibling_ok =
  fully_consistent_typecheck(
    "Width coercion sees through a sibling the module defines",
    {|module A = { module Inner = { type T = Int; let get = fun (t : Int) -> t }; let y = 1; let extra = 0 } in
module B : { module Inner : { type T; let get : T -> Int }; let y : Inner.T } = A in
B.Inner.get(B.y)|},
    Some(int()),
  );

let test_width_coercion_of_parameter_sibling_ok =
  fully_consistent_typecheck(
    "Width coercion of a parameter keeps its member typed by its sibling",
    {|fun (a : { module Inner : { type T; let get : T -> Int }; let y : Inner.T; let extra : Int }) -> let b = (a : { module Inner : { type T; let get : T -> Int }; let y : Inner.T }) in b.Inner.get(b.y)|},
    Some(
      arrow(
        sig_([
          mod_(
            "Inner",
            sig_([abs_("T"), val_("get", arrow(var("T"), int()))]),
          ),
          val_("y", prod_projection(var("Inner"), label("T"))),
          val_("extra", int()),
        ]),
        int(),
      ),
    ),
  );

/* Type application is generative as function application is: an abstract
   type escaping a type function's body is a new one at each
   instantiation, while one it captured from outside is kept. */
let make_poly = {|let make = typfun A -> (let m = ({ type T = Int; let x = 1; let get = fun t -> t } : { type T; let x : T; let get : T -> Int }) in (m.x, m.get)) in |};

let test_error_type_applications_are_generative =
  inconsistent_typecheck(
    "Two instantiations of a type function have distinct escaped types",
    make_poly
    ++ {|let (ax, aget) = make@<Int> in let (bx, bget) = make@<Bool> in bget(ax)|}
    |> parse_exp,
  );

let test_error_same_type_applications_are_generative =
  inconsistent_typecheck(
    "Two instantiations at the same type have distinct escaped types",
    make_poly
    ++ {|let (ax, aget) = make@<Int> in let (bx, bget) = make@<Int> in bget(ax)|}
    |> parse_exp,
  );

let test_type_application_joins_with_itself =
  fully_consistent_typecheck(
    "One instantiation's escaped type is its own",
    make_poly ++ {|let (ax, aget) = make@<Int> in aget(ax)|},
    Some(int()),
  );

let captured_escape = {|let (x, get) = (let m = ({ type T = Int; let x = 1; let get = fun t -> t } : { type T; let x : T; let get : T -> Int }) in (m.x, m.get)) in |};

let test_type_application_keeps_captured_escape =
  fully_consistent_typecheck(
    "A type function's captured escaped type is not renewed by instantiation",
    captured_escape ++ {|let k = typfun A -> x in get(k@<Int>)|},
    Some(int()),
  );

let test_application_keeps_captured_escape =
  fully_consistent_typecheck(
    "A function's captured escaped type is not renewed by a call",
    captured_escape ++ {|let k = fun () -> x in get(k())|},
    Some(int()),
  );

let test_error_application_result_still_generative =
  inconsistent_typecheck(
    "A function's own escaped type is still renewed by each call",
    {|let make = fun () -> (let m = ({ type T = Int; let x = 1; let get = fun t -> t } : { type T; let x : T; let get : T -> Int }) in (m.x, m.get)) in
let (ax, aget) = make() in let (bx, bget) = make() in bget(ax)|}
    |> parse_exp,
  );

/* A nested signature's own sibling shadows an enclosing one of its name:
   `Inner.T` in `N` is `N.Inner.T`. */
let nested_inner = {|{ module Inner : { type T = Int }; module N : { module Inner : { type T; let x : T }; let y : Inner.T } }|};

let test_error_nested_sibling_not_captured_by_enclosing =
  inconsistent_typecheck(
    "An enclosing module does not capture a nested sibling's path",
    "fun (m : " ++ nested_inner ++ ") -> m.N.y + 1" |> parse_exp,
  );

let test_nested_sibling_is_nested_member =
  fully_consistent_typecheck(
    "A nested sibling's path is the nested sibling's member",
    "fun (m : "
    ++ nested_inner
    ++ ") -> let z : m.N.Inner.T = m.N.y in let w : m.N.Inner.T = m.N.Inner.x in 1",
    Some(
      arrow(
        sig_([
          mod_("Inner", sig_([type_("T", int())])),
          mod_(
            "N",
            sig_([
              mod_("Inner", sig_([abs_("T"), val_("x", var("T"))])),
              val_("y", prod_projection(var("Inner"), label("T"))),
            ]),
          ),
        ]),
        int(),
      ),
    ),
  );

let test_error_nested_let_sibling_not_captured_by_enclosing =
  inconsistent_typecheck(
    "An enclosing module does not capture a nested let-bound sibling's path",
    {|fun (m : { let inner : { type T = Int }; module N : { let inner : { type T; let x : T }; let y : inner.T } }) -> m.N.y + 1|}
    |> parse_exp,
  );

let test_enclosing_sibling_seen_before_nested_shadow =
  fully_consistent_typecheck(
    "A nested member before its own sibling of the name sees the enclosing one",
    {|fun (m : { module Inner : { type T = Int }; module N : { let y : Inner.T; module Inner : { type T } } }) -> m.N.y + 1|},
    Some(
      arrow(
        sig_([
          mod_("Inner", sig_([type_("T", int())])),
          mod_(
            "N",
            sig_([
              val_("y", prod_projection(var("Inner"), label("T"))),
              mod_("Inner", sig_([abs_("T")])),
            ]),
          ),
        ]),
        int(),
      ),
    ),
  );

/* A deferred application's supplied arguments are coercion sites. */
let test_deferred_application_coerces_supplied_argument =
  fully_consistent_typecheck(
    "A deferred application seals a supplied module argument",
    {|let f = fun (m : { let x : Int }, y : Int) -> m.x + y in f({ let x = 1; let extra = true }, _)(2)|},
    Some(int()),
  );

let test_deferred_application_coerces_sealing_argument =
  fully_consistent_typecheck(
    "A deferred application seals a supplied module to an abstract signature",
    {|let f = fun (m : { type T; let x : T; let get : T -> Int }, y : Int) -> m.get(m.x) + y in f({ type T = Int; let x = 1; let get = fun t -> t; let extra = true }, _)(2)|},
    Some(int()),
  );

let test_deferred_application_result_is_sealed =
  fully_consistent_typecheck(
    "A deferred application's sealed argument has the parameter's signature",
    {|let f = fun (m : { let x : Int }, y : Int) -> m in f({ let x = 1; let extra = true }, _)(2)|},
    Some(sig_([val_("x", int())])),
  );

let test_error_deferred_application_sealed_member_inaccessible =
  inconsistent_typecheck(
    "A deferred application's sealed argument hides its extra member",
    {|let f = fun (m : { let x : Int }, y : Int) -> m in f({ let x = 1; let extra = true }, _)(2).extra|}
    |> parse_exp,
  );

let test_error_deferred_application_argument_mismatch =
  inconsistent_typecheck(
    "A deferred application's argument lacking a member is still a mismatch",
    {|let f = fun (m : { let x : Int }, y : Int) -> m.x + y in f({ let extra = true }, _)(2)|}
    |> parse_exp,
  );

/* Width coercion unrolls a recursive signature alias. */
let test_width_coercion_to_recursive_alias =
  fully_consistent_typecheck(
    "Width coercion to a recursive signature alias",
    {|type S = { let x : Int; let next : () -> S } in let g = fun (m : { let x : Int; let extra : Bool; let next : () -> S }) -> let s : S = m in s.x in 1|},
    Some(int()),
  );

let test_width_coercion_between_recursive_aliases =
  fully_consistent_typecheck(
    "Width coercion between recursive signature aliases",
    {|type S = { let x : Int; let next : S } in type F = { let x : Int; let extra : Bool; let next : F } in let g = fun (m : F) -> let s : S = m in s.x in 1|},
    Some(int()),
  );

let test_error_width_coercion_between_recursive_aliases =
  inconsistent_typecheck(
    "Width coercion between recursive aliases still checks each member",
    {|type S = { let x : Int; let next : S } in type F = { let x : Bool; let extra : Bool; let next : F } in let g = fun (m : F) -> let s : S = m in s.x in 1|}
    |> parse_exp,
  );

let test_error_width_coercion_between_recursive_aliases_deep =
  inconsistent_typecheck(
    "Width coercion between recursive aliases checks members past an unrolling",
    {|type S = { let x : Int; let next : S } in type F = { let x : Int; let extra : Bool; let next : { let x : Bool; let next : F } } in let g = fun (m : F) -> let s : S = m in s.x in 1|}
    |> parse_exp,
  );

let test_error_width_coercion_to_recursive_alias_missing_member =
  inconsistent_typecheck(
    "Width coercion to a recursive alias needs every member",
    {|type S = { let x : Int; let next : () -> S } in let g = fun (m : { let extra : Bool; let next : () -> S }) -> let s : S = m in s.x in 1|}
    |> parse_exp,
  );

let test_error_coercion_to_non_contractive_alias =
  inconsistent_typecheck(
    "Coercion to a non-contractive alias terminates and fails",
    {|type S = S in let g = fun (m : { let x : Int }) -> let s : S = m in 1 in 1|}
    |> parse_exp,
  );

/* An abstract type member named as a value is a type member, as a manifest
   one is. */
let test_abstract_type_member_as_value_mark =
  single_mark_test(
    "An abstract type member of a sub-module projected as a value is a type member",
    {|fun (m : { module P : { type T; let x : T } }) -> m.P.T|},
    fun
    | Language.Mark.ModuleMemberIsType("T") => true
    | _ => false,
  );

let test_abstract_type_member_of_non_path_as_value_mark =
  single_mark_test(
    "An abstract type member of a non-path projected as a value is a type member",
    {|({ type T = Int; let x = 1 } : { type T; let x : T }).T|},
    fun
    | Language.Mark.ModuleMemberIsType("T") => true
    | _ => false,
  );

let test_manifest_type_member_as_value_mark =
  single_mark_test(
    "A manifest type member projected as a value is a type member",
    {|fun (m : { type T = Int; let x : T }) -> m.T|},
    fun
    | Language.Mark.ModuleMemberIsType("T") => true
    | _ => false,
  );

let test_error_missing_member_still_not_found =
  has_mark_test(
    "A member that is neither a value nor a type is still not found",
    {|fun (m : { type T; let x : T }) -> m.U|},
    fun
    | Language.Mark.ModuleMemberNotFound({name: "U", _}) => true
    | _ => false,
  );

let tests = (
  "Statics.Modules",
  [
    /* Well-typed tests */
    test_empty_module,
    test_single_binding,
    test_multiple_bindings,
    test_shadowing,
    test_type_alias,
    test_bare_expression,
    test_module_access,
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
    test_tuple_label_at_element_type,
    test_type_member_as_value_dot_message,
    test_submodule_not_found_mark,
    test_value_used_as_module_path_mark,
    test_value_shadowing_tuple_alias_roots_path,
    test_value_shadowing_tuple_alias_hides_its_labels,
    test_unknown_typed_root_is_not_an_error,
    test_path_root_goes_to_its_module,
    test_member_path_of_shadowing_parameter,
    /* Hole binders */
    test_holes_assume_missing_members,
    test_signature_hole_declares_extra_members,
    test_signature_hole_member_is_unknown,
    test_signature_hole_type_member_in_path,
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
    test_label_mismatch_hole,
    /* Sealing at coercion sites */
    test_width_empty_sig,
    test_width_extra_member,
    test_width_narrower_sig,
    test_width_extra_type_member,
    test_sealed_member_inaccessible,
    test_width_in_asc,
    test_width_in_module_keyword,
    test_width_function_argument_literal,
    test_width_function_argument_variable,
    test_width_bound_variable,
    test_width_hole_member,
    test_width_depth,
    test_error_width_no_contravariance,
    test_error_width_covariant_domain,
    test_error_width_not_in_if,
    test_error_width_not_in_if_annotated,
    test_if_identical_sigs,
    test_width_not_for_tuples,
    test_width_interface_function,
    test_width_hides_helper,
    test_error_width_hidden_helper,
    test_width_nested_member_wider,
    test_width_if_branch_ascribed,
    /* Non-sites */
    test_error_sealing_not_in_list,
    test_sealing_in_list_ascribed,
    test_error_sealing_module_literal_in_list,
    test_sealing_tuple_argument,
    test_sealing_tuple_literal_annotated,
    test_sealing_labeled_tuple_component,
    test_sealing_tuple_variable,
    test_error_sealing_not_in_case_pattern,
    test_sealing_scrutinee_ascribed,
    test_sealing_function_body,
    test_sealing_through_parens,
    test_error_sealing_not_through_let_body,
    test_error_sealing_not_in_if_branches,
    test_sealing_constructor_argument,
    test_error_sealing_not_through_sum_variable,
    test_hole_named_member_matches_any,
    /* Abstract type members */
    test_abstract_member_wellformed,
    test_sealed_module_type,
    test_sealed_module_leaves_scope_abstract,
    test_sealed_member_has_path_type,
    test_error_sealed_representation_hidden,
    test_abstract_member_used_through_interface,
    test_abstract_path_annotation,
    test_error_distinct_sealings,
    test_error_same_sig_alias_distinct_instances,
    test_module_alias_shares_abstract_type,
    test_variable_alias_shares_abstract_type,
    test_error_abstract_member_is_not_outer_alias,
    test_member_of_shadowing_module_parameter,
    test_member_of_shadowing_sealed_module,
    test_sealed_body_member_named_like_outer_alias,
    test_sealed_member_named_like_outer_alias_stays_abstract,
    test_manifest_member_stays_transparent,
    test_unsealed_module_stays_transparent,
    test_error_sealed_alias_of_abstract_member_stays_abstract,
    test_let_alias_of_module_variable_shares_abstract_type,
    test_module_variable_fits_its_strengthened_signature,
    test_missing_type_member_mark,
    test_missing_type_member_only_error,
    test_missing_sibling_module_only_error,
    test_sig_member_path_through_sibling_module,
    test_sig_member_path_through_sibling_value,
    test_module_matches_sibling_path_member,
    test_error_type_member_kind_mismatch,
    test_error_forward_reference_in_sig,
    test_sealing_through_abstract_path,
    test_abstract_member_checked_at_definition,
    test_non_path_projection_escapes,
    test_error_manifest_alias_of_abstract_member,
    test_error_manifest_alias_chain_of_abstract_member,
    test_error_manifest_alias_in_list_of_abstract_member,
    test_error_manifest_alias_in_tuple_of_abstract_member,
    test_error_manifest_alias_of_abstract_member_is_not_int,
    test_manifest_alias_of_abstract_member_is_member,
    test_manifest_alias_of_abstract_parameter_member,
    test_error_manifest_alias_through_sub_module,
    test_manifest_alias_through_sub_module_is_member,
    test_error_non_path_sealed_projection_is_not_int,
    test_error_application_projection_is_not_int,
    test_application_projection_escapes,
    test_error_application_projections_are_distinct,
    test_error_non_path_projection_through_sibling,
    test_non_path_manifest_projection_is_definition,
    test_error_width_coercion_keeps_abstract_sibling,
    test_error_width_coercion_keeps_abstract_sibling_marked,
    test_error_width_coercion_keeps_abstract_sibling_reordered,
    test_error_width_coercion_keeps_nested_abstract_sibling,
    test_error_width_coercion_from_parameter_sibling,
    test_width_coercion_keeps_abstract_sibling_ok,
    test_width_coercion_through_manifest_sibling_ok,
    test_width_coercion_of_parameter_sibling_ok,
    test_error_type_applications_are_generative,
    test_error_same_type_applications_are_generative,
    test_type_application_joins_with_itself,
    test_type_application_keeps_captured_escape,
    test_application_keeps_captured_escape,
    test_error_application_result_still_generative,
    test_error_nested_sibling_not_captured_by_enclosing,
    test_nested_sibling_is_nested_member,
    test_error_nested_let_sibling_not_captured_by_enclosing,
    test_enclosing_sibling_seen_before_nested_shadow,
    test_deferred_application_coerces_supplied_argument,
    test_deferred_application_coerces_sealing_argument,
    test_deferred_application_result_is_sealed,
    test_error_deferred_application_sealed_member_inaccessible,
    test_error_deferred_application_argument_mismatch,
    test_width_coercion_to_recursive_alias,
    test_width_coercion_between_recursive_aliases,
    test_error_width_coercion_between_recursive_aliases,
    test_error_width_coercion_between_recursive_aliases_deep,
    test_error_width_coercion_to_recursive_alias_missing_member,
    test_error_coercion_to_non_contractive_alias,
    test_abstract_type_member_as_value_mark,
    test_abstract_type_member_of_non_path_as_value_mark,
    test_manifest_type_member_as_value_mark,
    test_error_missing_member_still_not_found,
    test_match_on_abstract_member,
    test_match_on_abstract_list,
    test_error_abstract_member_through_alias,
    test_error_abstract_member_through_alias_of_module_value,
    test_manifest_member_through_alias_ok,
    test_abstract_member_through_module_of_alias_ok,
    test_error_missing_member_through_alias,
    test_error_unknown_member_on_sealed,
    /* Module-typed functions */
    test_module_typed_parameter_interface,
    test_parameter_member_has_path_type_inside,
    test_escaping_member_type_escapes,
    test_escaping_path_nested_escapes,
    test_returning_parameter_is_generative,
    test_signature_identity_function,
    test_escaping_into_module_becomes_abstract,
    test_module_typed_argument_application,
    test_generative_result_wellformed,
    test_generative_result_escapes,
    test_error_generative_distinct_calls,
    test_match_binder_path_inside_arm,
    test_match_binder_path_escapes,
    test_sealed_let_member_escapes,
    test_escaped_value_is_not_concrete,
    test_escaped_value_flows_into_unknown,
    test_escapes_are_generative_per_call,
    test_escape_joins_with_itself,
    test_dependent_parameter_escapes,
    test_sibling_member_path_projects_through_module,
    test_error_sibling_member_path_is_abstract,
    test_written_out_signature_projection,
    /* Module keyword tests */
    test_module_keyword_lowercase,
    test_module_keyword_capitalized,
    test_module_keyword_in_mod,
    test_module_keyword_returns_module,
    test_capitalized_dot_access,
    test_module_shadowing_a_constructor,
    test_invalid_module_name_is_a_bad_token,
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
    test_rec_signature_binder_is_closed,
    test_annotated_member_checked_against_signature,
    test_annotated_member_checked_alongside_type_member,
    test_unannotated_component_keeps_definition_type,
    test_evaluated_member_keeps_its_type,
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
    test_evaluated_module_binding_recloses_earlier_members,
    test_outer_alias_member_exported_expanded,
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
    test_module_shadowing_tvar_keeps_variable_types,
    test_ascription_under_shadowing_module_keeps_expected_type,
    test_nested_module_type_keeps_enclosing_item,
    test_module_recursive_type_keeps_earlier_item,
    test_let_of_variable_is_not_a_type_alias,
    test_let_of_variable_aliases_shadowed_type,
    test_module_sig_rechecked_unresolved,
    test_sig_annotation_not_captured_by_module_item,
    test_module_items_sharing_an_id,
  ],
);
