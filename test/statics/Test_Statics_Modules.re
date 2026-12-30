open Test_Statics_Prelude;
open FTemp;
open Typ;

/* As in Test_Statics_Prelude, but read at once: the tests are of types, and
   have many programs. */
let parse_exp = AtOnce.exp;

/* ===== WELL-TYPED MODULE TESTS ===== */

/* Test empty module */
let test_empty_module =
  fully_consistent_typecheck("Empty module", {|{}|}, Some(prod([])));

/* Test single binding module */
let test_single_binding =
  fully_consistent_typecheck(
    "Single let binding",
    {|{ let x = 1 }|},
    Some(prod_entries([labeled("x", int())])),
  );

/* Test multiple bindings */
let test_multiple_bindings =
  fully_consistent_typecheck(
    "Multiple let bindings",
    {|{ let x = 1; let y = "hello" }|},
    Some(prod_entries([labeled("x", int()), labeled("y", string())])),
  );

/* Test shadowing - only last binding should be exported */
let test_shadowing =
  fully_consistent_typecheck(
    "Shadowed binding exports last value",
    {|{ let x = 1; let x = "hello" }|},
    Some(prod_entries([labeled("x", string())])),
  );

/* The exported tuple reads each name once, from its last binding.
   Even in a duplicate pattern the value comes from the last occurrence. */
let last_bindings = {
  /* Draw each item with the type of every binding, including occurrences
     of the same name with different types. */
  let integer = int();
  let boolean = bool();
  let arg = unknown(Internal);
  let fn = arrow(arg, integer);
  let nested = prod_entries([labeled("a", integer)]);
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
        prod_entries(
          List.map(expected, ~f=((name, ty)) => labeled(name, ty)),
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

let repeated_binding =
  Alcotest.test_case(
    "a repeated member reports at the first name but reads the last value",
    `Quick,
    () => {
      let src = "{ let (x: Int, x: Bool) = (1, true) }";
      let exp = parse_exp(src);
      let m = statics(exp);
      Alcotest.check(
        Alcotest.option(testable_typ),
        "exported type",
        Some(prod_entries([labeled("x", bool())])),
        type_of(~static_map=m, exp),
      );
      Alcotest.check(
        Alcotest.list(testable_issue),
        "both names marked",
        List.init(2, ~f=_ => Marks([DuplicateVar("x", unknown(Internal))])),
        List.map(errors(m), ~f=((_, ms)) => Marks(ms)),
      );
      let exports =
        switch (exp.term) {
        | Module(items) => Language.ModuleHelpers.value_exports(items)
        /* This check needs the written module items. */
        | _ => Alcotest.fail(src)
        };
      switch (exports) {
      | [{ name_pat, _ }] =>
        let id = Language.Pat.rep_id(name_pat);
        let info = Option.value_exn(Language.Statics.Map.lookup_pat(id, m));
        Alcotest.check(testable_typ, "first name", int(), info.ty);
      | []
      | [_, _, ..._] => Alcotest.fail(src)
      };
      let projection = parse_exp("module M = " ++ src ++ " in M.x");
      Alcotest.check(
        Test_Evaluator_Prelude.dhexp_typ,
        src,
        parse_exp("true"),
        Test_Evaluator_Prelude.(evaluate(elaborate(projection))),
      );
    },
  );

/* Test type alias in module */
let test_type_alias =
  fully_consistent_typecheck(
    "Type alias in module",
    {|{ type T = Int; let x = 1 : T }|},
    Some(prod_entries([labeled("x", int())])),
  );

/* Test bare expression in module */
let test_bare_expression =
  fully_consistent_typecheck(
    "Bare expression in module",
    {|{ 1 + 1; let x = 2 }|},
    Some(prod_entries([labeled("x", int())])),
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
    Some(prod_entries([labeled("y", int())])),
  );

/* Test module with two bindings in let */
let test_module_two_bindings_in_let =
  fully_consistent_typecheck(
    "Module with two bindings as let def",
    {|let m = { let x = 1; let y = 2 } in m|},
    Some(prod_entries([labeled("x", int()), labeled("y", int())])),
  );

/* Diagnostic: test the expanded form directly */
let test_expansion_directly =
  fully_consistent_typecheck(
    "Expanded module form directly",
    {|let y = 1 in (y=y)|},
    Some(prod_entries([labeled("y", int())])),
  );

/* Diagnostic: expanded form nested in let */
let test_expansion_in_let =
  fully_consistent_typecheck(
    "Expanded form in let",
    {|let m = (let y = 1 in (y=y)) in m|},
    Some(prod_entries([labeled("y", int())])),
  );

/* Test nested module */
let test_nested_module =
  fully_consistent_typecheck(
    "Nested modules",
    {|{ let m = { let y = 1 } }|},
    Some(
      prod_entries([labeled("m", prod_entries([labeled("y", int())]))]),
    ),
  );

/* Test module with complex expression */
let test_module_complex_expression =
  fully_consistent_typecheck(
    "Module with complex expression",
    {|{ let f = fun x : Int -> x + 1; let result = f(10) }|},
    Some(
      prod_entries([
        labeled("f", arrow(int(), int())),
        labeled("result", int()),
      ]),
    ),
  );

/* Test module used as labeled tuple */
let test_module_as_labeled_tuple =
  fully_consistent_typecheck(
    "Module as labeled tuple",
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
    Some(prod_entries([labeled("flag", bool())])),
  );

/* Test module with float binding */
let test_module_float =
  fully_consistent_typecheck(
    "Module with float binding",
    {|{ let pi = 3.14 }|},
    Some(prod_entries([labeled("pi", float())])),
  );

/* Test module with list binding */
let test_module_list =
  fully_consistent_typecheck(
    "Module with list binding",
    {|{ let xs = [1, 2, 3] }|},
    Some(prod_entries([labeled("xs", list(int()))])),
  );

/* Test module with tuple binding */
let test_module_tuple =
  fully_consistent_typecheck(
    "Module with tuple binding",
    {|{ let pair = (1, true) }|},
    Some(prod_entries([labeled("pair", prod([int(), bool()]))])),
  );

/* Test sequential binding reference */
let test_sequential_binding_ref =
  fully_consistent_typecheck(
    "Later bindings can reference earlier ones",
    {|{ let x = 1; let y = x + 1 }|},
    Some(prod_entries([labeled("x", int()), labeled("y", int())])),
  );

/* Test module with annotation (Prod type) */
let test_module_with_prod_annotation =
  fully_consistent_typecheck(
    "Module with labeled tuple annotation",
    {|let m : (x=Int) = { let x = 1 } in m|},
    Some(prod_entries([labeled("x", int())])),
  );

/* Test module with multi-field Prod annotation */
let test_module_with_multi_prod_annotation =
  fully_consistent_typecheck(
    "Module with multi-field labeled tuple annotation",
    {|let m : (x=Int, y=Bool) = { let x = 1; let y = true } in m|},
    Some(prod_entries([labeled("x", int()), labeled("y", bool())])),
  );

/* ===== SIGNATURE ANNOTATION TESTS (well-typed) ===== */

/* Sec 12: Empty module with matching empty sig annotation */
let test_empty_sig_annotation =
  fully_consistent_typecheck(
    "Empty module with empty sig annotation",
    {|let s1 : {} = {} in s1|},
    Some(prod([])),
  );

/* Sec 13: Module with matching sig annotation */
let test_matching_sig_annotation =
  fully_consistent_typecheck(
    "Module with matching sig annotation",
    {|let s1 : { let x : Int } = { let x = 42 } in s1|},
    Some(prod_entries([labeled("x", int())])),
  );

/* Sec 13b: Multi-member matching sig annotation */
let test_matching_sig_multi =
  fully_consistent_typecheck(
    "Module with multi-member matching sig annotation",
    {|let m : { let x : Int; let y : Bool } = { let x = 1; let y = true } in m|},
    Some(prod_entries([labeled("x", int()), labeled("y", bool())])),
  );

/* Sec 13c: A signature as a type argument stands for what it does as an
   annotation, so a module ascribed it is an argument of that type */
let test_sig_type_argument =
  fully_consistent_typecheck(
    "Signature as a type argument matches it as an annotation",
    {|let f = typfun A -> fun x : A -> x in
let m : { let y : Int } = { let y = 1 } in
f@<{ let y : Int }>(m)|},
    Some(prod_entries([labeled("y", int())])),
  );

/* ===== TYPE ERROR TESTS ===== */

/* Type mismatch: annotation says Int, module provides String */
let test_error_type_mismatch =
  inconsistent_typecheck(
    "Type mismatch in module annotation",
    {|let m : (x=Int) = { let x = "hello" } in m|},
  );

/* Type mismatch with multiple bindings */
let test_error_type_mismatch_multi =
  inconsistent_typecheck(
    "Type mismatch in one of multiple bindings",
    {|let m : (x=Int, y=Bool) = { let x = 1; let y = "oops" } in m|},
  );

/* Sec 14: Module member type doesn't match sig annotation */
let test_error_sig_type_mismatch =
  inconsistent_typecheck(
    "Module member type mismatch with sig annotation",
    {|let annotated : { let x : Int } = { let x = true } in annotated|},
  );

/* Sec 15: Module with matching and non-matching members */
let test_error_sig_partial_mismatch =
  inconsistent_typecheck(
    "Sig annotation with one matching and one mismatched member",
    {|let annotated : { let x : Int; let y : Bool } = { let x = 1; let y = 2 } in annotated|},
  );

/* Sec 16: Module missing members (sig wider than module) */
let test_error_sig_too_wide =
  inconsistent_typecheck(
    "Module missing members required by sig",
    {|let annotated : { let x : Int; let y : Bool; let z : String } = { let x = 1; let y = true } in annotated|},
  );

/* Sec 17: Singleton module missing a member (sig wider) */
let test_error_sig_too_wide_singleton =
  inconsistent_typecheck(
    "Singleton module missing member required by sig",
    {|let annotated : { let x : Int; let y : Bool } = { let x = 1 } in annotated|},
  );

/* Sec 18: Empty module missing all members */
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

/* ===== LIMITATIONS: Module/Tuple equivalence =====
   Currently modules are a sugar for labeled tuples. These tests document
   behaviors that are expected to change when full module types (Sig) are
   implemented. See plans/modules.md Phase 2.1. */

/* Sec 20: Module and tuple types are interchangeable (limitation) */
let test_limitation_sig_tuple_compat_mt =
  fully_consistent_typecheck(
    "Limitation: sig annotation accepts labeled tuple value",
    {|let mt : { let x : Int } = (x=1) in mt|},
    Some(prod_entries([labeled("x", int())])),
  );

let test_limitation_sig_tuple_compat_tm =
  fully_consistent_typecheck(
    "Limitation: prod annotation accepts module value",
    {|let tm : (x=Int) = { let x = 1 } in tm|},
    Some(prod_entries([labeled("x", int())])),
  );

/* Sec 21: Cross-type errors work regardless of module/tuple mix */
let test_limitation_cross_error_mt =
  inconsistent_typecheck(
    "Limitation: sig annotation catches tuple type error",
    {|let mt : { let x : Int } = (x=true) in mt|},
  );

let test_limitation_cross_error_tm =
  inconsistent_typecheck(
    "Limitation: prod annotation catches module type error",
    {|let tm : (x=Int) = { let x = true } in tm|},
  );

/* Sec 22-24: Precise width matching required (limitation).
   With full modules, extra members should be allowed (open meet).
   Currently, width mismatches are errors because modules desugar to Prods. */
let test_limitation_extra_member =
  inconsistent_typecheck(
    "Limitation: extra module member errors (should pass with full modules)",
    {|let annotated : {} = { let x = 1 } in annotated|},
  );

let test_limitation_extra_member_multi =
  inconsistent_typecheck(
    "Limitation: extra member in multi-member module errors",
    {|let annotated : { let x : Int } = { let x = 1; let y = 2 } in annotated|},
  );

let test_limitation_sig_too_narrow =
  inconsistent_typecheck(
    "Limitation: sig narrower than module errors",
    {|let annotated : { let x : Int; let y : Bool } = { let x = 1; let y = true; let z = "hello" } in annotated|},
  );

/* Sec 26: The module is not taken for the value of `x` */
let test_label_mismatch_hole =
  inconsistent_typecheck(
    "Label mismatch with hole type",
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
      prod_entries([
        labeled("Inner", prod_entries([labeled("z", int())])),
        labeled("r", int()),
      ]),
    ),
  );

/* Test module keyword returning the module itself */
let test_module_keyword_returns_module =
  fully_consistent_typecheck(
    "Module keyword returns module value",
    {|module M = { let a = 1; let b = true } in M|},
    Some(prod_entries([labeled("a", int()), labeled("b", bool())])),
  );

/* Test capitalized name in dot position (chained access) */
let test_capitalized_dot_access =
  fully_consistent_typecheck(
    "Capitalized name in dot position",
    {|module Outer = { module Inner = { let x = 10 } } in Outer.Inner.x|},
    Some(int()),
  );

/* Test module keyword with prod annotation */
let test_module_keyword_prod_annotation =
  fully_consistent_typecheck(
    "Module keyword with prod annotation",
    {|module M : (x=Int) = { let x = 1 } in M.x|},
    Some(int()),
  );

/* Test module keyword with sig annotation */
let test_module_keyword_sig_annotation =
  fully_consistent_typecheck(
    "Module keyword with sig annotation",
    {|module M : { let x : Int } = { let x = 42 } in M.x|},
    Some(int()),
  );

/* Test module keyword with multi-field annotation */
let test_module_keyword_multi_annotation =
  fully_consistent_typecheck(
    "Module keyword with multi-field annotation",
    {|module M : (x=Int, y=Bool) = { let x = 1; let y = true } in M|},
    Some(prod_entries([labeled("x", int()), labeled("y", bool())])),
  );

/* Test module keyword annotation type mismatch */
let test_error_module_keyword_annotation_mismatch =
  inconsistent_typecheck(
    "Module keyword annotation type mismatch",
    {|module M : (x=Int) = { let x = "hello" } in M|},
  );

/* Test module keyword sig annotation mismatch */
let test_error_module_keyword_sig_mismatch =
  inconsistent_typecheck(
    "Module keyword sig annotation mismatch",
    {|module M : { let x : Int } = { let x = true } in M|},
  );

/* ===== QUALIFIED TYPE ACCESS TESTS (Phase 1) ===== */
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

/* Type shadowing in module (last wins) — has ShadowsType diagnostic */
let test_qualified_type_shadowing =
  fully_consistent_typecheck(
    "Qualified type access: type used after non-shadowed definition",
    {|module M = { type T = Int; let x : T = 1 } in let y : M.T = 2 in y + 0|},
    Some(int()),
  );

/* Unknown type member (error) */
let test_error_qualified_type_unknown =
  inconsistent_typecheck(
    "Qualified type access: unknown member M.U",
    {|module M = { type T = Int } in let x : M.U = 5 in x|},
  );

/* ===== QUALIFIED TYPE ACCESS: ALIASING TESTS (Phase 1b) ===== */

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

/* Alias loops through a module name crashed statics before aliases
   resolved lexically (found by #2431's generators, listed on #2686). */
let test_alias_loop_through_module_name =
  inconsistent_typecheck(
    "An alias loop through a module name reports the unbound name",
    {|{ type y = x; module x = y; type z = x }|},
  );

/* Only termination is pinned: the module [m] shadows the type variable
   [m] that its own [t] names, so [m.t] is captured and the mismatch with
   [1] is missed. That is the known gap "a module shadowing an abstract
   type variable" (#2732); with the module named [n] it is reported. */
let test_module_shadowing_tvar_terminates =
  Alcotest.test_case(
    "A module shadowing the type variable its member names terminates",
    `Quick,
    () =>
    ignore(
      statics(
        parse_exp(
          {|typfun m -> let m = { type t = m; let v = 1 } in (1 : m.t)|},
        ),
      ),
    )
  );

/* A module's type item is resolved where it is written: the [S] in [T]
   names the second, renamed [S], so [N.T] is Bool, as [N.x] is. Reading
   the item as written would find the first [S] instead, Int: a false
   error. */
let test_module_type_item_names_renamed_alias =
  reports_errors(
    0,
    "A module's type item names the renamed alias in scope where it is written",
    {|type S = Int in
type S = Bool in
module N = { type T = S; let x : T = true } in
let y : N.T = N.x in
y|},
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

/* The [T] in [x]'s type names the member [type T = Bool], not the first
   outer [T], Int, nor the second, String. */
let test_sig_item_names_its_own_type_member =
  reports_errors(
    0,
    "A signature's item names its own type member, not an outer alias",
    {|type T = Int in
type T = String in
let f = fun (m : {type T = Bool; let x : T}) -> m.x in
let y : Bool = f({type T = Bool; let x = true}) in
y|},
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

/* A member may name one above it, take parameters, or be recursive; the last of
   two of one name is the one that the items below it name. */
let test_sig_type_members_by_definition =
  Alcotest.test_case(
    "A signature's type members are read as in a program", `Quick, () =>
    List.iter(
      [
        ("{type T = Bool; type U = [T]; let x : U}", "[Bool]"),
        ("{type P(a, b) = (b, a); let x : P(Bool, Int)}", "(Int, Bool)"),
        ("{type L = + Nil + Cons(L); let x : L}", "rec L -> + Nil + Cons(L)"),
        ("{type T = Int; let y : T; type T = Bool; let x : T}", "Bool"),
        ("{let n : {type T = Bool; let x : T}; let x : Int}", "Int"),
      ],
      ~f=((signature, field)) => {
      Alcotest.check(
        testable_typ,
        signature,
        parse_typ(field),
        {
          let normalize = Language.Typ.normalize(Language.Ctx.empty);
          normalize(
            prod_projection(
              normalize(parse_typ(signature)),
              Language.IdTagged.FreshGrammar.Label.label("x"),
            ),
          );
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
    Some(prod_entries([labeled("x", int())])),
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
        let read = item =>
          Language.Typ.normalize(
            Language.Ctx.empty,
            parse_typ("{ " ++ item ++ "; let y : Int }"),
          );
        Alcotest.check(testable_typ, module_, read(let_), read(module_));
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
  module N = { let x = true; let y = "" }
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
    {|let f : poly a -> { type F(b) = (a, b); type a = Bool; type G(b) = F(b); let x : G(String) } = typfun a -> { let x = (true, "hi") } in (f@<Int>).x|},
  );

let test_sig_shadowing_does_not_capture_outer_sig_member =
  fully_consistent_typecheck(
    "A signature's type member does not capture one of the signature around it that an earlier member names",
    {|let m : { type T = Int; let n : { type A = T; type T = Bool; type C = A; let x : C } } = { let n = { let x = 1 } } in m.n.x + 1|},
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
    {|let m : { type T = { let x : T }; let a : T } = { let a = { let x = 42 } } in m.a.x|},
  );

let test_name_twice_in_pattern =
  reports_errors(
    2,
    "A name bound twice by one pattern is an error at each, and nowhere else",
    {|let m = { let (x, x) = (1, 2); let y = 1 } in m.y|},
  );

/* Modules still capture type names in the ways below (known gaps, #2732):
   a module's name is bound as a type alias as well as a value, and that
   alias is not renamed when it shadows. Modules-ii part 1 (#2493) binds a
   module as a value only and fixes them. Each count is what part 1
   reports. */

/* [x]'s [N] is the type variable, but the module [N] takes its name, so
   [x] reads as the module's type and the ascription checks. */
let test_module_shadowing_tvar_keeps_variable_types =
  skip_known_bug(
    ~fixed_errors=3,
    "A module shadowing an abstract type variable leaves the types of earlier variables",
    {|typfun N -> fun (x : N) -> module N = { type U = Int } in (x : (U = Int))|},
  );

/* The expected [B.T] names the outer [B], Int, but is read against the
   inner one, Bool, so [true] checks. Part 1 also reports the inner [B.T]
   leaving its module's scope. */
let test_module_shadowing_module_keeps_expected_type =
  skip_known_bug(
    ~fixed_errors=4,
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
  reports_errors(
    0,
    "A nested module's type naming an item of its enclosing module is not captured by a later alias",
    {|module M = { type B = Int; module P = { type A = B } } in
type B = Bool in
let z : M.P.A = 1 in
z + 1|},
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

/* [L]'s [A] is [M]'s item, Int. Recursive type items expand earlier module
   items on export, so the later alias [A], Bool, does not capture it. */
let test_module_recursive_type_keeps_earlier_item =
  reports_errors(
    0,
    "A module's recursive type naming an earlier item of the module is not captured by a later alias",
    {|module M = { type A = Int; type L = Nil + Cons(A, L) } in
type A = Bool in
let l : M.L = Cons(1, Nil) in
l|},
  );

/* The variable [y] is not the type [y], so [x] names no type. */
let test_let_of_variable_is_not_a_type_alias =
  reports_errors(
    1,
    "A let whose definition is a variable does not alias a type of that name", // https://github.com/hazelgrove/hazel/issues/2956
    {|let y = 1 in type y = Bool in let x = y in (true : x)|},
  );

/* Nor is it with [y] bound as a type twice: the error is that [x] is unbound,
   not that [true] is no Int. */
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

/* The expanded let resolves T to Bool. Rechecking the definition against
   the unresolved signature used to report a false error. */
let test_module_sig_resolved =
  fully_consistent_typecheck(
    "A module's signature names the type in scope where it is written",
    {|type T = Int in type T = Bool in module M : { let x : T } = { let x = true } in !M.x|},
    Some(bool()),
  );

/* The signature's [T] is the outer one, Int, also where a member is checked,
   in the scope of the module's own [T], Bool. */
let test_sig_annotation_not_captured_by_module_item =
  reports_errors(
    0,
    "A signature annotation's type is not captured by the module's own type item",
    {|type T = Int in let m : { let x : T } = { type T = Bool; let x = 1 } in m.x + 1|},
  );

/* ===== GO TO DEFINITION ON MODULE PATHS (#2252) ===== */

open Language;

/* Binding sites (Statics.Map.binding_site_of, which go to definition follows)
   of the infos at the ids `ids_of` picks out, deduplicated. */
let binding_sites = (m: Statics.Map.t, ids_of: Info.t => list(Id.t)) =>
  Id.Map.fold(m, ~init=[], ~f=(~key as _, ~data as info, acc) =>
    ids_of(info) @ acc
  )
  |> List.filter_map(~f=id => Statics.Map.lookup(id, m))
  |> List.map(~f=Statics.Map.binding_site_of(m))
  |> List.dedup_and_sort(~compare=Option.compare(Id.compare));

/* The ids of the labels [name] projected by a Dot (M.x, p.a) or a type
   path (M.T). */
let projected_labels = (name, info: Info.t): list(Id.t) =>
  switch (info) {
  | InfoExp({
      user_term: { term: Dot(_, { term: Label(l), _ } as label), _ },
      _,
    })
      when String.equal(l, name) => [
      Label.rep_id(label),
    ]
  | InfoTyp({
      user_term:
        { term: ProdProjection(_, { term: Label(l), _ } as label), _ },
      _,
    })
      when String.equal(l, name) => [
      Label.rep_id(label),
    ]
  | _ => []
  };

let testable_site = Alcotest.(list(option(testable(Id.pp, Id.equal))));

/* The member [name] of a module path (the x in M.x, the T in M.T) goes to
   where the module binds it: the binding a reference to [name] inside the
   module resolves to. */
let member_goes_to_definition = (title, program, name) =>
  Alcotest.test_case(
    title,
    `Quick,
    () => {
      let m = program |> parse_exp |> statics;
      let members = binding_sites(m, projected_labels(name));
      let inner_references =
        binding_sites(m, (info: Info.t) =>
          switch (info) {
          | InfoExp({
              user_term: { term: Var(n) | Constructor(n, _), _ } as e,
              _,
            })
              when String.equal(n, name) => [
              Exp.rep_id(e),
            ]
          | InfoTyp({ user_term: { term: Var(n), _ } as t, _ })
              when String.equal(TyVar.written(n), name) => [
              Typ.rep_id(t),
            ]
          | _ => []
          }
        );
      switch (inner_references) {
      | [Some(_)] =>
        Alcotest.check(
          testable_site,
          "member's binding site",
          inner_references,
          members,
        )
      | _ => Alcotest.fail("expected one resolved reference to " ++ name)
      };
    },
  );

let test_goto_def_value_member =
  member_goes_to_definition(
    "Go to definition: a value member (M.x)",
    {|module M = { let x = 1; let y = x } in M.x + 1|},
    "x",
  );

let test_goto_def_function_member =
  member_goes_to_definition(
    "Go to definition: a function member (M.f)",
    {|module M = { let f(a) = a; let g = f } in M.f(1)|},
    "f",
  );

let test_goto_def_shadowed_member =
  member_goes_to_definition(
    "Go to definition: a shadowed member goes to its last binding",
    {|module M = { let x = 1; let x = true; let y = x } in M.x|},
    "x",
  );

let test_goto_def_member_through_module_alias =
  member_goes_to_definition(
    "Go to definition: a member through a module alias (N.x, N = M)",
    {|module M = { let x = 1; let y = x } in module N = M in N.x|},
    "x",
  );

let test_goto_def_member_through_variable_alias =
  member_goes_to_definition(
    "Go to definition: a member through a variable alias (n.x, n = M)",
    {|module M = { let x = 1; let y = x } in let n = M in n.x|},
    "x",
  );

let test_goto_def_type_member_through_alias =
  member_goes_to_definition(
    "Go to definition: a type member through a module alias (N.T, N = M)",
    {|module M = { type T = Int; let y : T = 1 } in module N = M in let z : N.T = 6 in z|},
    "T",
  );

let test_goto_def_nested_module_member =
  member_goes_to_definition(
    "Go to definition: a nested module member (M.N in M.N.z)",
    {|module M = { module N = { let z = 1 }; let w = N.z } in M.N.z + 1|},
    "N",
  );

let test_goto_def_type_member =
  member_goes_to_definition(
    "Go to definition: a type member (M.T)",
    {|module M = { type T = Int; let y : T = 1 } in let z : M.T = 6 in z|},
    "T",
  );

let test_goto_def_shadowed_type_member =
  member_goes_to_definition(
    "Go to definition: a shadowed type member goes to its last binding",
    {|module M = { type T = Int; type T = Bool; let y : T = true } in let z : M.T = true in z|},
    "T",
  );

let test_goto_def_nested_type_path =
  member_goes_to_definition(
    "Go to definition: a nested module in a type path (M.P in M.P.S)",
    {|module M = { module P = { type S = Int }; let y : P.S = 1 } in let x : M.P.S = 5 in x|},
    "P",
  );

let test_goto_def_destructured_member =
  member_goes_to_definition(
    "Go to definition: a destructured member (M.a, let (a, b) = ...)",
    {|module M = { let (a, b) = (1, 2); let c = a } in M.a + 1|},
    "a",
  );

/* A projected label [name] (the a in p.a) goes to the label [name] where
   the product's type declares it: the one type label of that name in
   [program] (an annotation or a type alias). */
let projection_goes_to_type_label = (title, program, name) =>
  Alcotest.test_case(
    title,
    `Quick,
    () => {
      let m = program |> parse_exp |> statics;
      let type_labels =
        Id.Map.fold(m, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
          switch (info) {
          | InfoTyp({ user_term: { term: Prod(entries), _ }, _ }) =>
            List.filter_map(entries, ~f=entry =>
              switch (entry) {
              | Grammar.Labeled(_, { term: Label(l), _ } as label, _)
                  when String.equal(l, name) =>
                Some(Label.rep_id(label))
              | Labeled(_)
              | Unlabeled(_) => None
              }
            )
            @ acc
          | _ => acc
          }
        )
        |> List.dedup_and_sort(~compare=Id.compare);
      switch (type_labels) {
      | [site] =>
        Alcotest.check(
          testable_site,
          "projected label's binding site",
          [Some(site)],
          binding_sites(m, projected_labels(name)),
        )
      | _ => Alcotest.fail("expected one type label " ++ name)
      };
    },
  );

/* A projected label [name] whose product type does not record where the
   label is declared has no binding site. */
let projection_has_no_site = (title, program, name) =>
  Alcotest.test_case(
    title,
    `Quick,
    () => {
      let m = program |> parse_exp |> statics;
      Alcotest.check(
        testable_site,
        "projected label's binding site",
        [None],
        binding_sites(m, projected_labels(name)),
      );
    },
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
          {|let f = fun (m : { type t = Int; let x : t }) -> m.x in f({ let x = 3 })|},
        ),
        (
          "Int",
          {|type S = { type T = Int; let x : T } in let m : S = { let x = 3 } in m.x|},
        ),
        /* the member's type, not the outer alias it shadows */
        (
          "Int",
          {|type T = Bool in module M : { type T = Int; let x : T } = { type T = Int; let x = 3 } in M.x|},
        ),
        /* [U] is the outer [T], also where the member [T] shadows it */
        (
          "Bool",
          {|type T = Bool in module M : { type U = T; type T = Int; let x : U; let y : T } = { let x = true; let y = 3 } in M.x && true|},
        ),
        (
          "Bool",
          {|type T = Bool in type U = T in let m : { type T = Int; let x : U; let y : T } = { let x = true; let y = 2 } in m.x && true|},
        ),
        /* a nested signature sees the outer signature's members */
        (
          "Int",
          {|module M : { type T = Int; let n : { type U = T; type T = Bool; let y : U; let z : T } } = { let n = { let y = 3; let z = true } } in M.n.y|},
        ),
        (
          "(Bool, Int)",
          {|module M : { type F(a) = (a, Int); let x : F(Bool) } = { let x = (true, 3) } in M.x|},
        ),
        /* a member with parameters: its constructors, and itself in its own
           definition */
        (
          "Int",
          {|module M : { type F(a) = + N + C(a); let x : F(Int) } = { let x = C(3) } in case M.x | N => 0 | C(n) => n end|},
        ),
        (
          "Int",
          {|module M : { type L(a) = + Nil + Cons(a, L(a)); let x : L(Int) } = { let x = Cons(1, Cons(2, Nil)) } in case M.x | Nil => 0 | Cons(n, _) => n end|},
        ),
        (
          "Int",
          {|module M : { type L = abs a -> abs b -> + Nil + Cons(a, b, L(b)(a)); let x : L(Int)(Bool) } = { let x = Cons(1, true, Cons(false, 2, Nil)) } in case M.x | Nil => 0 | Cons(n, _, _) => n end|},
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

let test_goto_def_annotated_tuple_label =
  projection_goes_to_type_label(
    "Go to definition: an annotated tuple's label (p.a) goes to the annotation",
    {|let p : (a = Int) = (a = 1) in p.a + 1|},
    "a",
  );

let test_goto_def_aliased_tuple_label =
  projection_goes_to_type_label(
    "Go to definition: a tuple's label through a type alias (p.a, p : P)",
    {|type P = (a = Int) in let p : P = (a = 1) in p.a + 1|},
    "a",
  );

let test_goto_def_list_column_label =
  projection_goes_to_type_label(
    "Go to definition: a list column projection (xs.a) goes to the annotation",
    {|let xs : [(a = Int)] = [(a = 1)] in xs.a|},
    "a",
  );

let test_goto_def_unannotated_tuple_label =
  projection_has_no_site(
    "Go to definition: an unannotated tuple's label ((a = 1).a) has no site",
    {|(a = 1).a + 1|},
    "a",
  );

/* A sealed module's type comes from its signature, whose labels record no
   binding (see PR 3184: whether this should go to the signature or to the
   implementation is still open). */
let test_goto_def_sealed_member =
  projection_has_no_site(
    "Go to definition: a sealed module's member (M.x) has no site",
    {|module M : { let x : Int } = { let x = 1 } in M.x + 1|},
    "x",
  );

/* Dot projection on non-product types (and nested lists or malformed labels)
   yields no binding site. */
let test_goto_def_dot_non_product =
  Alcotest.test_case(
    "Go to definition: dot projection on non-product types and malformed labels has no site",
    `Quick,
    () => {
      let programs = [
        {|[[(a = 1)]].a|},
        {|(fun x -> x).a|},
        {|type S = A in A.a|},
        {|typfun A -> fun x : A -> x.a|},
        {|(typfun A -> 1).a|},
        {|let x : `a` = `a` in x.a|},
        {|typfun A -> fun x : A.b -> x.a|},
        {|typfun A -> fun x : A .. (b = Int) -> x.a|},
        {|fun x : proof_of(true) -> x.a|},
        {|let x : rec T -> T = ? in x.a|},
      ];
      List.iter(
        programs,
        ~f=program => {
          let m = program |> parse_exp |> statics;
          Alcotest.check(
            testable_site,
            program,
            [None],
            binding_sites(m, projected_labels("a")),
          );
        },
      );
      /* A MultiHole label under Dot has no label_site */
      let mh =
        IdTagged.FreshGrammar.(
          Label.multi_hole([Exp(Exp.int(1)), Exp(Exp.int(2))])
        );
      let dot_mh =
        IdTagged.FreshGrammar.(
          Exp.dot(
            Exp.tuple_entries([TupleEntry.labeled("a", Exp.int(1))]),
            mh,
          )
        );
      let m = statics(dot_mh);
      let mh_site =
        Option.bind(
          Statics.Map.lookup(Label.rep_id(mh), m),
          ~f=Info.get_binding_site,
        );
      Alcotest.check(
        Alcotest.(option(testable(Id.pp, Id.equal))),
        "multihole label in Dot",
        None,
        mh_site,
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
        {|module M : { let y : T; type T = Int; let x : T } = { let y = 1; let x = 3 } in M.x|},
        [Marks([TypFreeTypeVariable("T")])],
      );
      check_marks(
        {|let m : { let y : T; type T = Int; let x : T } = { let y = 1; let x = 3 } in m.x|},
        [Marks([TypFreeTypeVariable("T")])],
      );
      check_marks(
        {|module M : { type F(a) = (a, Int); let x : F } = { let x = 3 } in M.x|},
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
            {|module M : { type T = Int; let x : T } = { let x = true } in M.x|},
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
  let mismatch = binding => {
    let ascribed =
      Exp.asc(
        binding,
        Typ.prod_projection(Typ.var("B"), Label.label("T")),
      );
    let m =
      statics_unchecked(
        Exp.module_exp(
          MPat.var("B"),
          module_with(Typ.list(expected)),
          ascribed,
        ),
      );
    Language.Info.marks_of(
      Language.Id.Map.find_exn(m, Language.Exp.rep_id(binding)),
    );
  };
  let body = Exp.int(1);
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
    /* Well-typed tests (Sections A, B) */
    repeated_binding,
    test_empty_module,
    test_single_binding,
    test_multiple_bindings,
    test_shadowing,
    test_type_alias,
    test_bare_expression,
    test_module_access,
    test_module_complex_expression,
    test_module_as_labeled_tuple,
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
    test_module_with_prod_annotation,
    test_module_with_multi_prod_annotation,
    /* Sig annotation tests (Section B) */
    test_empty_sig_annotation,
    test_matching_sig_annotation,
    test_matching_sig_multi,
    test_sig_type_argument,
    /* Type error tests (Sections B errors) */
    test_error_type_mismatch,
    test_error_type_mismatch_multi,
    test_error_sig_type_mismatch,
    test_error_sig_partial_mismatch,
    test_error_sig_too_wide,
    test_error_sig_too_wide_singleton,
    test_error_sig_too_wide_empty,
    test_error_wrong_type_in_body,
    test_error_free_variable,
    test_error_nested_type_mismatch,
    test_error_bad_field_access,
    test_error_bad_field_via_var,
    test_error_field_type_mismatch,
    test_error_binding_annotation_mismatch,
    test_error_sequential_type,
    /* Limitation tests (Section C) — expected to change with full modules */
    test_limitation_sig_tuple_compat_mt,
    test_limitation_sig_tuple_compat_tm,
    test_limitation_cross_error_mt,
    test_limitation_cross_error_tm,
    test_limitation_extra_member,
    test_limitation_extra_member_multi,
    test_limitation_sig_too_narrow,
    test_label_mismatch_hole,
    /* Module keyword tests */
    test_module_keyword_lowercase,
    test_module_keyword_capitalized,
    test_module_keyword_in_mod,
    test_module_keyword_returns_module,
    test_capitalized_dot_access,
    /* Module keyword annotation tests */
    test_module_keyword_prod_annotation,
    test_module_keyword_sig_annotation,
    test_module_keyword_multi_annotation,
    test_error_module_keyword_annotation_mismatch,
    test_error_module_keyword_sig_mismatch,
    /* Qualified type access tests (Phase 1) */
    test_qualified_type_basic,
    test_qualified_type_multiple,
    test_qualified_type_internal_ref,
    test_qualified_type_nested,
    test_qualified_type_lowercase,
    test_qualified_type_shadowing,
    test_error_qualified_type_unknown,
    /* Qualified type access aliasing tests (Phase 1b) */
    test_qualified_type_parameterized,
    test_qualified_type_parameterized_recursive,
    test_qualified_type_parameterized_recursive_local_alias,
    test_error_qualified_type_parameterized_recursive_local_alias,
    test_error_qualified_type_parameterized_recursive_shadowing_local_alias,
    test_error_qualified_type_recursive_local_alias,
    test_qualified_type_parameterized_shadowed_outer,
    test_qualified_recursive_type,
    test_qualified_type_var_alias,
    test_qualified_type_module_alias,
    test_qualified_type_chained_alias,
    test_qualified_type_nested_with_values,
    test_qualified_type_nested_alias,
    test_qualified_type_nested_alias_with_sibling,
    /* Type alias shadowing tests (Issue 5) */
    test_type_alias_shadowing_in_nested_module,
    test_type_alias_shadowing_sequential,
    test_type_alias_shadowing_nested_module,
    test_shadowed_module_keeps_earlier_paths,
    test_shadowing_module_roots_later_paths,
    test_renamed_alias_leaves_member_type,
    test_renamed_alias_leaves_module_of_same_name,
    test_renamed_alias_leaves_let_bound_module,
    test_renamed_alias_leaves_let_bound_module_alias,
    test_renamed_alias_avoids_let_bound_module_name,
    test_renamed_alias_survives_let_bound_module_without_types,
    test_renamed_alias_survives_module_without_types,
    test_module_item_let_bound_module_roots_paths,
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
    test_module_shadowing_tvar_terminates,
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
    test_module_shadowing_module_keeps_expected_type,
    test_constructor_shadowing_module_exports_no_types,
    test_constructor_shadowing_module_keeps_member,
    test_nested_module_type_keeps_enclosing_item,
    test_module_recursive_type_keeps_earlier_item,
    test_nested_module_names_outer_item,
    test_error_nested_module_names_outer_item,
    test_let_of_variable_is_not_a_type_alias,
    test_let_of_variable_aliases_shadowed_type,
    test_module_sig_resolved,
    test_sig_annotation_not_captured_by_module_item,
    test_goto_def_value_member,
    test_goto_def_function_member,
    test_goto_def_shadowed_member,
    test_goto_def_member_through_module_alias,
    test_goto_def_member_through_variable_alias,
    test_goto_def_type_member_through_alias,
    test_goto_def_nested_module_member,
    test_goto_def_type_member,
    test_goto_def_shadowed_type_member,
    test_goto_def_nested_type_path,
    test_goto_def_destructured_member,
    test_goto_def_annotated_tuple_label,
    test_goto_def_aliased_tuple_label,
    test_goto_def_list_column_label,
    test_goto_def_unannotated_tuple_label,
    test_goto_def_sealed_member,
    test_goto_def_dot_non_product,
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
  ]
  @ QuickAndSlow.law(
      ~quick=8,
      ~count=100,
      "Module and let bindings report the same mismatch in an expected type",
      QCheck_Util.arb_typ_full(~size=3, ~fuel=2, ()),
      module_and_let_report_the_same,
    ),
);
