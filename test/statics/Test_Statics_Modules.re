open Test_Statics_Prelude;
open FTemp;
open Typ;

/* ===== WELL-TYPED MODULE TESTS ===== */

/* Test empty module */
let test_empty_module =
  fully_consistent_typecheck("Empty module", {|{}|}, Some(prod([])));

/* Test single binding module */
let test_single_binding =
  fully_consistent_typecheck(
    "Single let binding",
    {|{ let x = 1 }|},
    Some(prod([tup_label(label("x"), int())])),
  );

/* Test multiple bindings */
let test_multiple_bindings =
  fully_consistent_typecheck(
    "Multiple let bindings",
    {|{ let x = 1; let y = "hello" }|},
    Some(
      prod([
        tup_label(label("x"), int()),
        tup_label(label("y"), string()),
      ]),
    ),
  );

/* Test shadowing - only last binding should be exported */
let test_shadowing =
  fully_consistent_typecheck(
    "Shadowed binding exports last value",
    {|{ let x = 1; let x = "hello" }|},
    Some(prod([tup_label(label("x"), string())])),
  );

/* Test type alias in module */
let test_type_alias =
  fully_consistent_typecheck(
    "Type alias in module",
    {|{ type T = Int; let x = 1 : T }|},
    Some(prod([tup_label(label("x"), int())])),
  );

/* Test bare expression in module */
let test_bare_expression =
  fully_consistent_typecheck(
    "Bare expression in module",
    {|{ 1 + 1; let x = 2 }|},
    Some(prod([tup_label(label("x"), int())])),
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
    Some(prod([tup_label(label("y"), int())])),
  );

/* Test module with two bindings in let */
let test_module_two_bindings_in_let =
  fully_consistent_typecheck(
    "Module with two bindings as let def",
    {|let m = { let x = 1; let y = 2 } in m|},
    Some(
      prod([tup_label(label("x"), int()), tup_label(label("y"), int())]),
    ),
  );

/* Diagnostic: test the expanded form directly */
let test_expansion_directly =
  fully_consistent_typecheck(
    "Expanded module form directly",
    {|let y = 1 in (y=y)|},
    Some(prod([tup_label(label("y"), int())])),
  );

/* Diagnostic: expanded form nested in let */
let test_expansion_in_let =
  fully_consistent_typecheck(
    "Expanded form in let",
    {|let m = (let y = 1 in (y=y)) in m|},
    Some(prod([tup_label(label("y"), int())])),
  );

/* Test nested module */
let test_nested_module =
  fully_consistent_typecheck(
    "Nested modules",
    {|{ let m = { let y = 1 } }|},
    Some(
      prod([
        tup_label(label("m"), prod([tup_label(label("y"), int())])),
      ]),
    ),
  );

/* Test module with complex expression */
let test_module_complex_expression =
  fully_consistent_typecheck(
    "Module with complex expression",
    {|{ let f = fun x : Int -> x + 1; let result = f(10) }|},
    Some(
      prod([
        tup_label(label("f"), arrow(int(), int())),
        tup_label(label("result"), int()),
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
    Some(prod([tup_label(label("flag"), bool())])),
  );

/* Test module with float binding */
let test_module_float =
  fully_consistent_typecheck(
    "Module with float binding",
    {|{ let pi = 3.14 }|},
    Some(prod([tup_label(label("pi"), float())])),
  );

/* Test module with list binding */
let test_module_list =
  fully_consistent_typecheck(
    "Module with list binding",
    {|{ let xs = [1, 2, 3] }|},
    Some(prod([tup_label(label("xs"), list(int()))])),
  );

/* Test module with tuple binding */
let test_module_tuple =
  fully_consistent_typecheck(
    "Module with tuple binding",
    {|{ let pair = (1, true) }|},
    Some(prod([tup_label(label("pair"), prod([int(), bool()]))])),
  );

/* Test sequential binding reference */
let test_sequential_binding_ref =
  fully_consistent_typecheck(
    "Later bindings can reference earlier ones",
    {|{ let x = 1; let y = x + 1 }|},
    Some(
      prod([tup_label(label("x"), int()), tup_label(label("y"), int())]),
    ),
  );

/* Test module with annotation (Prod type) */
let test_module_with_prod_annotation =
  fully_consistent_typecheck(
    "Module with labeled tuple annotation",
    {|let m : (x=Int) = { let x = 1 } in m|},
    Some(prod([tup_label(label("x"), int())])),
  );

/* Test module with multi-field Prod annotation */
let test_module_with_multi_prod_annotation =
  fully_consistent_typecheck(
    "Module with multi-field labeled tuple annotation",
    {|let m : (x=Int, y=Bool) = { let x = 1; let y = true } in m|},
    Some(
      prod([tup_label(label("x"), int()), tup_label(label("y"), bool())]),
    ),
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
    Some(prod([tup_label(label("x"), int())])),
  );

/* Sec 13b: Multi-member matching sig annotation */
let test_matching_sig_multi =
  fully_consistent_typecheck(
    "Module with multi-member matching sig annotation",
    {|let m : { let x : Int; let y : Bool } = { let x = 1; let y = true } in m|},
    Some(
      prod([tup_label(label("x"), int()), tup_label(label("y"), bool())]),
    ),
  );

/* Sec 13c: A signature as a type argument stands for what it does as an
   annotation, so a module ascribed it is an argument of that type */
let test_sig_type_argument =
  fully_consistent_typecheck(
    "Signature as a type argument matches it as an annotation",
    {|let f = typfun A -> fun x : A -> x in
let m : { let y : Int } = { let y = 1 } in
f@<{ let y : Int }>(m)|},
    Some(prod([tup_label(label("y"), int())])),
  );

/* ===== TYPE ERROR TESTS ===== */

/* Type mismatch: annotation says Int, module provides String */
let test_error_type_mismatch =
  inconsistent_typecheck(
    "Type mismatch in module annotation",
    {|let m : (x=Int) = { let x = "hello" } in m|} |> parse_exp,
  );

/* Type mismatch with multiple bindings */
let test_error_type_mismatch_multi =
  inconsistent_typecheck(
    "Type mismatch in one of multiple bindings",
    {|let m : (x=Int, y=Bool) = { let x = 1; let y = "oops" } in m|}
    |> parse_exp,
  );

/* Sec 14: Module member type doesn't match sig annotation */
let test_error_sig_type_mismatch =
  inconsistent_typecheck(
    "Module member type mismatch with sig annotation",
    {|let annotated : { let x : Int } = { let x = true } in annotated|}
    |> parse_exp,
  );

/* Sec 15: Module with matching and non-matching members */
let test_error_sig_partial_mismatch =
  inconsistent_typecheck(
    "Sig annotation with one matching and one mismatched member",
    {|let annotated : { let x : Int; let y : Bool } = { let x = 1; let y = 2 } in annotated|}
    |> parse_exp,
  );

/* Sec 16: Module missing members (sig wider than module) */
let test_error_sig_too_wide =
  inconsistent_typecheck(
    "Module missing members required by sig",
    {|let annotated : { let x : Int; let y : Bool; let z : String } = { let x = 1; let y = true } in annotated|}
    |> parse_exp,
  );

/* Sec 17: Singleton module missing a member (sig wider) */
let test_error_sig_too_wide_singleton =
  inconsistent_typecheck(
    "Singleton module missing member required by sig",
    {|let annotated : { let x : Int; let y : Bool } = { let x = 1 } in annotated|}
    |> parse_exp,
  );

/* Sec 18: Empty module missing all members */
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

/* ===== LIMITATIONS: Module/Tuple equivalence =====
   Currently modules are a sugar for labeled tuples. These tests document
   behaviors that are expected to change when full module types (Sig) are
   implemented. See plans/modules.md Phase 2.1. */

/* Sec 20: Module and tuple types are interchangeable (limitation) */
let test_limitation_sig_tuple_compat_mt =
  fully_consistent_typecheck(
    "Limitation: sig annotation accepts labeled tuple value",
    {|let mt : { let x : Int } = (x=1) in mt|},
    Some(prod([tup_label(label("x"), int())])),
  );

let test_limitation_sig_tuple_compat_tm =
  fully_consistent_typecheck(
    "Limitation: prod annotation accepts module value",
    {|let tm : (x=Int) = { let x = 1 } in tm|},
    Some(prod([tup_label(label("x"), int())])),
  );

/* Sec 21: Cross-type errors work regardless of module/tuple mix */
let test_limitation_cross_error_mt =
  inconsistent_typecheck(
    "Limitation: sig annotation catches tuple type error",
    {|let mt : { let x : Int } = (x=true) in mt|} |> parse_exp,
  );

let test_limitation_cross_error_tm =
  inconsistent_typecheck(
    "Limitation: prod annotation catches module type error",
    {|let tm : (x=Int) = { let x = true } in tm|} |> parse_exp,
  );

/* Sec 22-24: Precise width matching required (limitation).
   With full modules, extra members should be allowed (open meet).
   Currently, width mismatches are errors because modules desugar to Prods. */
let test_limitation_extra_member =
  inconsistent_typecheck(
    "Limitation: extra module member errors (should pass with full modules)",
    {|let annotated : {} = { let x = 1 } in annotated|} |> parse_exp,
  );

let test_limitation_extra_member_multi =
  inconsistent_typecheck(
    "Limitation: extra member in multi-member module errors",
    {|let annotated : { let x : Int } = { let x = 1; let y = 2 } in annotated|}
    |> parse_exp,
  );

let test_limitation_sig_too_narrow =
  inconsistent_typecheck(
    "Limitation: sig narrower than module errors",
    {|let annotated : { let x : Int; let y : Bool } = { let x = 1; let y = true; let z = "hello" } in annotated|}
    |> parse_exp,
  );

/* Sec 26: Label mismatch with hole type produces no error (limitation) */
let test_limitation_label_mismatch_hole =
  fully_consistent_typecheck(
    "Limitation: label mismatch with hole type has no error",
    {|let m : { let x : ? } = { let y = 1 } in m|},
    Some(prod([tup_label(label("x"), unknown(Hole(EmptyHole)))])),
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
      prod([
        tup_label(label("Inner"), prod([tup_label(label("z"), int())])),
        tup_label(label("r"), int()),
      ]),
    ),
  );

/* Test module keyword returning the module itself */
let test_module_keyword_returns_module =
  fully_consistent_typecheck(
    "Module keyword returns module value",
    {|module M = { let a = 1; let b = true } in M|},
    Some(
      prod([tup_label(label("a"), int()), tup_label(label("b"), bool())]),
    ),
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
    Some(
      prod([tup_label(label("x"), int()), tup_label(label("y"), bool())]),
    ),
  );

/* Test module keyword annotation type mismatch */
let test_error_module_keyword_annotation_mismatch =
  inconsistent_typecheck(
    "Module keyword annotation type mismatch",
    {|module M : (x=Int) = { let x = "hello" } in M|} |> parse_exp,
  );

/* Test module keyword sig annotation mismatch */
let test_error_module_keyword_sig_mismatch =
  inconsistent_typecheck(
    "Module keyword sig annotation mismatch",
    {|module M : { let x : Int } = { let x = true } in M|} |> parse_exp,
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
    {|module M = { type T = Int } in let x : M.U = 5 in x|} |> parse_exp,
  );

/* ===== A MODULE'S SUM TYPES, USED OUTSIDE IT ===== */
/* A module's type definitions are in scope after it by their own names, and
   a sum's constructors with them, beside the qualified M.T. The examples are
   the vocabulary of Messed Up Dress Up's game scripts, whose rules are
   modules sharing a Common one. */

/* A constructor built (in a synthetic position) and matched outside the
   module that declares it */
let test_module_sum_constructors_outside =
  fully_consistent_typecheck(
    "A module's sum constructors, outside it",
    {|module Common = { type Dir = + N + E + S + W; let opp = fun d : Dir -> case d | N => S | S => N | E => W | W => E end } in let n = N in case Common.opp(n) | S => 1 | _ => 0 end|},
    Some(int()),
  );

/* The sum's own name, unqualified, in an annotation outside the module */
let test_module_sum_name_outside =
  fully_consistent_typecheck(
    "A module's sum type by its own name, outside it",
    {|module Common = { type Side = + L + R } in let up = fun (s : Side) -> case s | L => true | R => false end in up(L)|},
    Some(bool()),
  );

/* ...and qualified, as before */
let test_module_sum_qualified_name =
  fully_consistent_typecheck(
    "A module's sum type qualified, with its constructors",
    {|module Common = { type Side = + L + R } in let up = fun (s : Common.Side) -> case s | L => true | R => false end in up(R)|},
    Some(bool()),
  );

/* A constructor with a payload */
let test_module_sum_payload =
  fully_consistent_typecheck(
    "A module's sum constructor with a payload, outside it",
    {|module Common = { type Out = + Auto + Nowhere + ToRoom(Int) } in case ToRoom(3) | ToRoom(r) => r + 1 | _ => 0 end|},
    Some(int()),
  );

/* Another module using them, as a game room's rule uses Common's */
let test_module_sum_in_another_module =
  fully_consistent_typecheck(
    "A module's sum constructors in another module",
    {|module Common = { type Dir = + N + E + S + W } in module World = { let north = fun d : Dir -> d == N } in World.north(E)|},
    Some(bool()),
  );

/* Not before the module */
let test_error_module_sum_before =
  inconsistent_typecheck(
    "A module's constructor is not in scope before it",
    {|let x = N in module Common = { type Dir = + N + E } in x|} |> parse_exp,
  );

/* Limitation, not intended behaviour: a signature that leaves the sum out,
   and it still comes out. Signatures here do
   not hide members (an extra value is an error, as in
   test_limitation_extra_member_multi), and types are not compared, so the
   module's Dir and its constructors are in scope after it. Sealing, in
   Modules II, would change this. */
let test_limitation_module_sum_outside_signature =
  fully_consistent_typecheck(
    "A module's sum comes out though its signature leaves it out",
    {|module M : { let x : Int } = { type Dir = + N + E; let x = 1 } in let f = fun (d : Dir) -> case d | N => 1 | E => 2 end in f(E)|},
    Some(int()),
  );

/* A module's sum shadows an outer type of the same name */
let test_module_sum_shadows_outer_type =
  fully_consistent_typecheck(
    "A module's sum shadows an outer type of the same name",
    {|type Dir = + A + B in module Common = { type Dir = + N + E } in let f = fun (d : Dir) -> case d | N => 1 | E => 2 end in f(N)|},
    Some(int()),
  );

/* Limitation, not intended behaviour: two modules with a constructor of the
   same name. Without an expected type, the later module's is the one in
   scope, silently (the cost of opening a module's types implicitly). The
   test only checks that the program is rejected, not the message. */
let test_limitation_module_sum_later_constructor_wins =
  inconsistent_typecheck(
    "Two modules' constructors of one name: the later one's, unannotated",
    {|module P = { type T = + N + S } in module Q = { type U = + N + W } in let n = N in let f = fun (t : T) -> 1 in f(n)|}
    |> parse_exp,
  );

/* ...but an expected type still picks the earlier module's */
let test_module_sum_expected_type_picks_constructor =
  fully_consistent_typecheck(
    "Two modules' constructors of one name: an expected type picks",
    {|module P = { type T = + N + S } in module Q = { type U = + N + W } in let f = fun (t : T) -> case t | N => 1 | S => 2 end in f(N)|},
    Some(int()),
  );

/* A nested module's sum does not come out of the outer module's binding:
   only the outer module's own type definitions do. The match is rejected
   because the constructor N is not in scope (the helper does not check the
   message). */
let test_error_nested_module_sum_constructors =
  inconsistent_typecheck(
    "A nested module's constructors do not come out of the outer module",
    {|module Outer = { module Inner = { type Dir = + N + E } } in case N | N => 1 | E => 2 end|}
    |> parse_exp,
  );

/* A module rebound under the same name: M.Dir follows the later module */
let test_module_rebound_qualified_follows_later =
  fully_consistent_typecheck(
    "A module rebound with the same name: M.Dir is the later one",
    {|module M = { type Dir = + N + E } in module M = { type Dir = + S + W } in let d : M.Dir = S in 1|},
    Some(int()),
  );

/* As with any shadowed type name (#2751, fixed by #2732): an outer sum's
   constructor is not accepted where the module's sum of the same name is
   expected. The opened Dir is renamed apart from the outer one, so f(A) is
   the one error. */
let test_error_shadowed_sum_name =
  reports_errors(
    1,
    "An outer sum's constructor does not pass as a module's sum of the same name",
    {|type Dir = + A + B in module Common = { type Dir = + N + E } in let f = fun (d : Dir) -> case d | N => 1 | E => 2 end in f(A)|},
  );

/* The same family: a module rebound with a different Dir does not let a
   value of the old Dir pass as the new one (it used to run to
   `N:(S + W)`). */
let test_error_rebound_module_sum =
  reports_errors(
    1,
    "A rebound module name does not let an old sum's value pass as the new one",
    {|module Inner = { type Dir = + N + E } in let x : Inner.Dir = N in module Inner = { type Dir = + S + W } in let y : Inner.Dir = x in y|},
  );

/* A match on an opened sum is checked for exhaustiveness */
let test_error_module_sum_not_exhaustive =
  inconsistent_typecheck(
    "A match on a module's sum, outside it, is checked for exhaustiveness",
    {|module M = { type T = + A + B } in case A | A => 1 end|} |> parse_exp,
  );

/* A type name defined twice in one module: the later definition is the one
   opened, as with M.T */
let test_module_sum_redefined_later_wins =
  fully_consistent_typecheck(
    "A module's type defined twice: the later one comes out",
    {|module M = { type T = + A; type T = + B } in let f = fun (t : T) -> case t | B => 1 end in f(B)|},
    Some(int()),
  );

let test_error_module_sum_redefined_not_exhaustive =
  inconsistent_typecheck(
    "A module's type defined twice: the earlier one's match is not exhaustive",
    {|module M = { type T = + A; type T = + B } in let f = fun (t : T) -> case t | A => 1 end in f(B)|}
    |> parse_exp,
  );

let test_module_sum_redefined_qualified_agrees =
  fully_consistent_typecheck(
    "A module's type defined twice: T and M.T agree",
    {|module M = { type T = + A; type T = + B } in let x : M.T = B in let y : T = x in 1|},
    Some(int()),
  );

/* The earlier definition's constructors do not come out with it */
let test_error_module_sum_redefined_ctr_hidden =
  inconsistent_typecheck(
    "A module's type defined twice: the earlier one's constructors stay inside",
    {|module M = { type T = + A; type T = + B } in let f = fun (t : T) -> case t | B => 1 end in f(A)|}
    |> parse_exp,
  );

let test_error_module_sum_redefined_as_alias_ctr_hidden =
  inconsistent_typecheck(
    "A module's sum redefined as Int: its constructors stay inside",
    {|module M = { type T = + A; type T = Int } in let x = A in x + 1|}
    |> parse_exp,
  );

/* A nested module's name is not opened: it would shadow an outer module of
   the same name in qualified types */
let test_nested_module_name_does_not_shadow =
  fully_consistent_typecheck(
    "A nested module's name does not shadow an outer module",
    {|module Inner = { type T = + Z } in module Outer = { module Inner = { type T = + A } } in let x : Inner.T = Z in 1|},
    Some(int()),
  );

let test_error_nested_module_name_not_opened =
  inconsistent_typecheck(
    "A nested module's name is not in scope after the outer module",
    {|module Outer = { module Inner = { type T = + A } } in let x : Inner.T = A in x|}
    |> parse_exp,
  );

let test_nested_module_qualified_after_outer =
  fully_consistent_typecheck(
    "A nested module's types, qualified, after the outer module",
    {|module Outer = { module Inner = { type T = + A } } in let x : Outer.Inner.T = A in 1|},
    Some(int()),
  );

/* A `type` item and a nested `module` with the same name in one module: the
   later one wins, and only a `type` is opened */
let test_error_module_type_then_same_named_module =
  inconsistent_typecheck(
    "A module's type, then a nested module of the same name: nothing is opened",
    {|module M = { type Inner = + A; module Inner = { type T = + B } } in let x = A in x|}
    |> parse_exp,
  );

let test_module_module_then_same_named_type =
  fully_consistent_typecheck(
    "A module's nested module, then a type of the same name: the type is opened",
    {|module M = { module Inner = { type T = + B }; type Inner = + A } in let x : Inner = A in 1|},
    Some(int()),
  );

/* As with a top-level `type`, a base type name is not redefined, so its
   constructors are not opened: `A` is not defined, rather than an `Int`
   inconsistent with `Int` */
let test_error_module_base_type_ctrs_not_opened =
  Alcotest.test_case(
    "A module's type named like a base type opens no constructors",
    `Quick,
    () => {
      let s = statics(parse_exp({|module M = { type Int = + A } in A + 1|}));
      let marks = List.concat_map(errors(s), ~f=snd);
      Alcotest.check(
        Alcotest.bool,
        "A is not defined",
        true,
        List.exists(marks, ~f=m => equal_mark(m, FreeConstructor("A"))),
      );
    },
  );

/* Two modules that each define T: the later T is opened apart from the
   earlier one, so each module's constructors keep their own type */
let test_error_two_modules_same_type_name_ctrs_apart =
  inconsistent_typecheck(
    "Two modules' T: one's constructor does not match the other's",
    {|module P = { type T = + A } in module Q = { type T = + B } in case A | B => 1 end|}
    |> parse_exp,
  );

let test_two_modules_same_type_name_latest_wins =
  fully_consistent_typecheck(
    "Two modules' T: a written T means the later one, P.T the earlier",
    {|module P = { type T = + A } in module Q = { type T = + B } in let f = fun (t : T) -> case t | B => 1 end in let g = fun (t : P.T) -> case t | A => 2 end in f(B) + g(A)|},
    Some(int()),
  );

/* A module keeps its own name. A type item named like the module is opened
   beneath the module's name, so `Dir.Dir` still reads the module (2729/F18) */
let test_module_type_named_like_module_qualified =
  reports_errors(
    0,
    "A module's type named like the module: qualified names still read the module",
    {|module Dir = { type Dir = + N + S; let opp = fun (d : Dir) -> case d | N => S | S => N end } in let d : Dir.Dir = Dir.opp(N) in d|},
  );

/* ...and its constructors are opened all the same */
let test_module_type_named_like_module_ctrs_opened =
  fully_consistent_typecheck(
    "A module's type named like the module: its constructors are opened",
    {|module Dir = { type Dir = + N + S } in let x = N in case x | N => 1 | S => 2 end|},
    Some(int()),
  );

/* A constructor named like the module is not opened over it, so `N.x` is
   still the module's field (2729/F20); the sum's other constructors are */
let test_module_ctr_named_like_module_field_access =
  fully_consistent_typecheck(
    "A module's constructor named like the module does not shadow it",
    {|module N = { type Dir = + N + S; let x = 1 } in let s = S in N.x|},
    Some(int()),
  );

/* An opened type does not leave the scope of its module (2729/F19): the
   type of the module expression is the sum itself, as with a `type` there,
   so a use that is wrong for it is reported */
let test_error_opened_sum_does_not_escape =
  inconsistent_typecheck(
    "A local module's opened sum does not escape as an unknown type",
    {|let x = (module M = { type Dir = + N + S } in N) in x + 1|} |> parse_exp,
  );

let test_error_opened_alias_does_not_escape =
  inconsistent_typecheck(
    "A local module's opened alias does not escape as an unknown type",
    {|let x = (module M = { type T = Int } in (1 : T)) in x && true|}
    |> parse_exp,
  );

let test_opened_sum_usable_past_its_module =
  reports_errors(
    0,
    "A value of a local module's opened sum is matched outside the module's scope",
    {|let x = (module M = { type Dir = + N + S } in N) in case x | N => 1 | S => 2 end|},
  );

/* A recursive sum naming a type the module defines twice means the later
   definition, here and after the module (2729/F22): the renamed name it was
   resolved to means nothing outside the module, so it is expanded */
let test_error_module_recursive_sum_names_redefined_type =
  inconsistent_typecheck(
    "A module's recursive sum naming a redefined type: the payload is checked",
    {|module M = { type A = String; type A = Int; type L = + Nil + Cons(A, L) } in let l : L = Cons("hi", Nil) in case l | Cons(x, _) => x + 1 | Nil => 0 end|}
    |> parse_exp,
  );

let test_module_recursive_sum_names_redefined_type =
  reports_errors(
    0,
    "A module's recursive sum naming a redefined type: the later definition",
    {|module M = { type A = String; type A = Int; type L = + Nil + Cons(A, L) } in let l : L = Cons(1, Nil) in case l | Cons(x, _) => x + 1 | Nil => 0 end|},
  );

/* ...and no later alias of that name captures it */
let test_module_recursive_sum_redefined_type_not_captured =
  reports_errors(
    0,
    "A module's recursive sum naming a redefined type is not captured by a later alias",
    {|module M = { type A = String; type A = Int; type L = + Nil + Cons(A, L) } in
type A = Bool in
let l : M.L = Cons(1, Nil) in
l|},
  );

let test_error_module_recursive_sum_redefined_type_not_captured =
  inconsistent_typecheck(
    "A module's recursive sum naming a redefined type does not take a later alias's type",
    {|module M = { type A = String; type A = Int; type L = + Nil + Cons(A, L) } in
type A = Bool in
let l : M.L = Cons(true, Nil) in
l|}
    |> parse_exp,
  );

/* The same for a nested module's type naming a redefined item */
let test_nested_module_type_redefined_item_not_captured =
  reports_errors(
    0,
    "A nested module's type naming a redefined item of its enclosing module is not captured by a later alias",
    {|module M = { type B = String; type B = Int; module P = { type A = B } } in
type B = Bool in
let z : M.P.A = 1 in
z + 1|},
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
    {|{ type y = x; module x = y; type z = x }|} |> parse_exp,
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

/* A signature's items are resolved in the outer ctx, not where its type
   members are bound (known gap, #2732; modules-ii part 1 fixes it). The
   [T] in [x]'s type names the member [type T = Bool], but desugaring drops
   the member and the written [T] finds the first outer [T], so [m.x] is
   Int: a false error. */
let test_sig_item_names_its_own_type_member =
  skip_known_bug(
    ~fixed_errors=0,
    "A signature's item names its own type member, not an outer alias",
    {|type T = Int in
type T = String in
let f = fun (m : {type T = Bool; let x : T}) -> m.x in
let y : Bool = f(?) in
y|},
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

/* [P.A]'s [B] is [M]'s item, Int. A nested module's exports have the
   enclosing module's earlier items expanded, so the later alias [B], Bool,
   does not capture it. */
let test_nested_module_type_keeps_enclosing_item =
  reports_errors(
    0,
    "A nested module's type naming an item of its enclosing module is not captured by a later alias",
    {|module M = { type B = Int; module P = { type A = B } } in
type B = Bool in
let z : M.P.A = 1 in
z + 1|},
  );

/* [L]'s [A] is [M]'s item, Int. A recursive type item is exported with
   its earlier items expanded, so the later alias [A], Bool, does not
   capture it. */
let test_module_recursive_type_keeps_earlier_item =
  reports_errors(
    0,
    "A module's recursive type naming an earlier item of the module is not captured by a later alias",
    {|module M = { type A = Int; type L = Nil + Cons(A, L) } in
type A = Bool in
let l : M.L = Cons(1, Nil) in
l|},
  );

/* Module aliasing applies to any name, so [x] is a type alias of the type
   [y] and the ascription checks. With the type named apart, [x] is an
   unbound type. */
let test_let_of_variable_is_not_a_type_alias =
  skip_known_bug(
    ~fixed_errors=1,
    "A let whose definition is a variable does not alias a type of that name", // https://github.com/hazelgrove/hazel/issues/2956
    {|let y = 1 in type y = Bool in let x = y in (true : x)|},
  );

/* With [y] bound as a type twice, [x] aliases the shadowed [y], Int, not
   the [y] in scope, Bool, so [true] is reported against it. Part 1 reports
   [x] unbound instead: one error, as here, so this checks which error, not
   how many (fixed by #2493 / Modules II part 1). */
let test_let_of_variable_aliases_shadowed_type =
  Alcotest.test_case(
    "Known Bug: A let whose definition is a variable does not alias a shadowed type of that name",
    `Quick,
    () => {
      let marks =
        {|let y = 1 in type y = Int in type y = Bool in let x = y in (true : x)|}
        |> parse_exp
        |> statics
        |> errors
        |> List.concat_map(~f=snd);
      switch (marks) {
      | [TypFreeTypeVariable("x")] =>
        Alcotest.fail(
          "the shadowed-type alias is fixed: make it an ordinary test",
        )
      | _ => Alcotest.skip()
      };
    },
  );

/* [M]'s signature names the [T] in scope, Bool, so [M] matches it, but
   [M]'s definition is checked a second time against the signature as
   written, unresolved, which reports a false error (fixed by #2493 /
   Modules II part 1). */
let test_module_sig_rechecked_unresolved =
  skip_known_bug(
    ~fixed_errors=0,
    "A module's signature names the type in scope where it is written",
    {|type T = Int in type T = Bool in module M : { let x : T } = { let x = true } in !M.x|},
  );

/* The signature's [T] is the outer one, Int, but it is read in the
   module's scope, where the module's own [T], Bool, captures it: false
   errors. Part 1 reports only the item the signature does not declare
   (fixed by #2493 / Modules II part 1). */
let test_sig_annotation_not_captured_by_module_item =
  skip_known_bug(
    ~fixed_errors=1,
    "A signature annotation's type is not captured by the module's own type item",
    {|type T = Int in let m : { let x : T } = { type T = Bool; let x = 1 } in m.x + 1|},
  );

let tests = (
  "Statics.Modules",
  [
    /* Well-typed tests (Sections A, B) */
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
    test_limitation_label_mismatch_hole,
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
    /* A module's sum types, used outside it */
    test_module_sum_constructors_outside,
    test_module_sum_name_outside,
    test_module_sum_qualified_name,
    test_module_sum_payload,
    test_module_sum_in_another_module,
    test_error_module_sum_before,
    test_limitation_module_sum_outside_signature,
    test_module_sum_shadows_outer_type,
    test_limitation_module_sum_later_constructor_wins,
    test_module_sum_expected_type_picks_constructor,
    test_error_nested_module_sum_constructors,
    test_module_rebound_qualified_follows_later,
    test_error_shadowed_sum_name,
    test_error_rebound_module_sum,
    test_error_module_sum_not_exhaustive,
    test_module_sum_redefined_later_wins,
    test_error_module_sum_redefined_not_exhaustive,
    test_module_sum_redefined_qualified_agrees,
    test_error_module_sum_redefined_ctr_hidden,
    test_error_module_sum_redefined_as_alias_ctr_hidden,
    test_nested_module_name_does_not_shadow,
    test_error_nested_module_name_not_opened,
    test_nested_module_qualified_after_outer,
    test_error_module_type_then_same_named_module,
    test_module_module_then_same_named_type,
    test_error_module_base_type_ctrs_not_opened,
    test_error_two_modules_same_type_name_ctrs_apart,
    test_two_modules_same_type_name_latest_wins,
    test_module_type_named_like_module_qualified,
    test_module_type_named_like_module_ctrs_opened,
    test_module_ctr_named_like_module_field_access,
    test_error_opened_sum_does_not_escape,
    test_error_opened_alias_does_not_escape,
    test_opened_sum_usable_past_its_module,
    test_error_module_recursive_sum_names_redefined_type,
    test_module_recursive_sum_names_redefined_type,
    test_module_recursive_sum_redefined_type_not_captured,
    test_error_module_recursive_sum_redefined_type_not_captured,
    test_nested_module_type_redefined_item_not_captured,
    /* Qualified type access aliasing tests (Phase 1b) */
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
    test_module_shadowing_tvar_keeps_variable_types,
    test_module_shadowing_module_keeps_expected_type,
    test_nested_module_type_keeps_enclosing_item,
    test_module_recursive_type_keeps_earlier_item,
    test_let_of_variable_is_not_a_type_alias,
    test_let_of_variable_aliases_shadowed_type,
    test_module_sig_rechecked_unresolved,
    test_sig_annotation_not_captured_by_module_item,
  ],
);
