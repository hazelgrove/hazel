/* Equational laws for Hazel's module system.

   Five laws over pairs (s, t) of types, signatures or modules written in two
   ways, over all types and signatures the generators draw (aliases, chains,
   `poly` up to renaming, applied families vs one-step bodies for types,
   signatures, recursive ones, entries `R(a)..T`, unused and swapping
   parameters, computed signature routes from `Programs.gen_route`, a module
   and its own types one to three submodules deep, module aliases, functor
   applications and functor aliases, with arguments of every kind, especially
   abstract types behind one- to three-step paths):

   1. Equivalence: s = t both ways (assignment, contravariant argument,
      covariant result), reflexive, symmetric, and transitive over three
      spellings.
   2. Congruence: s = t inside every type former and every signature item,
      one and two deep.
   3. Interchangeable everywhere: the same verdict and type for a client with
      s and one with t (annotation, argument, definition, list, case, `==`,
      and leaving a module scope).
   4. Order independence: the verdict on an expression does not depend on
      what was checked before it, with or without an earlier use, in either
      order.
   5. Non-equivalence: abstract types of different sites, other arguments,
      other functors, another module's T of the same shape, and a manifest
      type for an abstract one stay different through every way of writing.

   Left out (not faults): subtyping (a module showing more members than the
   parameter is refused), functor application at a module literal in place of
   a path, results that name the parameter (#3838), programs with holes, and
   the three known faults gated by flags below. */

open Language;
module Laws = Test_ModuleNameLaws;
module Gen = QCheck.Gen;
let fmt = Printf.sprintf;

/* Known faults being repaired elsewhere. Flip to false once repaired. */
let known_recursive_submodule_at_arg = true; /* f(A) where a submodule is expected at R(A.N.T) and R is recursive */
let known_unused_param_escape = true; /* L(Int, m.U) refused as escaping though its parameter is not used */
let known_eleven_nestings_order = true; /* a chain of eleven nestings changes later verdicts */

/* -------------------------------------------------------------------------
   1. Checking helpers and verdict comparison (reusing Test_ModuleNameLaws)
   ------------------------------------------------------------------------- */

let is_limit_error = (errors: list(string)) =>
  List.exists(
    errors,
    ~f=String.is_substring(~substring=Haz3lcore.ErrorPrint.type_does_not_end),
  );

type verdict =
  | Clean(Laws.checked)
  | Limit
  | Refused(list(string));

let verdict_of = (source: string): verdict => {
  let c = Laws.check(source);
  if (List.is_empty(c.errors)) {
    Clean(c);
  } else if (is_limit_error(c.errors)) {
    Limit;
  } else {
    Refused(c.errors);
  };
};

let fail_prop = (property, source, why) =>
  Laws.fail(source, fmt("[%s] %s", property, why));

let accept = (~property, ~limit=?, source) =>
  switch (verdict_of(source)) {
  | Clean(c) => Some(c)
  | Limit =>
    Option.iter(limit, ~f=QuickAndSlow.reach);
    None;
  | Refused(errs) =>
    fail_prop(
      property,
      source,
      "unexpectedly refused:\n" ++ String.concat(~sep="\n", errs),
    )
  };

let refuse = (~property, source) =>
  switch (verdict_of(source)) {
  | Clean(_) => fail_prop(property, source, "unexpectedly accepted")
  | Limit
  | Refused(_) => ()
  };

let var_type = (c: Laws.checked, name: string) =>
  Id.Map.to_alist(c.infos)
  |> List.find_map(~f=((_, info: Info.t)) =>
       switch (info) {
       | InfoExp({ user_term: { term: Var(x), _ }, elab_syn_ty, ctx, _ })
           when String.equal(x, name) =>
         Some((ctx, elab_syn_ty))
       | _ => None
       }
     )
  |> Option.value_exn(~message="missing " ++ name ++ " in\n" ++ c.source);

/* Check two client expressions in the same preamble: both must have the same
   verdict, and when both are accepted their elaborated types must agree. */
let same_client = (~property, ~limit=?, pre, body_s, body_t) => {
  let src_s = pre ++ "let it = (" ++ body_s ++ ") in it";
  let src_t = pre ++ "let it = (" ++ body_t ++ ") in it";
  switch (verdict_of(src_s), verdict_of(src_t)) {
  | (Limit, _)
  | (_, Limit) => Option.iter(limit, ~f=QuickAndSlow.reach)
  | (Refused(_), Refused(_)) => ()
  | (Clean(_), Refused(errs)) =>
    fail_prop(
      property,
      src_s ++ "\n--- vs ---\n" ++ src_t,
      "first accepted, second refused:\n" ++ String.concat(~sep="\n", errs),
    )
  | (Refused(errs), Clean(_)) =>
    fail_prop(
      property,
      src_s ++ "\n--- vs ---\n" ++ src_t,
      "first refused, second accepted:\n" ++ String.concat(~sep="\n", errs),
    )
  | (Clean(_), Clean(_)) =>
    let both =
      pre
      ++ "let it_s = ("
      ++ body_s
      ++ ") in let it_t = ("
      ++ body_t
      ++ ") in (it_s, it_t)";
    switch (accept(~property, ~limit?, both)) {
    | None => ()
    | Some(c) =>
      let (_, ty_s) = var_type(c, "it_s");
      let (ctx, ty_t) = var_type(c, "it_t");
      if (!Typ.equal_up_to_aliases(ctx, ty_s, ty_t)) {
        fail_prop(
          property,
          both,
          fmt(
            "types differ:\n  s: %s\n  t: %s",
            Typ.pretty_print(ty_s),
            Typ.pretty_print(ty_t),
          ),
        );
      };
    };
  };
};

/* -------------------------------------------------------------------------
   2. Data structures for generated pairs
   ------------------------------------------------------------------------- */

/* Two spellings (s, t) of the same type, with a third spelling u for
   transitivity, all valid under [pre]. */
type typ_pair = {
  kind: string,
  pre: string,
  s: string,
  t: string,
  u: string,
};

/* A module path [m] and an equivalent strengthened signature [view], plus an
   alternate path [m2] and alternate view [view2] for symmetry and aliases. */
type mod_pair = {
  kind: string,
  pre: string,
  m: string,
  m2: string,
  view: string,
  view2: string,
};

/* A type pair inside a module scope `m : { type U }` (or `module M : { type U }`),
   with [may_escape] telling whether an equal type without the hidden name exists. */
type escape_pair = {
  kind: string,
  pre: string,
  s: string,
  t: string,
  witness: string,
  may_escape: bool,
};

/* Two types that must stay different under [pre]. */
type distinct_pair = {
  kind: string,
  pre: string,
  s: string,
  t: string,
};

/* A one-hole type or signature context `C[_]`. */
type context = {
  name: string,
  wrap: string => string,
};

/* -------------------------------------------------------------------------
   3. Properties — short, human-readable theorems
   ------------------------------------------------------------------------- */

let assign = (pre, from_ty, to_ty) =>
  fmt("%sfun (x : %s) -> (let y : %s = x in y)", pre, from_ty, to_ty);

let as_arg = (pre, from_ty, to_ty) =>
  fmt(
    "%sfun (f : (%s) -> Int) -> (let g : (%s) -> Int = f in g)",
    pre,
    from_ty,
    to_ty,
  );

let as_higher_arg = (pre, from_ty, to_ty) =>
  fmt(
    "%sfun (h : ((%s) -> Int) -> Int) -> (let h2 : ((%s) -> Int) -> Int = h in h2)",
    pre,
    from_ty,
    to_ty,
  );

let as_result = (pre, from_ty, to_ty) =>
  fmt(
    "%sfun (f : Int -> (%s)) -> (let g : Int -> (%s) = f in g)",
    pre,
    from_ty,
    to_ty,
  );

/* Law 1a: Every type is equal to itself. */
let prop_reflexive = (~limit=?, { pre, s, t, _ }: typ_pair) => {
  ignore(accept(~property="reflexive", ~limit?, assign(pre, s, s)));
  ignore(accept(~property="reflexive", ~limit?, assign(pre, t, t)));
};

/* Law 1b: Equal types accept one another in assignment in both directions. */
let prop_symmetric_assignment = (~limit=?, { pre, s, t, _ }: typ_pair) => {
  ignore(
    accept(~property="symmetric assignment", ~limit?, assign(pre, s, t)),
  );
  ignore(
    accept(~property="symmetric assignment", ~limit?, assign(pre, t, s)),
  );
};

/* Law 1c: Equal types are interchangeable in contravariant argument positions. */
let prop_contravariant_argument = (~limit=?, { pre, s, t, _ }: typ_pair) => {
  ignore(
    accept(~property="contravariant argument", ~limit?, as_arg(pre, s, t)),
  );
  ignore(
    accept(~property="contravariant argument", ~limit?, as_arg(pre, t, s)),
  );
  ignore(
    accept(
      ~property="contravariant higher-order",
      ~limit?,
      as_higher_arg(pre, s, t),
    ),
  );
};

/* Law 1d: Equal types are interchangeable in covariant result positions. */
let prop_covariant_result = (~limit=?, { pre, s, t, _ }: typ_pair) => {
  ignore(
    accept(~property="covariant result", ~limit?, as_result(pre, s, t)),
  );
  ignore(
    accept(~property="covariant result", ~limit?, as_result(pre, t, s)),
  );
};

/* Law 1e: Equality is transitive across three spellings s, t, u. */
let prop_transitive = (~limit=?, { pre, s, t, u, _ }: typ_pair) => {
  ignore(accept(~property="transitive s=t", ~limit?, assign(pre, s, t)));
  ignore(accept(~property="transitive t=u", ~limit?, assign(pre, t, u)));
  ignore(accept(~property="transitive s=u", ~limit?, assign(pre, s, u)));
  ignore(accept(~property="transitive u=s", ~limit?, assign(pre, u, s)));
  ignore(
    accept(
      ~property="transitive contravariant s=u",
      ~limit?,
      as_arg(pre, s, u),
    ),
  );
};

/* Law 1f: A module path satisfies its own strengthened signature in every
   binding, annotation, argument and container position. */
let prop_module_strengthening =
    (~limit=?, { pre, m, m2, view, view2, _ }: mod_pair) => {
  let check_at = (label, body) =>
    ignore(accept(~property=label, ~limit?, pre ++ body));
  check_at(
    "module strengthening argument",
    fmt("(fun (p : %s) -> 0)(%s)", view, m),
  );
  check_at(
    "module strengthening argument via alias",
    fmt("(fun (p : %s) -> 0)(%s)", view2, m),
  );
  check_at(
    "module strengthening alias at original view",
    fmt("(fun (p : %s) -> 0)(%s)", view, m2),
  );
  check_at("module strengthening let", fmt("let p : %s = %s in 0", view, m));
  check_at("module strengthening ascription", fmt("(%s : %s)", m2, view));
  check_at(
    "module strengthening module item",
    fmt("module P : %s = %s in 0", view2, m),
  );
  check_at(
    "module strengthening in list",
    fmt("(fun (ps : [%s]) -> 0)([%s, %s])", view, m, m2),
  );
  check_at(
    "module strengthening in submodule",
    fmt(
      "(fun (w : { module Sub : %s }) -> 0)({ module Sub = %s })",
      view,
      m2,
    ),
  );
};

/* Law 2a: Equal types remain equal inside any type former or signature item. */
let prop_congruent_one = (~limit=?, { pre, s, t, _ }: typ_pair, c: context) => {
  let cs = c.wrap(s);
  let ct = c.wrap(t);
  let prop = "congruence (" ++ c.name ++ ")";
  ignore(accept(~property=prop, ~limit?, assign(pre, cs, ct)));
  ignore(
    accept(~property=prop ++ " symmetric", ~limit?, assign(pre, ct, cs)),
  );
};

/* Law 2b: Equal types remain equal two contexts deep. */
let prop_congruent_two =
    (~limit=?, { pre, s, t, _ }: typ_pair, outer: context, inner: context) => {
  let cs = outer.wrap(inner.wrap(s));
  let ct = outer.wrap(inner.wrap(t));
  let prop = fmt("congruence 2-deep (%s o %s)", outer.name, inner.name);
  ignore(accept(~property=prop, ~limit?, assign(pre, cs, ct)));
  ignore(
    accept(~property=prop ++ " symmetric", ~limit?, assign(pre, ct, cs)),
  );
};

/* Law 3a: Annotating a value with s or t gives the same verdict and type. */
let prop_interchangeable_annotation = (~limit=?, { pre, s, t, _ }: typ_pair) =>
  same_client(
    ~property="interchangeable annotation",
    ~limit?,
    pre,
    fmt("fun (v : %s) -> (v : %s)", s, s),
    fmt("fun (v : %s) -> (v : %s)", s, t),
  );

/* Law 3b: Passing a value to a parameter annotated s or t gives the same
   verdict and type. */
let prop_interchangeable_argument = (~limit=?, { pre, s, t, _ }: typ_pair) =>
  same_client(
    ~property="interchangeable argument",
    ~limit?,
    pre,
    fmt("fun (v : %s) -> (fun (x : %s) -> x)(v)", s, s),
    fmt("fun (v : %s) -> (fun (x : %s) -> x)(v)", s, t),
  );

/* Law 3c: Defining a type alias as s or t gives the same verdict and type. */
let prop_interchangeable_definition = (~limit=?, { pre, s, t, _ }: typ_pair) => {
  same_client(
    ~property="interchangeable definition",
    ~limit?,
    pre,
    fmt("type D = %s in fun (v : %s) -> (let y : D = v in y)", s, s),
    fmt("type D = %s in fun (v : %s) -> (let y : D = v in y)", t, s),
  );
  same_client(
    ~property="interchangeable module definition",
    ~limit?,
    pre,
    fmt(
      "fun (v : %s) -> (module Wrap = { type D = %s; let x : D = v } in Wrap.x)",
      s,
      s,
    ),
    fmt(
      "fun (v : %s) -> (module Wrap = { type D = %s; let x : D = v } in Wrap.x)",
      s,
      t,
    ),
  );
};

/* Law 3d: Combining values of types s and t in a list gives the same verdict
   and type as two values of type s. */
let prop_interchangeable_list = (~limit=?, { pre, s, t, _ }: typ_pair) =>
  same_client(
    ~property="interchangeable list",
    ~limit?,
    pre,
    fmt("fun (x : %s, y : %s) -> [x, y]", s, s),
    fmt("fun (x : %s, y : %s) -> [x, y]", s, t),
  );

/* Law 3e: Returning values of types s and t across case arms gives the same
   verdict and type as returning s in both arms. */
let prop_interchangeable_case = (~limit=?, { pre, s, t, _ }: typ_pair) =>
  same_client(
    ~property="interchangeable case",
    ~limit?,
    pre,
    fmt(
      "fun (x : %s, y : %s) -> case true | true => x | false => y end",
      s,
      s,
    ),
    fmt(
      "fun (x : %s, y : %s) -> case true | true => x | false => y end",
      s,
      t,
    ),
  );

/* Law 3f: Comparing values with `==` gives the same verdict and type across
   (s, s), (t, t), and (s, t). */
let prop_interchangeable_equality = (~limit=?, { pre, s, t, _ }: typ_pair) => {
  same_client(
    ~property="interchangeable == (s,s vs t,t)",
    ~limit?,
    pre,
    fmt("fun (x : %s, y : %s) -> x == y", s, s),
    fmt("fun (x : %s, y : %s) -> x == y", t, t),
  );
  same_client(
    ~property="interchangeable == (s,s vs s,t)",
    ~limit?,
    pre,
    fmt("fun (x : %s, y : %s) -> x == y", s, s),
    fmt("fun (x : %s, y : %s) -> x == y", s, t),
  );
};

/* Law 3g: A type leaving a module scope is refused if and only if no equal
   type without the hidden name exists, and s and t agree on escape. */
let prop_interchangeable_escape =
    (~limit=?, { pre, s, t, witness, may_escape, _ }: escape_pair) => {
  let via_fun = ty =>
    fmt("%sfun (m : { type U; let u : U }) -> (%s : %s)", pre, witness, ty);
  let via_block = ty =>
    fmt(
      "%s(module m : { type U; let u : U } = { type U = Int; let u = 1 } in (%s : %s))",
      pre,
      witness,
      ty,
    );
  if (may_escape) {
    ignore(accept(~property="escape fun s", ~limit?, via_fun(s)));
    ignore(accept(~property="escape fun t", ~limit?, via_fun(t)));
    ignore(accept(~property="escape block s", ~limit?, via_block(s)));
    ignore(accept(~property="escape block t", ~limit?, via_block(t)));
    same_client(
      ~property="escape block same type",
      ~limit?,
      pre,
      fmt(
        "module m : { type U; let u : U } = { type U = Int; let u = 1 } in (%s : %s)",
        witness,
        s,
      ),
      fmt(
        "module m : { type U; let u : U } = { type U = Int; let u = 1 } in (%s : %s)",
        witness,
        t,
      ),
    );
  } else {
    refuse(~property="escape fun s refused", via_fun(s));
    refuse(~property="escape fun t refused", via_fun(t));
    refuse(~property="escape block s refused", via_block(s));
    refuse(~property="escape block t refused", via_block(t));
  };
};

/* Law 4a: The verdict on checking s = t does not change when another use of
   the same types is checked beforehand, or in the opposite order. */
let prop_order_independent =
    (~limit=?, pre: string, first: string, second: string) => {
  let alone = pre ++ second;
  let first_then_second = pre ++ "let _ = (" ++ first ++ ") in " ++ second;
  let second_then_first =
    pre ++ "let res = (" ++ second ++ ") in let _ = (" ++ first ++ ") in res";
  let ok_label =
    fun
    | Clean(_) => "clean"
    | Limit => "limit"
    | Refused(_) => "refused";
  let check_pair = (label, a, b) =>
    switch (verdict_of(a), verdict_of(b)) {
    | (Limit, _)
    | (_, Limit) => Option.iter(limit, ~f=QuickAndSlow.reach)
    | (Clean(_), Clean(_))
    | (Refused(_), Refused(_)) => ()
    | (va, vb) =>
      fail_prop(
        label,
        a ++ "\n--- vs ---\n" ++ b,
        fmt("verdicts differ: %s vs %s", ok_label(va), ok_label(vb)),
      )
    };
  check_pair(
    "order independence (alone vs after earlier)",
    alone,
    first_then_second,
  );
  check_pair(
    "order independence (first;second vs second;first)",
    first_then_second,
    second_then_first,
  );
};

/* Law 5: Distinct types stay different in both directions (assignment,
   contravariant argument, covariant result), after verifying each side alone
   is well-typed. */
let prop_distinct = (~limit=?, { pre, s, t, _ }: distinct_pair) => {
  switch (
    accept(~property="distinct sanity s", ~limit?, assign(pre, s, s)),
    accept(~property="distinct sanity t", ~limit?, assign(pre, t, t)),
  ) {
  | (None, _)
  | (_, None) => ()
  | (Some(_), Some(_)) =>
    refuse(~property="distinct s != t", assign(pre, s, t));
    refuse(~property="distinct t != s", assign(pre, t, s));
    refuse(~property="distinct arg s != t", as_arg(pre, s, t));
    refuse(~property="distinct arg t != s", as_arg(pre, t, s));
    refuse(~property="distinct result s != t", as_result(pre, s, t));
    refuse(~property="distinct result t != s", as_result(pre, t, s));
  };
};

/* -------------------------------------------------------------------------
   4. Ambient preamble & generators of arguments, contexts, and pairs
   ------------------------------------------------------------------------- */

/* A shared environment with base modules at depths 0..3, rival modules of the
   same shape, parameterized abstract types, applicative and polymorphic
   functors, aliases of both, and reusable type/signature families. */
let ambient = {|
type S0 = { type T; let x : T; let read : T -> Int } in
type S0m = { type T = Int; let x : T; let read : T -> Int } in
type S1 = { module N : S0 } in
type S2 = { module N : { module M : S0 } } in
type S3 = { module N : { module M : { module Q : S0 } } } in
type SP = { type T(a); let x : T(Int); let read : T(Int) -> Int } in
type SD = { type T; type V = [T]; let x : T; let xs : V } in
module A : S0 = { type T = Int; let x = 1; let read(n) = n } in
module B : S0 = { type T = Int; let x = 2; let read(n) = n } in
module A1 : S1 = { module N = { type T = Int; let x = 1; let read(n) = n } } in
module B1 : S1 = { module N = { type T = Int; let x = 2; let read(n) = n } } in
module A2 : S2 = { module N = { module M = { type T = Int; let x = 1; let read(n) = n } } } in
module B2 : S2 = { module N = { module M = { type T = Int; let x = 2; let read(n) = n } } } in
module A3 : S3 = { module N = { module M = { module Q = { type T = Int; let x = 1; let read(n) = n } } } } in
module B3 : S3 = { module N = { module M = { module Q = { type T = Int; let x = 2; let read(n) = n } } } } in
module AP : SP = { type T(a) = [a]; let x = [1]; let read(xs) = 0 } in
module BP : SP = { type T(a) = [a]; let x = [2]; let read(xs) = 0 } in
module AD : SD = { type T = Int; type V = [T]; let x = 1; let xs = [1] } in
module KA = A in
module KA2 = KA in
let ka = A in
module K1 = A1 in
module KN = A1.N in
module K2 = A2 in
module KM = A2.N.M in
module K3 = A3 in
module KQ = A3.N.M.Q in
module KAP = AP in
module F : S0 -> S0 = fun m -> ({ type T = Int; let x = 1; let read(n) = n } : S0) in
module G : S0 -> S0 = fun m -> ({ type T = Int; let x = 1; let read(n) = n } : S0) in
let f_alias = F in
module FMod = F in
module FDeep : S1 -> S1 = fun m -> ({ module N = { type T = Int; let x = 1; let read(n) = n } } : S1) in
let fdeep_alias = FDeep in
module FP : poly a -> S0 -> S0 = typfun a -> fun m -> ({ type T = Int; let x = 1; let read(n) = n } : S0) in
let fp_alias = FP in
module FC : Int -> S0 = fun n -> ({ type T = Int; let x = n; let read(k) = k } : S0) in
module Holder = { module F = F; module FP = FP } in
module HolderK = Holder in
type Id(a) = a in
type Wrap(a) = (val = a, tag = Bool) in
type Drop(a, b) = [a] in
type Swap(a, b) = (first = b, second = a) in
type Pair(a, b) = (a, b) in
type RecList(a) = + Nil + Cons(a, RecList(a)) in
type RecProd(a) = (h = a, t = [RecProd(a)]) in
type RecGrow(a) = (h = a, t = [RecGrow([a])]) in
type RecDrop(a, b) = (h = a, t = [RecDrop(a, b)]) in
type RecSwap(a, b) = (h = a, next = [RecSwap(b, a)]) in
type RecSig(a) = { type T = a; let x : T; let more : [RecSig(a)] } in
type RecSigM(a) = { type T = a; let x : T; module Next : RecSigM(a) } in
type RecSigG(a) = { type T = a; let x : T; module Next : RecSigG([a]) } in
type RecSigDrop(a, b) = { type T = a; let x : T; let more : [RecSigDrop(a, b)] } in
type RecSigSwap(a, b) = { type T = a; let x : T; module Next : RecSigSwap(b, a) } in
type RecAbsSig(a) = { type U; let x : a; let u : U; module Next : RecAbsSig(a) } in
type RecEntry(a) = (e0 = (v = a, next = [RecEntry(a)..e1]), e1 = [RecEntry(a)..e0]) in
type RecSigEntry(a) = { type E0 = (v = a, next = [RecSigEntry(a)..E1]); type E1 = [RecSigEntry(a)..E0] } in
type RecApEntry = { type E0(a) = (v = a, next = [RecApEntry..E1(a)]); type E1(a) = [RecApEntry..E0(a)] } in
|};

/* Arguments of every kind, heavily weighting abstract types behind 1..3 step
   module paths and functor calls. */
let abstract_args = [
  "A.T",
  "A1.N.T",
  "A2.N.M.T",
  "A3.N.M.Q.T",
  "AP.T(Int)",
  "AP.T(A1.N.T)",
  "AD.T",
  "F(A).T",
  "F(A1.N).T",
  "F(A2.N.M).T",
  "FDeep(A1).N.T",
  "FP@<Int>(A).T",
  "FP@<A1.N.T>(A).T",
  "F(F(A)).T",
  "FC(1).T",
];

let base_args = ["Int", "Bool", "String"];

let rec gen_arg = (depth, rs) => {
  Gen.(
    if (depth <= 0) {
      oneof_weighted(
        [(3, oneof_list(abstract_args)), (1, oneof_list(base_args))],
        rs,
      );
    } else {
      let sub = () => gen_arg(depth - 1, rs);
      switch (int_bound(9, rs)) {
      | 0
      | 1
      | 2 => oneof_list(abstract_args, rs)
      | 3 => "[" ++ sub() ++ "]"
      | 4 => fmt("(%s, %s)", sub(), sub())
      | 5 => fmt("(k = %s, v = %s)", sub(), oneof_list(base_args, rs))
      | 6 => fmt("(%s -> %s)", sub(), sub())
      | 7 => fmt("(+ Left(%s) + Right)", sub())
      | 8 => fmt("(poly p -> (p, %s))", sub())
      | _ =>
        oneof_list(
          [
            "S0",
            "S0m",
            fmt("{ type T = %s; let x : T }", sub()),
            fmt("{ type T; let x : %s }", sub()),
            fmt("{ module N : { type T = %s; let x : T } }", sub()),
          ],
          rs,
        )
      };
    }
  );
};

/* Every type former and signature item as a one-hole context. */
let all_contexts: list(context) = [
  {
    name: "list",
    wrap: x => "[" ++ x ++ "]",
  },
  {
    name: "pair left",
    wrap: x => fmt("(%s, Int)", x),
  },
  {
    name: "pair right",
    wrap: x => fmt("(Bool, %s)", x),
  },
  {
    name: "labeled tuple",
    wrap: x => fmt("(a = %s, b = Bool)", x),
  },
  {
    name: "tuple override",
    wrap: x => fmt("((a = Bool) ... (a = %s))", x),
  },
  {
    name: "tuple projection",
    wrap: x => fmt("(a = %s, b = Bool)..a", x),
  },
  {
    name: "arrow domain",
    wrap: x => fmt("((%s) -> Bool)", x),
  },
  {
    name: "arrow codomain",
    wrap: x => fmt("(Bool -> (%s))", x),
  },
  {
    name: "sum payload",
    wrap: x => fmt("(+ Tag(%s) + None_)", x),
  },
  {
    name: "poly domain",
    wrap: x => fmt("(poly p -> (%s) -> p)", x),
  },
  {
    name: "poly pair",
    wrap: x => fmt("(poly p -> (p, %s))", x),
  },
  {
    name: "applied family",
    wrap: x => fmt("Wrap(%s)", x),
  },
  {
    name: "recursive family",
    wrap: x => fmt("RecProd(%s)", x),
  },
  {
    name: "sig value item",
    wrap: x => fmt("{ let v : %s }", x),
  },
  {
    name: "sig manifest type item",
    wrap: x => fmt("{ type U = %s; let v : U }", x),
  },
  {
    name: "sig parameterized type item",
    wrap: x => fmt("{ type U(p) = (p, %s); let v : U(Int) }", x),
  },
  {
    name: "sig submodule item",
    wrap: x => fmt("{ module Sub : { let v : %s } }", x),
  },
  {
    name: "recursive signature family",
    wrap: x => fmt("RecSig(%s)", x),
  },
];

let gen_context = Gen.oneof_list(all_contexts);

/* Build a generator of equal type triples (s, t, u) covering every way listed
   in the specification, plus computed signature routes via Programs.gen_route. */
let gen_typ_pair: Gen.t(typ_pair) = rs => {
  open Gen;
  let arg1 = gen_arg(1, rs);
  let arg2 = gen_arg(0, rs);
  let arg3 = gen_arg(0, rs);
  switch (int_bound(17, rs)) {
  | 0 =>
    /* Alias and alias chain (2-3 steps, also inside a module) */
    let extra =
      fmt(
        "type U1 = %s in type U2 = U1 in module Al = { type U3 = U2 } in ",
        arg1,
      );
    {
      kind: "alias chain",
      pre: ambient ++ extra,
      s: arg1,
      t: "U2",
      u: "Al.U3",
    };
  | 1 =>
    /* poly up to alpha-renaming (single, multi, swapped, nested, in sig) */
    switch (int_bound(4, rs)) {
    | 0 => {
        kind: "poly renaming",
        pre: ambient,
        s: fmt("(poly a -> a -> (%s))", arg1),
        t: fmt("(poly b -> b -> (%s))", arg1),
        u: fmt("(poly z -> z -> (%s))", arg1),
      }
    | 1 => {
        kind: "poly swapped binders",
        pre: ambient,
        s: fmt("(poly a, b -> a -> b -> (%s))", arg1),
        t: fmt("(poly b, a -> b -> a -> (%s))", arg1),
        u: fmt("(poly x, y -> x -> y -> (%s))", arg1),
      }
    | 2 => {
        kind: "poly nested",
        pre: ambient,
        s: fmt("(poly a -> poly b -> (a, b, %s))", arg1),
        t: fmt("(poly b -> poly a -> (b, a, %s))", arg1),
        u: fmt("(poly x -> poly y -> (x, y, %s))", arg1),
      }
    | _ => {
        kind: "poly in signature",
        pre: ambient,
        s: fmt("{ type Z = %s; let f : poly a -> a -> (a, Z) }", arg1),
        t: fmt("{ type Z = %s; let f : poly b -> b -> (b, Z) }", arg1),
        u: fmt("{ type Z = %s; let f : poly c -> c -> (c, %s) }", arg1, arg1),
      }
    }
  | 2 =>
    /* Non-recursive type family applied vs body, curried & deferred */
    switch (int_bound(2, rs)) {
    | 0 => {
        kind: "family unfolded",
        pre: ambient,
        s: fmt("Wrap(%s)", arg1),
        t: fmt("(val = %s, tag = Bool)", arg1),
        u: fmt("Id(Wrap(%s))", arg1),
      }
    | _ => {
        kind: "deferred family",
        pre: ambient,
        s: fmt("Pair(%s, %s)", arg1, arg2),
        t: fmt("Pair(%s, _)(%s)", arg1, arg2),
        u: fmt("(%s, %s)", arg1, arg2),
      }
    }
  | 3 =>
    /* Recursive type family unfolded one and two steps (sum, prod, growing) */
    switch (int_bound(3, rs)) {
    | 0 => {
        kind: "recursive sum family",
        pre: ambient,
        s: fmt("RecList(%s)", arg1),
        t: fmt("(+ Nil + Cons(%s, RecList(%s)))", arg1, arg1),
        u:
          fmt(
            "(+ Nil + Cons(%s, (+ Nil + Cons(%s, RecList(%s)))))",
            arg1,
            arg1,
            arg1,
          ),
      }
    | 1 => {
        kind: "recursive prod family",
        pre: ambient,
        s: fmt("RecProd(%s)", arg1),
        t: fmt("(h = %s, t = [RecProd(%s)])", arg1, arg1),
        u:
          fmt(
            "(h = %s, t = [(h = %s, t = [RecProd(%s)])])",
            arg1,
            arg1,
            arg1,
          ),
      }
    | _ => {
        kind: "recursive growing family",
        pre: ambient,
        s: fmt("RecGrow(%s)", arg1),
        t: fmt("(h = %s, t = [RecGrow([%s])])", arg1, arg1),
        u:
          fmt(
            "(h = %s, t = [(h = [%s], t = [RecGrow([[%s]])])])",
            arg1,
            arg1,
            arg1,
          ),
      }
    }
  | 4 =>
    /* Recursive signature family unfolded one step (manifest, submodule,
       growing, abstract member) */
    switch (int_bound(4, rs)) {
    | 0 => {
        kind: "recursive sig family",
        pre: ambient,
        s: fmt("RecSig(%s)", arg1),
        t:
          fmt(
            "{ type T = %s; let x : T; let more : [RecSig(%s)] }",
            arg1,
            arg1,
          ),
        u:
          fmt(
            "{ type T = %s; let x : %s; let more : [RecSig(%s)] }",
            arg1,
            arg1,
            arg1,
          ),
      }
    | 1 => {
        kind: "recursive submodule sig",
        pre: ambient,
        s: fmt("RecSigM(%s)", arg1),
        t:
          fmt(
            "{ type T = %s; let x : T; module Next : RecSigM(%s) }",
            arg1,
            arg1,
          ),
        u:
          fmt(
            "{ type T = %s; let x : %s; module Next : { type T = %s; let x : T; module Next : RecSigM(%s) } }",
            arg1,
            arg1,
            arg1,
            arg1,
          ),
      }
    | 2 => {
        kind: "recursive growing sig",
        pre: ambient,
        s: fmt("RecSigG(%s)", arg1),
        t:
          fmt(
            "{ type T = %s; let x : T; module Next : RecSigG([%s]) }",
            arg1,
            arg1,
          ),
        u: fmt("Id(RecSigG(%s))", arg1),
      }
    | _ => {
        kind: "recursive abstract sig",
        pre: ambient,
        s: fmt("RecAbsSig(%s)", arg1),
        t:
          fmt(
            "{ type U; let x : %s; let u : U; module Next : RecAbsSig(%s) }",
            arg1,
            arg1,
          ),
        u: fmt("Id(RecAbsSig(%s))", arg1),
      }
    }
  | 5 =>
    /* Entries R(a)..T: tuple entry, signature entry, applied entry */
    switch (int_bound(3, rs)) {
    | 0 => {
        kind: "recursive tuple entry",
        pre: ambient,
        s: fmt("RecEntry(%s)..e0", arg1),
        t: fmt("(v = %s, next = [RecEntry(%s)..e1])", arg1, arg1),
        u: fmt("(v = %s, next = [[RecEntry(%s)..e0]])", arg1, arg1),
      }
    | 1 => {
        kind: "recursive sig entry",
        pre: ambient,
        s: fmt("RecSigEntry(%s)..E0", arg1),
        t: fmt("(v = %s, next = [RecSigEntry(%s)..E1])", arg1, arg1),
        u: fmt("(v = %s, next = [[RecSigEntry(%s)..E0]])", arg1, arg1),
      }
    | _ => {
        kind: "recursive applied entry",
        pre: ambient,
        s: fmt("RecApEntry..E0(%s)", arg1),
        t: fmt("(v = %s, next = [RecApEntry..E1(%s)])", arg1, arg1),
        u: fmt("(v = %s, next = [[RecApEntry..E0(%s)]])", arg1, arg1),
      }
    }
  | 6 =>
    /* Families with unused parameters (non-recursive, recursive type,
       recursive signature) */
    switch (int_bound(3, rs)) {
    | 0 => {
        kind: "unused param family",
        pre: ambient,
        s: fmt("Drop(%s, %s)", arg1, arg2),
        t: fmt("Drop(%s, %s)", arg1, arg3),
        u: fmt("[%s]", arg1),
      }
    | 1 => {
        kind: "unused param recursive type",
        pre: ambient,
        s: fmt("RecDrop(%s, %s)", arg1, arg2),
        t: fmt("RecDrop(%s, %s)", arg1, arg3),
        u: fmt("(h = %s, t = [RecDrop(%s, %s)])", arg1, arg1, arg2),
      }
    | _ => {
        kind: "unused param recursive sig",
        pre: ambient,
        s: fmt("RecSigDrop(%s, %s)", arg1, arg2),
        t: fmt("RecSigDrop(%s, %s)", arg1, arg3),
        u:
          fmt(
            "{ type T = %s; let x : T; let more : [RecSigDrop(%s, %s)] }",
            arg1,
            arg1,
            arg3,
          ),
      }
    }
  | 7 =>
    /* Families with swapping parameters (non-recursive, recursive type,
       recursive signature, equal-arg collapse) */
    switch (int_bound(4, rs)) {
    | 0 => {
        kind: "swapping non-recursive",
        pre: ambient,
        s: fmt("Swap(%s, %s)", arg1, arg2),
        t: fmt("(first = %s, second = %s)", arg2, arg1),
        u: fmt("Swap(%s, _)(%s)", arg1, arg2),
      }
    | 1 => {
        kind: "swapping recursive type",
        pre: ambient,
        s: fmt("RecSwap(%s, %s)", arg1, arg2),
        t: fmt("(h = %s, next = [RecSwap(%s, %s)])", arg1, arg2, arg1),
        u:
          fmt(
            "(h = %s, next = [(h = %s, next = [RecSwap(%s, %s)])])",
            arg1,
            arg2,
            arg1,
            arg2,
          ),
      }
    | 2 => {
        kind: "swapping recursive sig",
        pre: ambient,
        s: fmt("RecSigSwap(%s, %s)", arg1, arg2),
        t:
          fmt(
            "{ type T = %s; let x : T; module Next : RecSigSwap(%s, %s) }",
            arg1,
            arg2,
            arg1,
          ),
        u:
          fmt(
            "{ type T = %s; let x : T; module Next : { type T = %s; let x : T; module Next : RecSigSwap(%s, %s) } }",
            arg1,
            arg2,
            arg1,
            arg2,
          ),
      }
    | _ => {
        kind: "swapping equal-arg collapse",
        pre: ambient,
        s: fmt("RecSigSwap(%s, %s)", arg1, arg1),
        t: fmt("RecSigM(%s)", arg1),
        u:
          fmt(
            "{ type T = %s; let x : T; module Next : RecSigSwap(%s, %s) }",
            arg1,
            arg1,
            arg1,
          ),
      }
    }
  | 8 =>
    /* Module aliases K.T vs P.T across depths 1..4 */
    switch (int_bound(5, rs)) {
    | 0 => {
        kind: "module alias depth 1",
        pre: ambient,
        s: "A.T",
        t: "KA.T",
        u: "KA2.T",
      }
    | 1 => {
        kind: "let alias depth 1",
        pre: ambient,
        s: "A.T",
        t: "ka.T",
        u: "KA.T",
      }
    | 2 => {
        kind: "module alias depth 2",
        pre: ambient,
        s: "A1.N.T",
        t: "K1.N.T",
        u: "KN.T",
      }
    | 3 => {
        kind: "module alias depth 3",
        pre: ambient,
        s: "A2.N.M.T",
        t: "K2.N.M.T",
        u: "KM.T",
      }
    | _ => {
        kind: "module alias depth 4",
        pre: ambient,
        s: "A3.N.M.Q.T",
        t: "K3.N.M.Q.T",
        u: "KQ.T",
      }
    }
  | 9 =>
    /* Functor applications with module aliases and functor aliases */
    switch (int_bound(5, rs)) {
    | 0 => {
        kind: "functor app module alias",
        pre: ambient,
        s: "F(A).T",
        t: "F(KA).T",
        u: "F(ka).T",
      }
    | 1 => {
        kind: "functor alias",
        pre: ambient,
        s: "F(A).T",
        t: "f_alias(A).T",
        u: "FMod(KA).T",
      }
    | 2 => {
        kind: "functor submodule arg",
        pre: ambient,
        s: "F(A1.N).T",
        t: "f_alias(K1.N).T",
        u: "FMod(KN).T",
      }
    | 3 => {
        kind: "nested functor app",
        pre: ambient,
        s: "F(F(A)).T",
        t: "f_alias(F(KA)).T",
        u: "FMod(FMod(ka)).T",
      }
    | _ => {
        kind: "functor deep result",
        pre: ambient,
        s: "FDeep(A1).N.T",
        t: "fdeep_alias(K1).N.T",
        u: "FDeep(K1).N.T",
      }
    }
  | 10 =>
    /* Polymorphic functor with equal type arguments & functor/module aliases */
    let extra = fmt("type ArgA = %s in ", arg1);
    {
      kind: "poly functor equal args",
      pre: ambient ++ extra,
      s: fmt("FP@<%s>(A).T", arg1),
      t: "fp_alias@<ArgA>(KA).T",
      u: fmt("HolderK.FP@<Id(%s)>(ka).T", arg1),
    };
  | 11 =>
    /* Named functor result vs direct call vs aliased call */
    let extra = "module R1 = F(A) in module R2 = f_alias(KA) in ";
    {
      kind: "named functor result",
      pre: ambient ++ extra,
      s: "F(A).T",
      t: "R1.T",
      u: "R2.T",
    };
  | 12 =>
    /* Functor in a module under module alias */
    {
      kind: "functor in aliased module",
      pre: ambient,
      s: "Holder.F(A1.N).T",
      t: "HolderK.F(KN).T",
      u: "F(K1.N).T",
    }
  | 13 =>
    /* Parameterized abstract type with equal arguments */
    let extra = fmt("type ArgP = %s in ", arg1);
    {
      kind: "parameterized abstract",
      pre: ambient ++ extra,
      s: fmt("AP.T(%s)", arg1),
      t: "KAP.T(ArgP)",
      u: fmt("AP.T(Id(%s))", arg1),
    };
  | 14 =>
    /* Tuple projection and extension equalities */
    {
      kind: "tuple projection and extension",
      pre: ambient,
      s: arg1,
      t: fmt("((a = %s) ... (a = %s))..a", arg2, arg1),
      u: fmt("(a = %s, b = %s)..a", arg1, arg3),
    }
  | 15 =>
    /* Signature with reordered items & manifest sibling equation */
    {
      kind: "signature item order",
      pre: ambient,
      s: fmt("{ type T = %s; let x : T; let y : %s }", arg1, arg2),
      t: fmt("{ let y : %s; type T = %s; let x : T }", arg2, arg1),
      u: fmt("{ type T = %s; let y : %s; let x : %s }", arg1, arg2, arg1),
    }
  | 16 =>
    /* Computed signature via Programs.gen_route vs written-out signature */
    let route = Programs.gen_route(rs);
    let leaf = fmt("{ type T = %s; let x : T }", arg1);
    let direct =
      Programs.computed_box(~direct=true, ~argument=leaf, ~body="", route);
    let computed =
      Programs.computed_box(~direct=false, ~argument=leaf, ~body="", route);
    let written = computed.written(leaf);
    {
      kind: "computed signature route",
      pre: ambient ++ computed.intro,
      s: computed.view,
      t: written,
      u:
        String.equal(direct.intro, computed.intro)
          ? computed.view : fmt("Id(%s)", written),
    };
  | _ =>
    /* Sibling type equation inside a module with abstract type (AD.V = [AD.T]) */
    let extra = "module KAD = AD in ";
    {
      kind: "manifest sibling of abstract",
      pre: ambient ++ extra,
      s: "AD.V",
      t: "[AD.T]",
      u: "[KAD.T]",
    };
  };
};

/* Generator of module strengthening pairs: a module path m and its own types
   expected at depths 0..3, with aliases, functor calls, functor aliases,
   and recursive wrappers. */
let gen_mod_pair: Gen.t(mod_pair) = rs => {
  open Gen;
  let sig_for = t =>
    fmt("{ type T = %s; let x : T; let read : T -> Int }", t);
  let sig_for_flat = t =>
    fmt("{ type T = %s; let x : %s; let read : %s -> Int }", t, t, t);
  let choices =
    [
      {
        kind: "depth 0 module",
        pre: ambient,
        m: "A",
        m2: "KA",
        view: sig_for("A.T"),
        view2: sig_for_flat("KA2.T"),
      },
      {
        kind: "depth 1 whole module",
        pre: ambient,
        m: "A1",
        m2: "K1",
        view: fmt("{ module N : %s }", sig_for("A1.N.T")),
        view2: fmt("{ module N : %s }", sig_for_flat("KN.T")),
      },
      {
        kind: "depth 1 submodule",
        pre: ambient,
        m: "A1.N",
        m2: "KN",
        view: sig_for("A1.N.T"),
        view2: sig_for_flat("K1.N.T"),
      },
      {
        kind: "depth 2 whole module",
        pre: ambient,
        m: "A2",
        m2: "K2",
        view: fmt("{ module N : { module M : %s } }", sig_for("A2.N.M.T")),
        view2: fmt("{ module N : { module M : %s } }", sig_for_flat("KM.T")),
      },
      {
        kind: "depth 2 middle submodule",
        pre: ambient,
        m: "A2.N",
        m2: "K2.N",
        view: fmt("{ module M : %s }", sig_for("A2.N.M.T")),
        view2: fmt("{ module M : %s }", sig_for_flat("KM.T")),
      },
      {
        kind: "depth 2 leaf submodule",
        pre: ambient,
        m: "A2.N.M",
        m2: "KM",
        view: sig_for("A2.N.M.T"),
        view2: sig_for_flat("K2.N.M.T"),
      },
      {
        kind: "depth 3 whole module",
        pre: ambient,
        m: "A3",
        m2: "K3",
        view:
          fmt(
            "{ module N : { module M : { module Q : %s } } }",
            sig_for("A3.N.M.Q.T"),
          ),
        view2:
          fmt(
            "{ module N : { module M : { module Q : %s } } }",
            sig_for_flat("KQ.T"),
          ),
      },
      {
        kind: "depth 3 leaf submodule",
        pre: ambient,
        m: "A3.N.M.Q",
        m2: "KQ",
        view: sig_for("A3.N.M.Q.T"),
        view2: sig_for_flat("K3.N.M.Q.T"),
      },
      {
        kind: "functor application",
        pre: ambient,
        m: "F(A)",
        m2: "f_alias(KA)",
        view: sig_for("F(A).T"),
        view2: sig_for_flat("FMod(ka).T"),
      },
      {
        kind: "functor on submodule",
        pre: ambient,
        m: "F(A1.N)",
        m2: "FMod(KN)",
        view: sig_for("F(A1.N).T"),
        view2: sig_for_flat("f_alias(K1.N).T"),
      },
      {
        kind: "functor returning submodule",
        pre: ambient,
        m: "FDeep(A1)",
        m2: "fdeep_alias(K1)",
        view: fmt("{ module N : %s }", sig_for("FDeep(A1).N.T")),
        view2: fmt("{ module N : %s }", sig_for_flat("fdeep_alias(K1).N.T")),
      },
      {
        kind: "functor result submodule dot",
        pre: ambient,
        m: "FDeep(A1).N",
        m2: "fdeep_alias(K1).N",
        view: sig_for("FDeep(A1).N.T"),
        view2: sig_for_flat("FDeep(K1).N.T"),
      },
      {
        kind: "polymorphic functor call",
        pre: ambient,
        m: "FP@<A1.N.T>(A)",
        m2: "fp_alias@<KN.T>(KA)",
        view: sig_for("FP@<A1.N.T>(A).T"),
        view2: sig_for_flat("HolderK.FP@<K1.N.T>(ka).T"),
      },
      {
        kind: "parameterized abstract module",
        pre: ambient,
        m: "AP",
        m2: "KAP",
        view: "{ type T(a) = AP.T(a); let x : T(Int); let read : T(Int) -> Int }",
        view2: "{ type T(a) = KAP.T(a); let x : KAP.T(Int); let read : KAP.T(Int) -> Int }",
      },
      {
        kind: "dependent sibling module",
        pre: ambient,
        m: "AD",
        m2: "(let k = AD in k)",
        view: "{ type T = AD.T; type V = [AD.T]; let x : T; let xs : V }",
        view2: "{ type T = AD.T; type V = AD.V; let x : AD.T; let xs : [AD.T] }",
      },
    ]
    @ (
      known_recursive_submodule_at_arg
        ? []
        : [
          {
            kind: "recursive submodule expected at R(A1.N.T)",
            pre:
              ambient
              ++ "type RS(a) = { type T = a; let x : T; let read : T -> Int; let more : [RS(a)] } in "
              ++ "module AR : { module N : { type T; let x : T; let read : T -> Int; let more : [RS(T)] } } = "
              ++ "{ module N = { type T = Int; let x = 1; let read(n) = n; let more = [] } } in ",
            m: "AR",
            m2: "AR",
            view: "{ module N : RS(AR.N.T) }",
            view2: "{ module N : RS(AR.N.T) }",
          },
        ]
    );
  oneof_list(choices, rs);
};

/* Generator of escape pairs: types inside a scope with hidden `m.U`, some
   genuinely depending on `m.U` (must be refused) and some where `m.U` is
   unused or overridden (must be accepted). */
let gen_escape_pair: Gen.t(escape_pair) = rs => {
  open Gen;
  let may_escape_cases =
    [
      {
        kind: "unused non-recursive family param",
        pre: ambient,
        s: "Drop(Int, m.U)",
        t: "[Int]",
        witness: "[1]",
        may_escape: true,
      },
      {
        kind: "unused param behind alias",
        pre: ambient ++ "type Keep(a, b) = Drop(a, b) in ",
        s: "Keep(Bool, m.U)",
        t: "[Bool]",
        witness: "[true]",
        may_escape: true,
      },
      {
        kind: "overridden tuple field",
        pre: ambient,
        s: "((a = m.U) ... (a = Int))",
        t: "(a = Int)",
        witness: "(a = 1)",
        may_escape: true,
      },
      {
        kind: "projected unused tuple field",
        pre: ambient,
        s: "(a = Int, b = m.U)..a",
        t: "Int",
        witness: "1",
        may_escape: true,
      },
      {
        kind: "non-recursive sig entry dropping param",
        pre:
          ambient
          ++ "type SigDrop(a, b) = { type T = [a]; let keep : Int } in ",
        s: "SigDrop(Int, m.U)..T",
        t: "[Int]",
        witness: "[1]",
        may_escape: true,
      },
    ]
    @ (
      known_unused_param_escape
        ? []
        : [
          {
            kind: "unused recursive family param",
            pre: ambient,
            s: "RecDrop(Int, m.U)",
            t: "RecProd(Int)",
            witness: "(h = 1, t = [])",
            may_escape: true,
          },
          {
            kind: "unused recursive sig param",
            pre: ambient,
            s: "RecSigDrop(Int, m.U)",
            t: "RecSig(Int)",
            witness: "{ type T = Int; let x = 1; let more = [] }",
            may_escape: true,
          },
        ]
    );
  let must_refuse_cases = [
    {
      kind: "direct hidden type",
      pre: ambient,
      s: "m.U",
      t: "Id(m.U)",
      witness: "m.u",
      may_escape: false,
    },
    {
      kind: "hidden type in list",
      pre: ambient,
      s: "[m.U]",
      t: "Drop(m.U, Int)",
      witness: "[m.u]",
      may_escape: false,
    },
    {
      kind: "hidden type in recursive prod",
      pre: ambient,
      s: "RecProd(m.U)",
      t: "(h = m.U, t = [RecProd(m.U)])",
      witness: "(h = m.u, t = [])",
      may_escape: false,
    },
    {
      kind: "hidden type in swapped family",
      pre: ambient,
      s: "Swap(Int, m.U)",
      t: "(first = m.U, second = Int)",
      witness: "(first = m.u, second = 1)",
      may_escape: false,
    },
    {
      kind: "hidden type in recursive entry",
      pre: ambient,
      s: "RecEntry(m.U)..e0",
      t: "(v = m.U, next = [RecEntry(m.U)..e1])",
      witness: "(v = m.u, next = [])",
      may_escape: false,
    },
  ];
  oneof_list(may_escape_cases @ must_refuse_cases, rs);
};

/* Generator of order-independence scenarios: an earlier expression touching
   the same families/modules and a target expression to compare. */
let gen_order_case: Gen.t((string, string, string, string)) = rs => {
  open Gen;
  let pair = gen_typ_pair(rs);
  let target = assign("", pair.s, pair.t);
  let earlier_choices =
    [
      ("earlier use of same s", assign("", pair.s, pair.s)),
      ("earlier use of same t", assign("", pair.t, pair.t)),
      ("earlier reverse check", assign("", pair.t, pair.s)),
      ("earlier distinct check", assign("", "A.T", "A1.N.T")),
      (
        "earlier recursive depth 6",
        "fun (x : RecProd(RecProd(RecProd(RecProd(RecProd(RecProd(Int))))))) -> x",
      ),
      (
        "earlier entry chain depth 5",
        "fun (x : RecSigEntry(RecSigEntry(RecSigEntry(RecSigEntry(RecSigEntry(Int)..E0)..E0)..E0)..E0)..E0) -> x",
      ),
      (
        "earlier functor calls",
        "fun (x : F(A).T, y : F(B).T, z : FP@<A1.N.T>(A).T) -> (x, y, z)",
      ),
    ]
    @ (
      known_eleven_nestings_order
        ? []
        : [
          (
            "earlier 11-deep entry nesting",
            "type R11(a, b) = { type T = [a]; type Deep = R11(R11(R11(R11(R11(R11(R11(R11(R11(R11(R11(a, b)..T, b)..T, b)..T, b)..T, b)..T, b)..T, b)..T, b)..T, b)..T, b)..T, b)..T } in ([] : R11(Int, Int)..Deep)",
          ),
        ]
    );
  let (label, earlier) = oneof_list(earlier_choices, rs);
  (pair.kind ++ " / " ++ label, pair.pre, earlier, target);
};

/* Generator of distinct (non-equal) pairs, wrapped through every spelling
   way so that no alias, family, entry, poly, or module/functor alias can
   accidentally collapse distinct types. */
let gen_distinct_pair: Gen.t(distinct_pair) = rs => {
  open Gen;
  let core_pairs = [
    ("different sites depth 1", ambient, "A.T", "B.T"),
    ("different sites depth 2", ambient, "A1.N.T", "B1.N.T"),
    ("different sites depth 3", ambient, "A2.N.M.T", "B2.N.M.T"),
    ("different sites depth 4", ambient, "A3.N.M.Q.T", "B3.N.M.Q.T"),
    ("different depths", ambient, "A.T", "A1.N.T"),
    ("resealed module", ambient ++ "module R : S0 = A in ", "A.T", "R.T"),
    (
      "resealed submodule",
      ambient ++ "module R1 : S1 = A1 in ",
      "A1.N.T",
      "R1.N.T",
    ),
    ("other functor arg", ambient, "F(A).T", "F(B).T"),
    ("other functor submodule arg", ambient, "F(A1.N).T", "F(B1.N).T"),
    ("other deep functor arg", ambient, "FDeep(A1).N.T", "FDeep(B1).N.T"),
    (
      "other functor type arg base",
      ambient,
      "FP@<Int>(A).T",
      "FP@<Bool>(A).T",
    ),
    (
      "other functor type arg abstract",
      ambient,
      "FP@<A.T>(A).T",
      "FP@<B.T>(A).T",
    ),
    ("other functor constant arg", ambient, "FC(1).T", "FC(2).T"),
    ("other functor same arg", ambient, "F(A).T", "G(A).T"),
    ("other functor aliased arg", ambient, "f_alias(KA).T", "G(A).T"),
    ("other module param abstract", ambient, "AP.T(Int)", "BP.T(Int)"),
    ("other arg param abstract", ambient, "AP.T(Int)", "AP.T(Bool)"),
    ("other abstract arg param abstract", ambient, "AP.T(A.T)", "AP.T(B.T)"),
    ("manifest vs abstract depth 1", ambient, "A.T", "Int"),
    ("manifest vs abstract depth 2", ambient, "A1.N.T", "Int"),
    ("manifest vs abstract depth 3", ambient, "A2.N.M.T", "Int"),
    ("manifest vs abstract depth 4", ambient, "A3.N.M.Q.T", "Int"),
    ("manifest vs functor abstract", ambient, "F(A).T", "Int"),
    ("manifest vs param abstract", ambient, "AP.T(Int)", "[Int]"),
    (
      "manifest vs abstract signature",
      ambient,
      "{ type T = Int; let x : T; let read : T -> Int }",
      "{ type T = A.T; let x : T; let read : T -> Int }",
    ),
    (
      "two modules same shape",
      ambient,
      "{ type T = A.T; let x : T; let read : T -> Int }",
      "{ type T = B.T; let x : T; let read : T -> Int }",
    ),
    (
      "swapped recursive args",
      ambient,
      "RecSwap(A.T, B.T)",
      "RecSwap(B.T, A.T)",
    ),
    (
      "swapped recursive sig args",
      ambient,
      "RecSigSwap(A.T, B.T)",
      "RecSigSwap(B.T, A.T)",
    ),
    ("recursive prod diff arg", ambient, "RecProd(A.T)", "RecProd(B.T)"),
    (
      "recursive entry diff arg",
      ambient,
      "RecEntry(A1.N.T)..e0",
      "RecEntry(B1.N.T)..e0",
    ),
  ];
  let (kind, pre, u, v) = oneof_list(core_pairs, rs);
  /* Wrap both sides through an equal spelling transformation so every way
     of writing is tested on the non-equivalence side too. */
  switch (int_bound(9, rs)) {
  | 0 => {
      kind,
      pre,
      s: u,
      t: v,
    }
  | 1 =>
    let extra = fmt("type X1 = %s in type X2 = X1 in type Y1 = %s in ", u, v);
    {
      kind: kind ++ " via aliases",
      pre: pre ++ extra,
      s: "X2",
      t: "Y1",
    };
  | 2 => {
      kind: kind ++ " via family",
      pre,
      s: fmt("Wrap(%s)", u),
      t: fmt("(val = %s, tag = Bool)", v),
    }
  | 3 => {
      kind: kind ++ " via recursive family",
      pre,
      s: fmt("RecProd(%s)", u),
      t: fmt("(h = %s, t = [RecProd(%s)])", v, v),
    }
  | 4 => {
      kind: kind ++ " via recursive sig",
      pre,
      s: fmt("RecSig(%s)", u),
      t: fmt("{ type T = %s; let x : T; let more : [RecSig(%s)] }", v, v),
    }
  | 5 => {
      kind: kind ++ " via recursive entry",
      pre,
      s: fmt("RecSigEntry(%s)..E0", u),
      t: fmt("(v = %s, next = [RecSigEntry(%s)..E1])", v, v),
    }
  | 6 => {
      kind: kind ++ " via unused param",
      pre,
      s: fmt("Drop(%s, Int)", u),
      t: fmt("Drop(%s, Bool)", v),
    }
  | 7 => {
      kind: kind ++ " via poly",
      pre,
      s: fmt("(poly a -> a -> (%s))", u),
      t: fmt("(poly b -> b -> (%s))", v),
    }
  | _ =>
    let c = gen_context(rs);
    {
      kind: kind ++ " via " ++ c.name,
      pre,
      s: c.wrap(u),
      t: c.wrap(v),
    };
  };
};

/* -------------------------------------------------------------------------
   5. Laws — composing properties with QuickAndSlow counts and aims
   ------------------------------------------------------------------------- */

let law_equivalence = {
  let limit = QuickAndSlow.aim(~maximum=20, "hit the unfolding limit");
  QuickAndSlow.law(
    ~quick=3,
    ~count=300,
    ~parts=6,
    ~aims=[limit],
    "equal types are reflexive, symmetric, transitive and work contravariantly",
    QCheck.make(
      ~print=(p: typ_pair) => fmt("%s: %s = %s = %s", p.kind, p.s, p.t, p.u),
      gen_typ_pair,
    ),
    p => {
      prop_reflexive(~limit, p);
      prop_symmetric_assignment(~limit, p);
      prop_contravariant_argument(~limit, p);
      prop_covariant_result(~limit, p);
      prop_transitive(~limit, p);
      true;
    },
  );
};

let law_module_strengthening = {
  let limit = QuickAndSlow.aim(~maximum=10, "hit the unfolding limit");
  QuickAndSlow.law(
    ~quick=2,
    ~count=120,
    ~parts=4,
    ~aims=[limit],
    "a module satisfies its own strengthened signature across depths and aliases",
    QCheck.make(
      ~print=(mp: mod_pair) => fmt("%s: %s at %s", mp.kind, mp.m, mp.view),
      gen_mod_pair,
    ),
    mp => {
      prop_module_strengthening(~limit, mp);
      true;
    },
  );
};

let law_congruence = {
  let limit = QuickAndSlow.aim(~maximum=20, "hit the unfolding limit");
  let gen = {
    open Gen;
    let+ p = gen_typ_pair
    and+ c1 = gen_context
    and+ c2 = gen_context;
    (p, c1, c2);
  };
  QuickAndSlow.law(
    ~quick=2,
    ~count=300,
    ~parts=6,
    ~aims=[limit],
    "equal types stay equal inside every type former and signature item, one and two deep",
    QCheck.make(
      ~print=
        ((p: typ_pair, c1, c2)) =>
          fmt(
            "%s inside %s o %s: %s = %s",
            p.kind,
            c1.name,
            c2.name,
            p.s,
            p.t,
          ),
      gen,
    ),
    ((p, c1, c2)) => {
      prop_congruent_one(~limit, p, c1);
      prop_congruent_two(~limit, p, c1, c2);
      true;
    },
  );
};

let law_interchangeable = {
  let limit = QuickAndSlow.aim(~maximum=20, "hit the unfolding limit");
  QuickAndSlow.law(
    ~quick=2,
    ~count=240,
    ~parts=6,
    ~aims=[limit],
    "equal types are interchangeable in annotations, arguments, definitions, lists, cases and ==",
    QCheck.make(
      ~print=(p: typ_pair) => fmt("%s: %s = %s", p.kind, p.s, p.t),
      gen_typ_pair,
    ),
    p => {
      prop_interchangeable_annotation(~limit, p);
      prop_interchangeable_argument(~limit, p);
      prop_interchangeable_definition(~limit, p);
      prop_interchangeable_list(~limit, p);
      prop_interchangeable_case(~limit, p);
      prop_interchangeable_equality(~limit, p);
      true;
    },
  );
};

let law_escape = {
  let limit = QuickAndSlow.aim(~maximum=10, "hit the unfolding limit");
  QuickAndSlow.law(
    ~quick=2,
    ~count=120,
    ~parts=4,
    ~aims=[limit],
    "a type leaves a module scope iff an equal type without the hidden name exists",
    QCheck.make(
      ~print=
        (ep: escape_pair) =>
          fmt("%s (%b): %s = %s", ep.kind, ep.may_escape, ep.s, ep.t),
      gen_escape_pair,
    ),
    ep => {
      prop_interchangeable_escape(~limit, ep);
      true;
    },
  );
};

let law_order_independence = {
  let limit = QuickAndSlow.aim(~maximum=20, "hit the unfolding limit");
  QuickAndSlow.law(
    ~quick=2,
    ~count=200,
    ~parts=5,
    ~aims=[limit],
    "the verdict on an expression does not depend on what was checked before it",
    QCheck.make(~print=((label, _, _, _)) => label, gen_order_case),
    ((_, pre, first, second)) => {
      prop_order_independent(~limit, pre, first, second);
      true;
    },
  );
};

let law_distinct = {
  let limit = QuickAndSlow.aim(~maximum=10, "hit the unfolding limit");
  QuickAndSlow.law(
    ~quick=3,
    ~count=300,
    ~parts=6,
    ~aims=[limit],
    "distinct abstract and manifest types stay different through every way of writing",
    QCheck.make(
      ~print=(np: distinct_pair) => fmt("%s: %s != %s", np.kind, np.s, np.t),
      gen_distinct_pair,
    ),
    np => {
      prop_distinct(~limit, np);
      true;
    },
  );
};

let tests = (
  "Module equality laws",
  List.concat([
    law_equivalence,
    law_module_strengthening,
    law_congruence,
    law_interchangeable,
    law_escape,
    law_order_independence,
    law_distinct,
  ]),
);
