/* Equational laws for Hazel's module system.

   Laws over pairs (s, t) of types, signatures or modules written in two
   ways, over all types and signatures the generators draw (aliases, chains,
   `poly` up to renaming, applied families vs one-step bodies for types,
   signatures, recursive ones, coinductively equal recursive definitions,
   entries `R(a)..T`, unused and swapping parameters, computed signature
   routes from `Programs.gen_route`, a module and its own types one to three
   submodules deep, module aliases, functor applications and functor aliases,
   with arguments of every kind, especially abstract types behind one- to
   three-step paths):

   1. Equivalence: s = t both ways (assignment, contravariant argument,
      covariant result), reflexive, symmetric, and transitive over three
      spellings; and module strengthening across depths, aliases and functors.
   2. Congruence: s = t inside every type former and every signature item,
      one and two deep.
      3. Interchangeable everywhere: the same verdict and type for a client with
      s and one with t (annotation, argument, definition, list, case, `==`,
      the result of a function whose parameter it names, and leaving a module
      scope).
   4. Order independence: the verdict on an expression does not depend on
      what was checked before it, with or without an earlier use, in either
      order (both in one program and across checks sharing a context).
   5. Non-equivalence: abstract types of different sites, other arguments,
      other functors, another module's T of the same shape, and a manifest
      type for an abstract one stay different through every way of writing.
   6. No subtyping: where no module is known by a path, a type is taken exactly
      if it is equal.
      7. Names: `let y = Q in y` is `Q`, as a function and as an argument.
   8. Leaving a scope: a program gives the same type wherever a `let` in it
      stands, but for one under a function, in a list or in a branch; with a
      path put in for its name; and as every branch of a `case`.

   Types are the same if they are equal up to what the things are called whose
   names have ended.

      Left out (not faults): functor application at a module literal in place of
   a path, and programs with holes. */

open Language;
module Laws = Test_ModuleNameLaws;
module Gen = QCheck.Gen;
let fmt = Printf.sprintf;

/* -------------------------------------------------------------------------
   1. Checking helpers and verdict comparison (reusing Test_ModuleNameLaws)
   ------------------------------------------------------------------------- */

let is_limit_error = (errors: list(string)) =>
  List.exists(
    errors,
    ~f=
      String.is_substring(~substring=Haz3lcore.ErrorPrint.comparison_stopped),
  );

type verdict =
  | Clean(Laws.checked)
  | Limit
  | Refused(list(string));

let verdict_of = (~ctx=?, source: string): verdict => {
  let c = Laws.check(~ctx?, source);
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

let accept = (~property, ~limit=?, ~ctx=?, source) =>
  switch (verdict_of(~ctx?, source)) {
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

let refuse = (~property, ~ctx=?, source) =>
  switch (verdict_of(~ctx?, source)) {
  | Clean(_) => fail_prop(property, source, "unexpectedly accepted")
  | Limit
  | Refused(_) => ()
  };

let var_type = (c: Laws.checked, name: string) =>
  Id.Map.to_alist(c.infos)
  |> List.find_map(~f=((_, info: Info.t)) =>
       switch (info) {
       | InfoExp({
           user_term: { term: Var(x), _ },
           elab_syn_ty,
           ctx,
           known,
           _,
         })
           when String.equal(x, name) =>
         Some((ctx, elab_syn_ty, known))
       /* Only variable occurrences carry the type we inspect. */
       | _ => None
       }
     )
  |> Option.value_exn(~message="missing " ++ name ++ " in\n" ++ c.source);

/* [ty], of a thing of which [known] is, with a number for each different type of a thing
   whose name has ended, in the order in which they occur. One that is a member is called
   by it, as at the end of a module: a `let` that ends leaves it its hidden name, so
   `{ module I = M; let v = M.x }` says of v `I.T` or `M.T` by where M ended. */
let hidden_numbered = (ctx, ty: Typ.t, known): Typ.t => {
  let seen = ref([]);
  let number = ty =>
    switch (
      List.findi(seen^, ~f=(_, other) =>
        Typ.equal_up_to_aliases(ctx, ty, other)
      )
    ) {
    | Some((i, _)) => i
    | None =>
      seen := seen^ @ [ty];
      List.length(seen^) - 1;
    };
  let rec go = (ty: Typ.t): Typ.t =>
    switch (ty.term) {
    | Path(Select(_, TypeStep, _)) =>
      let ty = TypWalk.map_path_types(go, ty);
      List.is_empty(TypWalk.hidden_in(ty))
        ? ty
        : Typ.fresh(Var(TyVar.of_written(fmt("hidden%d", number(ty)))));
    | _ => TypWalk.map_parts(go, ty)
    };
  Path.of_members(ctx, ~siblings=Ctx.TyVarMap.empty, known, ty)
  |> Typ.normalize(ctx)
  |> go;
};

/* Check two client expressions under [pre]: both must give the same verdict,
   and when both are accepted their elaborated types must agree. */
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
      let (_, ty_s, known_s) = var_type(c, "it_s");
      let (ctx, ty_t, known_t) = var_type(c, "it_t");
      if (!
            Typ.equal_up_to_aliases(
              ctx,
              hidden_numbered(ctx, ty_s, known_s),
              hidden_numbered(ctx, ty_t, known_t),
            )) {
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

/* A type pair inside a scope with hidden `m.U`, with [may_escape] telling
   whether an equal type without the hidden name exists. */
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
  pre: string,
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

/* Law 1f: A module path satisfies its own strengthened signature in argument,
   let, module, ascription, parenthesized, list and submodule positions. */
let prop_module_strengthening =
    (~limit=?, { pre, m, m2, view, view2, _ }: mod_pair) => {
  let places = [
    (
      "module strengthening argument",
      fmt("(fun (p : %s) -> 0)(%s)", view, m),
    ),
    (
      "module strengthening parenthesized argument",
      fmt("(fun (p : %s) -> 0)((%s))", view, m),
    ),
    (
      "module strengthening argument via alias view",
      fmt("(fun (p : %s) -> 0)(%s)", view2, m),
    ),
    (
      "module strengthening alias at original view",
      fmt("(fun (p : %s) -> 0)(%s)", view, m2),
    ),
    ("module strengthening let", fmt("let p : %s = %s in 0", view, m)),
    (
      "module strengthening ascription",
      fmt("let _ = (%s : %s) in 0", m2, view),
    ),
    (
      "module strengthening module item",
      fmt("module P : %s = %s in 0", view2, m),
    ),
    (
      "module strengthening in list",
      fmt("(fun (ps : [%s]) -> 0)([%s, %s])", view, m, m2),
    ),
    (
      "module strengthening in submodule",
      fmt(
        "(fun (w : { module Sub : %s }) -> 0)({ module Sub = %s })",
        view,
        m2,
      ),
    ),
    (
      "module strengthening in case pattern",
      fmt("case %s | cp => (fun (p : %s) -> 0)(cp) end", m, view2),
    ),
  ];
  QuickAndSlow.share(~quick=3, ~key=m ++ view, places)
  |> List.iter(~f=((label, body)) =>
       ignore(accept(~property=label, ~limit?, pre ++ body))
     );
};

/* Law 2a: Equal types remain equal inside any type former or signature item. */
let prop_congruent_one = (~limit=?, { pre, s, t, _ }: typ_pair, c: context) => {
  let full_pre = pre ++ c.pre;
  let cs = c.wrap(s);
  let ct = c.wrap(t);
  let prop = "congruence (" ++ c.name ++ ")";
  ignore(accept(~property=prop, ~limit?, assign(full_pre, cs, ct)));
  ignore(
    accept(
      ~property=prop ++ " symmetric",
      ~limit?,
      assign(full_pre, ct, cs),
    ),
  );
};

/* Law 2b: Equal types remain equal two contexts deep. */
let prop_congruent_two =
    (~limit=?, { pre, s, t, _ }: typ_pair, outer: context, inner: context) => {
  let full_pre =
    String.equal(outer.pre, inner.pre)
      ? pre ++ outer.pre : pre ++ outer.pre ++ inner.pre;
  let cs = outer.wrap(inner.wrap(s));
  let ct = outer.wrap(inner.wrap(t));
  let prop = fmt("congruence 2-deep (%s o %s)", outer.name, inner.name);
  ignore(accept(~property=prop, ~limit?, assign(full_pre, cs, ct)));
  ignore(
    accept(
      ~property=prop ++ " symmetric",
      ~limit?,
      assign(full_pre, ct, cs),
    ),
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

/* A call without a path works exactly when the result can do without the
   parameter. A module's own scope may still leave a hidden name. */
let prop_interchangeable_escape =
    (~limit=?, { pre, s, t, witness, may_escape, _ }: escape_pair) => {
  let via_fun = ty => {
    let source =
      pre
      ++ fmt(
           "type Input={type U;let u:U} in fun (x:Input,y:Input) -> (fun (m:Input) -> (%s:%s))(if true then x else y)",
           witness,
           ty,
         );
    switch (verdict_of(source)) {
    | Clean(_) when may_escape => ()
    | Refused([error])
        when
          !may_escape
          && String.is_substring(
               error,
               ~substring=Haz3lcore.ErrorPrint.result_path,
             ) =>
      ()
    | Limit => Option.iter(limit, ~f=QuickAndSlow.reach)
    | Clean(_) => fail_prop("a path is needed", source, "accepted")
    | Refused(errors) =>
      fail_prop("a path is needed", source, String.concat(~sep="\n", errors))
    };
  };
  let block = ty =>
    fmt(
      "module m : { type U; let u : U } = { type U = Int; let u = 1 } in (%s : %s)",
      witness,
      ty,
    );
  let via_block = ty => fmt("%slet res = (%s) in res", pre, block(ty));
  let through_block = () => {
    ignore(accept(~property="escape block s", ~limit?, via_block(s)));
    ignore(accept(~property="escape block t", ~limit?, via_block(t)));
    same_client(
      ~property="escape block same type",
      ~limit?,
      pre,
      block(s),
      block(t),
    );
  };
  let through_function = () => List.iter([s, t], ~f=via_fun);
  QuickAndSlow.share(
    ~quick=1,
    ~key=s ++ t,
    [through_block, through_function],
  )
  |> List.iter(~f=check => check());
};

/* Law 4: The verdict on an expression does not depend on what was checked
   before it, with or without an earlier check, in either order, both within
   one program (when [first] is well-typed) and across separate checks
   sharing the same preamble context. */
let prop_order_independent =
    (~limit=?, ~first_valid: bool, pre: string, first: string, second: string) => {
  let ok_label =
    fun
    | Clean(_) => "clean"
    | Limit => "limit"
    | Refused(_) => "refused";
  let agree = (label, src_a, va, src_b, vb) =>
    switch (va, vb) {
    | (Limit, _)
    | (_, Limit) => Option.iter(limit, ~f=QuickAndSlow.reach)
    | (Clean(_), Clean(_))
    | (Refused(_), Refused(_)) => ()
    | (Clean(_), Refused(_))
    | (Refused(_), Clean(_)) =>
      fail_prop(
        label,
        src_a ++ "\n--- vs ---\n" ++ src_b,
        fmt("verdicts differ: %s vs %s", ok_label(va), ok_label(vb)),
      )
    };
  let in_one_program = () => {
    let alone = pre ++ second;
    let first_then_second = pre ++ "let _ = (" ++ first ++ ") in " ++ second;
    let second_then_first =
      pre ++ "let res = (" ++ second ++ ") in let _ = (" ++ first ++ ") in res";
    let v_alone = verdict_of(alone);
    let v_12 = verdict_of(first_then_second);
    let v_21 = verdict_of(second_then_first);
    agree(
      "order independence (alone vs after earlier)",
      alone,
      v_alone,
      first_then_second,
      v_12,
    );
    agree(
      "order independence (first;second vs second;first)",
      first_then_second,
      v_12,
      second_then_first,
      v_21,
    );
  };
  /* Also test sharing the preamble's Ctx.t (including any mutable caches on
     its type definitions) across two separate checks in both orders. */
  let in_one_ctx = () => {
    let ctx_of_pre = () => {
      let c = Laws.check(pre ++ "let it = 0 in it");
      let (ctx, _, _) = var_type(c, "it");
      ctx;
    };
    let ctx1 = ctx_of_pre();
    let v_fresh = verdict_of(~ctx=ctx1, second);
    let ctx2 = ctx_of_pre();
    ignore(verdict_of(~ctx=ctx2, first));
    let v_after = verdict_of(~ctx=ctx2, second);
    agree(
      "order independence (shared ctx: fresh vs after earlier)",
      pre ++ second,
      v_fresh,
      pre ++ "/* after: " ++ first ++ " */ " ++ second,
      v_after,
    );
  };
  QuickAndSlow.share(
    ~quick=1,
    ~key=first ++ second,
    first_valid ? [in_one_program, in_one_ctx] : [in_one_ctx],
  )
  |> List.iter(~f=check => check());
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
    QuickAndSlow.share(
      ~quick=2,
      ~key=s ++ t,
      [
        ("distinct s != t", assign(pre, s, t)),
        ("distinct t != s", assign(pre, t, s)),
        ("distinct arg s != t", as_arg(pre, s, t)),
        ("distinct arg t != s", as_arg(pre, t, s)),
        ("distinct result s != t", as_result(pre, s, t)),
        ("distinct result t != s", as_result(pre, t, s)),
      ],
    )
    |> List.iter(~f=((property, source)) => refuse(~property, source))
  };
};

/* Law 6: There is no subtyping. Where no module is known by a path, a value is
   taken at a type exactly if its own type is equal to it: an argument that is
   the result of a call, and what a function takes or gives, or a list holds. */
let prop_no_subtyping = (~limit=?, ~equal, pre, s, t) => {
  let taken = (label, source) =>
    equal
      ? ignore(accept(~property=label, ~limit?, source))
      : refuse(~property=label, source);
  QuickAndSlow.share(
    ~quick=1,
    ~key=s ++ t,
    [
      (
        "the result of a call as an argument",
        fmt(
          "%sfun (gives : Int -> (%s)) -> fun (takes : (%s) -> Int) -> takes(gives(1 + 1))",
          pre,
          s,
          t,
        ),
      ),
      ("a function's argument", as_arg(pre, s, t)),
      ("a function's result", as_result(pre, s, t)),
      (
        "a list's element",
        fmt("%sfun (x : [%s]) -> (let y : [%s] = x in y)", pre, s, t),
      ),
    ],
  )
  |> List.iter(~f=((label, source)) => taken(label, source));
};

/* Law 6b: Nor is there subtyping where the module has a name: it shows a type that
   the parameter hides, or has a member that it does not list. */
let prop_no_subtyping_at_a_name = (~limit=?, ~equal, pre, s, t) => {
  let source =
    fmt("%sfun (m : %s) -> fun (takes : (%s) -> Int) -> takes(m)", pre, s, t);
  equal
    ? ignore(accept(~property="a name as an argument", ~limit?, source))
    : refuse(~property="a name as an argument", source);
};

/* Law 7: A name for a module, and nothing else, changes no verdict and no type:
   neither for the function of a call nor for its argument. */
let prop_named_module = (~limit=?, pre, client, f, arg) => {
  let named = q => fmt("(let y = %s in y)", q);
  let same = (f2, arg2) =>
    same_client(
      ~property="a name for a module",
      ~limit?,
      pre,
      client(f, arg),
      client(f2, arg2),
    );
  QuickAndSlow.share(
    ~quick=1,
    ~key=client(f, arg),
    [(named(f), arg), (f, named(arg)), (named(f), named(arg))],
  )
  |> List.iter(~f=((f2, arg2)) => same(f2, arg2));
};

/* -------------------------------------------------------------------------
   4. Minimal building blocks and generators of arguments, contexts & pairs
   ------------------------------------------------------------------------- */

/* Small, targeted declarations — each generated program includes only what
   it references, keeping every check fast and counterexamples tiny. */
let sig0 = "{ type T; let x : T; let read : T -> Int }";
let mod0 = "{ type T = Int; let x = 1; let read(n) = n }";
let mod0_b = "{ type T = Int; let x = 2; let read(n) = n }";

let decl_a0 = fmt("module A : %s = %s in ", sig0, mod0);
let decl_a1 =
  fmt("module A1 : { module N : %s } = { module N = %s } in ", sig0, mod0);
let decl_a2 =
  fmt(
    "module A2 : { module N : { module M : %s } } = { module N = { module M = %s } } in ",
    sig0,
    mod0,
  );
let decl_a3 =
  fmt(
    "module A3 : { module N : { module M : { module Q : %s } } } = { module N = { module M = { module Q = %s } } } in ",
    sig0,
    mod0,
  );
let decl_ap = "module AP : { type T(a); let x : T(Int); let read : T(Int) -> Int } = { type T(a) = [a]; let x = [1]; let read(xs) = 0 } in ";
let decl_f =
  fmt("module F : %s -> %s = fun m -> (%s : %s) in ", sig0, sig0, mod0, sig0);
let decl_fp =
  fmt(
    "module FP : poly a -> %s -> %s = typfun a -> fun m -> (%s : %s) in ",
    sig0,
    sig0,
    mod0,
    sig0,
  );
let decl_fdeep =
  fmt(
    "module FDeep : { module N : %s } -> { module N : %s } = fun m -> ({ module N = %s } : { module N : %s }) in ",
    sig0,
    sig0,
    mod0,
    sig0,
  );

let decl_pair =
  fmt("module Pair(x:%s,y:%s):%s=%s in ", sig0, sig0, sig0, mod0);

/* A minimal argument: the declarations it needs plus its type spelling. */
type arg = {
  pre: string,
  ty: string,
};

let merge_pre = (p1, p2) => String.equal(p1, p2) ? p1 : p1 ++ p2;

let abstract_atoms: list(arg) = [
  {
    pre: decl_a0 ++ decl_pair,
    ty: "Pair(A, A).T",
  },
  {
    pre: decl_a0,
    ty: "A.T",
  },
  {
    pre: decl_a1,
    ty: "A1.N.T",
  },
  {
    pre: decl_a2,
    ty: "A2.N.M.T",
  },
  {
    pre: decl_a3,
    ty: "A3.N.M.Q.T",
  },
  {
    pre: decl_ap,
    ty: "AP.T(Int)",
  },
  {
    pre: decl_a1 ++ decl_ap,
    ty: "AP.T(A1.N.T)",
  },
  {
    pre: decl_a0 ++ decl_f,
    ty: "F(A).T",
  },
  {
    pre: decl_a1 ++ decl_f,
    ty: "F(A1.N).T",
  },
  {
    pre: decl_a2 ++ decl_f,
    ty: "F(A2.N.M).T",
  },
  {
    pre: decl_a1 ++ decl_fdeep,
    ty: "FDeep(A1).N.T",
  },
  {
    pre: decl_a0 ++ decl_a1 ++ decl_fp,
    ty: "FP@<A1.N.T>(A).T",
  },
  {
    pre: decl_a0 ++ decl_f,
    ty: "F(F(A)).T",
  },
];

let base_atoms: list(arg) = [
  {
    pre: "",
    ty: "Int",
  },
  {
    pre: "",
    ty: "Bool",
  },
  {
    pre: "",
    ty: "String",
  },
];

/* Draw an argument of any kind, weighting abstract types behind 1..3 step
   module paths and functor calls. */
let gen_arg = (rs): arg => {
  open Gen;
  let atom =
    oneof_weighted(
      [(3, oneof_list(abstract_atoms)), (1, oneof_list(base_atoms))],
      rs,
    );
  let base = oneof_list(["Int", "Bool", "String"], rs);
  switch (int_bound(9, rs)) {
  | 0
  | 1
  | 2 => atom
  | 3 => {
      pre: atom.pre,
      ty: "[" ++ atom.ty ++ "]",
    }
  | 4 => {
      pre: atom.pre,
      ty: fmt("(%s, %s)", atom.ty, base),
    }
  | 5 => {
      pre: atom.pre,
      ty: fmt("(k = %s, v = %s)", atom.ty, base),
    }
  | 6 => {
      pre: atom.pre,
      ty: fmt("((%s) -> %s)", atom.ty, base),
    }
  | 7 => {
      pre: atom.pre,
      ty: fmt("(+ Left(%s) + Right)", atom.ty),
    }
  | 8 => {
      pre: atom.pre,
      ty: fmt("(poly p -> (p, %s))", atom.ty),
    }
  | _ =>
    let sig_body =
      oneof_list(
        [
          fmt("{ type T = %s; let x : T }", atom.ty),
          fmt("{ type U; let x : %s }", atom.ty),
          fmt("{ module N : { type T = %s; let x : T } }", atom.ty),
        ],
        rs,
      );
    {
      pre: atom.pre,
      ty: sig_body,
    };
  };
};

/* Every type former and signature item as a one-hole context. */
let all_contexts: list(context) = [
  {
    name: "list",
    pre: "",
    wrap: x => "[" ++ x ++ "]",
  },
  {
    name: "pair left",
    pre: "",
    wrap: x => fmt("(%s, Int)", x),
  },
  {
    name: "pair right",
    pre: "",
    wrap: x => fmt("(Bool, %s)", x),
  },
  {
    name: "labeled tuple",
    pre: "",
    wrap: x => fmt("(a = %s, b = Bool)", x),
  },
  {
    name: "tuple override",
    pre: "",
    wrap: x => fmt("((a = Bool) ... (a = %s))", x),
  },
  {
    name: "tuple projection",
    pre: "",
    wrap: x => fmt("(a = %s, b = Bool)..a", x),
  },
  {
    name: "arrow domain",
    pre: "",
    wrap: x => fmt("((%s) -> Bool)", x),
  },
  {
    name: "arrow codomain",
    pre: "",
    wrap: x => fmt("(Bool -> (%s))", x),
  },
  {
    name: "sum payload",
    pre: "",
    wrap: x => fmt("(+ Tag(%s) + None_)", x),
  },
  {
    name: "poly domain",
    pre: "",
    wrap: x => fmt("(poly p -> (%s) -> p)", x),
  },
  {
    name: "poly pair",
    pre: "",
    wrap: x => fmt("(poly p -> (p, %s))", x),
  },
  {
    name: "applied family",
    pre: "type CWrap(a) = (val = a, tag = Bool) in ",
    wrap: x => fmt("CWrap(%s)", x),
  },
  {
    name: "recursive family",
    pre: "type CRec(a) = (h = a, t = [CRec(a)]) in ",
    wrap: x => fmt("CRec(%s)", x),
  },
  {
    name: "sig value item",
    pre: "",
    wrap: x => fmt("{ let v : %s }", x),
  },
  {
    name: "sig manifest type item",
    pre: "",
    wrap: x => fmt("{ type U = %s; let v : U }", x),
  },
  {
    name: "sig parameterized type item",
    pre: "",
    wrap: x => fmt("{ type U(p) = (p, %s); let v : U(Int) }", x),
  },
  {
    name: "sig submodule item",
    pre: "",
    wrap: x => fmt("{ module Sub : { let v : %s } }", x),
  },
  {
    name: "recursive signature family",
    pre: "type CRecSig(a) = { type T = a; let x : T; let more : [CRecSig(a)] } in ",
    wrap: x => fmt("CRecSig(%s)", x),
  },
  {
    name: "functor type argument",
    pre:
      fmt(
        "module CF : poly a -> {} -> { type T } = typfun a -> fun m -> ({ type T = Int } : { type T }) in module CM = {} in ",
      ),
    wrap: x => fmt("CF@<%s>(CM).T", x),
  },
];

let gen_context = Gen.oneof_list(all_contexts);

/* Generator of equal type triples (s, t, u) covering every way listed in the
   specification, plus coinductively equal recursive definitions, functor type
   arguments, sibling type functions, and Programs.gen_route. */
let gen_typ_pair: Gen.t(typ_pair) = rs => {
  open Gen;
  let a1 = gen_arg(rs);
  let base2 = oneof_list(["Int", "Bool", "String"], rs);
  let base3 = oneof_list(["Bool", "String", "Float"], rs);
  switch (int_bound(28, rs)) {
  | 28 => {
      kind: "arrow renaming",
      pre: a1.pre,
      s: fmt("((p:%s) -> (p.T,%s))", sig0, a1.ty),
      t: fmt("((q:%s) -> (q.T,%s))", sig0, a1.ty),
      u: fmt("((r:%s) -> (r.T,%s))", sig0, a1.ty),
    }
  | 0 =>
    /* Alias and chain of aliases (including inside a module) */
    {
      kind: "alias chain",
      pre:
        a1.pre
        ++ fmt(
             "type U1 = %s in type U2 = U1 in module Al = { type U3 = U2 } in ",
             a1.ty,
           ),
      s: a1.ty,
      t: "U2",
      u: "Al.U3",
    }
  | 1 =>
    /* poly up to alpha-renaming (single, swapped multi, nested, in sig,
       shadowing module name) */
    switch (int_bound(6, rs)) {
    | 0 => {
        kind: "poly renaming",
        pre: a1.pre,
        s: fmt("(poly a -> a -> (%s))", a1.ty),
        t: fmt("(poly b -> b -> (%s))", a1.ty),
        u: fmt("(poly z -> z -> (%s))", a1.ty),
      }
    | 1 => {
        kind: "poly swapped binders",
        pre: a1.pre,
        s: fmt("(poly a, b -> a -> b -> (%s))", a1.ty),
        t: fmt("(poly b, a -> b -> a -> (%s))", a1.ty),
        u: fmt("(poly x, y -> x -> y -> (%s))", a1.ty),
      }
    | 2 => {
        kind: "poly nested",
        pre: a1.pre,
        s: fmt("(poly a -> poly b -> (a, b, %s))", a1.ty),
        t: fmt("(poly b -> poly a -> (b, a, %s))", a1.ty),
        u: fmt("(poly x -> poly y -> (x, y, %s))", a1.ty),
      }
    | 3 => {
        kind: "poly in signature",
        pre: a1.pre,
        s: fmt("{ type Z = %s; let f : poly a -> a -> (a, Z) }", a1.ty),
        t: fmt("{ type Z = %s; let f : poly b -> b -> (b, Z) }", a1.ty),
        u:
          fmt(
            "{ type Z = %s; let f : poly c -> c -> (c, %s) }",
            a1.ty,
            a1.ty,
          ),
      }
    | 4 => {
        kind: "poly implicit vs explicit in sig",
        pre: a1.pre,
        s: fmt("{ let f : a -> (a, %s) }", a1.ty),
        t: fmt("{ let f : poly b -> b -> (b, %s) }", a1.ty),
        u: fmt("{ let f : poly c -> c -> (c, %s) }", a1.ty),
      }
    | 5 => {
        kind: "poly signature body",
        pre: a1.pre,
        s: fmt("(poly a -> { type T = (a, %s); let x : T })", a1.ty),
        t: fmt("(poly b -> { type T = (b, %s); let x : T })", a1.ty),
        u:
          fmt(
            "(poly c -> { type T = (c, %s); let x : (c, %s) })",
            a1.ty,
            a1.ty,
          ),
      }
    | _ => {
        kind: "poly shadowing module name",
        pre: "module a : { type T; let x : T } = { type T = Int; let x = 1 } in ",
        s: "(poly a -> a -> a.T)",
        t: "(poly b -> b -> a.T)",
        u: "(poly z -> z -> a.T)",
      }
    }
  | 2 =>
    /* Non-recursive type family applied vs body, curried & deferred */
    switch (int_bound(2, rs)) {
    | 0 => {
        kind: "family unfolded",
        pre:
          a1.pre
          ++ "type Id(a) = a in type Wrap(a) = (val = a, tag = Bool) in ",
        s: fmt("Wrap(%s)", a1.ty),
        t: fmt("(val = %s, tag = Bool)", a1.ty),
        u: fmt("Id(Wrap(%s))", a1.ty),
      }
    | 1 => {
        kind: "deferred family",
        pre: a1.pre ++ "type Pair(a, b) = (a, b) in ",
        s: fmt("Pair(%s, %s)", a1.ty, base2),
        t: fmt("Pair(%s, _)(%s)", a1.ty, base2),
        u: fmt("(%s, %s)", a1.ty, base2),
      }
    | _ => {
        kind: "abs vs named family",
        pre: a1.pre ++ "type F1(a) = [a] in type F2 = abs a -> [a] in ",
        s: fmt("F1(%s)", a1.ty),
        t: fmt("F2(%s)", a1.ty),
        u: fmt("(abs a -> [a])(%s)", a1.ty),
      }
    }
  | 3 =>
    /* Recursive type family unfolded one and two steps (sum, prod, growing) */
    switch (int_bound(2, rs)) {
    | 0 => {
        kind: "recursive sum family",
        pre: a1.pre ++ "type RL(a) = + Nil + Cons(a, RL(a)) in ",
        s: fmt("RL(%s)", a1.ty),
        t: fmt("(+ Nil + Cons(%s, RL(%s)))", a1.ty, a1.ty),
        u:
          fmt(
            "(+ Nil + Cons(%s, (+ Nil + Cons(%s, RL(%s)))))",
            a1.ty,
            a1.ty,
            a1.ty,
          ),
      }
    | 1 => {
        kind: "recursive prod family",
        pre: a1.pre ++ "type RP(a) = (h = a, t = [RP(a)]) in ",
        s: fmt("RP(%s)", a1.ty),
        t: fmt("(h = %s, t = [RP(%s)])", a1.ty, a1.ty),
        u: fmt("(h = %s, t = [(h = %s, t = [RP(%s)])])", a1.ty, a1.ty, a1.ty),
      }
    | _ => {
        kind: "recursive growing family",
        pre: a1.pre ++ "type RG(a) = (h = a, t = [RG([a])]) in ",
        s: fmt("RG(%s)", a1.ty),
        t: fmt("(h = %s, t = [RG([%s])])", a1.ty, a1.ty),
        u:
          fmt(
            "(h = %s, t = [(h = [%s], t = [RG([[%s]])])])",
            a1.ty,
            a1.ty,
            a1.ty,
          ),
      }
    }
  | 4 =>
    /* Recursive signature family unfolded one step */
    switch (int_bound(4, rs)) {
    | 0 => {
        kind: "recursive sig family",
        pre:
          a1.pre
          ++ "type RSig(a) = { type T = a; let x : T; let more : [RSig(a)] } in ",
        s: fmt("RSig(%s)", a1.ty),
        t:
          fmt(
            "{ type T = %s; let x : T; let more : [RSig(%s)] }",
            a1.ty,
            a1.ty,
          ),
        u:
          fmt(
            "{ type T = %s; let x : %s; let more : [RSig(%s)] }",
            a1.ty,
            a1.ty,
            a1.ty,
          ),
      }
    | 1 => {
        kind: "recursive submodule sig",
        pre:
          a1.pre
          ++ "type RSigM(a) = { type T = a; let x : T; module Next : RSigM(a) } in ",
        s: fmt("RSigM(%s)", a1.ty),
        t:
          fmt(
            "{ type T = %s; let x : T; module Next : RSigM(%s) }",
            a1.ty,
            a1.ty,
          ),
        u:
          fmt(
            "{ type T = %s; let x : %s; module Next : { type T = %s; let x : T; module Next : RSigM(%s) } }",
            a1.ty,
            a1.ty,
            a1.ty,
            a1.ty,
          ),
      }
    | 2 => {
        kind: "recursive growing sig",
        pre:
          a1.pre
          ++ "type Id(a) = a in type RSigG(a) = { type T = a; let x : T; module Next : RSigG([a]) } in ",
        s: fmt("RSigG(%s)", a1.ty),
        t:
          fmt(
            "{ type T = %s; let x : T; module Next : RSigG([%s]) }",
            a1.ty,
            a1.ty,
          ),
        u: fmt("Id(RSigG(%s))", a1.ty),
      }
    | 3 => {
        kind: "recursive abstract sig",
        pre:
          a1.pre
          ++ "type Id(a) = a in type RAbs(a) = { type U; let x : a; let u : U; module Next : RAbs(a) } in ",
        s: fmt("RAbs(%s)", a1.ty),
        t:
          fmt(
            "{ type U; let x : %s; let u : U; module Next : RAbs(%s) }",
            a1.ty,
            a1.ty,
          ),
        u: fmt("Id(RAbs(%s))", a1.ty),
      }
    | _ => {
        kind: "recursive sig via sibling type fn",
        pre:
          a1.pre
          ++ "type RG(a) = { type G(b) = b; type T = a; let x : T; module Next : G(RG(a)) } in ",
        s: fmt("RG(%s)", a1.ty),
        t:
          fmt(
            "{ type G(b) = b; type T = %s; let x : T; module Next : RG(%s) }",
            a1.ty,
            a1.ty,
          ),
        u:
          fmt(
            "{ type G(b) = b; type T = %s; let x : %s; module Next : G(RG(%s)) }",
            a1.ty,
            a1.ty,
            a1.ty,
          ),
      }
    }
  | 5 =>
    /* Entries R(a)..T: tuple entry, signature entry, applied entry */
    switch (int_bound(2, rs)) {
    | 0 => {
        kind: "recursive tuple entry",
        pre:
          a1.pre
          ++ "type RE(a) = (e0 = (v = a, next = [RE(a)..e1]), e1 = [RE(a)..e0]) in ",
        s: fmt("RE(%s)..e0", a1.ty),
        t: fmt("(v = %s, next = [RE(%s)..e1])", a1.ty, a1.ty),
        u: fmt("(v = %s, next = [[RE(%s)..e0]])", a1.ty, a1.ty),
      }
    | 1 => {
        kind: "recursive sig entry",
        pre:
          a1.pre
          ++ "type RSE(a) = { type E0 = (v = a, next = [RSE(a)..E1]); type E1 = [RSE(a)..E0] } in ",
        s: fmt("RSE(%s)..E0", a1.ty),
        t: fmt("(v = %s, next = [RSE(%s)..E1])", a1.ty, a1.ty),
        u: fmt("(v = %s, next = [[RSE(%s)..E0]])", a1.ty, a1.ty),
      }
    | _ => {
        kind: "recursive applied entry",
        pre:
          a1.pre
          ++ "type RAE = { type E0(a) = (v = a, next = [RAE..E1(a)]); type E1(a) = [RAE..E0(a)] } in ",
        s: fmt("RAE..E0(%s)", a1.ty),
        t: fmt("(v = %s, next = [RAE..E1(%s)])", a1.ty, a1.ty),
        u: fmt("(v = %s, next = [[RAE..E0(%s)]])", a1.ty, a1.ty),
      }
    }
  | 6 =>
    /* Families with unused parameters, including when the unused argument
       contains a hidden type or a function (which must not poison `==` or
       equality). */
    let unused_a =
      oneof_list(
        [
          ("", "Int"),
          ("", "Bool"),
          ("", "(Int -> Int)"),
          (decl_a0, "A.T"),
          (decl_a1, "A1.N.T"),
        ],
        rs,
      );
    let unused_b = oneof_list(["Int", "Bool", "String"], rs);
    let pre_u = merge_pre(a1.pre, fst(unused_a));
    let u1 = snd(unused_a);
    let u2 = unused_b;
    switch (int_bound(4, rs)) {
    | 0 => {
        kind: "unused param family",
        pre: pre_u ++ "type Drop(a, b) = [a] in ",
        s: fmt("Drop(%s, %s)", a1.ty, u1),
        t: fmt("Drop(%s, %s)", a1.ty, u2),
        u: fmt("[%s]", a1.ty),
      }
    | 1 => {
        kind: "unused param recursive type",
        pre: pre_u ++ "type RDrop(a, b) = (h = a, t = [RDrop(a, b)]) in ",
        s: fmt("RDrop(%s, %s)", a1.ty, u1),
        t: fmt("RDrop(%s, %s)", a1.ty, u2),
        u: fmt("(h = %s, t = [RDrop(%s, %s)])", a1.ty, a1.ty, u1),
      }
    | 2 => {
        kind: "unused param recursive sig",
        pre:
          pre_u
          ++ "type RSDrop(a, b) = { type T = a; let x : T; let more : [RSDrop(a, b)] } in ",
        s: fmt("RSDrop(%s, %s)", a1.ty, u1),
        t: fmt("RSDrop(%s, %s)", a1.ty, u2),
        u:
          fmt(
            "{ type T = %s; let x : T; let more : [RSDrop(%s, %s)] }",
            a1.ty,
            a1.ty,
            u2,
          ),
      }
    | 3 => {
        kind: "unused growing param",
        pre: pre_u ++ "type GDrop(a, b) = (h = a, t = [GDrop(a, [b])]) in ",
        s: fmt("GDrop(%s, %s)", a1.ty, u1),
        t: fmt("GDrop(%s, %s)", a1.ty, u2),
        u: fmt("(h = %s, t = [GDrop(%s, [%s])])", a1.ty, a1.ty, u1),
      }
    | _ => {
        kind: "unused swapping params",
        pre:
          pre_u ++ "type SwDrop(a, b, c) = (h = a, t = [SwDrop(a, c, b)]) in ",
        s: fmt("SwDrop(%s, %s, %s)", a1.ty, u1, u2),
        t: fmt("SwDrop(%s, %s, %s)", a1.ty, u2, u1),
        u: fmt("(h = %s, t = [SwDrop(%s, Int, Bool)])", a1.ty, a1.ty),
      }
    };
  | 7 =>
    /* Families with swapping parameters */
    switch (int_bound(3, rs)) {
    | 0 => {
        kind: "swapping non-recursive",
        pre: a1.pre ++ "type Sw(a, b) = (first = b, second = a) in ",
        s: fmt("Sw(%s, %s)", a1.ty, base2),
        t: fmt("(first = %s, second = %s)", base2, a1.ty),
        u: fmt("Sw(%s, _)(%s)", a1.ty, base2),
      }
    | 1 => {
        kind: "swapping recursive type",
        pre: a1.pre ++ "type RSw(a, b) = (h = a, next = [RSw(b, a)]) in ",
        s: fmt("RSw(%s, %s)", a1.ty, base2),
        t: fmt("(h = %s, next = [RSw(%s, %s)])", a1.ty, base2, a1.ty),
        u:
          fmt(
            "(h = %s, next = [(h = %s, next = [RSw(%s, %s)])])",
            a1.ty,
            base2,
            a1.ty,
            base2,
          ),
      }
    | 2 => {
        kind: "swapping recursive sig",
        pre:
          a1.pre
          ++ "type SSw(a, b) = { type T = a; let x : T; module Next : SSw(b, a) } in ",
        s: fmt("SSw(%s, %s)", a1.ty, base2),
        t:
          fmt(
            "{ type T = %s; let x : T; module Next : SSw(%s, %s) }",
            a1.ty,
            base2,
            a1.ty,
          ),
        u:
          fmt(
            "{ type T = %s; let x : T; module Next : { type T = %s; let x : T; module Next : SSw(%s, %s) } }",
            a1.ty,
            base2,
            a1.ty,
            base2,
          ),
      }
    | _ => {
        kind: "swapping equal-arg collapse",
        pre:
          a1.pre
          ++ "type SSw(a, b) = { type T = a; let x : T; module Next : SSw(b, a) } in "
          ++ "type S1(a) = { type T = a; let x : T; module Next : S1(a) } in ",
        s: fmt("SSw(%s, %s)", a1.ty, a1.ty),
        t: fmt("S1(%s)", a1.ty),
        u:
          fmt(
            "{ type T = %s; let x : T; module Next : SSw(%s, %s) }",
            a1.ty,
            a1.ty,
            a1.ty,
          ),
      }
    }
  | 8 =>
    /* Coinductively equal distinct recursive definitions (1-step vs 2-step,
       two separate definitions, rec vs alias) */
    switch (int_bound(2, rs)) {
    | 0 => {
        kind: "coinductive 1-step vs 2-step",
        pre:
          a1.pre
          ++ "type RA(a) = (h = a, t = [RA(a)]) in "
          ++ "type RB(a) = (h = a, t = [(h = a, t = [RB(a)])]) in ",
        s: fmt("RA(%s)", a1.ty),
        t: fmt("RB(%s)", a1.ty),
        u: fmt("(rec r -> (h = %s, t = [r]))", a1.ty),
      }
    | 1 => {
        kind: "coinductive recursive sigs",
        pre:
          a1.pre
          ++ "type SA(a) = { type T = a; let x : T; module Next : SA(a) } in "
          ++ "type SB(a) = { type T = a; let x : T; module Next : { type T = a; let x : T; module Next : SB(a) } } in ",
        s: fmt("SA(%s)", a1.ty),
        t: fmt("SB(%s)", a1.ty),
        u:
          fmt(
            "{ type T = %s; let x : T; module Next : SB(%s) }",
            a1.ty,
            a1.ty,
          ),
      }
    | _ => {
        kind: "coinductive entry vs plain rec",
        pre:
          a1.pre
          ++ "type RE(a) = (e0 = (v = a, next = [RE(a)..e1]), e1 = [RE(a)..e0]) in "
          ++ "type RPlain(a) = (v = a, next = [[RPlain(a)]]) in ",
        s: fmt("RE(%s)..e0", a1.ty),
        t: fmt("RPlain(%s)", a1.ty),
        u: fmt("(v = %s, next = [[RE(%s)..e0]])", a1.ty, a1.ty),
      }
    }
  | 9 =>
    /* Module aliases K.T vs P.T across depths 1..4 (module, let, block,
       parens, pair) */
    switch (int_bound(5, rs)) {
    | 0 => {
        kind: "module alias depth 1",
        pre: decl_a0 ++ "module K = A in module K2 = K in ",
        s: "A.T",
        t: "K.T",
        u: "K2.T",
      }
    | 1 => {
        kind: "let/block alias depth 1",
        pre: decl_a0 ++ "let k = (let _ = 0 in A) in let (k2, _) = (k, 1) in ",
        s: "A.T",
        t: "k.T",
        u: "k2.T",
      }
    | 2 => {
        kind: "module alias depth 2",
        pre: decl_a1 ++ "module K1 = A1 in module KN = A1.N in ",
        s: "A1.N.T",
        t: "K1.N.T",
        u: "KN.T",
      }
    | 3 => {
        kind: "module alias depth 3",
        pre: decl_a2 ++ "module K2 = A2 in module KM = A2.N.M in ",
        s: "A2.N.M.T",
        t: "K2.N.M.T",
        u: "KM.T",
      }
    | 4 => {
        kind: "module alias depth 4",
        pre: decl_a3 ++ "module K3 = A3 in module KQ = A3.N.M.Q in ",
        s: "A3.N.M.Q.T",
        t: "K3.N.M.Q.T",
        u: "KQ.T",
      }
    | _ => {
        kind: "parens/tuple alias depth 2",
        pre:
          decl_a1
          ++ "let k = ((A1.N)) in let (k2, _) = (k, 1) in module KN = k2 in ",
        s: "A1.N.T",
        t: "k.T",
        u: "KN.T",
      }
    }
  | 10 =>
    /* Functor applications with module aliases, functor aliases, and
       transparent signature views `(Big : Desk)` */
    switch (int_bound(6, rs)) {
    | 0 => {
        kind: "functor app module alias",
        pre: decl_a0 ++ decl_f ++ "module K = A in let k = K in ",
        s: "F(A).T",
        t: "F(K).T",
        u: "F(k).T",
      }
    | 1 => {
        kind: "functor alias",
        pre:
          decl_a0 ++ decl_f ++ "let g = F in module G = g in module K = A in ",
        s: "F(A).T",
        t: "g(A).T",
        u: "G(K).T",
      }
    | 2 => {
        kind: "functor submodule arg",
        pre:
          decl_a1
          ++ decl_f
          ++ "let g = F in module K1 = A1 in module KN = A1.N in ",
        s: "F(A1.N).T",
        t: "g(K1.N).T",
        u: "F(KN).T",
      }
    | 3 => {
        kind: "nested functor app",
        pre: decl_a0 ++ decl_f ++ "let g = F in module K = A in ",
        s: "F(F(A)).T",
        t: "g(F(K)).T",
        u: "g(g(K)).T",
      }
    | 4 => {
        kind: "functor deep result",
        pre: decl_a1 ++ decl_fdeep ++ "let g = FDeep in module K1 = A1 in ",
        s: "FDeep(A1).N.T",
        t: "g(K1).N.T",
        u: "FDeep(K1).N.T",
      }
    | 5 => {
        kind: "functor narrow view alias",
        pre:
          "type Desk = { let start : Int } in type Desk2 = { let start : Int } in "
          ++ "type DeskA = Desk in module Big = { let start = 1; let extra = 2 } in "
          ++ "module BigK = Big in "
          ++ "module Mk : Desk -> { type T; let x : T } = fun d -> ({ type T = Int; let x = d.start } : { type T; let x : T }) in "
          ++ "let mk = Mk in ",
        s: "Mk((Big : Desk)).T",
        t: "mk((BigK : DeskA)).T",
        u: "Mk((Big : Desk2)).T",
      }
    | _ => {
        kind: "functor narrow view manifest alias",
        pre:
          "type Num = Int in "
          ++ "type D1 = { type N = Int; let start : N } in "
          ++ "type D2 = { type N = Num; let start : Int } in "
          ++ "module Big = { type N = Int; let start = 1; let extra = 2 } in "
          ++ "module Mk : D1 -> { type T; let x : T } = fun d -> ({ type T = Int; let x = d.start } : { type T; let x : T }) in ",
        s: "Mk((Big : D1)).T",
        t: "Mk((Big : D2)).T",
        u: "Mk((Big : { type N = Int; let start : Int })).T",
      }
    }
  | 11 =>
    /* Polymorphic functor with equal type arguments of various shapes */
    switch (int_bound(3, rs)) {
    | 0 => {
        kind: "poly functor alias type arg",
        pre:
          a1.pre
          ++ decl_a0
          ++ decl_fp
          ++ fmt("type ArgA = %s in let g = FP in module K = A in ", a1.ty),
        s: fmt("FP@<%s>(A).T", a1.ty),
        t: "g@<ArgA>(K).T",
        u: fmt("FP@<%s>(K).T", a1.ty),
      }
    | 1 => {
        kind: "poly functor poly-renamed type arg",
        pre: decl_a0 ++ decl_fp ++ "let g = FP in module K = A in ",
        s: "FP@<poly a -> a -> Int>(A).T",
        t: "g@<poly b -> b -> Int>(K).T",
        u: "FP@<poly c -> c -> Int>(K).T",
      }
    | 2 => {
        kind: "poly functor recursive type arg",
        pre:
          a1.pre
          ++ decl_a0
          ++ decl_fp
          ++ "type RP(a) = (h = a, t = [RP(a)]) in let g = FP in module K = A in ",
        s: fmt("FP@<RP(%s)>(A).T", a1.ty),
        t: fmt("g@<(h = %s, t = [RP(%s)])>(K).T", a1.ty, a1.ty),
        u: fmt("FP@<RP(%s)>(K).T", a1.ty),
      }
    | _ => {
        kind: "poly functor unused-param type arg",
        pre:
          a1.pre
          ++ decl_a0
          ++ decl_fp
          ++ "type Drop(a, b) = [a] in let g = FP in module K = A in ",
        s: fmt("FP@<Drop(%s, Int)>(A).T", a1.ty),
        t: fmt("g@<[%s]>(K).T", a1.ty),
        u: fmt("FP@<Drop(%s, Bool)>(K).T", a1.ty),
      }
    }
  | 12 =>
    /* Named functor result vs direct call vs aliased call */
    {
      kind: "named functor result",
      pre:
        decl_a0
        ++ decl_f
        ++ "let g = F in module K = A in module R1 = F(A) in module R2 = g(K) in ",
      s: "F(A).T",
      t: "R1.T",
      u: "R2.T",
    }
  | 13 =>
    /* Functor inside a module under module alias */
    {
      kind: "functor in aliased module",
      pre:
        decl_a1
        ++ decl_f
        ++ "module H = { module F = F } in module HK = H in module KN = A1.N in ",
      s: "H.F(A1.N).T",
      t: "HK.F(KN).T",
      u: "F(A1.N).T",
    }
  | 14 =>
    /* Parameterized abstract type with equal arguments */
    {
      kind: "parameterized abstract",
      pre:
        a1.pre
        ++ decl_ap
        ++ fmt(
             "module KAP = AP in type ArgP = %s in type Id(a) = a in ",
             a1.ty,
           ),
      s: fmt("AP.T(%s)", a1.ty),
      t: "KAP.T(ArgP)",
      u: fmt("AP.T(Id(%s))", a1.ty),
    }
  | 15 =>
    /* Tuple projection and extension equalities */
    {
      kind: "tuple projection and extension",
      pre: a1.pre,
      s: a1.ty,
      t: fmt("((a = %s) ... (a = %s))..a", base2, a1.ty),
      u: fmt("(a = %s, b = %s)..a", a1.ty, base3),
    }
  | 16 =>
    /* Signature with reordered items & manifest sibling equation */
    {
      kind: "signature item order",
      pre: a1.pre,
      s: fmt("{ type T = %s; let x : T; let y : %s }", a1.ty, base2),
      t: fmt("{ let y : %s; type T = %s; let x : T }", base2, a1.ty),
      u: fmt("{ type T = %s; let y : %s; let x : %s }", a1.ty, base2, a1.ty),
    }
  | 17 =>
    /* Computed signature via Programs.gen_route vs written-out signature */
    let route = Programs.gen_route(rs);
    let leaf = fmt("{ type T = %s; let x : T }", a1.ty);
    let computed =
      Programs.computed_box(~direct=false, ~argument=leaf, ~body="", route);
    let written = computed.written(leaf);
    {
      kind: "computed signature route",
      pre: a1.pre ++ "type Id(a) = a in " ++ computed.intro,
      s: computed.view,
      t: written,
      u: fmt("Id(%s)", written),
    };
  | 18 =>
    /* Manifest sibling of an abstract type */
    {
      kind: "manifest sibling of abstract",
      pre: "module AD : { type T; type V = [T]; let x : T } = { type T = Int; type V = [T]; let x = 1 } in module KAD = AD in ",
      s: "AD.V",
      t: "[AD.T]",
      u: "[KAD.T]",
    }
  | 19 =>
    /* Signature entry projection S..T and S..N..T */
    {
      kind: "signature entry projection",
      pre:
        a1.pre
        ++ fmt(
             "type S = { module N : { type T = %s; let x : T } } in ",
             a1.ty,
           ),
      s: "S..N..T",
      t: a1.ty,
      u: fmt("{ type T = %s; let x : T }..T", a1.ty),
    }
  | 20 =>
    /* Recursive family applied to an aliased abstract path behind 1..3 steps */
    let (pre_p, p1, p2) =
      oneof_list(
        [
          (
            decl_a1 ++ "module K = A1 in module KN = A1.N in ",
            "A1.N.T",
            "KN.T",
          ),
          (
            decl_a2 ++ "module K = A2 in module KM = A2.N.M in ",
            "A2.N.M.T",
            "KM.T",
          ),
          (
            decl_a3 ++ "module K = A3 in module KQ = A3.N.M.Q in ",
            "A3.N.M.Q.T",
            "KQ.T",
          ),
          (
            decl_a0 ++ decl_f ++ "let g = F in module K = A in ",
            "F(A).T",
            "g(K).T",
          ),
        ],
        rs,
      );
    {
      kind: "recursive family at aliased abstract path",
      pre: pre_p ++ "type RP(a) = (h = a, t = [RP(a)]) in ",
      s: fmt("RP(%s)", p1),
      t: fmt("RP(%s)", p2),
      u: fmt("(h = %s, t = [RP(%s)])", p1, p2),
    };
  | 21 =>
    /* Curried and partially applied recursive families */
    switch (int_bound(1, rs)) {
    | 0 => {
        kind: "curried recursive swap",
        pre:
          a1.pre ++ "type RC = abs a -> abs b -> (h = a, t = [RC(b)(a)]) in ",
        s: fmt("RC(%s)(%s)", a1.ty, base2),
        t: fmt("(h = %s, t = [RC(%s)(%s)])", a1.ty, base2, a1.ty),
        u:
          fmt(
            "(h = %s, t = [(h = %s, t = [RC(%s)(%s)])])",
            a1.ty,
            base2,
            a1.ty,
            base2,
          ),
      }
    | _ => {
        kind: "partial recursive swap",
        pre:
          a1.pre
          ++ fmt(
               "type R(a, b) = (h = a, t = [R(b, a)]) in type P = R(%s, _) in type Q = R(_, %s) in ",
               a1.ty,
               base2,
             ),
        s: fmt("P(%s)", base2),
        t: fmt("Q(%s)", a1.ty),
        u: fmt("(h = %s, t = [R(%s, %s)])", a1.ty, base2, a1.ty),
      }
    }
  | 22 =>
    /* Polymorphic module instantiated at equal type arguments */
    {
      kind: "polymorphic module equal args",
      pre:
        a1.pre
        ++ fmt(
             "module M : poly a -> %s = typfun a -> (%s : %s) in module K = M in type ArgM = %s in type Id(a) = a in ",
             sig0,
             mod0,
             sig0,
             a1.ty,
           ),
      s: fmt("M@<%s>.T", a1.ty),
      t: "K@<ArgM>.T",
      u: fmt("M@<Id(%s)>.T", a1.ty),
    }
  | 23 =>
    /* Internal and cross-submodule aliases inside a module */
    switch (int_bound(1, rs)) {
    | 0 => {
        kind: "internal module alias",
        pre:
          fmt(
            "module W = { module A : %s = %s; module B = A } in module K = W in ",
            sig0,
            mod0,
          ),
        s: "W.A.T",
        t: "W.B.T",
        u: "K.B.T",
      }
    | _ => {
        kind: "cross-submodule alias",
        pre:
          fmt(
            "module W = { module P = { module A : %s = %s }; module Q = { module B = P.A } } in module K = W in ",
            sig0,
            mod0,
          ),
        s: "W.P.A.T",
        t: "W.Q.B.T",
        u: "K.Q.B.T",
      }
    }
  | 24 =>
    /* Signature-level equalities: reordered abstract types/submodules,
       module vs let item, swapped type-function binder names */
    switch (int_bound(2, rs)) {
    | 0 => {
        kind: "reordered abstract signature",
        pre: "",
        s: "{ type T; type U; type V = (T, U); let x : V }",
        t: "{ type U; type T; type V = (T, U); let x : (T, U) }",
        u: "{ type T; type U; let x : (T, U); type V = (T, U) }",
      }
    | 1 => {
        kind: "module vs let signature item",
        pre: "",
        s: fmt("{ module m : %s; let y : m.T }", sig0),
        t: fmt("{ let m : %s; let y : m.T }", sig0),
        u: fmt("{ module m : %s; let y : m.T }", sig0),
      }
    | _ => {
        kind: "swapped type-fn binders in signature",
        pre: a1.pre,
        s: fmt("{ type F(a, b) = (a, b, %s); let x : F(Int, Bool) }", a1.ty),
        t: fmt("{ type F(b, a) = (b, a, %s); let x : F(Int, Bool) }", a1.ty),
        u:
          fmt(
            "{ type F(x, y) = (x, y, %s); let x : (Int, Bool, %s) }",
            a1.ty,
            a1.ty,
          ),
      }
    }
  | 25 =>
    /* Curried functor & higher-order functor aliases */
    switch (int_bound(1, rs)) {
    | 0 => {
        kind: "curried functor alias",
        pre:
          decl_a0
          ++ fmt(
               "module B : %s = %s in module KA = A in module KB = B in module F : %s -> %s -> %s = fun _ -> fun _ -> (%s : %s) in let g = F in ",
               sig0,
               mod0_b,
               sig0,
               sig0,
               sig0,
               mod0,
               sig0,
             ),
        s: "F(A)(B).T",
        t: "g(KA)(KB).T",
        u: "F(KA)(B).T",
      }
    | _ => {
        kind: "higher-order functor alias",
        pre:
          decl_f
          ++ fmt(
               "let g = F in module G = g in module HO : (%s -> %s) -> %s = fun _ -> (%s : %s) in ",
               sig0,
               sig0,
               sig0,
               mod0,
               sig0,
             ),
        s: "HO(F).T",
        t: "HO(g).T",
        u: "HO(G).T",
      }
    }
  | 26 =>
    /* Recursive manifest family inside a sealed module referencing abstract T */
    {
      kind: "recursive manifest in sealed module",
      pre: "module M : { type T; type R = (h = T, t = [R]); let x : R } = { type T = Int; type R = (h = T, t = [R]); let x = (h = 1, t = []) } in module K = M in ",
      s: "M.R",
      t: "K.R",
      u: "(h = K.T, t = [M.R])",
    }
  | _ =>
    /* Growing recursive family with unused or permuted parameter */
    switch (int_bound(2, rs)) {
    | 0 => {
        kind: "growing unused param vs single",
        pre:
          a1.pre
          ++ "type RG(a) = (h = a, t = [RG([a])]) in type RGDrop(a, b) = (h = a, t = [RGDrop([a], b)]) in ",
        s: fmt("RGDrop(%s, Bool)", a1.ty),
        t: fmt("RG(%s)", a1.ty),
        u: fmt("RGDrop(%s, Int)", a1.ty),
      }
    | _ => {
        kind: "growing permuted params",
        pre:
          a1.pre
          ++ "type FG1(a, b) = (x = a, y = b, next = [FG1([a], [b])]) in type FG2(b, a) = (x = a, y = b, next = [FG2([b], [a])]) in ",
        s: fmt("FG1(%s, %s)", a1.ty, base2),
        t: fmt("FG2(%s, %s)", base2, a1.ty),
        u: fmt("FG1(%s, %s)", a1.ty, base2),
      }
    }
  };
};

/* Generator of module strengthening pairs across depths 0..3, aliases,
   functor calls, functor aliases, parameterized abstract types, dependent
   siblings, and recursive signatures. */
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
        pre: decl_a0 ++ "module KA = A in module KA2 = KA in ",
        m: "A",
        m2: "KA",
        view: sig_for("A.T"),
        view2: sig_for_flat("KA2.T"),
      },
      {
        kind: "depth 1 whole module",
        pre: decl_a1 ++ "module K1 = A1 in module KN = A1.N in ",
        m: "A1",
        m2: "K1",
        view: fmt("{ module N : %s }", sig_for("A1.N.T")),
        view2: fmt("{ module N : %s }", sig_for_flat("KN.T")),
      },
      {
        kind: "depth 1 submodule",
        pre: decl_a1 ++ "module K1 = A1 in module KN = A1.N in ",
        m: "A1.N",
        m2: "KN",
        view: sig_for("A1.N.T"),
        view2: sig_for_flat("K1.N.T"),
      },
      {
        kind: "depth 2 whole module",
        pre: decl_a2 ++ "module K2 = A2 in module KM = A2.N.M in ",
        m: "A2",
        m2: "K2",
        view: fmt("{ module N : { module M : %s } }", sig_for("A2.N.M.T")),
        view2: fmt("{ module N : { module M : %s } }", sig_for_flat("KM.T")),
      },
      {
        kind: "depth 2 middle submodule",
        pre: decl_a2 ++ "module K2 = A2 in module KM = A2.N.M in ",
        m: "A2.N",
        m2: "K2.N",
        view: fmt("{ module M : %s }", sig_for("A2.N.M.T")),
        view2: fmt("{ module M : %s }", sig_for_flat("KM.T")),
      },
      {
        kind: "depth 2 leaf submodule",
        pre: decl_a2 ++ "module K2 = A2 in module KM = A2.N.M in ",
        m: "A2.N.M",
        m2: "KM",
        view: sig_for("A2.N.M.T"),
        view2: sig_for_flat("K2.N.M.T"),
      },
      {
        kind: "depth 3 whole module",
        pre: decl_a3 ++ "module K3 = A3 in module KQ = A3.N.M.Q in ",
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
        pre: decl_a3 ++ "module K3 = A3 in module KQ = A3.N.M.Q in ",
        m: "A3.N.M.Q",
        m2: "KQ",
        view: sig_for("A3.N.M.Q.T"),
        view2: sig_for_flat("K3.N.M.Q.T"),
      },
      {
        kind: "functor application",
        pre: decl_a0 ++ decl_f ++ "let g = F in module KA = A in ",
        m: "F(A)",
        m2: "g(KA)",
        view: sig_for("F(A).T"),
        view2: sig_for_flat("g(A).T"),
      },
      {
        kind: "functor on submodule",
        pre:
          decl_a1
          ++ decl_f
          ++ "let g = F in module K1 = A1 in module KN = A1.N in ",
        m: "F(A1.N)",
        m2: "g(KN)",
        view: sig_for("F(A1.N).T"),
        view2: sig_for_flat("g(K1.N).T"),
      },
      {
        kind: "functor returning submodule",
        pre: decl_a1 ++ decl_fdeep ++ "let g = FDeep in module K1 = A1 in ",
        m: "FDeep(A1)",
        m2: "g(K1)",
        view: fmt("{ module N : %s }", sig_for("FDeep(A1).N.T")),
        view2: fmt("{ module N : %s }", sig_for_flat("g(K1).N.T")),
      },
      {
        kind: "functor result submodule dot",
        pre: decl_a1 ++ decl_fdeep ++ "let g = FDeep in module K1 = A1 in ",
        m: "FDeep(A1).N",
        m2: "g(K1).N",
        view: sig_for("FDeep(A1).N.T"),
        view2: sig_for_flat("FDeep(K1).N.T"),
      },
      {
        kind: "polymorphic functor call",
        pre:
          decl_a0
          ++ decl_a1
          ++ decl_fp
          ++ "let g = FP in module KA = A in module KN = A1.N in ",
        m: "FP@<A1.N.T>(A)",
        m2: "g@<KN.T>(KA)",
        view: sig_for("FP@<A1.N.T>(A).T"),
        view2: sig_for_flat("g@<A1.N.T>(KA).T"),
      },
      {
        kind: "parameterized abstract module",
        pre: decl_ap ++ "module KAP = AP in ",
        m: "AP",
        m2: "KAP",
        view: "{ type T(a) = AP.T(a); let x : T(Int); let read : T(Int) -> Int }",
        view2: "{ type T(b) = KAP.T(b); let x : KAP.T(Int); let read : KAP.T(Int) -> Int }",
      },
      {
        kind: "parameterized abstract 2-arg eta",
        pre: "module AP2 : { type T(a, b); let x : T(Int, Bool) } = { type T(a, b) = (a, b); let x = (1, true) } in module KAP2 = AP2 in ",
        m: "AP2",
        m2: "KAP2",
        view: "{ type T = AP2.T; let x : T(Int, Bool) }",
        view2: "{ type T(x, y) = KAP2.T(x, y); let x : T(Int, Bool) }",
      },
      {
        kind: "dependent sibling module",
        pre: "module AD : { type T; type V = [T]; let x : T; let xs : V } = { type T = Int; type V = [T]; let x = 1; let xs = [1] } in module KAD = AD in ",
        m: "AD",
        m2: "KAD",
        view: "{ type T = AD.T; type V = [AD.T]; let x : T; let xs : V }",
        view2: "{ type T = KAD.T; type V = AD.V; let x : AD.T; let xs : [AD.T] }",
      },
      {
        kind: "strengthening through computed view",
        pre:
          decl_a1
          ++ "type Id(s) = s in type Box(s) = { module N : s } in module K1 = A1 in ",
        m: "A1",
        m2: "K1",
        view: fmt("Box(Id(%s))", sig_for("A1.N.T")),
        view2: fmt("Id({ module N : %s })", sig_for_flat("K1.N.T")),
      },
      {
        kind: "strengthening recursive module 1 level",
        pre:
          "type R = { type T; let x : T; module Next : R } in "
          ++ "let f = fun (r : R) -> let k = r in ",
        m: "r",
        m2: "k",
        view: "{ type T = r.T; let x : T; module Next : R }",
        view2: "{ type T = k.T; let x : r.T; module Next : R }",
      },
      {
        kind: "strengthening recursive module 2 levels",
        pre:
          "type R = { type T; let x : T; module Next : R } in "
          ++ "let f = fun (r : R) -> let k = r in ",
        m: "r",
        m2: "k",
        view: "{ type T = r.T; let x : T; module Next : { type T = r.Next.T; let x : T; module Next : R } }",
        view2: "{ type T = k.T; let x : T; module Next : { type T = k.Next.T; let x : T; module Next : R } }",
      },
      {
        kind: "strengthening recursive submodule dot",
        pre:
          "type R = { type T; let x : T; module Next : R } in "
          ++ "let f = fun (r : R) -> let n = r.Next in ",
        m: "r.Next",
        m2: "n",
        view: "{ type T = r.Next.T; let x : T; module Next : R }",
        view2: "{ type T = n.T; let x : r.Next.T; module Next : R }",
      },
      {
        kind: "partial strengthening with second abstract type",
        pre: "module P : { type T; type U; let p : (T, U) } = { type T = Int; type U = Bool; let p = (1, true) } in module K = P in ",
        m: "P",
        m2: "K",
        view: "{ type T = P.T; type U; let p : (T, U) }",
        view2: "{ type T = K.T; type U; let p : (P.T, U) }",
      },
      {
        kind: "3-deep dependent module strengthening",
        pre:
          "module D : { type T1; module N : { type T2; type V1 = T1; module M : { type T3; type V2 = (T1, T2); let x : (T3, V2) } } } = "
          ++ "{ type T1 = Int; module N = { type T2 = Bool; type V1 = T1; module M = { type T3 = String; type V2 = (T1, T2); let x = (\"a\", (1, true)) } } } in "
          ++ "module KD = D in ",
        m: "D",
        m2: "KD",
        view: "{ type T1 = D.T1; module N : { type T2 = D.N.T2; type V1 = D.T1; module M : { type T3 = D.N.M.T3; type V2 = (D.T1, D.N.T2); let x : (T3, V2) } } }",
        view2: "{ type T1 = KD.T1; module N : { type T2 = KD.N.T2; type V1 = KD.T1; module M : { type T3 = KD.N.M.T3; type V2 = (KD.T1, KD.N.T2); let x : (D.N.M.T3, (D.T1, D.N.T2)) } } }",
      },
      {
        kind: "internal module alias cross-strengthening",
        pre:
          fmt(
            "module W = { module A : %s = %s; module B = A } in module KW = W in ",
            sig0,
            mod0,
          ),
        m: "W",
        m2: "KW",
        view:
          fmt(
            "{ module A : %s; module B : %s }",
            sig_for("W.B.T"),
            sig_for("W.A.T"),
          ),
        view2:
          fmt(
            "{ module A : %s; module B : %s }",
            sig_for_flat("KW.A.T"),
            sig_for_flat("KW.B.T"),
          ),
      },
      {
        kind: "polymorphic module strengthening",
        pre:
          fmt(
            "module M : poly a -> %s = typfun a -> (%s : %s) in module K = M in type Num = Int in ",
            sig0,
            mod0,
            sig0,
          ),
        m: "M@<Int>",
        m2: "K@<Num>",
        view: sig_for("K@<Num>.T"),
        view2: sig_for_flat("M@<Int>.T"),
      },
      {
        kind: "sealed module with recursive manifest family",
        pre:
          "module M : { type T; type F(a) = (a, T, [F(a)]); let x : F(Int) } = "
          ++ "{ type T = Int; type F(a) = (a, T, [F(a)]); let x = (1, 1, []) } in module K = M in ",
        m: "M",
        m2: "K",
        view: "{ type T = M.T; type F(a) = (a, M.T, [F(a)]); let x : F(Int) }",
        view2: "{ type T = K.T; type F = K.F; let x : M.F(Int) }",
      },
      {
        kind: "recursive signature passing own abstract T",
        pre:
          "type R(a) = { type T; let v : (a, T); module Next : R(T) } in "
          ++ "fun (r : R(Int)) -> let k = r in ",
        m: "r",
        m2: "k",
        view: "{ type T = r.T; let v : (Int, T); module Next : R(r.T) }",
        view2: "{ type T = k.T; let v : (Int, r.T); module Next : R(k.T) }",
      },
    ]
    @ [
      {
        kind: "recursive submodule expected at R(AR.N.T)",
        pre:
          "type RS(a) = { type T = a; let x : T; let read : T -> Int; let more : [RS(a)] } in "
          ++ "module AR : { module N : { type T; let x : T; let read : T -> Int; let more : [RS(T)] } } = "
          ++ "{ module N = { type T = Int; let x = 1; let read(n) = n; let more = [] } } in ",
        m: "AR",
        m2: "AR",
        view: "{ module N : RS(AR.N.T) }",
        view2: "{ module N : RS(AR.N.T) }",
      },
      {
        kind: "functor member call strengthening (fault 1)",
        pre:
          fmt(
            "module M : { module F : Int -> %s; let v : F(1).T } = { module F = fun _ -> (%s : %s); let v = F(1).x } in module KM = M in ",
            sig0,
            mod0,
            sig0,
          ),
        m: "M",
        m2: "KM",
        view: fmt("{ module F : Int -> %s; let v : M.F(1).T }", sig0),
        view2: fmt("{ module F : Int -> %s; let v : KM.F(1).T }", sig0),
      },
    ];
  let mp = oneof_list(choices, rs);
  /* For lambda-scoped recursive module cases, close the `let f = ... in 0`. */
  if (String.is_substring(mp.pre, ~substring="let f = fun")) {
    {
      ...mp,
      pre:
        "type R = { type T; let x : T; module Next : R } in "
        ++ "fun (r : R) -> let k = r in let n = r.Next in ",
    };
  } else {
    mp;
  };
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
        pre: "type Drop(a, b) = [a] in ",
        s: "Drop(Int, m.U)",
        t: "[Int]",
        witness: "[1]",
        may_escape: true,
      },
      {
        kind: "unused param behind alias",
        pre: "type Drop(a, b) = [a] in type Keep(a, b) = Drop(a, b) in ",
        s: "Keep(Bool, m.U)",
        t: "[Bool]",
        witness: "[true]",
        may_escape: true,
      },
      {
        kind: "unused deferred param",
        pre: "type Drop(a, b) = [a] in ",
        s: "Drop(Int, _)(m.U)",
        t: "[Int]",
        witness: "[1]",
        may_escape: true,
      },
      {
        kind: "overridden tuple field",
        pre: "",
        s: "((a = m.U) ... (a = Int))",
        t: "(a = Int)",
        witness: "(a = 1)",
        may_escape: true,
      },
      {
        kind: "projected unused tuple field",
        pre: "",
        s: "(a = Int, b = m.U)..a",
        t: "Int",
        witness: "1",
        may_escape: true,
      },
      {
        kind: "projected signature ignoring hidden value",
        pre: "",
        s: "{ type T = Int; let x : m.U }..T",
        t: "Int",
        witness: "1",
        may_escape: true,
      },
      {
        kind: "non-recursive sig entry dropping param",
        pre: "type SigDrop(a, b) = { type T = [a]; let keep : Int } in ",
        s: "SigDrop(Int, m.U)..T",
        t: "[Int]",
        witness: "[1]",
        may_escape: true,
      },
      {
        kind: "unused param in functor type arg",
        pre: decl_a0 ++ decl_fp ++ "type Drop(a, b) = [a] in ",
        s: "FP@<Drop(Int, m.U)>(A).T",
        t: "FP@<[Int]>(A).T",
        witness: "FP@<[Int]>(A).x",
        may_escape: true,
      },
      {
        kind: "curried unused param",
        pre: "type Drop = abs a -> abs b -> [a] in ",
        s: "Drop(Int)(m.U)",
        t: "[Int]",
        witness: "[1]",
        may_escape: true,
      },
      {
        kind: "functor with manifest result on local module",
        pre: "module FM : { type U; let u : U } -> { type T = Int; let x : T } = fun _ -> { type T = Int; let x = 1 } in ",
        s: "FM(m).T",
        t: "Int",
        witness: "1",
        may_escape: true,
      },
    ]
    @ [
      {
        kind: "outer non-recursive entry referencing recursive sibling family (fault 3)",
        pre:
          "type R = { type G(b) = b; type Bad = [R..G(R)..Bad] } in "
          ++ "type Outer(a) = { type Drop = [R..Bad]; let xs : [Outer(a)] } in ",
        s: "Outer(m.U)..Drop",
        t: "[R..Bad]",
        witness: "[]",
        may_escape: true,
      },
      {
        kind: "unused recursive family param",
        pre:
          "type RDrop(a, b) = (h = a, t = [RDrop(a, b)]) in "
          ++ "type RP(a) = (h = a, t = [RP(a)]) in ",
        s: "RDrop(Int, m.U)",
        t: "RP(Int)",
        witness: "(h = 1, t = [])",
        may_escape: true,
      },
      {
        kind: "unused recursive sig param",
        pre:
          "type RSDrop(a, b) = { type T = a; let x : T; let more : [RSDrop(a, b)] } in "
          ++ "type RSig(a) = { type T = a; let x : T; let more : [RSig(a)] } in ",
        s: "RSDrop(Int, m.U)",
        t: "RSig(Int)",
        witness: "{ type T = Int; let x = 1; let more = [] }",
        may_escape: true,
      },
    ];
  let needs_path_cases = [
    {
      kind: "direct hidden type",
      pre: "type Id(a) = a in ",
      s: "m.U",
      t: "Id(m.U)",
      witness: "m.u",
      may_escape: false,
    },
    {
      kind: "hidden type in list",
      pre: "type Drop(a, b) = [a] in ",
      s: "[m.U]",
      t: "Drop(m.U, Int)",
      witness: "[m.u]",
      may_escape: false,
    },
    {
      kind: "hidden type in recursive prod",
      pre: "type RP(a) = (h = a, t = [RP(a)]) in ",
      s: "RP(m.U)",
      t: "(h = m.U, t = [RP(m.U)])",
      witness: "(h = m.u, t = [])",
      may_escape: false,
    },
    {
      kind: "hidden type in swapped family",
      pre: "type Sw(a, b) = (first = b, second = a) in ",
      s: "Sw(Int, m.U)",
      t: "(first = m.U, second = Int)",
      witness: "(first = m.u, second = 1)",
      may_escape: false,
    },
    {
      kind: "hidden type in recursive entry",
      pre: "type RE(a) = (e0 = (v = a, next = [RE(a)..e1]), e1 = [RE(a)..e0]) in ",
      s: "RE(m.U)..e0",
      t: "(v = m.U, next = [RE(m.U)..e1])",
      witness: "(v = m.u, next = [])",
      may_escape: false,
    },
    {
      kind: "hidden type in functor type arg",
      pre: decl_a0 ++ decl_fp ++ "type Id(a) = a in ",
      s: "FP@<m.U>(A).T",
      t: "FP@<Id(m.U)>(A).T",
      witness: "FP@<m.U>(A).x",
      may_escape: false,
    },
  ];
  oneof_list(may_escape_cases @ needs_path_cases, rs);
};

/* Generator of order-independence scenarios: an earlier expression touching
   the same families/modules (either well-typed or mismatched) and a target. */
let gen_order_case: Gen.t((string, bool, string, string, string)) = rs => {
  open Gen;
  let pair = gen_typ_pair(rs);
  let target = assign("", pair.s, pair.t);
  let earlier_choices =
    [
      ("earlier use of same s", true, assign("", pair.s, pair.s)),
      ("earlier use of same t", true, assign("", pair.t, pair.t)),
      ("earlier reverse check", true, assign("", pair.t, pair.s)),
      ("earlier triple check", true, assign("", pair.s, pair.u)),
      ("earlier mismatched use", false, assign("", pair.s, "Float")),
      (
        "earlier recursive depth 6",
        true,
        "type P6(a) = (h = a, t = [P6(a)]) in fun (x : P6(P6(P6(P6(P6(P6(Int))))))) -> x",
      ),
      (
        "earlier entry chain depth 5",
        true,
        "type E5(a) = { type E0 = (v = a, next = [E5(a)..E1]); type E1 = [E5(a)..E0] } in fun (x : E5(E5(E5(E5(E5(Int)..E0)..E0)..E0)..E0)..E0) -> x",
      ),
    ]
    @ [
      (
        "earlier 11-deep entry nesting",
        true,
        "type R11(a, b) = { type T = [a]; type Deep = R11(R11(R11(R11(R11(R11(R11(R11(R11(R11(R11(a, b)..T, b)..T, b)..T, b)..T, b)..T, b)..T, b)..T, b)..T, b)..T, b)..T, b)..T } in let _ = ([] : R11(Int, Int)..Deep) in module M11 : { type U } = { type U = Int } in ([1] : R11(Int, M11.U)..T)",
      ),
    ];
  let (label, first_valid, earlier) = oneof_list(earlier_choices, rs);
  (pair.kind ++ " / " ++ label, first_valid, pair.pre, earlier, target);
};

/* Generator of distinct (non-equal) pairs, wrapped through every spelling
   way so that no alias, family, entry, poly, or module/functor alias can
   accidentally collapse distinct types. */
let gen_distinct_pair: Gen.t(distinct_pair) = rs => {
  open Gen;
  let decl_b0 = fmt("module B : %s = %s in ", sig0, mod0_b);
  let decl_b1 =
    fmt(
      "module B1 : { module N : %s } = { module N = %s } in ",
      sig0,
      mod0_b,
    );
  let decl_b2 =
    fmt(
      "module B2 : { module N : { module M : %s } } = { module N = { module M = %s } } in ",
      sig0,
      mod0_b,
    );
  let decl_b3 =
    fmt(
      "module B3 : { module N : { module M : { module Q : %s } } } = { module N = { module M = { module Q = %s } } } in ",
      sig0,
      mod0_b,
    );
  let decl_bp = "module BP : { type T(a); let x : T(Int); let read : T(Int) -> Int } = { type T(a) = [a]; let x = [2]; let read(xs) = 0 } in ";
  let decl_g =
    fmt(
      "module G : %s -> %s = fun m -> (%s : %s) in ",
      sig0,
      sig0,
      mod0,
      sig0,
    );
  let decl_fc =
    fmt(
      "module FC : Int -> %s = fun n -> ({ type T = Int; let x = n; let read(k) = k } : %s) in ",
      sig0,
      sig0,
    );
  let core_pairs = [
    ("different sites depth 1", decl_a0 ++ decl_b0, "A.T", "B.T"),
    ("different sites depth 2", decl_a1 ++ decl_b1, "A1.N.T", "B1.N.T"),
    ("different sites depth 3", decl_a2 ++ decl_b2, "A2.N.M.T", "B2.N.M.T"),
    (
      "different sites depth 4",
      decl_a3 ++ decl_b3,
      "A3.N.M.Q.T",
      "B3.N.M.Q.T",
    ),
    ("different depths", decl_a0 ++ decl_a1, "A.T", "A1.N.T"),
    (
      "resealed module",
      decl_a0 ++ fmt("module R : %s = A in ", sig0),
      "A.T",
      "R.T",
    ),
    (
      "resealed submodule",
      decl_a1 ++ fmt("module R1 : { module N : %s } = A1 in ", sig0),
      "A1.N.T",
      "R1.N.T",
    ),
    ("other functor arg", decl_a0 ++ decl_b0 ++ decl_f, "F(A).T", "F(B).T"),
    (
      "other functor submodule arg",
      decl_a1 ++ decl_b1 ++ decl_f,
      "F(A1.N).T",
      "F(B1.N).T",
    ),
    (
      "other deep functor arg",
      decl_a1 ++ decl_b1 ++ decl_fdeep,
      "FDeep(A1).N.T",
      "FDeep(B1).N.T",
    ),
    (
      "other functor type arg base",
      decl_a0 ++ decl_fp,
      "FP@<Int>(A).T",
      "FP@<Bool>(A).T",
    ),
    (
      "other functor type arg abstract",
      decl_a0 ++ decl_b0 ++ decl_fp,
      "FP@<A.T>(A).T",
      "FP@<B.T>(A).T",
    ),
    ("other functor constant arg", decl_fc, "FC(1).T", "FC(2).T"),
    (
      "other functor same arg",
      decl_a0 ++ decl_f ++ decl_g,
      "F(A).T",
      "G(A).T",
    ),
    (
      "other functor aliased arg",
      decl_a0 ++ decl_f ++ decl_g ++ "let fa = F in module KA = A in ",
      "fa(KA).T",
      "G(A).T",
    ),
    (
      "other module param abstract",
      decl_ap ++ decl_bp,
      "AP.T(Int)",
      "BP.T(Int)",
    ),
    ("other arg param abstract", decl_ap, "AP.T(Int)", "AP.T(Bool)"),
    (
      "other abstract arg param abstract",
      decl_a0 ++ decl_b0 ++ decl_ap,
      "AP.T(A.T)",
      "AP.T(B.T)",
    ),
    ("manifest vs abstract depth 1", decl_a0, "A.T", "Int"),
    ("manifest vs abstract depth 2", decl_a1, "A1.N.T", "Int"),
    ("manifest vs abstract depth 3", decl_a2, "A2.N.M.T", "Int"),
    ("manifest vs abstract depth 4", decl_a3, "A3.N.M.Q.T", "Int"),
    ("manifest vs functor abstract", decl_a0 ++ decl_f, "F(A).T", "Int"),
    ("manifest vs param abstract", decl_ap, "AP.T(Int)", "[Int]"),
    (
      "manifest vs abstract signature",
      decl_a0,
      "{ type T = Int; let x : T; let read : T -> Int }",
      "{ type T = A.T; let x : T; let read : T -> Int }",
    ),
    (
      "two modules same shape",
      decl_a0 ++ decl_b0,
      "{ type T = A.T; let x : T; let read : T -> Int }",
      "{ type T = B.T; let x : T; let read : T -> Int }",
    ),
    (
      "swapped recursive args",
      decl_a0 ++ decl_b0 ++ "type RSw(a, b) = (h = a, next = [RSw(b, a)]) in ",
      "RSw(A.T, B.T)",
      "RSw(B.T, A.T)",
    ),
    (
      "swapped recursive sig args",
      decl_a0
      ++ decl_b0
      ++ "type SSw(a, b) = { type T = a; let x : T; module Next : SSw(b, a) } in ",
      "SSw(A.T, B.T)",
      "SSw(B.T, A.T)",
    ),
    (
      "recursive prod diff arg",
      decl_a0 ++ decl_b0 ++ "type RP(a) = (h = a, t = [RP(a)]) in ",
      "RP(A.T)",
      "RP(B.T)",
    ),
    (
      "recursive entry diff arg",
      decl_a1
      ++ decl_b1
      ++ "type RE(a) = (e0 = (v = a, next = [RE(a)..e1]), e1 = [RE(a)..e0]) in ",
      "RE(A1.N.T)..e0",
      "RE(B1.N.T)..e0",
    ),
    (
      "computed route diff abstract leaf",
      decl_a0 ++ decl_b0 ++ "type Box(s) = { type P = s; module I : P } in ",
      "Box({ type T = A.T; let x : T })",
      "Box({ type T = B.T; let x : T })",
    ),
    (
      "narrow view different modules",
      "type Desk = { let start : Int } in "
      ++ "module Big1 = { let start = 1; let extra = 2 } in "
      ++ "module Big2 = { let start = 1; let extra = 2 } in "
      ++ "module Mk : Desk -> { type T; let x : T } = fun d -> ({ type T = Int; let x = d.start } : { type T; let x : T }) in ",
      "Mk((Big1 : Desk)).T",
      "Mk((Big2 : Desk)).T",
    ),
    (
      "poly swapped body",
      "",
      "(poly a, b -> (a, b))",
      "(poly a, b -> (b, a))",
    ),
    (
      "multi-param abstract swapped args",
      decl_a0
      ++ decl_b0
      ++ "module AP2 : { type T(a, b); let x : T(Int, Bool) } = { type T(a, b) = (a, b); let x = (1, true) } in ",
      "AP2.T(A.T, B.T)",
      "AP2.T(B.T, A.T)",
    ),
    (
      "multi-param abstract swapped eta sig",
      "module AP2 : { type T(a, b); let x : T(Int, Bool) } = { type T(a, b) = (a, b); let x = (1, true) } in ",
      "{ type T = AP2.T; let x : T(Int, Bool) }",
      "{ type T(a, b) = AP2.T(b, a); let x : T(Bool, Int) }",
    ),
    (
      "shadowed module different site",
      decl_a0 ++ "type OuterT = A.T in " ++ decl_a0,
      "OuterT",
      "A.T",
    ),
    (
      "seal breaks internal alias",
      fmt(
        "module W = { module A : %s = %s; module B = A } in module Sealed : { module A : %s; module B : %s } = W in ",
        sig0,
        mod0,
        sig0,
        sig0,
      ),
      "Sealed.A.T",
      "Sealed.B.T",
    ),
    (
      "polymorphic module different type args",
      fmt(
        "module M : poly a -> %s = typfun a -> (%s : %s) in ",
        sig0,
        mod0,
        sig0,
      ),
      "M@<Int>.T",
      "M@<Bool>.T",
    ),
    (
      "polymorphic module different sites",
      fmt(
        "module M1 : poly a -> %s = typfun a -> (%s : %s) in module M2 : poly a -> %s = typfun a -> (%s : %s) in ",
        sig0,
        mod0,
        sig0,
        sig0,
        mod0,
        sig0,
      ),
      "M1@<Int>.T",
      "M2@<Int>.T",
    ),
    (
      "curried functor swapped args",
      decl_a0
      ++ decl_b0
      ++ fmt(
           "module FC2 : %s -> %s -> %s = fun _ -> fun _ -> (%s : %s) in ",
           sig0,
           sig0,
           sig0,
           mod0,
           sig0,
         ),
      "FC2(A)(B).T",
      "FC2(B)(A).T",
    ),
    (
      "higher-order functor different args",
      decl_f
      ++ decl_g
      ++ fmt(
           "module HO : (%s -> %s) -> %s = fun _ -> (%s : %s) in ",
           sig0,
           sig0,
           sig0,
           mod0,
           sig0,
         ),
      "HO(F).T",
      "HO(G).T",
    ),
    (
      "two abstract types swapped in sig",
      "",
      "{ type T; type U; let f : T -> U }",
      "{ type T; type U; let f : U -> T }",
    ),
    (
      "curried vs uncurried family in sig",
      "",
      "{ type F(a, b) = (a, b) }",
      "{ type F = abs a -> abs b -> (a, b) }",
    ),
    (
      "same name type vs module member",
      "module M : { type T = (a = Int); module T : { type a; let x : a } } = { type T = (a = Int); module T = { type a = Int; let x = 1 } } in ",
      "M.T..a",
      "M.T.a",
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
      pre: pre ++ "type DWrap(a) = (val = a, tag = Bool) in ",
      s: fmt("DWrap(%s)", u),
      t: fmt("(val = %s, tag = Bool)", v),
    }
  | 3 => {
      kind: kind ++ " via recursive family",
      pre: pre ++ "type DRP(a) = (h = a, t = [DRP(a)]) in ",
      s: fmt("DRP(%s)", u),
      t: fmt("(h = %s, t = [DRP(%s)])", v, v),
    }
  | 4 => {
      kind: kind ++ " via recursive sig",
      pre:
        pre
        ++ "type DRSig(a) = { type T = a; let x : T; let more : [DRSig(a)] } in ",
      s: fmt("DRSig(%s)", u),
      t: fmt("{ type T = %s; let x : T; let more : [DRSig(%s)] }", v, v),
    }
  | 5 => {
      kind: kind ++ " via recursive entry",
      pre:
        pre
        ++ "type DRSE(a) = { type E0 = (v = a, next = [DRSE(a)..E1]); type E1 = [DRSE(a)..E0] } in ",
      s: fmt("DRSE(%s)..E0", u),
      t: fmt("(v = %s, next = [DRSE(%s)..E1])", v, v),
    }
  | 6 => {
      kind: kind ++ " via unused param",
      pre: pre ++ "type DDrop(a, b) = [a] in ",
      s: fmt("DDrop(%s, Int)", u),
      t: fmt("DDrop(%s, Bool)", v),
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
      pre: pre ++ c.pre,
      s: c.wrap(u),
      t: c.wrap(v),
    };
  };
};

/* Two signatures of which one says more than the other: each pair would be in
   order one way if there were subtyping. */
let gen_wider_pair: Gen.t(typ_pair) = rs => {
  open Gen;
  let { pre, ty } = gen_arg(rs);
  let (kind, s, t) =
    oneof_list(
      [
        (
          "a member more",
          fmt("{ let x : %s; let y : Int }", ty),
          fmt("{ let x : %s }", ty),
        ),
        (
          "a type more",
          fmt("{ type T; let x : %s }", ty),
          fmt("{ let x : %s }", ty),
        ),
        (
          "a definition more",
          fmt("{ type T = %s; let x : T }", ty),
          "{ type T; let x : T }",
        ),
        (
          "a second type that is the first",
          fmt("{ type T; type U = T; let x : (T, U, %s) }", ty),
          fmt("{ type T; type U; let x : (T, U, %s) }", ty),
        ),
        (
          "a submodule's member more",
          fmt("{ module M : { let x : %s; let y : Int } }", ty),
          fmt("{ module M : { let x : %s } }", ty),
        ),
        (
          "a submodule's definition more",
          fmt("{ module M : { type T(a) = (a, %s) } }", ty),
          "{ module M : { type T(a) } }",
        ),
      ],
      rs,
    );
  let around =
    oneof_list(
      [
        ty => ty,
        fmt("(%s, Int)"),
        fmt("[%s]"),
        fmt("(+ Has(%s) + None)"),
        fmt("(Int -> %s)"),
        fmt("{ let m : %s }"),
      ],
      rs,
    );
  let (s, t) = bool(rs) ? (s, t) : (t, s);
  {
    kind,
    pre,
    s: around(s),
    t: around(t),
    u: around(t),
  };
};

/* Two programs that are one, but for where a scope ends. */
type scoped_pair = {
  kind: string,
  s: string,
  t: string,
};

let decl_scoped =
  decl_a0
  ++ decl_f
  ++ fmt("let reads = fun (p : %s) -> p.read(p.x) in ", sig0);

let gen_scoped_pair: Gen.t(scoped_pair) = rs => {
  open Gen;
  let one = choices => oneof_list(choices, rs);
  let (binder, name) =
    one([
      (fmt("module M : %s = %s in", sig0, mod0), "M"),
      (
        fmt("module M : { module N : %s } = { module N = %s } in", sig0, mod0),
        "M.N",
      ),
      ("module M = A in", "M"),
      ("module M = F(A) in", "M"),
      (decl_pair ++ "module M = Pair(A, A) in", "M"),
      (fmt("module L : %s = %s in module M = F(L) in", sig0, mod0), "M"),
    ]);
  /* What the scope gives, and programs around it: those that use it well, and
     some that do not. */
  let (inside, around) =
    one([
      (
        m => fmt("%s.x", m),
        ["let r = □ in r", "let r = □ in (r, r)", "(□, 1)", "A.read(□)"],
      ),
      (
        m => fmt("(%s.x, %s.read)", m, m),
        [
          "let (x, read) = □ in read(x)",
          "let (x, read) = □ in (read, x)",
          "let r = □ in r",
          "{ let v = □ }",
        ],
      ),
      (
        m => fmt("(%s, %s.x)", m, m),
        ["let (m, x) = □ in m.read(x)", "let (m, x) = □ in A.read(x)"],
      ),
      (
        m => fmt("{ module I = %s; let v = %s.x }", m, m),
        [
          "let r = □ in r.I.read(r.v)",
          "{ module K = □ }",
          "let r = □ in A.read(r.v)",
        ],
      ),
      (m => m, ["reads(□)", "F(□).x", "F(□)", "let r = □ in (r.x, F(r).x)"]),
      (m => fmt("F(%s).x", m), ["let r = □ in r", "F(A).read(□)"]),
      (
        m => fmt("%s.read(%s.x)", m, m),
        ["if □ == 1 then A.x else A.x", "(□, A.x)", "□ + 1"],
      ),
    ]);
  let put = (at, e) => String.substr_replace_all(at, ~pattern="□", ~with_=e);
  let around = put(one(around));
  let scope = e => fmt("(%s %s)", binder, e);
  let (kind, s, t) =
    one([
      (
        "a scope moved out",
        around(scope(inside(name))),
        scope(around(inside(name))),
      ),
      (
        "a path for its name",
        around(scope(inside(name))),
        around(scope(fmt("(let n = %s in %s)", name, inside("n")))),
      ),
      {
        let e = scope(inside(name));
        (
          "every branch",
          around(e),
          around(fmt("(case 1 | 1 => %s | 2 => %s | _ => %s end)", e, e, e)),
        );
      },
    ]);
  let outside =
    put(
      one([
        "□",
        "(□, 1)",
        "let q = □ in (q, q)",
        "fun (k : Int) -> □",
        "[□]",
        "case 1 | 1 => □ | _ => □ end",
      ]),
    );
  {
    kind,
    s: outside(fmt("(%s)", s)),
    t: outside(fmt("(%s)", t)),
  };
};

/* Type names that end, and two types by them that are not equal. */
type scoped_types = {
  names: list(string),
  /* One of them grows (the page, §3). */
  grows: bool,
  ty: string,
  other: string,
};

/* An `S` and a `Q` whose entries `F` go through each other: that of `S(Q)` reads
   the one of Q, by its argument. */
let gen_scoped_types: Gen.t(scoped_types) = rs => {
  open Gen;
  let one = choices => oneof_list(choices, rs);
  let around =
    one([
      fmt("[%s]"),
      fmt("(Int, [%s])"),
      fmt("(+ Nil + Cons(%s))"),
      fmt("(%s -> Int)"),
    ]);
  /* It takes the entry of a parameter, which is an error, or the parameter. */
  let (j, argument) =
    one([
      ("module J : a", fmt("%s")),
      ("module J : {type F = a}", fmt("%s..F")),
    ]);
  let of_ = q => fmt("S(%s)..F", argument(q));
  let (q, at, grows) =
    one([
      (fmt("type Q = {type F = %s}", of_("Q")), "Q", false),
      (fmt("type Q = (F = %s)", of_("Q")), "Q", false),
      (fmt("type Q = {type F = (Int, %s)}", of_("Q")), "Q", false),
      (fmt("type Q(b) = {type F = %s}", of_("Q(b)")), "Q(Bool)", false),
      (fmt("type Q(b) = {type F = %s}", of_("Q([b])")), "Q(Int)", true),
      (
        fmt("type Q(b) = {type F = (b, %s)}", of_("Q([b])")),
        "Q(Int)",
        true,
      ),
    ]);
  {
    names: [
      fmt("type S(a) = {%s; type F = %s}", j, around("S(a)..J..F")),
      q,
    ],
    grows,
    ty:
      one([
        of_(at),
        fmt("%s..F", at),
        fmt("(%s..F, %s)", at, of_(at)),
        of_(fmt("{type F = %s}", of_(at))),
      ]),
    other: of_("{type F = Bool}"),
  };
};

/* A function, an argument, and a program with both. */
let gen_call = rs => {
  open Gen;
  let at_a = "{ type T = A.T; let x : T; let read : T -> Int }";
  let pre =
    decl_a0
    ++ decl_a1
    ++ decl_f
    ++ decl_pair
    ++ fmt("module G : %s -> %s = fun m -> (m : %s) in ", at_a, sig0, sig0)
    ++ fmt("let make = fun (n : Int) -> (%s : %s) in ", mod0, sig0)
    ++ "let which = fun (n : Int) -> F in "
    ++ "module KA = A in ";
  let f =
    oneof_list(
      [
        "F",
        "G",
        fmt("(fun (p : %s) -> p)", sig0),
        fmt("(fun (p : %s) -> (p : %s))", sig0, sig0),
        "(if true then F else F)",
        "which(1 + 1)",
      ],
      rs,
    );
  let arg =
    oneof_list(
      [
        "A",
        "KA",
        "A1.N",
        "F(A)",
        "F(F(KA))",
        "Pair(A, KA)",
        "(if true then A else KA)",
        fmt("(A : %s)", sig0),
        "make(1 + 1)",
      ],
      rs,
    );
  let (name, client) =
    oneof_list(
      [
        ("the call", (f, arg) => fmt("%s(%s)", f, arg)),
        ("a member", (f, arg) => fmt("%s(%s).x", f, arg)),
        (
          "a member of the argument",
          (f, arg) => fmt("(%s.x, %s(%s).x)", arg, f, arg),
        ),
        (
          "two members of the argument",
          (_, arg) => fmt("%s.read(%s.x)", arg, arg),
        ),
        ("a call of it", (f, arg) => fmt("F(%s(%s))", f, arg)),
        (
          "two calls",
          (f, arg) => fmt("%s(%s).read(%s(%s).x)", f, arg, f, arg),
        ),
        (
          "the result of an argument's type",
          (f, arg) =>
            fmt(
              "let project : (m:%s) -> m.T = fun n -> n.x in let u=%s(%s) in u.read(project(u))",
              sig0,
              f,
              arg,
            ),
        ),
        (
          "beside the names",
          (f, arg) => fmt("F(A).read(%s(%s).x)", f, arg),
        ),
      ],
      rs,
    );
  (name, pre, client, f, arg);
};

/* -------------------------------------------------------------------------
   5. Laws — composing properties with QuickAndSlow counts and aims
   ------------------------------------------------------------------------- */

let typ_pair_aims = count => {
  let min_cat = max(1, count / 40);
  let abstract_path =
    QuickAndSlow.aim(~minimum=min_cat, "abstract paths in arguments");
  let recursive = QuickAndSlow.aim(~minimum=min_cat, "recursive families");
  let functor_ = QuickAndSlow.aim(~minimum=min_cat, "functor paths");
  let computed = QuickAndSlow.aim(~minimum=1, "computed signature routes");
  let limit = QuickAndSlow.aim(~maximum=20, "the comparison stopped");
  let reach_pair = (p: typ_pair) => {
    if (String.is_substring(p.s, ~substring=".T")
        || String.is_substring(p.pre, ~substring="type T;")) {
      QuickAndSlow.reach(abstract_path);
    };
    if (String.is_substring(p.kind, ~substring="recursive")
        || String.is_substring(p.kind, ~substring="coinductive")
        || String.is_substring(p.kind, ~substring="swapping")) {
      QuickAndSlow.reach(recursive);
    };
    if (String.is_substring(p.kind, ~substring="functor")) {
      QuickAndSlow.reach(functor_);
    };
    if (String.equal(p.kind, "computed signature route")) {
      QuickAndSlow.reach(computed);
    };
  };
  (limit, [abstract_path, recursive, functor_, computed, limit], reach_pair);
};

let law_equivalence = {
  let count = 400;
  let (limit, aims, reach_pair) = typ_pair_aims(count);
  QuickAndSlow.law(
    ~quick=3,
    ~count,
    ~parts=8,
    ~aims,
    "equal types are reflexive, symmetric, transitive and work contravariantly",
    QCheck.make(
      ~print=(p: typ_pair) => fmt("%s: %s = %s = %s", p.kind, p.s, p.t, p.u),
      gen_typ_pair,
    ),
    p => {
      QuickAndSlow.share(
        ~quick=2,
        ~key=p.s ++ p.t,
        [
          prop_reflexive(~limit),
          prop_symmetric_assignment(~limit),
          prop_contravariant_argument(~limit),
          prop_covariant_result(~limit),
          prop_transitive(~limit),
        ],
      )
      |> List.iter(~f=prop => prop(p));
      reach_pair(p);
      true;
    },
  );
};

let law_module_strengthening = {
  let deep = QuickAndSlow.aim(~minimum=10, "depth 2-3 submodules");
  let functor_ = QuickAndSlow.aim(~minimum=10, "functor applications");
  let limit = QuickAndSlow.aim(~maximum=10, "the comparison stopped");
  QuickAndSlow.law(
    ~quick=3,
    ~count=200,
    ~parts=4,
    ~aims=[deep, functor_, limit],
    "a module satisfies its own strengthened signature across depths and aliases",
    QCheck.make(
      ~print=(mp: mod_pair) => fmt("%s: %s at %s", mp.kind, mp.m, mp.view),
      gen_mod_pair,
    ),
    mp => {
      prop_module_strengthening(~limit, mp);
      if (String.is_substring(mp.kind, ~substring="depth 2")
          || String.is_substring(mp.kind, ~substring="depth 3")
          || String.is_substring(mp.kind, ~substring="3-deep")) {
        QuickAndSlow.reach(deep);
      };
      if (String.is_substring(mp.kind, ~substring="functor")) {
        QuickAndSlow.reach(functor_);
      };
      true;
    },
  );
};

let law_congruence = {
  let count = 400;
  let (limit, aims, reach_pair) = typ_pair_aims(count);
  let sig_ctx = QuickAndSlow.aim(~minimum=20, "signature item contexts");
  let gen = {
    open Gen;
    let+ p = gen_typ_pair
    and+ c1 = gen_context
    and+ c2 = gen_context;
    (p, c1, c2);
  };
  QuickAndSlow.law(
    ~quick=3,
    ~count,
    ~parts=8,
    ~aims=[sig_ctx, ...aims],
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
      reach_pair(p);
      if (String.is_substring(c1.name, ~substring="sig")
          || String.is_substring(c2.name, ~substring="sig")) {
        QuickAndSlow.reach(sig_ctx);
      };
      true;
    },
  );
};

let law_interchangeable = {
  let count = 300;
  let (limit, aims, reach_pair) = typ_pair_aims(count);
  QuickAndSlow.law(
    ~quick=2,
    ~count,
    ~parts=6,
    ~aims,
    "equal types are interchangeable in annotations, arguments, definitions, lists, cases and ==",
    QCheck.make(
      ~print=(p: typ_pair) => fmt("%s: %s = %s", p.kind, p.s, p.t),
      gen_typ_pair,
    ),
    p => {
      QuickAndSlow.share(
        ~quick=1,
        ~key=p.s ++ p.t,
        [
          prop_interchangeable_annotation(~limit),
          prop_interchangeable_argument(~limit),
          prop_interchangeable_definition(~limit),
          prop_interchangeable_list(~limit),
          prop_interchangeable_case(~limit),
          prop_interchangeable_equality(~limit),
        ],
      )
      |> List.iter(~f=prop => prop(p));
      reach_pair(p);
      true;
    },
  );
};

let law_escape = {
  let allowed = QuickAndSlow.aim(~minimum=20, "the call needs no path");
  let refused = QuickAndSlow.aim(~minimum=20, "the call needs a path");
  let limit = QuickAndSlow.aim(~maximum=10, "the comparison stopped");
  QuickAndSlow.law(
    ~quick=1,
    ~count=200,
    ~parts=4,
    ~aims=[allowed, refused, limit],
    "equal results need a path at the same calls and agree outside a module",
    QCheck.make(
      ~print=
        (ep: escape_pair) =>
          fmt("%s (%b): %s = %s", ep.kind, ep.may_escape, ep.s, ep.t),
      gen_escape_pair,
    ),
    ep => {
      prop_interchangeable_escape(~limit, ep);
      QuickAndSlow.reach(ep.may_escape ? allowed : refused);
      true;
    },
  );
};

let law_order_independence = {
  let count = 300;
  let limit = QuickAndSlow.aim(~maximum=20, "the comparison stopped");
  let mismatched =
    QuickAndSlow.aim(~minimum=10, "after an ill-typed earlier check");
  QuickAndSlow.law(
    ~quick=3,
    ~count,
    ~parts=6,
    ~aims=[mismatched, limit],
    "the verdict on an expression does not depend on what was checked before it",
    QCheck.make(~print=((label, _, _, _, _)) => label, gen_order_case),
    ((_, first_valid, pre, first, second)) => {
      prop_order_independent(~limit, ~first_valid, pre, first, second);
      if (!first_valid) {
        QuickAndSlow.reach(mismatched);
      };
      true;
    },
  );
};

let law_distinct = {
  let sites = QuickAndSlow.aim(~minimum=20, "different abstract sites");
  let functors = QuickAndSlow.aim(~minimum=20, "distinct functor paths");
  let manifest = QuickAndSlow.aim(~minimum=20, "manifest vs abstract");
  let limit = QuickAndSlow.aim(~maximum=10, "the comparison stopped");
  QuickAndSlow.law(
    ~quick=2,
    ~count=400,
    ~parts=8,
    ~aims=[sites, functors, manifest, limit],
    "distinct abstract and manifest types stay different through every way of writing",
    QCheck.make(
      ~print=(np: distinct_pair) => fmt("%s: %s != %s", np.kind, np.s, np.t),
      gen_distinct_pair,
    ),
    np => {
      prop_distinct(~limit, np);
      if (String.is_substring(np.kind, ~substring="site")
          || String.is_substring(np.kind, ~substring="resealed")) {
        QuickAndSlow.reach(sites);
      };
      if (String.is_substring(np.kind, ~substring="functor")) {
        QuickAndSlow.reach(functors);
      };
      if (String.is_substring(np.kind, ~substring="manifest")) {
        QuickAndSlow.reach(manifest);
      };
      true;
    },
  );
};

let law_no_subtyping = {
  let count = 200;
  let (limit, aims, reach_pair) = typ_pair_aims(count);
  let wider = QuickAndSlow.aim(~minimum=40, "one says more");
  QuickAndSlow.law(
    ~quick=4,
    ~count,
    ~parts=4,
    ~aims=[wider, ...aims],
    "without a path a type is taken exactly if it is equal: there is no subtyping",
    QCheck.make(
      ~print=
        ((equal, p: typ_pair)) =>
          fmt("%s: %s %s %s", p.kind, p.s, equal ? "=" : "!=", p.t),
      Gen.(
        bool
        >>= (
          equal =>
            map(p => (equal, p), equal ? gen_typ_pair : gen_wider_pair)
        )
      ),
    ),
    ((equal, p)) => {
      prop_no_subtyping(~limit, ~equal, p.pre, p.s, p.t);
      prop_no_subtyping_at_a_name(~limit, ~equal, p.pre, p.s, p.t);
      equal ? reach_pair(p) : QuickAndSlow.reach(wider);
      true;
    },
  );
};

let law_named_module = {
  let accepted = QuickAndSlow.aim(~minimum=20, "accepted");
  let refused = QuickAndSlow.aim(~minimum=20, "refused");
  QuickAndSlow.law(
    ~quick=2,
    ~count=150,
    ~parts=3,
    ~aims=[accepted, refused],
    "a name for a module changes no verdict, for the function and for the argument",
    QCheck.make(
      ~print=
        ((name, _, client, f, arg)) => fmt("%s: %s", name, client(f, arg)),
      gen_call,
    ),
    ((_, pre, client, f, arg)) => {
      prop_named_module(pre, client, f, arg);
      switch (verdict_of(pre ++ client(f, arg))) {
      | Clean(_) => QuickAndSlow.reach(accepted)
      | Limit
      | Refused(_) => QuickAndSlow.reach(refused)
      };
      true;
    },
  );
};

let law_scopes = {
  let accepted = QuickAndSlow.aim(~minimum=100, "accepted");
  let refused = QuickAndSlow.aim(~minimum=20, "refused");
  QuickAndSlow.law(
    ~quick=2,
    ~count=300,
    ~parts=6,
    ~aims=[accepted, refused],
    "a program gives one type wherever its scopes end, and as every branch of a case",
    QCheck.make(
      ~print=
        ({ kind, s, t }: scoped_pair) => fmt("%s: %s ~> %s", kind, s, t),
      gen_scoped_pair,
    ),
    ({ kind, s, t }) => {
      same_client(~property=kind, decl_scoped, s, t);
      switch (verdict_of(decl_scoped ++ s)) {
      | Clean(_) => QuickAndSlow.reach(accepted)
      | Limit
      | Refused(_) => QuickAndSlow.reach(refused)
      };
      true;
    },
  );
};

let law_type_scopes = {
  let without_error = QuickAndSlow.aim(~minimum=40, "names without an error");
  QuickAndSlow.law(
    ~quick=4,
    ~count=160,
    ~parts=4,
    ~aims=[without_error],
    "a type whose names have ended is what it is where they are written again",
    QCheck.make(
      ~print=
        ({ names, ty, other, _ }: scoped_types) =>
          fmt("%s; %s and %s", String.concat(~sep="; ", names), ty, other),
      gen_scoped_types,
    ),
    ({ names, grows, ty, other }) => {
      let within = e =>
        String.concat(List.map(names, ~f=name => name ++ " in ")) ++ e;
      let as_members =
        fmt(
          "module M = {%s; let it = fun (x : %s) -> x} in M.it",
          String.concat(~sep="; ", names),
          ty,
        );
      let errors = e => Laws.check(e).errors;
      /* The names can have errors of their own, each time that they are written. */
      let of_names = errors(within("1"));
      List.iter(
        [within(fmt("fun (x : %s) -> x", ty)), as_members],
        ~f=scope => {
          let more_at = expected => {
            let all =
              fmt("let it = (%s) in ", scope)
              ++ within(fmt("let same : %s -> %s = it in 1", ty, expected))
              |> errors;
            List.filter(all, ~f=e =>
              !List.mem(of_names, e, ~equal=String.equal)
            );
          };
          let more = more_at(ty);
          if (!List.is_empty(more) && !(grows && is_limit_error(more))) {
            fail_prop(
              "the same type",
              scope,
              String.concat(~sep="\n", more),
            );
          };
          /* What has an error can be `?`, which is any type. */
          if (List.is_empty(of_names)) {
            QuickAndSlow.reach(without_error);
            if (List.is_empty(more_at(other))) {
              fail_prop("another type", scope, "accepted at " ++ other);
            };
          };
        },
      );
      true;
    },
  );
};

/* A module that ends in a tuple, inside of the module K or around it. */
let a_scope_in_a_tuple =
  Alcotest.test_case(
    "A module that ends in a tuple leaves one type, inside or outside",
    `Quick,
    () => {
      let m = body =>
        "(module M : { type T; let x : T } = { type T = Int; let x = 1 } in "
        ++ body
        ++ ")";
      let members = "{ module I = M; let v = M.x }";
      same_client(
        ~property="a scope moved out",
        "",
        "({ module K = " ++ m(members) ++ " }, 1)",
        "(" ++ m("{ module K = " ++ members ++ " }") ++ ", 1)",
      );
    },
  );

/* A returned member still has its argument's type, even beside the module. */
let returned_member =
  Alcotest.test_case("a module returned beside its member", `Quick, () =>
    List.iter(
      [
        "type S = { type T; let x : T; let read : T -> Int } in module A : S = { type T = Int; let x = 1; let read = fun n -> n } in let f = fun (m : S) -> { module M = m; let v = m.x } in let k = f(A) in A.read(k.v)",
        "type S = { type T; let x : T; let read : T -> Int } in module A : S = { type T = Int; let x = 1; let read = fun n -> n } in let f = fun (m : S) -> { module M = ?; let v = m.x } in let k = f(A) in A.read(k.v)",
        decl_a0
        ++ fmt(
             "let f=fun (m:%s) -> {module M=m;let v=m.x} in f(A).M.read(A.x)",
             sig0,
           ),
        decl_a0
        ++ fmt(
             "let f=fun (m:%s) -> fun (_:Int) -> {module M=m;let v=m.x} in let k=f(A)(0) in A.read(k.v)",
             sig0,
           ),
      ],
      ~f=source =>
      ignore(Laws.clean(source))
    )
  );

/* The result at A or any second name for A has the type of the body at A. */
let call_is_body = (d: Laws.draw) => {
  let body = x =>
    switch (d.head) {
    | Simple => x ++ ".x"
    | Apply => "[" ++ x ++ ".x]"
    | Field => fmt("(%s.x, %s.read)", x, x)
    | Family => fmt("fun (_:Int) -> %s.x", x)
    | Member => fmt("{type T=%s.T; let get:T=%s.x}", x, x)
    | Both => fmt("{module N={let v=%s.x}}", x)
    };
  let pre = decl_a0 ++ fmt("let f=fun (m:%s) -> %s in ", sig0, body("m"));
  let source =
    pre
    ++ Laws.by(d, "A", a =>
         fmt(
           "let actual=f(%s) in let want=%s in (actual,want)",
           a,
           body("A"),
         )
       );
  let c = Laws.clean(source);
  let (_, actual, _) = var_type(c, "actual");
  let (ctx, want, _) = var_type(c, "want");
  if (!Typ.equal_up_to_aliases(ctx, actual, want)) {
    fail_prop(
      "call is body",
      source,
      Typ.pretty_print(actual) ++ " vs " ++ Typ.pretty_print(want),
    );
  };
};

/* In a written type, a member returning the argument names its type at that call. */
let returned_path = (d: Laws.draw) => {
  let (member, path) =
    d.shadow ? ("module M=m", "M") : ("module N={module M=m}", "N.M");
  let f = fmt("let f=fun (m:%s) -> {%s;let v=m.x} in ", sig0, member);
  let pre = decl_a0 ++ fmt("module Other:%s=%s in ", sig0, mod0) ++ f;
  let through = a => fmt("f(%s).%s.T", a, path);
  let source =
    pre ++ Laws.by(d, "A", a => fmt("let it:%s=A.x in it", through(a)));
  let (ctx, ty) = Laws.at_it(Laws.clean(source));
  Laws.reads(source, ctx, ty, "A.T");
  if (Typ.equal_up_to_aliases(
        ctx,
        ty,
        Laws.Show.read(ctx, through("Other")),
      )) {
    fail_prop("returned path", source, "both calls name the same type");
  };
  let outside = decl_a0 ++ fmt("let it=(%sf(A).v) in it", f);
  let (ctx, ty) = Laws.at_it(Laws.clean(outside));
  Laws.reads(outside, ctx, ty, "A.T");
};

/* Reading the displayed type binds exactly the occurrences that the function binds. */
let named_result_reads = (d: Laws.draw) => {
  let source =
    decl_a0
    ++ fmt(
         "fun (m:%s) -> let outside=m.x in let it=fun (m:%s) -> %s in it",
         sig0,
         sig0,
         d.shadow ? "(m.x,outside)" : "{type T=m.T;let v:T=m.x}",
       );
  let (ctx, ty) = Laws.at_it(Laws.clean(source));
  Laws.reads(source, ctx, ty, Laws.inspect(ctx, ty));
};

/* An eta expansion has the clients of f and stays distinct from g,
   even when a field in the return type is a hole. */
let eta_argument = (d: Laws.draw) => {
  let (input, expansion) =
    switch (d.head) {
    | Simple => ("Int", "fun x -> f(x)")
    | Field => ("(a=Int,b=Int)", "fun p -> f(p.a,p.b)")
    | Apply => ("(Int,Int)", "fun (x,y) -> f(x,y)")
    | Member => ("(Int,Int)", "fun p -> f(p)")
    | Family => ("Int -> Int", "fun x -> fun y -> f(x)(y)")
    | Both => ("Int -> (Int,Int)", "fun x -> fun (y,z) -> f(x)(y,z)")
    };
  let f = input ++ (d.shadow ? " -> {let y:?}" : " -> Int");
  let source =
    fmt(
      "fun (f:%s,g:%s) -> fun (h:(%s) -> %s) -> let it=h(%s).x in ",
      f,
      f,
      f,
      sig0,
      expansion,
    );
  let accepted = source ++ "h(f).read(it)";
  let (ctx, ty) = Laws.at_it(Laws.clean(accepted));
  Laws.reads(accepted, ctx, ty, "h(f).T");
  refuse(~property="eta keeps distinct arguments", source ++ "h(g).read(it)");
};

/* Merely forwarding the same number of arguments is insufficient. */
let permuted =
  Alcotest.test_case(
    "eta preserves argument order",
    `Quick,
    () => {
      let pre =
        fmt(
          "fun (f:(Int,Int) -> Int) -> fun (h:((Int,Int) -> Int) -> %s) -> ",
          sig0,
        );
      ignore(Laws.clean(pre ++ "h(f).read(h(fun (x,y) -> f(x,y)).x)"));
      refuse(
        ~property="eta preserves order",
        pre ++ "h(f).read(h(fun (x,y) -> f(y,x)).x)",
      );
    },
  );

/* An already known result can have a path shorter than the call. */
let eta_known =
  Alcotest.test_case(
    "eta at a result with its own name",
    `Quick,
    () => {
      let test = (arrow, f, body) => {
        let source =
          decl_a0
          ++ fmt(
               "let f=%s in fun (h:(%s) -> %s) -> let it=h(fun x -> %s).x in h(f).read(it)",
               f,
               arrow,
               sig0,
               body,
             );
        let (ctx, ty) = Laws.at_it(Laws.clean(source));
        Laws.reads(source, ctx, ty, "h(f).T");
      };
      test("Int -> " ++ sig0, "fun (_:Int) -> A", "f(x)");
      test("Int -> " ++ sig0, "fun (_:Int) -> A", "let y=f(x) in y");
      test(
        "(m:" ++ sig0 ++ ") -> m.T",
        "fun (m:" ++ sig0 ++ ") -> m.x",
        "let y=f(x) in y",
      );
    },
  );

/* Expanding functions independently inside a tuple preserves the whole argument. */
let eta_pair =
  Alcotest.test_case(
    "eta for functions in a tuple",
    `Quick,
    () => {
      let source =
        fmt(
          "fun (f:Int -> Int,g:Bool -> Bool) -> fun (h:((Int -> Int),(Bool -> Bool)) -> %s) -> let it=h((fun x -> f(x)),(fun y -> g(y))).x in h(f,g).read(it)",
          sig0,
        );
      let (ctx, ty) = Laws.at_it(Laws.clean(source));
      Laws.reads(source, ctx, ty, "h(f,g).T");
    },
  );

/* A supplied or deferred field has the same type when selected
   directly or through a returned module member. */
let tuple_result = (d: Laws.draw) => {
  let (field, call) =
    switch (d.head) {
    | Simple => ("a", "f(a=A,b=B)")
    | Field => ("b", "f(b=B,a=A)")
    | Apply => ("a", "f(a=A,b=_)(b=B)")
    | Family => ("b", "f(a=A,b=_)(b=B)")
    | Member => ("a", "let pair=(a=A,b=B) in f(pair)")
    | Both => ("b", "f(a=_,b=_)(a=A,b=B)")
    };
  let (body, result) =
    d.shadow
      ? (fmt("{module M=p.%s}", field), fmt("(%s).M.x", call))
      : (fmt("p.%s.x", field), call);
  let source =
    decl_a0
    ++ fmt(
         "module B:%s=%s in let f=fun (p:(a=%s,b=%s)) -> %s in let it=%s in it",
         sig0,
         mod0,
         sig0,
         sig0,
         body,
         result,
       );
  let (ctx, ty) = Laws.at_it(Laws.clean(source));
  let want = String.equal(field, "a") ? "A.T" : "B.T";
  if (!Typ.equal_up_to_aliases(ctx, ty, Laws.Show.read(ctx, want))) {
    fail_prop(
      "projected result",
      source,
      Typ.pretty_print(ty) ++ " vs " ++ want,
    );
  };
};

/* Renaming the argument leaves its projections bound. */
let rename_argument = (d: Laws.draw) => {
  let ty = x =>
    fmt("(%s:%s) -> (%s.T,%s)", x, sig0, x, d.shadow ? "A.T" : x ++ ".T");
  prop_symmetric_assignment({
    kind: "result",
    pre: decl_a0,
    s: ty("m"),
    t: ty("p"),
    u: ty("q"),
  });
};

/* The unused binder can be dropped. Distinct used binders must stay apart. */
let binder_examples =
  Alcotest.test_case(
    "unused, recursive and distinct parameters",
    `Quick,
    () => {
      ignore(
        Laws.clean(
          assign("", fmt("(m:%s) -> Int", sig0), sig0 ++ " -> Int"),
        ),
      );
      let rec_at = x => fmt("(%s:%s) -> R(%s.T)", x, sig0, x);
      ignore(
        Laws.clean(
          assign("type R(a) = (a,R([a])) in ", rec_at("m"), rec_at("p")),
        ),
      );
      refuse(
        ~property="different parameters",
        "type S="
        ++ sig0
        ++ " in "
        ++ assign("", "(m:S) -> (n:S) -> m.T", "(x:S) -> (y:S) -> y.T"),
      );
    },
  );

let results = (~quick=2, name, property) =>
  QuickAndSlow.law(
    ~quick,
    ~count=36,
    name,
    QCheck.make(~print=Laws.print, ~shrink=Laws.shrink, Laws.gen),
    d => {
      property(d);
      true;
    },
  );
/* Rebuilding every member from one module preserves its identity as an argument. */
let module_argument = (d: Laws.draw) => {
  let (pre, parent) = d.int_ ? (decl_a0, "A") : (decl_a1, "A1.N");
  let use =
    Laws.by(
      d,
      parent,
      other => {
        let x = fmt("let x=%s.x", other);
        let read = fmt("let read=%s.read", parent);
        let items = d.other_first ? x ++ ";" ++ read : read ++ ";" ++ x;
        let body = fmt("{type T=%s.T;%s}", other, items);
        let call =
          switch (d.head) {
          | Family =>
            fmt(
              "module Rebuilt:{type T=%s.T;let x:T;let read:T -> Int}=%s in F(Rebuilt).x",
              parent,
              body,
            )
          | _ when d.shadow => fmt("module Rebuilt=%s in F(Rebuilt).x", body)
          | _ => fmt("F(%s).x", body)
          };
        fmt("let it=%s in it", call);
      },
    );
  let source = pre ++ decl_f ++ use;
  let (ctx, ty) = Laws.at_it(Laws.clean(source));
  Laws.reads(source, ctx, ty, fmt("F(%s).T", parent));
};

/* Observing a different argument must distinguish the two calls themselves. */
let separate_arguments = (pre, left, right) => {
  let check = (a, b) => fmt("h(%s).read(h(%s).x)", a, b);
  ignore(Laws.clean(pre ++ check(left, left)));
  ignore(Laws.clean(pre ++ check(right, right)));
  refuse(~property="different module arguments", pre ++ check(left, right));
};

/* A common type for all the projections does not imply a common source. */
let different_module = (d: Laws.draw) => {
  let pre =
    "type S={let x:Int;let y:Int} in fun (p:S,q:S) -> "
    ++ fmt("fun (h:? -> %s) -> ", sig0);
  let other =
    switch (d.head) {
    | Simple => "{let x=p.x;let y=q.y}"
    | Member => "{let x=p.y;let y=p.x}"
    | Field => "{let x=p.x}"
    | Family => "{let x=p.x;let y=p.y;let z=1}"
    | Apply => "{let x=p.x;let y=p.y;type Extra=Int}"
    | Both => "{let x=p.x;let y=p.y+1}"
    };
  separate_arguments(pre ++ "module N=" ++ other ++ " in ", "p", "N");
};

/* A second seal creates its own hidden type, even over the same module. */
let sealed_again =
  Alcotest.test_case("a fresh seal is a different argument", `Quick, () =>
    separate_arguments(
      decl_a0
      ++ fmt("module B:%s=A in fun (h:%s -> %s) -> ", sig0, sig0, sig0),
      "A",
      "B",
    )
  );

/* A partial view of the source cannot supply its whole identity. */
let smaller_view =
  Alcotest.test_case(
    "all members of a smaller view are only some of the source", `Quick, () =>
    separate_arguments(
      "fun (p:{let x:Int;let y:Int}) -> module V:{let x:Int}=p in module N={let x=V.x} in "
      ++ fmt("fun (h:? -> %s) -> ", sig0),
      "p",
      "N",
    )
  );

/* A forwarded call must give the concrete parent's path. An unknown
   identity could accidentally accept the use of the wrong function. */
let forwarded_member =
  Alcotest.test_case(
    "the function member at its fresh argument",
    `Quick,
    () => {
      let pre =
        decl_a0
        ++ decl_f
        ++ "module N={type T=A.T;let x=A.x;let read=fun n -> A.read(n)} in ";
      let source = pre ++ "let it=F(N).x in it";
      let (ctx, ty) = Laws.at_it(Laws.clean(source));
      Laws.reads(source, ctx, ty, "F(A).T");
    },
  );

/* An application in a larger body is no longer a forwarding. */
let changed_function =
  Alcotest.test_case("the function changes the result", `Quick, () =>
    separate_arguments(
      "type S={let read:Int -> Int} in fun (p:S) -> module N={let read=fun n -> p.read(n)+1} in "
      ++ fmt("fun (h:S -> %s) -> ", sig0),
      "p",
      "N",
    )
  );

/* A comparison has one key under renaming. Capturing a different
   argument must change the key even if its domain is the same. */
let question_keys =
  Alcotest.test_case(
    "comparison keys distinguish the argument in scope",
    `Quick,
    () => {
      let (ctx, _) =
        Laws.at_it(Laws.clean("type S=" ++ sig0 ++ " in let it=1 in it"));
      List.iter(
        [false, true],
        ~f=casts => {
          let key = text =>
            Compare.question(
              ~casts,
              ctx,
              Laws.Show.read(ctx, text),
              Typ.temp(Atom(Int)),
            );
          let same = (a, b) => {
            let (x, xs) = key(a);
            let (y, ys) = key(b);
            String.equal(x, y) && List.equal(Definition.equal_needed, xs, ys);
          };
          let outer = "(m:S) -> (n:S) -> m.T";
          Alcotest.(check(bool))(
            "renaming",
            true,
            same(outer, "(x:S) -> (y:S) -> x.T"),
          );
          Alcotest.(check(bool))(
            "capture",
            false,
            same(outer, "(x:S) -> (y:S) -> y.T"),
          );
          Alcotest.(check(bool))(
            "unused",
            true,
            same("(m:S) -> Int", "S -> Int"),
          );
        },
      );
    },
  );

/* The parameter entries are identified by their labels in either order. */
let labeled_eta = (d: Laws.draw) => {
  let pre =
    "type F=(a=Int,b=Int) -> Int in fun (f:F) -> "
    ++ fmt("fun (h:F -> %s) -> ", sig0);
  List.iter(
    ["(b=y,a=x)", "(a=x,b=y)"],
    ~f=pat => {
      let g = (x, y) => {
        let args =
          d.shadow ? fmt("b=%s,a=%s", y, x) : fmt("a=%s,b=%s", x, y);
        fmt("fun %s -> f(%s)", pat, args);
      };
      let use = fn => pre ++ fmt("h(f).read(h(%s).x)", fn);
      ignore(Laws.clean(use(g("x", "y"))));
      refuse(
        ~property="swapping forwarded entries changes the argument",
        use(g("y", "x")),
      );
    },
  );
};

/* The returned argument still selects the same abstract type in a further
   call, independently of any use of it in a second field. */
let returned_client = (d: Laws.draw) => {
  let items =
    switch (d.head) {
    | Simple => "module M=m"
    | Field
    | Family => "module M=m;let v=?"
    | Member => "let v=?;module M=m"
    | Apply
    | Both => d.other_first ? "module M=m;let v=m.x" : "let v=m.x;module M=m"
    };
  let pre =
    fmt(
      "type C={type T;let x:T} in fun (a:C,b:C) -> fun (h:C -> %s) -> let f=fun (m:C) -> {%s} in ",
      sig0,
      items,
    );
  let source =
    pre
    ++ Laws.by(d, "a", x => fmt("let it=h(f(%s).M).x in h(a).read(it)", x));
  let (ctx, ty) = Laws.at_it(Laws.clean(source));
  Laws.reads(source, ctx, ty, "h(a).T");
  refuse(
    ~property="the result still distinguishes arguments",
    pre ++ "h(b).read(h(f(a).M).x)",
  );
};

/* Only projections of A can rebuild A, even when their values are literals. */
let literal_members =
  Alcotest.test_case(
    "projections with known values still identify their source",
    `Quick,
    () => {
      let pre =
        fmt(
          "module A={let x=1;let y=2} in fun (h:{let x:Int;let y:Int} -> %s) -> ",
          sig0,
        );
      let source = pre ++ "let it=h({let x=A.x;let y=A.y}).x in h(A).read(it)";
      let (ctx, ty) = Laws.at_it(Laws.clean(source));
      Laws.reads(source, ctx, ty, "h(A).T");
      separate_arguments(pre ++ "module N={let x=1;let y=2} in ", "A", "N");
    },
  );

/* A hole in the type of a projection cannot change which module supplied it. */
let projected_client = (d: Laws.draw) => {
  let (field, forward) =
    switch (d.head) {
    | Simple
    | Member => ("?", "p.y")
    | Field
    | Family => ("Int -> ?", "p.y")
    | Apply
    | Both => ("Int -> ?", "fun x -> p.y(x)")
    };
  let (decl, def) = d.shadow ? ("type T;", "type T=p.T;") : ("", "");
  let source =
    fmt(
      "type W={%slet x:Int;let y:%s} in fun (p:W,q:W) -> fun (h:W -> %s) -> let it=h({%slet x=p.x;let y=%s}).x in ",
      decl,
      field,
      sig0,
      def,
      forward,
    );
  let accepted = source ++ "h(p).read(it)";
  let (ctx, ty) = Laws.at_it(Laws.clean(accepted));
  Laws.reads(accepted, ctx, ty, "h(p).T");
  refuse(
    ~property="the projections still distinguish p from q",
    source ++ "h(q).read(it)",
  );
};

let dependent_results =
  List.concat([
    [
      Alcotest.test_case(
        "an unused parameter prints as an ordinary arrow",
        `Quick,
        () => {
          let source =
            decl_a0
            ++ fmt("let it:(p:%s) -> Int = fun p -> p.read(p.x) in it", sig0);
          let (ctx, ty) = Laws.at_it(Laws.clean(source));
          let ordinary = Laws.Show.read(ctx, sig0 ++ " -> Int");
          Alcotest.(check(string))(
            "display",
            Laws.inspect(ctx, ordinary),
            Laws.inspect(ctx, ty),
          );
        },
      ),
    ],
    [returned_member],
    [
      Alcotest.test_case(
        "the same returned member in two branches",
        `Quick,
        () => {
          let mk = n =>
            fmt("fun (%s:%s) -> {module X=%s;let y=%s.x}", n, sig0, n, n);
          ignore(
            Laws.clean(
              decl_a0
              ++ fmt(
                   "let f=if true then (%s) else (%s) in A.read(f(A).y)",
                   mk("p"),
                   mk("q"),
                 ),
            ),
          );
        },
      ),
      Alcotest.test_case(
        "joining a parameterless branch before parameterized ones",
        `Quick,
        () => {
          let mk = (b1, b2, b3) =>
            decl_a0
            ++ fmt("module B : %s = %s in ", sig0, mod0)
            ++ fmt(
                 "let f = case 1 | 1 => (%s) | 2 => (%s) | _ => (%s) end in let (_, m) = f(B) in B.read(m.x)",
                 b1,
                 b2,
                 b3,
               );
          let hole_branch = fmt("fun (p:%s) -> (A, ?)", sig0);
          let q_branch = fmt("fun (q:%s) -> (A, q)", sig0);
          let r_branch = fmt("fun (r:%s) -> (A, r)", sig0);
          ignore(Laws.clean(mk(hole_branch, q_branch, r_branch)));
          ignore(Laws.clean(mk(q_branch, r_branch, hole_branch)));
        },
      ),
    ],
    results(
      "a call has the type of its body at any equal path",
      call_is_body,
    ),
    results(
      ~quick=1,
      "renaming the parameter preserves the arrow",
      rename_argument,
    ),
    results(~quick=1, "an eta expansion is the same argument", eta_argument),
    [permuted, eta_known, eta_pair, binder_examples],
    results("a result selects the supplied entry", tuple_result),
    results("a named result reads back under shadowing", named_result_reads),
    results(
      ~quick=1,
      "a returned member names its argument at each call",
      returned_path,
    ),
    results(
      ~quick=1,
      "all projections of a module give the same argument",
      module_argument,
    ),
    results(
      ~quick=1,
      "changing a module projection changes the argument",
      different_module,
    ),
    [
      sealed_again,
      smaller_view,
      forwarded_member,
      changed_function,
      question_keys,
    ],
    results(
      ~quick=1,
      "eta preserves the binding of labeled arguments",
      labeled_eta,
    ),
    results(
      ~quick=1,
      "a returned argument has the same clients with an unused or missing field",
      returned_client,
    ),
    [literal_members],
    results(
      ~quick=1,
      "a projection with a hole in its type still identifies the argument",
      projected_client,
    ),
    [
      Alcotest.test_case(
        "shadowless hole projection and narrowed hole projection",
        `Quick,
        () => {
          let mk = rhs =>
            fmt(
              "type W={let x:Int;let y:?} in fun (p:W,q:W) -> fun (h:W -> %s) -> let it=h({let x=p.x;let y=%s}).x in ",
              sig0,
              rhs,
            );
          let direct = mk("p.y");
          let accepted = direct ++ "h(p).read(it)";
          let (ctx, ty) = Laws.at_it(Laws.clean(accepted));
          Laws.reads(accepted, ctx, ty, "h(p).T");
          refuse(
            ~property="shadowless hole projection distinguishes p from q",
            direct ++ "h(q).read(it)",
          );
          let narrowed = mk("(p.y : Int)");
          ignore(Laws.clean(narrowed ++ "h(p).read(it)"));
          ignore(Laws.clean(narrowed ++ "h(q).read(it)"));
        },
      ),
    ],
  ]);

let tests = (
  "Module equality laws",
  List.concat([
    dependent_results,
    [a_scope_in_a_tuple],
    law_equivalence,
    law_module_strengthening,
    law_congruence,
    law_interchangeable,
    law_escape,
    law_order_independence,
    law_distinct,
    law_no_subtyping,
    law_named_module,
    law_scopes,
    law_type_scopes,
  ]),
);
